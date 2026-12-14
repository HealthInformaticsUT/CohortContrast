"""Private, immutable patient-study drafts shared by Dash callback processes.

Browser stores carry opaque aliases only. The server resolves those aliases to
complete R-saved bundles outside the study directory and web assets.
"""

import hashlib
import logging
import math
import os
from pathlib import Path
import re
import shutil
import tempfile
import time
import uuid

import diskcache
import pyarrow.parquet as pq


_PREFIX = "_ccv_draft_"
_ALIAS = re.compile(r"^_ccv_draft_[0-9a-f]{32}$")
_VERSION = "patient-drafts-v1"
_registry = None
logger = logging.getLogger(__name__)


def viewer_mapping_timeout():
    value = os.environ.get("CONTRAST_VIEWER_MAPPING_TIMEOUT_SECONDS", "3600").strip().lower()
    if value == "none":
        return None
    try:
        seconds = float(value)
    except ValueError:
        seconds = float("nan")
    if not math.isfinite(seconds) or seconds <= 0:
        raise ValueError("CONTRAST_VIEWER_MAPPING_TIMEOUT_SECONDS must be positive finite seconds or 'none'.")
    return seconds


def _namespace(data_dir):
    return hashlib.sha256(str(Path(data_dir).resolve()).encode()).hexdigest()[:24]


def _session(value):
    if not isinstance(value, str) or not value.strip() or len(value) > 200:
        raise ValueError("A valid Viewer session is required. Reload the page and try again.")
    return value


def _inside(path, parent):
    try:
        Path(path).resolve().relative_to(Path(parent).resolve())
        return True
    except ValueError:
        return False


def _alive(pid):
    try:
        os.kill(int(pid), 0)
        return True
    except ProcessLookupError:
        return False
    except (PermissionError, ValueError, TypeError):
        return True


class StudyDraftRegistry:
    def __init__(self, cache, data_dir=None):
        cache_root = Path(cache.directory).resolve()
        # Unsaved state stays in the Viewer process, shared with workers by IPC.
        from data.working_memory import MemoryCache
        self.cache = MemoryCache(str(cache_root))
        self.private_root = cache_root / "patient-study-drafts"
        self.namespaces = set()
        if data_dir is not None:
            self.namespaces.add(_namespace(data_dir))

    def key(self, kind, namespace, *parts):
        return (_VERSION, kind, namespace, *parts)

    def touch(self, session_id, namespace=None):
        if not session_id:
            return
        for ns in ([namespace] if namespace else self.namespaces):
            self.cache.set(self.key("session", ns, session_id), time.time())

    def current(self, data_dir, session_id, source_study):
        if not session_id:
            return None
        ns = _namespace(data_dir)
        self.namespaces.add(ns)
        alias = self.cache.get(self.key("current", ns, session_id, source_study))
        if alias:
            try:
                info = self.resolve(data_dir, alias)
            except ValueError:
                self.cache.delete(self.key("current", ns, session_id, source_study))
                return None
            if info is None or info.get("session_id") != session_id:
                return None
        return alias

    def resolve(self, data_dir, alias):
        if not isinstance(alias, str) or not alias.startswith(_PREFIX):
            return None
        if not _ALIAS.fullmatch(alias):
            raise ValueError("Invalid mapped-study draft.")
        ns = _namespace(data_dir)
        self.namespaces.add(ns)
        info = self.cache.get(self.key("alias", ns, alias))
        if not isinstance(info, dict):
            raise ValueError("This mapped-study draft is no longer available. Select the original study again.")
        root = Path(info["root"])
        expected = Path(data_dir).resolve() if info.get('memory') else self.private_root / ns
        if not _inside(root, expected) or root.is_symlink() or not root.is_dir():
            raise ValueError("The mapped-study draft is unavailable or invalid.")
        self.touch(info["session_id"], ns)
        return info

    def context(self, data_dir, selected_study, session_id):
        from data.comparisons import resolve_study_path
        session_id = _session(session_id)
        branch, identity = resolve_study_path(data_dir, selected_study)
        base = str(selected_study).split("/")[0]
        draft = self.resolve(data_dir, base)
        if draft and draft["session_id"] != session_id:
            raise ValueError("This draft belongs to another Viewer session.")
        source_name = draft["source_study"] if draft else base
        ns = _namespace(data_dir)
        self.namespaces.add(ns)
        self.touch(session_id, ns)
        return dict(namespace=ns, session_id=session_id, source_study=source_name,
                    selected_study=selected_study, root=Path(identity["root"]),
                    source_root=Path(draft["source_root"]) if draft else Path(identity["root"]),
                    draft_alias=base if draft else None, comparison=identity.get("comparison"),
                    occurrence=identity.get("occurrence_mode", "all"), identity=identity, draft=draft)

    def capability(self, data_dir, selected_study, session_id):
        from data.comparisons import load_comparison_manifest
        from data.r_mapping import backend_info
        from utils.helpers import is_exports_enabled
        result = dict(available=False, reason="Select a patient-level study.", is_draft=False,
                      draft_alias=None, saved=False, can_save=False)
        if not selected_study:
            return result
        try:
            ctx = self.context(data_dir, selected_study, session_id)
            root = ctx["root"]
            manifest = load_comparison_manifest(root)
            if manifest:
                if manifest["mode"] != "patient":
                    raise ValueError("Summary data cannot be merged. Load the complete patient-level study.")
                canonical = (root / "target/data_patients.parquet").is_file() and all(
                    (root / entry["path"] / "control_data_patients.parquet").is_file()
                    for entry in manifest["comparisons"])
                if not canonical and manifest.get("occurrence_mode", "all") != "all":
                    raise ValueError("Merging needs the complete canonical patient study, not a projected occurrence folder.")
            else:
                if not all((root / (name + ".parquet")).is_file()
                           for name in ("data_patients", "data_initial", "data_person", "data_features")):
                    raise ValueError("Summary data cannot be merged. Load the complete patient-level study.")
                if ctx["identity"].get("saved_occurrence_mode", "all") != "all":
                    raise ValueError("Merging needs the complete canonical patient study, not a projected occurrence folder.")
            backend = backend_info()
            if not backend.get("available"):
                raise ValueError(backend.get("reason") or "The matching R mapping backend is unavailable.")
            current = self.current(data_dir, session_id, ctx["source_study"])
            if current != ctx["draft_alias"]:
                raise ValueError("The study changed. Its latest mapped draft will be reloaded; retry the action there.")
            result.update(available=True, reason="", source_study=ctx["source_study"],
                          draft_alias=current, is_draft=ctx["draft_alias"] is not None,
                          saved=bool(ctx["draft"] and ctx["draft"].get("saved_to")),
                          can_save=is_exports_enabled(), suggested_concept_id=self.next_id(ctx))
        except (ValueError, OSError) as exc:
            result["reason"] = str(exc)
        return result

    def next_id(self, ctx):
        """Find an unused negative ID across canonical records and history."""
        root = ctx["root"]
        paths = ([root / "target/data_patients.parquet"] +
                 list((root / "comparisons").glob("*/control_data_patients.parquet")))
        if not any(path.is_file() for path in paths):
            paths = [root / "data_patients.parquet"]
        paths += [root / "complementaryMappingTable.parquet", root / "concept_log.parquet"]
        signature = tuple((str(p), p.stat().st_size, p.stat().st_mtime_ns) for p in paths if p.is_file())
        key = self.key("next-id", ctx["namespace"], hashlib.sha256(repr(signature).encode()).hexdigest())
        cached = self.cache.get(key)
        if cached is not None:
            while ctx.get('draft') and cached in ctx['draft'].get('new_ids',[]):
                cached=str(int(cached)-1)
            return cached
        occupied = set()
        for path in paths:
            if not path.is_file():
                continue
            parquet = pq.ParquetFile(path)
            columns = [name for name in ("CONCEPT_ID", "NEW_CONCEPT_ID") if name in parquet.schema.names]
            for batch in parquet.iter_batches(columns=columns):
                for column in batch.columns:
                    for value in column.unique().to_pylist():
                        text = str(value)
                        if text.endswith(".0"):
                            text = text[:-2]
                        if re.fullmatch(r"[+-]?[0-9]+", text):
                            occupied.add(int(text))
        candidate = -1
        while candidate in occupied:
            candidate -= 1
        value = str(candidate)
        self.cache.set(key, value, expire=86400)
        return value

    def _begin(self, ctx, request_id=None, kind=None, deadline=300):
        key = self.key("busy", ctx["namespace"], ctx["session_id"], ctx["source_study"])
        token = uuid.uuid4().hex
        with self.cache.transact():
            busy = self.cache.get(key)
            if busy and _alive(busy.get("pid")) and time.time() - busy.get("updated", busy.get("started", 0)) < 3600:
                raise ValueError("Another merge or save is in progress for this study. Wait for it to finish.")
            current = self.current_from_context(ctx)
            if current != ctx["draft_alias"]:
                raise ValueError("The mapped study changed. Its latest draft will be reloaded; retry the action there.")
            now = time.time()
            self.cache.set(key, dict(token=token, pid=os.getpid(), started=now, updated=now), expire=3600)
            if request_id:
                self.cache.set(self.key("job", ctx["namespace"], ctx["session_id"], ctx["source_study"]),
                    dict(token=token, request_id=request_id, session_id=ctx["session_id"], source_study=ctx["source_study"],
                         selected_study=ctx["selected_study"], view_root=ctx["draft_alias"] or ctx["source_study"],
                         kind=kind, status="running", started=now, updated=now, elapsed_seconds=0,
                         stage=None, stage_elapsed_seconds=0, deadline_seconds=deadline), expire=86400)
        return key, token

    def _progress_scope(self, data_dir, selected_study, session_id):
        session_id = _session(session_id)
        base = str(selected_study or "").split("/")[0]
        if not base:
            return None
        draft = self.resolve(data_dir, base)
        if draft and draft["session_id"] != session_id:
            return None
        source = draft["source_study"] if draft else base
        ns = _namespace(data_dir)
        return self.key("job", ns, session_id, source), self.key("busy", ns, session_id, source)

    def progress(self, data_dir, selected_study, session_id, request_id=None):
        scope = self._progress_scope(data_dir, selected_study, session_id)
        if not scope:
            return None
        record = self.cache.get(scope[0])
        if not record or (request_id and record.get("request_id") != request_id):
            return None
        if record["status"] in {"running", "cancelling"}:
            busy = self.cache.get(scope[1])
            if not busy or (busy.get("token") == record.get("token") and not _alive(busy.get("pid"))):
                # A dead callback cannot publish through the registry. Keep the
                # prior draft and let normal private-session cleanup retire files.
                with self.cache.transact():
                    current = self.cache.get(scope[0])
                    if current and current.get("token") == record.get("token"):
                        record = dict(current, status="complete", updated=time.time())
                        record["result"] = dict(status="error", kind=record["kind"], request_id=record["request_id"],
                            session_id=session_id, selected_study=record["selected_study"], source_study=record["source_study"],
                            view_root=record["view_root"], message="The operation stopped unexpectedly. Your original study and previous successful draft were retained; retry the action.")
                        self.cache.set(scope[0], record, expire=86400)
        value = {k: v for k, v in record.items() if k != "token"}
        if value["status"] in {"running", "cancelling"}:
            value["elapsed_seconds"] = max(0, time.time()-record["started"])
            value["heartbeat_age_seconds"] = max(0, time.time()-record["updated"])
        return value

    def cancel(self, data_dir, selected_study, session_id, request_id):
        scope = self._progress_scope(data_dir, selected_study, session_id)
        if not scope or not request_id:
            return False
        with self.cache.transact():
            record, busy = self.cache.get(scope[0]), self.cache.get(scope[1])
            if (not record or not busy or record.get("request_id") != request_id
                    or record.get("token") != busy.get("token") or record.get("status") not in {"running", "cancelling"}):
                return False
            busy["cancel_requested"] = True
            record["status"] = "cancelling"
            self.cache.set(scope[1], busy, expire=3600)
            self.cache.set(scope[0], record, expire=86400)
        return True

    def _report_progress(self, ctx, busy_key, token, value):
        from data.r_mapping import MappingBackendError
        with self.cache.transact():
            self._unchanged(ctx, busy_key, token)
            busy = self.cache.get(busy_key)
            if busy.get("cancel_requested"):
                return False
            key = self.key("job", ctx["namespace"], ctx["session_id"], ctx["source_study"])
            record = self.cache.get(key)
            if not record or record.get("token") != token:
                raise MappingBackendError("The operation lease changed. No stale result was applied.")
            now = time.time()
            for name in ("unit", "completed", "total"):
                if name not in value:
                    record.pop(name, None)
            record.update(value, updated=now, elapsed_seconds=max(0, now-record["started"]))
            busy["updated"] = now
            self.cache.set(busy_key, busy, expire=3600)
            self.cache.set(key, record, expire=86400)
            self.touch(ctx["session_id"], ctx["namespace"])
        return True

    def current_from_context(self, ctx):
        return self.cache.get(self.key("current", ctx["namespace"], ctx["session_id"], ctx["source_study"]))

    def _unchanged(self, ctx, busy_key, token):
        busy = self.cache.get(busy_key) or {}
        if busy.get("token") != token or self.current_from_context(ctx) != ctx["draft_alias"]:
            raise ValueError("The study changed while the action was running. No stale result was applied.")
        if busy.get("cancel_requested"):
            from data.r_mapping import MappingBackendError
            error = MappingBackendError("The operation was cancelled. No new draft or study copy was applied; your original study and previous successful draft were retained.")
            error.cancelled = True
            raise error

    def _finish(self, busy_key, token):
        with self.cache.transact():
            if (self.cache.get(busy_key) or {}).get("token") == token:
                self.cache.delete(busy_key)

    def operate(self, kind, data_dir, selected_study, session_id, *, mapping_rows=None, output_path=None, request_id=None):
        from data.r_mapping import run_mapping, save_study
        result = dict(status="error", kind=kind, session_id=session_id, selected_study=selected_study,
                      source_study=str(selected_study or "").split("/")[0],
                      view_root=str(selected_study or "").split("/")[0], request_id=uuid.uuid4().hex)
        diagnostic_seed = result["request_id"]
        busy_key = token = transaction_root = None
        try:
            if request_id is not None and (not isinstance(request_id, str) or not re.fullmatch(r"[A-Za-z0-9_.:-]{1,128}", request_id)):
                raise ValueError("The operation request is invalid. Reload the page and retry.")
            deadline = viewer_mapping_timeout() if request_id is not None else 300
            if request_id:
                result["request_id"] = request_id
            ctx = self.context(data_dir, selected_study, session_id)
            result["source_study"] = ctx["source_study"]
            result["view_root"] = ctx["draft_alias"] or result["view_root"]
            result["draft_alias"] = ctx["draft_alias"]
            capability = self.capability(data_dir, selected_study, session_id)
            if not capability["available"]:
                raise ValueError(capability["reason"])
            if kind == "save" and not capability["can_save"]:
                raise ValueError("Saving study copies is disabled for this Viewer run.")
            busy_key, token = self._begin(ctx, request_id, kind, deadline)
            options = dict(comparison=ctx["comparison"], occurrence=ctx["occurrence"])
            if request_id:
                options.update(timeout=deadline, progress=lambda value: self._report_progress(ctx, busy_key, token, value))
            if kind == "merge":
                alias = _PREFIX + uuid.uuid4().hex
                from data.incremental_mapping import prepare_request, combine_state
                from data.r_mapping import run_incremental_mapping, _mapping_rows, _snapshot
                normalized = _mapping_rows(mapping_rows)
                before_source = _snapshot(ctx['source_root'])
                previous = self.working_state(ctx) if ctx['draft_alias'] else None
                if previous and previous.get('source_fingerprint') != before_source:
                    raise ValueError('The source study changed. Reopen it before making another edit.')
                request = prepare_request(ctx['source_root'], normalized, previous, ctx['comparison'], ctx['occurrence'])
                saved = run_incremental_mapping(request, timeout=deadline, progress=options.get('progress'))
                if saved.get("diagnostic_id"):
                    result["diagnostic_id"] = saved["diagnostic_id"]
                if _snapshot(ctx['source_root']) != before_source:
                    raise ValueError('The source study changed during merging. No edit was applied.')
                state = combine_state(previous, saved, request)
                state['source_fingerprint'] = before_source
                signature=hashlib.sha256(repr(before_source).encode()).hexdigest()
                new_ids=set((ctx.get('draft') or {}).get('new_ids',[]))
                new_ids.update(row['NEW_CONCEPT_ID'] for row in normalized)
                info = dict(root=str(ctx['source_root']), source_root=str(ctx["source_root"]),
                            source_study=ctx["source_study"], session_id=session_id,
                            created=time.time(), saved_to=None,memory=True,alias=alias,
                            revision=state['study_revision'],signature=signature,new_ids=sorted(new_ids),
                            occurrence_modes=state['available_occurrences'],occurrence_mode=ctx['occurrence'])
                with self.cache.transact():
                    self._unchanged(ctx, busy_key, token)
                    self.cache.set(self.key('working',ctx['namespace'],alias),state)
                    self.cache.set(self.key("alias", ctx["namespace"], alias), info)
                    self.cache.set(self.key("current", ctx["namespace"], session_id, ctx["source_study"]), alias)
                result.update(status="success", draft_alias=alias,
                              message="Merge applied. Unsaved changes are held in this Viewer session. Save Study State Copy to write them to disk.")
            elif kind == "save":
                if ctx.get('draft') and ctx['draft'].get('memory'):
                    from data.r_mapping import _snapshot
                    if self.working_state(ctx)['source_fingerprint']!=_snapshot(ctx['source_root']):
                        raise ValueError('The source study changed after this unsaved edit. No study copy was saved.')
                if not isinstance(output_path, str) or not output_path.strip():
                    raise ValueError("Enter a new output folder for the complete mapped study.")
                output = Path(output_path).expanduser()
                output = (output if output.is_absolute() else Path(data_dir) / output).resolve()
                if output.name.startswith(_PREFIX):
                    raise ValueError("Choose a study folder name without the reserved _ccv_draft_ prefix.")
                if output.exists():
                    raise ValueError("Output folder already exists. Choose a new folder.")
                if (_inside(output, ctx["source_root"]) or _inside(output, ctx["root"])
                        or _inside(output, self.private_root)):
                    raise ValueError("Save outside the original study and private draft folders.")
                # R verifies a complete staged copy first. Publish only after
                # checking the active generation, on the destination filesystem.
                transaction_root = Path(tempfile.mkdtemp(prefix=".viewer-save-", dir=output.parent))
                staged_output = transaction_root / "study"
                if ctx.get('draft') and ctx['draft'].get('memory'):
                    from data.r_mapping import save_working_study
                    state=self.working_state(ctx)
                    saved=save_working_study(ctx['source_root'],staged_output,state['mapping_batches'],**options)
                else:
                    saved = save_study(ctx["root"], staged_output, **options)
                if saved.get("diagnostic_id"):
                    result["diagnostic_id"] = saved["diagnostic_id"]
                if not saved.get("success"):
                    raise ValueError(saved.get("error") or "The complete study could not be saved.")
                with self.cache.transact():
                    self._unchanged(ctx, busy_key, token)
                    if output.exists() or output.is_symlink():
                        raise ValueError("Output folder already exists. Choose a new folder.")
                    staged_output.rename(output)
                    if ctx["draft_alias"]:
                        info = dict(ctx["draft"])
                        info["saved_to"] = str(output)
                        self.cache.set(self.key("alias", ctx["namespace"], ctx["draft_alias"]), info)
                result.update(status="success", draft_alias=ctx["draft_alias"], saved_name=output.name,
                              message=f"Saved the complete study copy as {output.name}, including all comparators and occurrence views.")
            else:
                raise ValueError("Unknown mapping action.")
        except Exception as exc:
            result["message"] = str(exc)
            progress = self.cache.get(self.key("job", ctx["namespace"], ctx["session_id"], ctx["source_study"])) if busy_key is not None else None
            progress = progress if progress and progress.get("token") == token else {}
            diagnostic = getattr(exc, "diagnostic_id", None) or result.get("diagnostic_id") or progress.get("diagnostic_id")
            diagnostic = diagnostic if isinstance(diagnostic, str) and re.fullmatch(r"[0-9a-f]{32}", diagnostic) else diagnostic_seed
            result["diagnostic_id"] = diagnostic
            from data.r_mapping import _STAGES, MappingBackendError
            if isinstance(exc, MappingBackendError) and "Diagnostic " + diagnostic not in result["message"]:
                result["message"] += " Diagnostic " + diagnostic + "."
            stage = getattr(exc, "last_stage", None) or progress.get("stage")
            stage = stage if isinstance(stage, str) and stage in _STAGES else None
            deadline = getattr(exc, "deadline_seconds", None) if getattr(exc, "deadline_seconds", None) is not None else progress.get("deadline_seconds")
            if stage is not None:
                result["last_stage"] = stage
            if isinstance(deadline, (int, float)) and not isinstance(deadline, bool) and 0 < deadline < float("inf"):
                result["deadline_seconds"] = deadline
            # Native output can contain clinical details; log only controlled
            # diagnostics, including failures returned rather than raised.
            logger.warning("Patient mapping action=%s status=error diagnostic=%s last_stage=%s deadline_seconds=%s",
                           kind if kind in {"merge", "save"} else "invalid", diagnostic, stage,
                           result.get("deadline_seconds"))
        finally:
            if result["status"] == "error" and not result.get("message"):
                result["message"] = "The operation stopped unexpectedly. Your original study and previous successful draft were retained; retry the action."
            if transaction_root is not None:
                started = time.monotonic()
                try:
                    shutil.rmtree(transaction_root, ignore_errors=True)
                finally:
                    logger.info("Patient mapping diagnostic=%s phase=registry_cleanup elapsed_seconds=%.6f",
                                result.get("diagnostic_id", result["request_id"]), time.monotonic() - started)
            if busy_key is not None:
                key = self.key("job", ctx["namespace"], ctx["session_id"], ctx["source_study"])
                with self.cache.transact():
                    record = self.cache.get(key)
                    if record and record.get("token") == token:
                        now = time.time()
                        record.update(status="complete", updated=now, elapsed_seconds=max(0, now-record["started"]), result=dict(result))
                        self.cache.set(key, record, expire=86400)
                self._finish(busy_key, token)
        return result

    def working_state(self, ctx):
        value=self.cache.get(self.key('working',ctx['namespace'],ctx['draft_alias']))
        if not isinstance(value,dict):
            raise ValueError('This unsaved working session is no longer available. Reopen the original study.')
        return value

    def remember_clustering(self,data_dir,selected,session_id,model):
        if not isinstance(model,dict) or not model.get('patient_assignments') or not model.get('optimal_cluster_count'):
            return False
        if model.get('_study_key',selected)!=selected:
            return False
        try:
            ctx=self.context(data_dir,selected,session_id)
            if self.current_from_context(ctx)!=ctx['draft_alias']:
                return False
            key=self.key('models',ctx['namespace'],session_id,ctx['source_study'])
            scope=(ctx['comparison'],ctx['occurrence'])
            with self.cache.transact():
                if self.current_from_context(ctx)!=ctx['draft_alias']:
                    return False
                models=self.cache.get(key,{})
                models[scope]=dict(model)
                self.cache.set(key,models)
            return True
        except (ValueError,TypeError,KeyError):
            return False

    def clustering_snapshot(self,data_dir,selected,session_id):
        try:
            ctx=self.context(data_dir,selected,session_id)
            models=self.cache.get(self.key('models',ctx['namespace'],session_id,ctx['source_study']),{})
            return models.get((ctx['comparison'],ctx['occurrence']))
        except (ValueError,TypeError,KeyError):
            return None

    def remember_feature_rows(self,data_dir,selected,session_id,frame):
        try:
            ctx=self.context(data_dir,selected,session_id)
            cachekey=self.key('feature-rows',ctx['namespace'],session_id,ctx['source_study'])
            with self.cache.transact():
                if self.current_from_context(ctx)!=ctx['draft_alias']:
                    return False
                snapshots=self.cache.get(cachekey,{})
                snapshots[(ctx['comparison'],ctx['occurrence'])]=dict(generation=ctx['draft_alias'],frame=frame)
                self.cache.set(cachekey,snapshots)
            return True
        except (ValueError,TypeError,KeyError):
            return False

    def feature_rows_snapshot(self,data_dir,selected,session_id):
        try:
            ctx=self.context(data_dir,selected,session_id)
            snapshots=self.cache.get(self.key('feature-rows',ctx['namespace'],session_id,ctx['source_study']),{})
            value=snapshots.get((ctx['comparison'],ctx['occurrence']))
            return value.get('frame') if value else None
        except (ValueError,TypeError,KeyError):
            return None

    def cleanup(self, max_idle_seconds=10800):
        now = time.time()
        for key in list(self.cache.iterkeys()):
            if not isinstance(key, tuple) or len(key) != 4 or key[:2] != (_VERSION, "session"):
                continue
            _, _, ns, owner = key
            if now - float(self.cache.get(key, default=now)) <= max_idle_seconds:
                continue
            retired_session = None
            with self.cache.transact():
                if now - float(self.cache.get(key, default=now)) <= max_idle_seconds:
                    continue
                keys = list(self.cache.iterkeys())
                busy = [self.cache.get(k) for k in keys if isinstance(k, tuple) and len(k) == 5
                        and k[:3] == (_VERSION, "busy", ns) and k[3] == owner]
                if any(value and _alive(value.get("pid")) for value in busy):
                    continue
                private_session = self.private_root / ns / hashlib.sha256(owner.encode()).hexdigest()
                if private_session.exists():
                    retired_session = private_session.with_name(".expired-" + uuid.uuid4().hex)
                    try:
                        private_session.rename(retired_session)
                    except OSError:
                        # Leave ownership intact and retry on a later cleanup.
                        continue
                for k in keys:
                    if not isinstance(k, tuple) or len(k) < 3 or k[0] != _VERSION or k[2] != ns:
                        continue
                    if len(k) == 5 and k[1] == "current" and k[3] == owner:
                        self.cache.delete(k)
                    elif len(k) == 4 and k[1] == "alias":
                        info = self.cache.get(k)
                        if isinstance(info, dict) and info.get("session_id") == owner:
                            self.cache.delete(self.key('working',ns,k[3]))
                            self.cache.delete(k)
                    elif len(k)==5 and k[1] in {'models','feature-rows'} and k[3]==owner:
                        self.cache.delete(k)
                self.cache.delete(key)
            # Reactivation may now create a new session directory. Delete only
            # the immutable tree retired while ownership was locked.
            if retired_session is not None and _inside(retired_session, self.private_root):
                shutil.rmtree(retired_session, ignore_errors=True)


def configure_drafts(cache, data_dir=None):
    global _registry
    _registry = StudyDraftRegistry(cache, data_dir)
    return _registry


def _get_registry():
    global _registry
    if _registry is None:
        from data.cache import initialize_disk_cache
        _registry = StudyDraftRegistry(initialize_disk_cache())
    return _registry


def resolve_draft(data_dir, alias):
    # Ordinary study resolution must not initialise disk state.
    if not isinstance(alias, str) or not alias.startswith(_PREFIX):
        return None
    return _get_registry().resolve(data_dir, alias)


def working_draft_state(data_dir,alias):
    registry=_get_registry()
    info=registry.resolve(data_dir,alias)
    if not info or not info.get('memory'):
        return None
    return registry.working_state(dict(namespace=_namespace(data_dir),draft_alias=alias))


def remember_patient_clustering(data_dir,selected_study,session_id,model_snapshot):
    return _get_registry().remember_clustering(data_dir,selected_study,session_id,model_snapshot)


def patient_clustering_snapshot(data_dir,selected_study,session_id):
    return _get_registry().clustering_snapshot(data_dir,selected_study,session_id)


def remember_patient_feature_rows(data_dir,selected_study,session_id,frame):
    return _get_registry().remember_feature_rows(data_dir,selected_study,session_id,frame)


def patient_feature_rows_snapshot(data_dir,selected_study,session_id):
    return _get_registry().feature_rows_snapshot(data_dir,selected_study,session_id)


def current_draft(data_dir, session_id, source_study):
    return _get_registry().current(data_dir, session_id, source_study) if session_id else None


def logical_study(data_dir, base):
    info = resolve_draft(data_dir, base)
    return info["source_study"] if info else base


def capability_patient_study(data_dir, selected_study, session_id):
    return _get_registry().capability(data_dir, selected_study, session_id)


def merge_patient_study(data_dir, selected_study, session_id, mapping_rows, *, request_id=None):
    return _get_registry().operate("merge", data_dir, selected_study, session_id, mapping_rows=mapping_rows, request_id=request_id)


def save_patient_study(data_dir, selected_study, session_id, output_path, *, request_id=None):
    return _get_registry().operate("save", data_dir, selected_study, session_id, output_path=output_path, request_id=request_id)


def patient_study_progress(data_dir, selected_study, session_id, request_id=None):
    return _get_registry().progress(data_dir, selected_study, session_id, request_id)


def cancel_patient_study(data_dir, selected_study, session_id, request_id):
    return _get_registry().cancel(data_dir, selected_study, session_id, request_id)


def touch_draft_session(session_id):
    if _registry is not None:
        _registry.touch(session_id)


def cleanup_drafts(max_idle_seconds=10800):
    if _registry is not None:
        _registry.cleanup(max_idle_seconds)
