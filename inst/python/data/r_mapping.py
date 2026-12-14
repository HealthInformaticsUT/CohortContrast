"""Transactional viewer mappings through the exact CohortContrast R backend.

This module never recalculates clinical data in Python or installs R packages.
The caller owns draft registration/publication after a successful transaction.
"""
from functools import lru_cache
import hashlib
import json
import logging
import math
import os
from pathlib import Path
import queue
import re
import shutil
import signal
import subprocess
import tempfile
import threading
import time
import uuid


logger = logging.getLogger(__name__)
_STAGE_PREFIX = "COHORTCONTRAST_STAGE "
_OUTPUT_LIMIT = 65536
_STAGES = {
    "bootstrap": "starting the R backend", "load_study": "loading the complete study",
    "select_view": "selecting the current view", "validate_mapping": "validating the mapping",
    "apply_mapping": "applying the mapping", "validate_membership": "checking cohort membership",
    "save_study": "saving the complete study", "reload_study": "reloading the saved study",
    "validate_roundtrip": "checking the saved study", "publish_study": "publishing the complete study",
    "complete": "finishing the transaction",
}


def _bounded_output(value):
    """Keep a bounded local diagnostic tail; it is never included in UI/logs."""
    if isinstance(value, bytes):
        value = value[-_OUTPUT_LIMIT:].decode("utf-8", errors="replace")
    return str(value or "")[-_OUTPUT_LIMIT:].replace("\x00", "")


def _checkpoints(stderr):
    """Accept only the helper's controlled aggregate checkpoint schema."""
    result = []
    for line in _bounded_output(stderr).splitlines():
        if not line.startswith(_STAGE_PREFIX):
            continue
        try:
            item = json.loads(line[len(_STAGE_PREFIX):])
            if not isinstance(item, dict) or set(item) not in (
                    {"stage", "elapsed_seconds"}, {"stage", "elapsed_seconds", "completed", "total", "unit"}):
                continue
            elapsed = item["elapsed_seconds"]
            if (not isinstance(item["stage"], str) or item["stage"] not in _STAGES
                    or isinstance(elapsed, bool) or not isinstance(elapsed, (int, float))
                    or not math.isfinite(elapsed) or elapsed < 0
                    or (result and elapsed < result[-1]["elapsed_seconds"])):
                continue
            clean = dict(stage=item["stage"], elapsed_seconds=float(elapsed))
            if "unit" in item:
                if (item["unit"] not in {"comparisons", "occurrence_views"}
                        or any(isinstance(item[k], bool) or not isinstance(item[k], int) for k in ("completed", "total"))
                        or not 0 <= item["completed"] <= item["total"] <= 10000):
                    continue
                clean.update({k: item[k] for k in ("completed", "total", "unit")})
            result.append(clean)
        except (ValueError, TypeError, OverflowError):
            continue
    return tuple(result[-64:])


class MappingBackendError(RuntimeError):
    """The R mapping transaction failed without publishing a draft."""

    def __init__(self, message, *, diagnostic_id=None, checkpoints=(), deadline_seconds=None,
                 stdout="", stderr=""):
        super().__init__(message)
        self.diagnostic_id = diagnostic_id
        self.checkpoints = tuple(checkpoints)
        self.last_stage = self.checkpoints[-1]["stage"] if self.checkpoints else None
        self.deadline_seconds = deadline_seconds
        self.stdout = _bounded_output(stdout)
        self.stderr = _bounded_output(stderr)


def _log_diagnostic(diagnostic_id, status, checkpoints, timeout):
    # Never log native output, request data, paths, or clinical values.
    level = logging.INFO if status == "success" else logging.WARNING
    logger.log(level, "R mapping diagnostic=%s status=%s deadline_seconds=%s checkpoints=%s",
               diagnostic_id, status, timeout, json.dumps(checkpoints, separators=(",", ":")))


def _stop_native(process):
    """Terminate only the session/process group created for this invocation."""
    if os.name == "posix":
        try:
            os.killpg(process.pid, signal.SIGTERM)
        except ProcessLookupError:
            pass
        except PermissionError:
            if process.poll() is None:
                raise
        try:
            process.wait(timeout=2)
        except subprocess.TimeoutExpired:
            pass
        try:
            os.killpg(process.pid, signal.SIGKILL)
        except ProcessLookupError:
            pass
        except PermissionError:
            if process.poll() is None:
                raise
    else:
        # taskkill's /T targets this owned process and its descendants only.
        subprocess.run(["taskkill", "/PID", str(process.pid), "/T", "/F"],
                       stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL, check=False)
    process.wait()


def _run_native(arguments, *, env, timeout, diagnostic_id, progress=None, input_data=None,
                stdout_limit=_OUTPUT_LIMIT):
    """Drain both pipes continuously, reporting controlled stages and heartbeats."""
    process = subprocess.Popen(arguments, env=env, shell=False,
                               stdin=subprocess.PIPE if input_data is not None else subprocess.DEVNULL,
                               stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                               start_new_session=(os.name == "posix"))
    tails = {"stdout": bytearray(), "stderr": bytearray()}
    events = queue.Queue(maxsize=64)
    def drain(name, pipe):
        pending = b""
        oversized = False
        try:
            while True:
                chunk = os.read(pipe.fileno(), 4096)
                if not chunk:
                    break
                tails[name].extend(chunk)
                limit = stdout_limit if name == "stdout" else _OUTPUT_LIMIT
                del tails[name][:-limit]
                if name != "stderr":
                    continue
                pending += chunk
                while b"\n" in pending:
                    line, pending = pending.split(b"\n", 1)
                    if not oversized:
                        for item in _checkpoints(line):
                            try:
                                events.put_nowait(item)
                            except queue.Full:
                                try:
                                    events.get_nowait()
                                except queue.Empty:
                                    pass
                                events.put_nowait(item)
                    oversized = False
                if len(pending) > 4096:
                    pending = b""
                    oversized = True
        except (OSError, ValueError):
            pass
        finally:
            pipe.close()
    threads = [threading.Thread(target=drain, args=(name, pipe), daemon=True)
               for name, pipe in (("stdout", process.stdout), ("stderr", process.stderr))]
    for thread in threads:
        thread.start()
    if input_data is not None:
        def send_input():
            try:
                process.stdin.write(input_data.encode('utf-8') if isinstance(input_data, str) else input_data)
                process.stdin.flush()
            except (BrokenPipeError, OSError):
                pass
            finally:
                process.stdin.close()
        sender = threading.Thread(target=send_input, daemon=True)
        sender.start()
        threads.append(sender)
    started = stage_started = time.monotonic()
    latest, checkpoints, sent = None, [], 0.0
    def collect():
        nonlocal latest, stage_started
        changed = False
        while not events.empty():
            item = events.get_nowait()
            if latest and item["elapsed_seconds"] < latest["elapsed_seconds"]:
                continue
            if not latest or item["stage"] != latest["stage"]:
                stage_started = time.monotonic()
            latest = item
            checkpoints.append(item)
            del checkpoints[:-64]
            changed = True
        return changed
    def notify():
        now = time.monotonic()
        value = dict(status="running", diagnostic_id=diagnostic_id, stage=latest["stage"] if latest else "bootstrap",
                     elapsed_seconds=now-started, stage_elapsed_seconds=now-stage_started,
                     deadline_seconds=timeout)
        if latest:
            value.update({k: latest[k] for k in ("completed", "total", "unit") if k in latest})
        try:
            accepted = progress(value) if progress is not None else None
        except OSError as exc:
            raise MappingBackendError("The operation stopped because progress storage is unavailable. "
                "Your original study and previous successful draft were retained. Diagnostic " + diagnostic_id + ".",
                diagnostic_id=diagnostic_id, checkpoints=checkpoints, deadline_seconds=timeout) from exc
        if accepted is False:
            error = MappingBackendError("The operation was cancelled. No new draft or study copy was applied; "
                "your original study and previous successful draft were retained. Diagnostic " + diagnostic_id + ".",
                diagnostic_id=diagnostic_id, checkpoints=checkpoints, deadline_seconds=timeout)
            error.cancelled = True
            raise error
    try:
        while True:
            changed = collect()
            now = time.monotonic()
            if changed or now-sent >= 1:
                notify(); sent = now
            if timeout is not None and now-started >= timeout:
                raise subprocess.TimeoutExpired(arguments, timeout)
            if process.poll() is not None:
                break
            time.sleep(.05)
        for thread in threads:
            thread.join(timeout=1)
        collect()
        notify()
        completed = subprocess.CompletedProcess(arguments, process.returncode,
            (bytes(tails["stdout"]).decode('utf-8', errors='replace') if stdout_limit > _OUTPUT_LIMIT
             else _bounded_output(bytes(tails["stdout"]))), _bounded_output(bytes(tails["stderr"])))
        completed.checkpoints = tuple(checkpoints)
        return completed
    except BaseException as exc:
        _stop_native(process)
        for thread in threads:
            thread.join(timeout=1)
        collect()
        if isinstance(exc, subprocess.TimeoutExpired):
            exc.stdout, exc.stderr = bytes(tails["stdout"]), bytes(tails["stderr"])
            exc.checkpoints = tuple(checkpoints)
        if isinstance(exc, MappingBackendError):
            exc.stdout, exc.stderr = _bounded_output(bytes(tails["stdout"])), _bounded_output(bytes(tails["stderr"]))
            exc.diagnostic_id = exc.diagnostic_id or diagnostic_id
            if not exc.checkpoints:
                exc.checkpoints = tuple(checkpoints)
                exc.last_stage = checkpoints[-1]["stage"] if checkpoints else None
            exc.deadline_seconds = timeout
        raise


def _package_root():
    python_root = Path(__file__).resolve().parents[1]
    parent = python_root.parent
    return parent.parent if parent.name == "inst" and (parent.parent / "DESCRIPTION").is_file() else parent


def _backend_config():
    trusted = _package_root().resolve()
    supplied = os.environ.get("CONTRAST_VIEWER_R_PACKAGE_DIR")
    package = Path(supplied).expanduser().resolve() if supplied else trusted
    if package != trusted:
        raise MappingBackendError("The R backend package differs from this viewer. Restart it with runCohortContrastViewer() from the intended CohortContrast package.")
    helper = package / ("inst/r/viewer_mapping.R" if (package / "inst/python").is_dir() else "r/viewer_mapping.R")
    if not helper.is_file():
        raise MappingBackendError("This CohortContrast installation has no R mapping bridge. Update the package and restart the viewer.")
    rscript = os.environ.get("CONTRAST_VIEWER_RSCRIPT") or shutil.which("Rscript")
    if not rscript:
        for candidate in ("/usr/local/bin/Rscript", "/opt/homebrew/bin/Rscript"):
            if Path(candidate).is_file():
                rscript = candidate
                break
    if not rscript or not Path(rscript).is_file() or not os.access(rscript, os.X_OK):
        raise MappingBackendError("Rscript is unavailable. Start the viewer from R with runCohortContrastViewer() to enable patient-level mappings.")
    libraries = os.environ.get("CONTRAST_VIEWER_R_LIBRARIES", "")
    if libraries:
        try:
            parsed = json.loads(libraries)
            if not isinstance(parsed, list) or not all(isinstance(item, str) and item for item in parsed):
                raise ValueError()
        except (ValueError, TypeError):
            raise MappingBackendError("CONTRAST_VIEWER_R_LIBRARIES must be a JSON list of R library paths.") from None
    return str(Path(rscript).resolve()), str(package), str(helper), libraries


def run_incremental_mapping(request, *, timeout=300, progress=None):
    """Compute an unsaved edit using pipes only; no request/result/study files."""
    rscript, package, _helper, libraries = _backend_config()
    helper = Path(package) / ('inst/r/viewer_incremental_mapping.R'
        if (Path(package) / 'inst/python').is_dir() else 'r/viewer_incremental_mapping.R')
    if not helper.is_file():
        raise MappingBackendError('This installation has no in-memory mapping backend. Update the package and restart the Viewer.')
    diagnostic = uuid.uuid4().hex
    env = os.environ.copy()
    env['CONTRAST_VIEWER_R_PACKAGE_DIR'] = package
    if libraries:
        env['CONTRAST_VIEWER_R_LIBRARIES'] = libraries
        env['R_LIBS'] = os.pathsep.join(json.loads(libraries))
    try:
        completed = _run_native([rscript, '--vanilla', str(helper)], env=env, timeout=timeout,
            diagnostic_id=diagnostic, progress=progress,
            input_data=json.dumps(request, ensure_ascii=False, allow_nan=False),
            stdout_limit=128 * 1024**2)
    except subprocess.TimeoutExpired as error:
        raise MappingBackendError('The in-memory merge timed out. The previous working study was retained. Diagnostic '+diagnostic+'.',
            diagnostic_id=diagnostic, checkpoints=_observed_checkpoints(error), deadline_seconds=timeout) from error
    except OSError as error:
        raise MappingBackendError('Could not start the in-memory R backend. Diagnostic '+diagnostic+'.', diagnostic_id=diagnostic) from error
    try:
        response = json.loads(completed.stdout)
    except (ValueError, TypeError):
        response = None
    if completed.returncode or not isinstance(response, dict) or response.get('success') is not True:
        # R diagnostics may contain clinical values. Keep them out of UI/logs.
        raise MappingBackendError('The in-memory R merge failed; no edit was applied. Diagnostic '+diagnostic+'.',
            diagnostic_id=diagnostic, checkpoints=_observed_checkpoints(completed),
            deadline_seconds=timeout, stderr=completed.stderr, stdout=_bounded_output(completed.stdout))
    response['diagnostic_id'] = diagnostic
    return response


def save_working_study(source_root, output_root, mapping_batches, comparison=None,
                       occurrence='all', *, timeout=300, progress=None):
    """Materialize RAM edits only after an explicit Save action."""
    return _run('save', source_root, output_root, [], comparison, occurrence,
        timeout=timeout, progress=progress,
        extra=dict(mapping_batches=mapping_batches, validation='lean'))


def _observed_checkpoints(outcome):
    """Keep live stage history even when native output rolls out of its tail."""
    streamed = getattr(outcome, "checkpoints", None)
    return tuple(streamed[-64:]) if streamed is not None else _checkpoints(outcome.stderr)


def _invoke(config, request, timeout, progress=None):
    rscript, package, helper, libraries = config
    transaction = request.get("transaction")
    diagnostic_id = transaction if isinstance(transaction, str) and re.fullmatch(r"[0-9a-f]{32}", transaction) else uuid.uuid4().hex
    env = os.environ.copy()
    env["CONTRAST_VIEWER_R_PACKAGE_DIR"] = package
    if libraries:
        env["CONTRAST_VIEWER_R_LIBRARIES"] = libraries
        # R needs these paths at startup, before jsonlite can decode the pin.
        env["R_LIBS"] = os.pathsep.join(json.loads(libraries))
    with tempfile.TemporaryDirectory(prefix="cohortcontrast-r-mapping-") as temporary:
        root = Path(temporary)
        req, res = root / "request.json", root / "response.json"
        req.write_text(json.dumps(request, ensure_ascii=False, allow_nan=False), encoding="utf-8")
        try:
            arguments = [rscript, "--vanilla", helper, str(req), str(res)]
            if request.get("action") == "probe":
                completed = subprocess.run(arguments, env=env, shell=False, capture_output=True, text=True, timeout=timeout)
            else:
                completed = _run_native(arguments, env=env, timeout=timeout,
                                        diagnostic_id=diagnostic_id, progress=progress)
        except subprocess.TimeoutExpired as exc:
            checkpoints = _observed_checkpoints(exc)
            _log_diagnostic(diagnostic_id, "timeout", checkpoints, timeout)
            stage = " while " + _STAGES[checkpoints[-1]["stage"]] if checkpoints else ""
            operation = "save" if request.get("action") == "save" else "merge" if request.get("action") == "mapping" else "R backend check"
            message = (f"The {operation} timed out after {timeout:g} seconds{stage}. "
                       "No new draft or study copy was applied; your original study and previous successful draft were retained. "
                       f"Diagnostic {diagnostic_id}.")
            raise MappingBackendError(message, diagnostic_id=diagnostic_id, checkpoints=checkpoints,
                                      deadline_seconds=timeout, stdout=exc.stdout, stderr=exc.stderr) from exc
        except OSError as exc:
            _log_diagnostic(diagnostic_id, "start_error", (), timeout)
            raise MappingBackendError("Could not start the R mapping backend: " + str(exc),
                                      diagnostic_id=diagnostic_id, deadline_seconds=timeout) from exc
        except MappingBackendError as exc:
            _log_diagnostic(diagnostic_id, "cancelled" if getattr(exc, "cancelled", False) else "error",
                            exc.checkpoints, timeout)
            raise
        checkpoints = _observed_checkpoints(completed)
        response = None
        if res.is_file():
            try:
                response = json.loads(res.read_text(encoding="utf-8"))
            except (ValueError, OSError):
                pass
        if completed.returncode or not isinstance(response, dict) or not response.get("success"):
            reason = response.get("error") if isinstance(response, dict) else None
            if not reason:
                # Unstructured R output can contain clinical values. Keep it
                # on the exception only; preserve this known dependency hint.
                native = _bounded_output(completed.stderr or completed.stdout)
                exit_status = (f"was stopped by signal {-completed.returncode}" if completed.returncode < 0
                               else f"exited with status {completed.returncode}" if completed.returncode else "did not return a valid result")
                stage = " while " + _STAGES[checkpoints[-1]["stage"]] if checkpoints else ""
                reason = ("The R mapping backend requires jsonlite."
                          if not checkpoints and any(re.fullmatch(
                              r"Error: The R mapping backend requires (?:jsonlite|the installed jsonlite dependency)\.?", line)
                              for line in native.splitlines())
                          else f"The R process {exit_status}{stage}. Diagnostic {diagnostic_id}.")
            _log_diagnostic(diagnostic_id, "error", checkpoints, timeout)
            raise MappingBackendError(str(reason), diagnostic_id=diagnostic_id, checkpoints=checkpoints,
                                      deadline_seconds=timeout, stdout=completed.stdout, stderr=completed.stderr)
        _log_diagnostic(diagnostic_id, "success", checkpoints, timeout)
        response["diagnostic_id"] = diagnostic_id
        return response


@lru_cache(maxsize=8)
def _probe(config, helper_mtime):
    try:
        result = _invoke(config, {"action": "probe"}, 45)
        return {"available": True, "reason": "", **{key: result[key] for key in ("package_root", "package_version", "rscript") if key in result}}
    except MappingBackendError as exc:
        return {"available": False, "reason": str(exc)}


def backend_info():
    """Probe required public exports in the exact installed/development package."""
    try:
        config = _backend_config()
        return dict(_probe(config, Path(config[2]).stat().st_mtime_ns))
    except (MappingBackendError, OSError) as exc:
        return {"available": False, "reason": str(exc)}


def _integer(value, field):
    if isinstance(value, bool) or not isinstance(value, (str, int)):
        raise MappingBackendError(field + " must be an exact integer string, never a floating-point identifier.")
    text = str(value)
    if not re.fullmatch(r"-?(?:0|[1-9][0-9]*)", text) or abs(int(text)) > 2**53 - 1:
        raise MappingBackendError(field + " must be a whole number within R's exact concept-ID range.")
    return str(int(text))


def _mapping_rows(rows):
    if not isinstance(rows, (list, tuple)) or not rows:
        raise MappingBackendError("Choose at least one fully scoped concept mapping.")
    required = {"CONCEPT_ID", "NEW_CONCEPT_ID", "NEW_CONCEPT_NAME", "HERITAGE", "ABSTRACTION_LEVEL"}
    allowed = required | {"CONCEPT_NAME", "NEW_HERITAGE", "NEW_ABSTRACTION_LEVEL", "TYPE"}
    result, destinations, sources = [], {}, {}
    for original in rows:
        if not isinstance(original, dict):
            raise MappingBackendError("Each mapping must be a concept-only JSON object.")
        row = {str(key).upper(): value for key, value in original.items()}
        if len(row) != len(original) or not required.issubset(row) or set(row) - allowed:
            raise MappingBackendError("Mappings require explicit CONCEPT_ID, NEW_CONCEPT_ID, NEW_CONCEPT_NAME, HERITAGE and ABSTRACTION_LEVEL; patient/event fields are not accepted.")
        source = _integer(row["CONCEPT_ID"], "CONCEPT_ID")
        destination = _integer(row["NEW_CONCEPT_ID"], "NEW_CONCEPT_ID")
        level = _integer(row["ABSTRACTION_LEVEL"], "ABSTRACTION_LEVEL")
        heritage, name = row["HERITAGE"], row["NEW_CONCEPT_NAME"]
        if not isinstance(heritage, str) or not heritage.strip() or any(char in heritage for char in "\r\n\x00"):
            raise MappingBackendError("HERITAGE must be an explicit, non-empty source domain.")
        heritage = heritage.strip()
        if not isinstance(name, str) or not name.strip() or "\x00" in name:
            raise MappingBackendError("NEW_CONCEPT_NAME must be non-empty text.")
        if row.get("NEW_HERITAGE", heritage) != heritage or _integer(row.get("NEW_ABSTRACTION_LEVEL", level), "NEW_ABSTRACTION_LEVEL") != level:
            raise MappingBackendError("Viewer mappings cannot combine domains or abstraction levels.")
        scope = (heritage, level, name.strip())
        if destination in destinations and destinations[destination] != scope:
            raise MappingBackendError("Each destination group must use one domain, abstraction level and name.")
        destinations[destination] = scope
        source_key = (source, heritage, level)
        if source_key in sources and sources[source_key] != (destination, name.strip()):
            raise MappingBackendError("A source concept has conflicting destinations.")
        sources[source_key] = (destination, name.strip())
        result.append(dict(CONCEPT_ID=source, NEW_CONCEPT_ID=destination, NEW_CONCEPT_NAME=name.strip(),
                           HERITAGE=heritage, ABSTRACTION_LEVEL=level, TYPE="viewer"))
    return result


def _occurrence(value):
    if value is None:
        return "all"
    if isinstance(value, bool) or not isinstance(value, (str, int)):
        raise MappingBackendError("occurrence must be all, first, or an integer from 1 to 10.")
    text = str(value).strip().lower()
    if text in {"all", "na"}:
        return "all"
    if text in {"first", "1"}:
        return "first"
    if text in {str(number) for number in range(2, 11)}:
        return text
    raise MappingBackendError("occurrence must be all, first, or an integer from 1 to 10.")


def _snapshot(folder):
    result = {}
    for path in sorted(folder.rglob("*")):
        if path.is_symlink():
            raise MappingBackendError("Patient study folders must not contain symbolic links.")
        if path.is_file():
            digest = hashlib.sha256()
            with path.open("rb") as handle:
                for block in iter(lambda: handle.read(1024 * 1024), b""):
                    digest.update(block)
            result[str(path.relative_to(folder))] = digest.hexdigest()
    return result


def _remove(path):
    if path.is_symlink() or path.is_file():
        path.unlink()
    elif path.is_dir():
        shutil.rmtree(path)


def _cleanup(stage, output, transaction):
    # Only unique transaction paths and an output bearing OUR token are owned.
    _remove(stage)
    marker = output / ".viewer-bridge-transaction.json"
    try:
        owned = not output.is_symlink() and json.loads(marker.read_text())["transaction"] == transaction
    except (OSError, ValueError, KeyError, TypeError):
        owned = False
    if owned:
        _remove(output)


def _run(action, source_root, output_root, mapping_rows, comparison, occurrence, timeout, progress=None, extra=None):
    if action == "save" and os.environ.get("CONTRAST_VIEWER_ALLOW_EXPORTS", "1").strip().lower() not in {"1", "true", "yes", "on"}:
        raise MappingBackendError("Saving studies is disabled for this viewer session.")
    if comparison is not None and (not isinstance(comparison, str) or not re.fullmatch(r"[A-Za-z][A-Za-z0-9_-]*", comparison)):
        raise MappingBackendError("Choose a valid named comparison.")
    mode = _occurrence(occurrence)
    rows = _mapping_rows(mapping_rows) if action == "mapping" else []
    if timeout is not None and (isinstance(timeout, bool) or not isinstance(timeout, (int, float)) or not math.isfinite(timeout) or timeout <= 0):
        raise MappingBackendError("timeout must be a positive number of seconds or None.")
    source_input, output_input = Path(source_root).expanduser(), Path(output_root).expanduser()
    if source_input.is_symlink() or not source_input.is_dir():
        raise MappingBackendError("The source must be a complete local patient study folder.")
    source = source_input.resolve()
    if output_input.exists() or output_input.is_symlink():
        raise MappingBackendError("The output folder already exists. Choose a new folder; existing studies are never overwritten.")
    if not output_input.parent.is_dir():
        raise MappingBackendError("The output parent directory must already exist.")
    output = output_input.parent.resolve() / output_input.name
    if source == output or source in output.parents or output in source.parents:
        raise MappingBackendError("Source and output study folders must be separate, without nesting.")
    config = _backend_config()
    transaction = uuid.uuid4().hex
    started = time.monotonic()
    before = _snapshot(source)
    logger.info("R mapping diagnostic=%s phase=source_fingerprint_before elapsed_seconds=%.6f",
                transaction, time.monotonic() - started)
    stage = output.parent / ("." + output.name[:60] + "-viewer-" + transaction)
    request = dict(action=action, source_root=str(source), output_root=str(output), stage_root=str(stage),
                   transaction=transaction, mapping_rows=rows, comparison=comparison, occurrence=mode)
    if extra:
        request.update(extra)
    owned_stage = False
    try:
        stage.mkdir(mode=0o700)
        owned_stage = True
        (stage / ".viewer-bridge-transaction.json").write_text(json.dumps({"transaction": transaction}))
        result = _invoke(config, request, timeout, progress=progress) if progress is not None else _invoke(config, request, timeout)
        started = time.monotonic()
        after = _snapshot(source)
        logger.info("R mapping diagnostic=%s phase=source_fingerprint_after elapsed_seconds=%.6f",
                    transaction, time.monotonic() - started)
        if after != before:
            raise MappingBackendError("The source study changed during mapping. The draft was discarded; reload the current source and retry.")
        if result.get("output_root") != str(output) or not output.is_dir():
            raise MappingBackendError("The R backend did not return the requested complete study folder.")
        marker = output / ".viewer-bridge-transaction.json"
        try:
            verified = json.loads(marker.read_text())["transaction"] == transaction
        except (OSError, ValueError, KeyError, TypeError):
            verified = False
        if not verified:
            raise MappingBackendError("The R backend output transaction could not be verified.")
        marker.unlink()
        _remove(stage)
        return result
    except BaseException as exc:
        if isinstance(exc, MappingBackendError) and not exc.diagnostic_id:
            exc.diagnostic_id = transaction
        if owned_stage:
            started = time.monotonic()
            try:
                _cleanup(stage, output, transaction)
            finally:
                logger.info("R mapping diagnostic=%s phase=transaction_cleanup elapsed_seconds=%.6f",
                            transaction, time.monotonic() - started)
        raise


def run_mapping(source_root, output_root, mapping_rows, comparison=None, occurrence="all", *, timeout=300, progress=None):
    """Apply a scoped mapping globally in R, returning a complete new study."""
    return _run("mapping", source_root, output_root, mapping_rows, comparison, occurrence, timeout, progress)


def save_study(source_root, output_root, comparison=None, occurrence="all", *, timeout=300, progress=None):
    """Save/reload the complete canonical study with the requested active view."""
    return _run("save", source_root, output_root, None, comparison, occurrence, timeout, progress)
