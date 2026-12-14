"""Draft generations must isolate sessions and survive every view switch."""
import hashlib
import json
import os
from pathlib import Path
import shutil
import sys
import tempfile
import threading
import time
import unittest
from unittest.mock import patch

import diskcache
import pandas as pd
from dash import no_update

sys.path[:0] = [str(Path(__file__).resolve().parents[2] / "inst/python"), str(Path(__file__).parent)]
from data import study_drafts
from data.cache import get_or_load_parquet_data
from data.comparisons import resolve_study_path, study_root_path
from callbacks.study import register_study_callbacks
from test_comparison_views import write_bundle, CallbackApp


def hashes(root):
    return {str(p.relative_to(root)): hashlib.sha256(p.read_bytes()).hexdigest()
            for p in root.rglob("*") if p.is_file()}


def complete_named_bundle(root, ranks=10):
    """A complete saved clinical family, with every actually available rank."""
    from data.incremental_mapping import MODES
    manifest = write_bundle(root, "patient")
    modes = MODES[:ranks + 1]
    config = dict(complName="Patient", patientLevelData=True, runChi2YTests=True,
                  runLogitTests=True, topK=False, prevalenceCutOff=0, occurrenceMode="all")
    for name in ("self", "matched"):
        branch = root / "comparisons" / name
        patients = pd.read_parquet(branch / "data_patients.parquet")
        patients["TIME_TO_EVENT"] = json.dumps(list(range(ranks)))
        patients["PREVALENCE"] = ranks
        patients.to_parquet(branch / "data_patients.parquet", index=False)
        patients.loc[patients.COHORT_DEFINITION_ID.eq("control")].to_parquet(branch / "control_data_patients.parquet", index=False)
        features = pd.read_parquet(branch / "data_features.parquet")
        features["TIME_TO_EVENT"] = json.dumps(list(range(ranks)) * 10)
        features["OCCURRENCE"] = pd.array([None], dtype="Int32")
        features.to_parquet(branch / "data_features.parquet", index=False)
        (branch / "config.json").write_text(json.dumps(config))
        (branch / "comparison_state.json").write_text(json.dumps(dict(revision=1, targetRevision=1, targetIds=None)))
        features[["CONCEPT_ID", "CONCEPT_NAME", "ABSTRACTION_LEVEL", "HERITAGE"]].to_parquet(branch / "tested_concepts.parquet", index=False)
        for mode in modes:
            folder = root / "occurrences" / mode / "comparisons" / name
            folder.mkdir(parents=True)
            view = features.copy()
            if mode != "all":
                number = 1 if mode == "first" else int(mode)
                view["TIME_TO_EVENT"] = json.dumps([number - 1] * 10)
                view["OCCURRENCE"] = pd.array([number], dtype="Int32")
            for filename in ("data_features", "selected_features"):
                view.to_parquet(folder / (filename + ".parquet"), index=False)
            (folder / "selected_feature_data.json").write_text(json.dumps(dict(selectedFeatureNames=["Example condition"], selectedFeatureIds=["1"])))
            (folder / "config.json").write_text(json.dumps(dict(config, occurrenceMode=mode)))
    target = root / "target"; target.mkdir()
    branch = root / "comparisons/self"
    for component, role_column in (("data_patients", "COHORT_DEFINITION_ID"), ("data_initial", "COHORT_DEFINITION_ID")):
        frame = pd.read_parquet(branch / (component + ".parquet"))
        frame.loc[frame[role_column].eq("target")].to_parquet(target / (component + ".parquet"), index=False)
    people = pd.read_parquet(branch / "data_person.parquet")
    people.loc[people.PERSON_ID.str.startswith("target")].to_parquet(target / "data_person.parquet", index=False)
    (target / "target_state.json").write_text(json.dumps(dict(revision=1, config=config)))
    manifest.update(revision=1, target_revision=1, occurrence_mode="all", occurrence_view_type="features",
                    occurrence_views={mode: "occurrences/" + mode for mode in modes})
    (root / "comparison_manifest.json").write_text(json.dumps(manifest))
    for mode in modes:
        sidecar = dict(manifest, feature_only=True, occurrence_mode=mode)
        sidecar.pop("occurrence_views"); sidecar.pop("occurrence_view_type")
        (root / "occurrences" / mode / "comparison_manifest.json").write_text(json.dumps(sidecar))
    for path in branch.iterdir():
        shutil.copy2(path, root / path.name)


def fake_incremental(request, **options):
    """Rename one scope in an in-memory response; clinical math is tested in R."""
    import copy
    from data.incremental_mapping import KEY, key
    mapping = request["mapping_rows"]
    changes = {key(row): row for row in mapping}
    removed = set(changes)
    removed.update((str(row["NEW_CONCEPT_ID"]), str(row["ABSTRACTION_LEVEL"]), row["HERITAGE"]) for row in mapping)
    def mapped(row):
        result = copy.deepcopy(row)
        change = changes.get(key(result))
        if change:
            result.update(CONCEPT_ID=change["NEW_CONCEPT_ID"], CONCEPT_NAME=change["NEW_CONCEPT_NAME"])
        return result
    affected = request["affected"]
    canonical = dict(target=[mapped(row) for row in affected["target"]],
                     controls={name: [mapped(row) for row in values] for name, values in affected["controls"].items()})
    increment = 2 if request["occurrence"] == "all" else 4
    comparisons = {}
    for name, branch in request["comparisons"].items():
        features = {mode: [mapped(row) for row in values] for mode, values in branch["features"].items()}
        timings = {}
        for mode in features:
            records = {}
            for row in canonical["target"]:
                values = row.get("TIME_TO_EVENT") or []
                if isinstance(values, str): values = json.loads(values)
                if mode != "all":
                    number = 1 if mode == "first" else int(mode)
                    values = sorted(set(values))
                    values = values[number - 1:number]
                records.setdefault(key(row), []).extend(values)
            timings[mode] = [dict(CONCEPT_ID=k[0], ABSTRACTION_LEVEL=k[1], HERITAGE=k[2], TIME_TO_EVENT=values)
                             for k, values in records.items()]
        comparisons[name] = dict(features=features, timing_replacements=timings,
            revision=branch["revision"] + increment, tested_concepts=[mapped(row) for row in branch["tested_concepts"]],
            feature_schema=branch["feature_schema"], selections={})
    history = [mapped(row) if "CONCEPT_ID" in row else row for row in request["mapping_history"]]
    history.extend(copy.deepcopy(mapping))
    return dict(success=True, removed_keys=[list(k) for k in sorted(removed)], canonical_affected=canonical,
                canonical_scope_order=[row["HERITAGE"] for row in mapping], comparisons=comparisons,
                mapping_history=history, target_revision=request["target_revision"] + 1,
                revision=request["revision"] + increment,
                available_occurrences=request["available_occurrences"])


class StudyDraftTests(unittest.TestCase):
    def setUp(self):
        self.temp = tempfile.TemporaryDirectory(prefix="cc-study-draft-")
        self.addCleanup(self.temp.cleanup)
        self.root = Path(self.temp.name)
        self.data = self.root / "data"
        self.source = self.data / "patient"
        complete_named_bundle(self.source)
        self.original = hashes(self.source)
        self.cache = diskcache.Cache(str(self.root / "private-cache"))
        self.addCleanup(self.cache.close)
        self.registry = study_drafts.StudyDraftRegistry(self.cache, self.data)
        self.addCleanup(self.registry.cache.close)
        self.patch = patch.object(study_drafts, "_registry", self.registry)
        self.patch.start()
        self.addCleanup(self.patch.stop)
        self.backend = patch("data.r_mapping.backend_info", return_value=dict(available=True, reason=""))
        self.backend.start()
        self.addCleanup(self.backend.stop)

    def fake_map(self, request, **options):
        return fake_incremental(request, **options)

    def fake_save(self, source, output, batches, **context):
        self.assertEqual(Path(source).resolve(), self.source.resolve())
        shutil.copytree(source, output)
        for batch in batches:
            for row in batch['mapping_rows']:
                for path in Path(output).rglob('*.parquet'):
                    table = pd.read_parquet(path)
                    if not {'CONCEPT_ID','HERITAGE','ABSTRACTION_LEVEL'} <= set(table):
                        continue
                    mask = (table.CONCEPT_ID.astype(str).eq(row['CONCEPT_ID']) &
                            table.HERITAGE.eq(row['HERITAGE']) &
                            table.ABSTRACTION_LEVEL.astype(float).eq(float(row['ABSTRACTION_LEVEL'])))
                    table.loc[mask, 'CONCEPT_ID'] = row['NEW_CONCEPT_ID']
                    if 'CONCEPT_NAME' in table: table.loc[mask, 'CONCEPT_NAME'] = row['NEW_CONCEPT_NAME']
                    table.to_parquet(path,index=False)
        return dict(success=True)

    def merge(self, selected="patient/occurrences/all/comparisons/self", owner="session-a", old="1", new="-10"):
        rows = [dict(CONCEPT_ID=old, NEW_CONCEPT_ID=new, NEW_CONCEPT_NAME="Merged",
                     HERITAGE="condition_occurrence", ABSTRACTION_LEVEL=-1)]
        with patch("data.r_mapping.run_incremental_mapping", side_effect=self.fake_map):
            return self.registry.operate("merge", self.data, selected, owner, mapping_rows=rows)

    def test_generations_reload_all_comparators_and_occurrences_without_changing_original(self):
        before = get_or_load_parquet_data("patient/occurrences/all/comparisons/self", self.data, self.cache)
        first = self.merge()
        self.assertEqual(first["status"], "success", first)
        alias1 = first["draft_alias"]
        self.assertFalse((self.data / alias1).exists())
        info = self.registry.resolve(self.data, alias1)
        self.assertTrue(info["memory"])
        self.assertEqual(study_root_path(self.data, alias1)[0], self.source.resolve())
        self.assertFalse(self.registry.private_root.exists())
        self.assertTrue(self.registry.working_state(self.registry.context(self.data, alias1, "session-a")))
        for comparison in ("self", "matched"):
            for mode in ("all", "first", "2"):
                selected = f"{alias1}/occurrences/{mode}/comparisons/{comparison}"
                value = get_or_load_parquet_data(selected, self.data, self.cache)
                self.assertEqual(set(value["data_patients"].CONCEPT_ID.astype(str)), {"-10"})
                self.assertEqual(value["_base_study"], "patient")
                self.assertEqual(value["_occurrence_mode"], mode)
        second = self.merge(f"{alias1}/occurrences/2/comparisons/matched", old="-10", new="-20")
        self.assertEqual(second["status"], "success", second)
        alias2 = second["draft_alias"]
        self.assertNotEqual(alias1, alias2)
        self.assertEqual(set(get_or_load_parquet_data(f"{alias2}/occurrences/all/comparisons/self", self.data, self.cache)["data_patients"].CONCEPT_ID), {"-20"})
        self.assertEqual(set(get_or_load_parquet_data(f"{alias1}/occurrences/all/comparisons/self", self.data, self.cache)["data_patients"].CONCEPT_ID), {"-10"})
        self.assertEqual(set(before["data_patients"].CONCEPT_ID), {"1"})
        self.assertEqual(hashes(self.source), self.original)

    def test_source_and_session_scope_survive_comparator_and_occurrence_changes(self):
        merged = self.merge()
        alias = merged["draft_alias"]
        app = CallbackApp()
        register_study_callbacks(app, pd.DataFrame(), None, data_dir=self.data)
        select = app.callbacks["select_comparison"]
        result = select("patient", "matched", "2", {"patient": "forged"}, "session-a", {},
                        "patient/occurrences/2/comparisons/matched")
        self.assertEqual(result[5], f"{alias}/occurrences/2/comparisons/matched")
        self.assertIsNone(result[15])
        other = select("patient", "self", "all", {"patient": alias}, "session-b", {}, None)
        self.assertEqual(other[5], "patient/occurrences/all/comparisons/self")
        self.assertIs(app.callbacks["commit_mapping_draft"](merged, "session-b", {}), no_update)
        self.assertEqual(app.callbacks["commit_mapping_draft"](merged, "session-a", {}), {"patient": alias})
        denied = self.merge(f"{alias}/occurrences/all/comparisons/self", owner="session-b")
        self.assertEqual(denied["status"], "error")
        self.assertIn("another Viewer session", denied["message"])

    def test_failed_or_stale_merge_publishes_no_new_draft_and_private_files_are_cleaned(self):
        with patch("data.r_mapping.run_incremental_mapping", side_effect=RuntimeError("R calculation failed")):
            result = self.registry.operate("merge", self.data, "patient", "session-a", mapping_rows=[dict(CONCEPT_ID="1", NEW_CONCEPT_ID="-10", NEW_CONCEPT_NAME="Merged", HERITAGE="condition_occurrence", ABSTRACTION_LEVEL=-1)])
        self.assertEqual(result["status"], "error")
        self.assertIsNone(self.registry.current(self.data, "session-a", "patient"))
        self.assertFalse(list(self.registry.private_root.glob("*/*/*/study")))
        self.assertFalse(any(key[1] == "working" for key in self.registry.cache.iterkeys()))
        first = self.merge()
        stale = self.merge()  # Original-generation action arriving after first completed.
        self.assertEqual(stale["status"], "error")
        self.assertIn("changed", stale["message"])
        self.assertEqual(self.registry.current(self.data, "session-a", "patient"), first["draft_alias"])
        self.assertEqual(hashes(self.source), self.original)

    def test_concurrent_merge_is_rejected_without_overwriting_the_completed_result(self):
        started, release = threading.Event(), threading.Event()
        result = []
        def delayed(*args, **kwargs):
            started.set()
            self.assertTrue(release.wait(10))
            return self.fake_map(*args, **kwargs)
        rows = [dict(CONCEPT_ID="1", NEW_CONCEPT_ID="-10", NEW_CONCEPT_NAME="Merged", HERITAGE="condition_occurrence", ABSTRACTION_LEVEL=-1)]
        with patch("data.r_mapping.run_incremental_mapping", side_effect=delayed):
            worker = threading.Thread(target=lambda: result.append(self.registry.operate("merge", self.data, "patient", "session-a", mapping_rows=rows)))
            worker.start()
            self.assertTrue(started.wait(5))
            second = self.registry.operate("merge", self.data, "patient", "session-a", mapping_rows=rows)
            self.assertEqual(second["status"], "error")
            self.assertIn("in progress", second["message"])
            release.set()
            worker.join(10)
            self.assertFalse(worker.is_alive())
        self.assertEqual(result[0]["status"], "success", result)
        self.assertEqual(self.registry.current(self.data, "session-a", "patient"), result[0]["draft_alias"])

    def test_save_uses_complete_draft_and_refuses_existing_source_descendant_or_disabled_output(self):
        first = self.merge()
        selected = f"{first['draft_alias']}/occurrences/2/comparisons/matched"
        with patch("data.r_mapping.save_working_study") as save:
            for output in (self.source, self.source / "new-child", self.data / "_ccv_draft_saved"):
                result = self.registry.operate("save", self.data, selected, "session-a", output_path=str(output))
                self.assertEqual(result["status"], "error", result)
            with patch.dict(os.environ, {"CONTRAST_VIEWER_ALLOW_EXPORTS": "0"}):
                result = self.registry.operate("save", self.data, selected, "session-a", output_path=str(self.data / "saved"))
                self.assertEqual(result["status"], "error")
            save.assert_not_called()
        def copy(source, output, batches, **context):
            self.assertEqual(context, dict(comparison="matched", occurrence="2"))
            self.assertEqual(len(batches), 1)
            return self.fake_save(source, output, batches, **context)
        output = self.data / "saved"
        with patch("data.r_mapping.save_working_study", side_effect=copy):
            result = self.registry.operate("save", self.data, selected, "session-a", output_path="saved")
        self.assertEqual(result["status"], "success", result)
        for path in output.rglob("data_features.parquet"):
            self.assertEqual(set(pd.read_parquet(path).CONCEPT_ID.astype(str)), {"-10"})
        self.assertEqual(len(list((output / "occurrences").glob("*/comparisons/*/data_features.parquet"))), 22)
        self.assertEqual(hashes(self.source), self.original)
        self.assertTrue(self.registry.capability(self.data, selected, "session-a")["saved"])

    def test_idle_cleanup_never_removes_an_in_use_draft_or_original_study(self):
        first = self.merge()
        alias = first["draft_alias"]
        ctx = self.registry.context(self.data, alias, "session-a")
        key, token = self.registry._begin(ctx)
        session_key = self.registry.key("session", ctx["namespace"], "session-a")
        self.registry.cache.set(session_key, 0.)
        self.registry.cleanup(max_idle_seconds=1)
        self.assertIsNotNone(self.registry.resolve(self.data, alias))
        self.registry._finish(key, token)
        self.registry.cache.set(session_key, 0.)
        self.registry.cleanup(max_idle_seconds=1)
        with self.assertRaisesRegex(ValueError, "no longer available"):
            self.registry.resolve(self.data, alias)
        self.assertIsNone(self.registry.current(self.data, "session-a", "patient"))
        self.assertIsNone(self.registry.cache.get(self.registry.key("working", ctx["namespace"], alias)))
        self.assertEqual(hashes(self.source), self.original)

    def test_backend_failure_and_projected_or_summary_input_never_enable_mutation(self):
        with patch("data.r_mapping.backend_info", return_value=dict(available=False, reason="Matching R unavailable")):
            self.assertFalse(self.registry.capability(self.data, "patient", "session-a")["available"])
        write_bundle(self.data / "summary", "summary")
        self.assertFalse(self.registry.capability(self.data, "summary", "session-a")["available"])
        shutil.copytree(self.source / "comparisons/self", self.data / "projected")
        (self.data / "projected/metadata.json").write_text(json.dumps(dict(mode="patient", occurrence_mode="2")))
        self.assertIn("canonical", self.registry.capability(self.data, "projected", "session-a")["reason"])

    def test_disposable_data_cache_clearing_does_not_remove_draft_or_lease(self):
        first = self.merge()
        alias = first["draft_alias"]
        ctx = self.registry.context(self.data, alias, "session-a")
        before_state = self.registry.working_state(ctx)
        key, token = self.registry._begin(ctx)
        # A fresh callback process must find the same authoritative registry.
        worker = study_drafts.StudyDraftRegistry(self.cache, self.data)
        self.addCleanup(worker.cache.close)
        self.cache.clear()
        self.cache.cull()
        self.assertEqual(worker.current(self.data, "session-a", "patient"), alias)
        self.assertEqual(worker.resolve(self.data, alias)["session_id"], "session-a")
        self.assertEqual(worker.working_state(worker.context(self.data, alias, "session-a")), before_state)
        with self.assertRaisesRegex(ValueError, "in progress"):
            worker._begin(worker.context(self.data, alias, "session-a"))
        self.registry._finish(key, token)
        self.assertEqual(hashes(self.source), self.original)

    def test_idle_reactivation_does_not_delete_a_newly_published_draft(self):
        first = self.merge()
        ctx = self.registry.context(self.data, first["draft_alias"], "session-a")
        self.registry.cache.set(self.registry.key("session", ctx["namespace"], "session-a"), 0.)
        from contextlib import contextmanager
        actual_transact = self.registry.cache.transact
        reactivated = []
        session_key = self.registry.key("session", ctx["namespace"], "session-a")
        @contextmanager
        def transaction():
            with actual_transact():
                yield
            if not reactivated and self.registry.cache.get(session_key) is None:
                reactivated.append(None)
                reactivated[0] = self.merge(owner="session-a", new="-20")
        with patch.object(self.registry.cache, "transact", side_effect=transaction):
            self.registry.cleanup(max_idle_seconds=1)
        self.assertEqual(reactivated[0]["status"], "success", reactivated)
        alias = reactivated[0]["draft_alias"]
        self.assertEqual(self.registry.current(self.data, "session-a", "patient"), alias)
        self.assertTrue(Path(self.registry.resolve(self.data, alias)["root"]).is_dir())
        self.assertEqual(hashes(self.source), self.original)

    def test_stale_save_is_discarded_before_publication(self):
        first = self.merge()
        alias = first["draft_alias"]
        output = self.data / "stale-save"
        def save(source, staged, batches, **kwargs):
            shutil.copytree(source, staged)
            return dict(success=True)
        with patch("data.r_mapping.save_working_study", side_effect=save), patch.object(
                self.registry, "_unchanged", side_effect=ValueError("No stale result was applied.")):
            result = self.registry.operate("save", self.data, alias, "session-a", output_path=str(output))
        self.assertEqual(result["status"], "error", result)
        self.assertFalse(output.exists())
        self.assertEqual(list(self.data.glob(".viewer-save-*")), [])
        self.assertEqual(self.registry.current(self.data, "session-a", "patient"), alias)
        self.assertEqual(hashes(self.source), self.original)

    def test_saved_study_remains_listed_after_merge_results_and_search(self):
        app = CallbackApp()
        register_study_callbacks(app, pd.DataFrame([dict(study="patient")]), "patient", data_dir=self.data)
        callback = app.callbacks["update_study_table"]
        refreshed = pd.DataFrame([dict(study="patient"), dict(study="saved")])
        with patch("data.loader.load_study_summaries", return_value=refreshed):
            table = callback(None, dict(kind="save", status="success"))
        self.assertEqual([row["study"] for row in table.data], ["patient", "saved"])
        table = callback(None, dict(kind="merge", status="success"))
        self.assertEqual([row["study"] for row in table.data], ["patient", "saved"])
        self.assertEqual([row["study"] for row in callback("saved").data], ["saved"])

    def test_default_destination_checks_other_comparators_and_history_without_float_rounding(self):
        for path, value in ((self.source / "target/data_patients.parquet", "-1"),
                            (self.source / "comparisons/matched/control_data_patients.parquet", "-2")):
            frame = pd.read_parquet(path)
            extra = frame.iloc[:1].copy()
            extra["CONCEPT_ID"] = value
            pd.concat([frame, extra], ignore_index=True).to_parquet(path, index=False)
        pd.DataFrame(dict(CONCEPT_ID=["-9007199254740993"], NEW_CONCEPT_ID=["-3"])).to_parquet(
            self.source / "complementaryMappingTable.parquet", index=False)
        capability = self.registry.capability(self.data, "patient", "session-a")
        self.assertTrue(capability["available"], capability)
        self.assertEqual(capability["suggested_concept_id"], "-4")

    def test_complete_legacy_all_merges_in_ram_without_borrowing_all_timing(self):
        legacy = self.data / "legacy"
        shutil.copytree(self.source / "comparisons/self", legacy)
        patients = pd.read_parquet(legacy / "data_patients.parquet")
        extra = patients.copy()
        extra["CONCEPT_ID"] = "3"
        extra["CONCEPT_NAME"] = "Untouched condition"
        extra["PREVALENCE"] = 2
        extra["TIME_TO_EVENT"] = "[10,20]"
        pd.concat([patients, extra], ignore_index=True).to_parquet(legacy / "data_patients.parquet", index=False)
        features = pd.read_parquet(legacy / "data_features.parquet")
        extra = features.copy()
        extra["CONCEPT_ID"] = "3"
        extra["CONCEPT_NAME"] = "Untouched condition"
        extra["TIME_TO_EVENT"] = json.dumps([10, 20] * 10)
        pd.concat([features, extra], ignore_index=True).to_parquet(legacy / "data_features.parquet", index=False)
        before = hashes(legacy)
        result = self.merge(selected="legacy")
        self.assertEqual(result["status"], "success", result)
        alias = result["draft_alias"]
        payload = get_or_load_parquet_data(alias + "/occurrences/2", self.data, self.cache)
        self.assertEqual(set(payload["data_patients"].CONCEPT_ID.astype(str)), {"-10", "3"})
        untouched = payload["data_features"].loc[payload["data_features"].CONCEPT_ID.astype(str).eq("3")].iloc[0]
        self.assertEqual(untouched.TIME_TO_EVENT, [20] * 10)
        self.assertEqual(hashes(legacy), before)
        self.assertFalse(self.registry.private_root.exists())

    def test_valid_named_low_rank_study_infers_only_unsupported_higher_views(self):
        low = self.data / "low"
        complete_named_bundle(low, ranks=2)
        before = hashes(low)
        result = self.merge(selected="low/occurrences/2/comparisons/matched")
        self.assertEqual(result["status"], "success", result)
        alias = result["draft_alias"]
        payload = get_or_load_parquet_data(alias + "/occurrences/10/comparisons/matched", self.data, self.cache)
        self.assertTrue(payload["data_patients"].empty)
        self.assertEqual(payload["data_features"].TARGET_SUBJECT_COUNT.tolist(), [0])
        self.assertEqual(payload["data_features"].TIME_TO_EVENT.tolist(), [[]])
        self.assertEqual(hashes(low), before)

    def test_missing_declared_rank_is_rejected_without_publishing_ram_state(self):
        (self.source / "occurrences/2/comparisons/self/data_features.parquet").unlink()
        before = hashes(self.source)
        with patch("data.r_mapping.run_incremental_mapping", side_effect=self.fake_map) as backend:
            result = self.registry.operate("merge", self.data, "patient", "session-a", mapping_rows=[
                dict(CONCEPT_ID="1", NEW_CONCEPT_ID="-10", NEW_CONCEPT_NAME="Merged",
                     HERITAGE="condition_occurrence", ABSTRACTION_LEVEL=-1)])
        self.assertEqual(result["status"], "error", result)
        self.assertIn("declared", result["message"])
        backend.assert_not_called()
        self.assertIsNone(self.registry.current(self.data, "session-a", "patient"))
        self.assertEqual(hashes(self.source), before)


if __name__ == "__main__":
    unittest.main()
