"""Mapping actions collect fresh rows and delegate complete studies to R drafts."""

import copy
import json
import logging
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
from types import ModuleType
import unittest
from unittest.mock import Mock, patch

import pandas as pd
from dash import no_update

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "inst" / "python"))
import callbacks.mappings as mappings
import data.study_drafts as study_drafts


class App:
    def __init__(self):
        self.callbacks = {}; self.registrations = {}; self.clients = []

    def callback(self, *args, **kwargs):
        def register(function):
            self.callbacks[function.__name__] = function
            self.registrations[function.__name__] = (args, kwargs)
            return function
        return register

    def clientside_callback(self, *args, **kwargs):
        self.clients.append((args, kwargs))


class MappingActionTests(unittest.TestCase):
    def setUp(self):
        temporary = tempfile.TemporaryDirectory(); self.addCleanup(temporary.cleanup)
        self.root = Path(temporary.name)
        self.study = "patient/occurrences/2/comparisons/matched"; self.session = "mapping-session"
        self.rows = [self.row("9007199254740992"), self.row("9007199254740993"),
                     self.row("17", heritage="measurement"), self.row("18", level=1)]
        self.payload = dict(data_features=pd.DataFrame(self.rows), data_patients=pd.DataFrame([
            dict(row, PERSON_ID="9007199254740993", TIME_TO_EVENT=[2, 5]) for row in self.rows]))
        self.store = {self.study: self.payload}
        self.backend = ModuleType("data.study_drafts")
        self.backend.capability_patient_study = Mock(return_value=dict(available=True,
            reason="Canonical R backend ready", suggested_concept_id="-9007199254740994",
            is_draft=False, can_save=True))
        self.backend.merge_patient_study = Mock(side_effect=self.merge_result)
        self.backend.save_patient_study = Mock(return_value=self.result("save", message="Complete study copy saved."))
        for name in ("capability_patient_study", "merge_patient_study", "save_patient_study"):
            mocked = patch.object(study_drafts, name, getattr(self.backend, name))
            mocked.start(); self.addCleanup(mocked.stop)
        self.app = App()
        mappings.register_mappings_callbacks(self.app, logger_obj=logging.getLogger(__name__),
            data_dir=self.root, cache_store=None, loaded_parquet_data_store=self.store)

    def row(self, cid, heritage="condition_occurrence", level=-1, study=None, **extra):
        return dict(CONCEPT_ID=cid, CONCEPT_NAME="Concept " + cid, HERITAGE=heritage,
            ABSTRACTION_LEVEL=level, OCCURRENCE=2, IS_ORDINAL=False, _show=True,
            _map=True, _study_key=study or self.study, TARGET_SUBJECT_PREVALENCE=.5, **extra)

    def result(self, kind="merge", **extra):
        value = dict(status="success", kind=kind, source_study="patient", selected_study=self.study,
            session_id=self.session, request_id="registry-request", draft_alias="draft-one",
            message="Unsaved private draft updated.")
        value.update(extra)
        return value

    def merge_result(self, data_dir, selected, session, rows, **kwargs):
        return dict(self.result(), selected_study=selected, session_id=session)

    def request(self, action="merge", **extra):
        value = dict(action=action, study=self.study, session_id=self.session,
            request_id="client-request", rows=copy.deepcopy(self.rows[:2]),
            new_id="-9007199254740994", new_name="Merged concept", heritage="condition_occurrence")
        value.update(extra); return value

    def execute(self, request, study=None, session=None, rows=None, mode="patient"):
        return self.app.callbacks["execute_mapping_operation"](request, study or self.study,
            mode, session or self.session, self.rows if rows is None else rows)

    def test_manual_merge_preserves_exact_ids_and_ignores_current_occurrence_for_scope(self):
        before = copy.deepcopy(self.payload)
        with patch.object(mappings, "_execute_single_merge", side_effect=AssertionError("unsafe Python merge")), \
             patch.object(mappings, "_save_patient_study_state_copy", side_effect=AssertionError("unsafe Python save")):
            result = self.execute(self.request())
        self.assertEqual(result["status"], "success")
        args = self.backend.merge_patient_study.call_args.args
        self.assertEqual(self.backend.merge_patient_study.call_args.kwargs["request_id"], "client-request")
        self.assertEqual(args[:3], (self.root, self.study, self.session))
        self.assertEqual([row["CONCEPT_ID"] for row in args[3]], ["9007199254740992", "9007199254740993"])
        self.assertTrue(all(row["NEW_CONCEPT_ID"] == "-9007199254740994" for row in args[3]))
        self.assertTrue(all(row["HERITAGE"] == row["NEW_HERITAGE"] == "condition_occurrence" for row in args[3]))
        self.assertTrue(all(row["ABSTRACTION_LEVEL"] == -1 and "OCCURRENCE" not in row for row in args[3]))
        for key in before: pd.testing.assert_frame_equal(before[key], self.payload[key])
        output = self.app.registrations["execute_mapping_operation"][0][0]
        self.assertEqual((output.component_id, output.component_property), ("mapping-operation-result-store", "data"))
        self.assertTrue(output.allow_duplicate)
        states = self.app.registrations["execute_mapping_operation"][0][2]
        self.assertEqual({state.component_id for state in states},
            {"selected-study-store", "data-mode-store", "session-id-store", "dashboard-data-store",
             "clustering-results-store"})

    def test_invalid_manual_batches_are_rejected_before_the_registry(self):
        cases = [self.request(rows=self.rows[:1]), self.request(rows=[self.rows[0], self.rows[0]]),
            self.request(rows=[self.rows[0], self.rows[2]]), self.request(rows=[self.rows[0], self.rows[3]]),
            self.request(new_id=1.5), self.request(new_id=2001.0), self.request(new_id="2e3"),
            self.request(new_id=True), self.request(new_name="  "), self.request(heritage="measurement"),
            self.request(rows=[self.rows[0], self.row("999")])]
        for request in cases:
            with self.subTest(request=request):
                result = self.execute(request)
                self.assertEqual(result["status"], "error")
                self.assertTrue(result["message"])
        self.backend.merge_patient_study.assert_not_called()

    def test_stale_and_cross_session_requests_and_rows_are_rejected(self):
        for request, kwargs in [
            (self.request(study="other"), {}), (self.request(session_id="other-session"), {}),
            (self.request(rows=[self.rows[0], dict(self.rows[1], _study_key="old")]), {}),
            (self.request(), {"rows": [dict(row, _study_key="old") for row in self.rows]}),
            (self.request(error="Grid no longer mounted"), {})]:
            with self.subTest(request=request, kwargs=kwargs):
                self.assertEqual(self.execute(request, **kwargs)["status"], "error")
        self.backend.merge_patient_study.assert_not_called()

    def test_repeated_edits_use_current_draft_and_save_delegates_complete_bundle(self):
        original = copy.deepcopy(self.rows)
        first = self.execute(self.request())
        selected = first["draft_alias"] + "/occurrences/2/comparisons/matched"
        current = [self.row("-9007199254740994", study=selected), self.row("19", study=selected)]
        second = self.execute(self.request(study=selected, rows=current, new_id="-9007199254740995"),
            study=selected, rows=current)
        self.assertEqual(second["status"], "success")
        self.assertEqual(self.backend.merge_patient_study.call_args.args[1], selected)
        self.assertEqual([row["CONCEPT_ID"] for row in self.backend.merge_patient_study.call_args.args[3]],
            ["-9007199254740994", "19"])
        saved = self.execute(self.request("save", study=selected, output_path="  /tmp/new-private-study  "),
            study=selected, rows=current)
        self.assertEqual(saved["status"], "success")
        self.backend.save_patient_study.assert_called_once_with(self.root, selected, self.session, "/tmp/new-private-study", request_id="client-request")
        self.assertEqual(self.rows, original)
        self.backend.merge_patient_study.return_value = None
        self.backend.merge_patient_study.side_effect = lambda *args, **kwargs: dict(status="error", message="R mapping failed; previous draft retained")
        rejected = self.execute(self.request(study=selected, rows=current), study=selected, rows=current)
        self.assertEqual(rejected["status"], "error")
        self.assertIn("previous draft retained", rejected["message"])
        self.assertEqual(self.rows, original)

    def test_suggestions_form_one_scoped_atomic_batch_and_ambiguous_or_overlapping_sources_fail(self):
        current = [self.row(str(cid)) for cid in (1, 2, 3, 4)]
        suggestions = [dict(_map=True, _study_key=self.study, SOURCE_CONCEPT_IDS=ids,
            NEW_CONCEPT_ID=destination, NEW_CONCEPT_NAME="Combined " + destination, HERITAGE="condition_occurrence")
            for ids, destination in (("1,2", "1"), ("3,4", "3"))]
        result = self.execute(self.request("hierarchy", rows=suggestions), rows=current)
        self.assertEqual(result["status"], "success")
        self.assertEqual(len(self.backend.merge_patient_study.call_args.args[3]), 4)
        self.backend.merge_patient_study.reset_mock()
        bad = suggestions + [dict(suggestions[0], SOURCE_CONCEPT_IDS="2,3", NEW_CONCEPT_ID="3")]
        self.assertEqual(self.execute(self.request("correlation", rows=bad), rows=current)["status"], "error")
        ambiguous = current + [self.row("1", heritage="visit_occurrence")]
        self.assertEqual(self.execute(self.request("hierarchy", rows=suggestions), rows=ambiguous)["status"], "error")
        self.backend.merge_patient_study.assert_not_called()

    def test_form_defaults_and_action_status_follow_current_session_and_draft_alias(self):
        form = self.execute(self.request("open"))
        self.assertEqual(form["form"][0]["display"], "block")
        self.assertEqual(form["form"][1], "-9007199254740994")
        self.assertEqual(form["form"][3], "condition_occurrence")
        self.assertIn("all records, comparisons and occurrence", form["message"])
        self.assertEqual(form["status"], "info")
        self.assertEqual(form["session_id"], self.session)
        refresh = self.app.callbacks["refresh_mappings_tab"](self.study, self.rows, "patient", self.session)
        capability = self.app.callbacks["refresh_mapping_capability"](self.study, "patient", self.session)
        self.assertTrue(capability["available"]); self.assertTrue(capability["can_save"])
        self.assertIn("in memory", refresh[6])
        self.assertIn("remain unsaved", refresh[6])
        self.backend.capability_patient_study.return_value.update(is_draft=True, saved=False, can_save=False)
        refresh = self.app.callbacks["refresh_mappings_tab"](self.study, self.rows, "patient", self.session)
        self.assertIn("Unsaved", refresh[6])
        self.assertFalse(self.app.callbacks["refresh_mapping_capability"](self.study, "patient", self.session)["can_save"])

    def test_summary_backend_and_export_permissions_prevent_actions(self):
        self.assertEqual(self.execute(self.request(), mode="summary")["status"], "error")
        self.backend.capability_patient_study.return_value.update(available=False, reason="Rscript is missing")
        self.assertIn("Rscript", self.execute(self.request())["message"])
        self.backend.capability_patient_study.return_value.update(available=True, can_save=False)
        self.assertIn("disabled", self.execute(self.request("save", output_path="/tmp/new-study"))["message"])
        self.backend.merge_patient_study.assert_not_called(); self.backend.save_patient_study.assert_not_called()

    def test_actual_client_action_captures_current_checkbox_edits_and_all_pages(self):
        node = shutil.which("node")
        if not node: self.skipTest("Node is needed to exercise the actual clientside collector")
        script = mappings._mapping_action_js("merge", "mappings-candidate-table", ["new_id", "new_name", "heritage"])
        records = [dict(row, _map=index < 2) for index, row in enumerate(self.rows)]
        program = """
const rows=ROWS;global.window={dash_clientside:{no_update:'unchanged'},dash_ag_grid:{getApi:id=>({forEachNode:fn=>rows.forEach(data=>fn({data}))})}};
(async()=>{const fn=FUNCTION;const result=(await fn(1,STUDY,SESSION,'patient',null,'-9007199254740994','Merged','condition_occurrence'))[0];console.log(JSON.stringify(result))})().catch(error=>{console.error(error);process.exit(1)});
""".replace("ROWS", json.dumps(records)).replace("FUNCTION", "(" + script + ")").replace("STUDY", json.dumps(self.study)).replace("SESSION", json.dumps(self.session))
        result = subprocess.run([node, "-e", program], capture_output=True, text=True, check=True)
        request = json.loads(result.stdout)
        self.assertEqual(request["rows"], records)
        self.assertEqual(request["new_id"], "-9007199254740994")
        self.assertEqual(request["rows"][1]["CONCEPT_ID"], "9007199254740993")
        self.assertEqual(request["action"], "merge")
        self.assertEqual(self.execute(request)["status"], "success")

    def test_draft_vocabulary_uses_resolved_root_then_branch_without_alias_paths(self):
        canonical = self.root / "canonical-draft"; canonical.mkdir()
        branch = canonical / "comparisons" / "matched"; branch.mkdir(parents=True)
        root_table = pd.DataFrame(dict(ancestor_concept_id=[1], descendant_concept_id=[2]))
        branch_table = pd.DataFrame(dict(ancestor_concept_id=[3], descendant_concept_id=[4]))
        root_table.to_parquet(canonical / "concepts_concept_ancestor.parquet", index=False)
        branch_table.to_parquet(branch / "concepts_concept_ancestor.parquet", index=False)
        data = dict(_comparison_root=canonical, _disease_folder=branch)
        result = mappings._load_concept_ancestor_table(data, "opaque-alias/occurrences/2/comparisons/matched", self.root)
        pd.testing.assert_frame_equal(result, root_table)
        self.assertIs(data["concepts_concept_ancestor"], result)
        (canonical / "concepts_concept_ancestor.parquet").unlink()
        data.pop("concepts_concept_ancestor")
        pd.testing.assert_frame_equal(mappings._load_concept_ancestor_table(data, "opaque-alias", self.root), branch_table)


if __name__ == "__main__": unittest.main()
