"""Mapped drafts retain scoped assignments; refreshing descriptions never fits."""

import copy
import logging
from pathlib import Path
import sys
from types import SimpleNamespace
import unittest
from unittest.mock import patch

import numpy as np
import pandas as pd

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "inst/python"))
from callbacks.clustering_state import refresh_preserved_clustering
from callbacks.clustering_callbacks import register_clustering_callbacks
import callbacks.clustering_callbacks as callbacks
import data.study_drafts as drafts


class App:
    def __init__(self):
        self.callbacks = {}
    def callback(self, *args, **kwargs):
        def capture(function):
            self.callbacks[function.__name__] = function
            return function
        return capture


class PreservedClusteringTests(unittest.TestCase):
    def setUp(self):
        self.study = "_ccv_draft_new/occurrences/all/comparisons/matched"
        self.ids = ["alpha", "9007199254740993", "c", "no-event"]
        def row(cid=100, heritage="condition_occurrence", level=-1, number=None):
            return dict(CONCEPT_ID=cid, HERITAGE=heritage, ABSTRACTION_LEVEL=level,
                OCCURRENCE=number, IS_ORDINAL=number is not None, CONCEPT_NAME=f"Concept {cid}",
                TARGET_SUBJECT_PREVALENCE=.75, PREVALENCE_DIFFERENCE_RATIO=3,
                _show=True, _study_key=self.study)
        self.rows = [row(), row(number=1), row(number=2), row(number=10),
                     row(heritage="visit_detail"), row(level=1), row(cid=300, number=1)]
        records = []
        for person, times, heritage, level, cid in [
            ("alpha", [1, 3], "condition_occurrence", -1, 100),
            ("9007199254740993", [2], "condition_occurrence", -1, 100),
            ("c", [5], "condition_occurrence", -1, 100),
            ("alpha", [30], "visit_detail", -1, 100),
            ("9007199254740993", [90], "condition_occurrence", 1, 100),
            ("alpha", [np.nan], "condition_occurrence", -1, 300)]:
            records.append(dict(PERSON_ID=person, CONCEPT_ID=cid, HERITAGE=heritage,
                ABSTRACTION_LEVEL=level, COHORT_DEFINITION_ID="target", PREVALENCE=1, TIME_TO_EVENT=times))
        records.append(dict(records[0], COHORT_DEFINITION_ID="control", TIME_TO_EVENT=[999]))
        self.data = dict(_memory_draft=True, _occurrence_mode="all", data_patients=pd.DataFrame(records),
            data_initial=pd.DataFrame(dict(COHORT_DEFINITION_ID="target", SUBJECT_ID=person) for person in self.ids))
        self.snapshot = dict(_study_key="patient/occurrences/all/comparisons/matched", optimal_cluster_count=2,
            best_silhouette_score=.7, summary_matrix=[dict(CONCEPT_ID=100, prevalence=.01)],
            patient_assignments=[dict(patient_id=person, cluster="C1" if index < 2 else "C2")
                                 for index, person in enumerate(self.ids)])
        self.app = App()
        register_clustering_callbacks(self.app, logger_obj=logging.getLogger(__name__),
            data_dir=Path("/unused"), cache_store=None, loaded_parquet_data_store={})

    def result(self):
        return refresh_preserved_clustering(self.data, self.rows, self.snapshot, self.study)

    def entry(self, result, cluster="C1", number=None, heritage="condition_occurrence", level=-1, cid=100):
        return next(row for row in result["summary_matrix"] if row["CONCEPT_ID"] == cid
                    and row["cluster"] == cluster and row["OCCURRENCE"] == number
                    and row["HERITAGE"] == heritage and row["ABSTRACTION_LEVEL"] == level)

    def test_existing_destination_recount_uses_union_and_full_membership_not_old_summary(self):
        before = copy.deepcopy(self.snapshot)
        records_before = copy.deepcopy(self.data["data_patients"])
        result = self.result()
        self.assertEqual(result["patient_assignments"], before["patient_assignments"])
        self.assertEqual(result["cluster_counts"], {"C1": 2, "C2": 2})
        self.assertEqual(result["optimal_cluster_count"], 2)
        self.assertEqual(self.entry(result)["prevalence"], 1)
        self.assertEqual(self.entry(result)["time_median"], 2)
        self.assertEqual(self.entry(result)["median_count"], 1.5)
        self.assertEqual(self.entry(result, cluster="C2")["prevalence"], .5)
        self.assertEqual(self.entry(result, heritage="visit_detail")["time_median"], 30)
        self.assertEqual(self.entry(result, level=1)["time_median"], 90)
        self.assertIsNone(result["best_silhouette_score"])
        self.assertEqual(result["historical_fit_silhouette"], .7)
        self.assertEqual(self.snapshot, before)
        pd.testing.assert_frame_equal(self.data["data_patients"], records_before)

    def test_numbered_rows_unknown_presence_and_no_nth_support_are_not_fabricated(self):
        result = self.result()
        self.assertEqual(self.entry(result, number=1)["time_median"], 1.5)
        self.assertEqual(self.entry(result, number=2)["prevalence"], .5)
        self.assertEqual(self.entry(result, number=2)["time_median"], 3)
        self.assertEqual(self.entry(result, number=10)["prevalence"], 0)
        self.assertIsNone(self.entry(result, number=10)["time_median"])
        self.assertEqual(self.entry(result, cid=300, number=1)["prevalence"], .5)
        self.assertIsNone(self.entry(result, cid=300, number=1)["time_median"])

    def test_already_projected_global_nth_is_not_ranked_again(self):
        self.study = self.study.replace("/all/", "/2/")
        self.snapshot["_study_key"] = self.snapshot["_study_key"].replace("/all/", "/2/")
        from data.occurrences import project_occurrences
        self.data["data_patients"] = project_occurrences(self.data["data_patients"], 2)
        self.rows = [dict(self.rows[2], IS_ORDINAL=False)]
        result = self.result()
        self.assertEqual(self.entry(result, number=2)["prevalence"], .5)
        self.assertEqual(self.entry(result, number=2)["time_median"], 3)

    def test_wrong_population_scope_and_duplicate_assignment_are_refused(self):
        for change in (lambda s: s.update(_study_key="patient/occurrences/2/comparisons/matched"),
                       lambda s: s.update(_study_key="patient/occurrences/all/comparisons/self"),
                       lambda s: s["patient_assignments"].pop(),
                       lambda s: s["patient_assignments"].append(s["patient_assignments"][0])):
            snapshot = copy.deepcopy(self.snapshot); change(snapshot)
            with self.assertRaises(ValueError):
                refresh_preserved_clustering(self.data, self.rows, snapshot, self.study)

    def test_registered_merge_refresh_never_fits_and_unknown_views_require_recluster(self):
        initial = self.app.callbacks["perform_initial_clustering"]
        with patch.object(callbacks, "load_study_parquet_data", return_value=self.data), \
             patch.object(callbacks, "perform_patient_clustering") as fit, \
             patch.object(drafts, "patient_clustering_snapshot", return_value=self.snapshot, create=True):
            result, _ = initial({"study": self.study}, self.rows, self.study, "2", "session-a")
            self.assertEqual(result["patient_assignments"], self.snapshot["patient_assignments"])
            self.assertEqual(result["_clustering_status"], "assignments_preserved")
            fit.assert_not_called()
        with patch.object(callbacks, "load_study_parquet_data", return_value=self.data), \
             patch.object(callbacks, "perform_patient_clustering") as fit, \
             patch.object(drafts, "patient_clustering_snapshot", return_value=None, create=True):
            result, _ = initial({"study": self.study}, self.rows, self.study, "2", "session-a")
            self.assertEqual(result["_clustering_status"], "recluster_required")
            self.assertEqual(result["patient_assignments"], [])
            fit.assert_not_called()

    def test_explicit_recluster_still_fits_and_remembers_its_current_scope(self):
        with patch("dash.ctx", SimpleNamespace(triggered_id="recluster-btn")), \
             patch.object(callbacks, "load_study_parquet_data", return_value=self.data), \
             patch.object(callbacks, "_run_patient_clustering", return_value=(self.snapshot, ["100"])) as fit, \
             patch.object(drafts, "remember_patient_clustering", create=True) as remember:
            result, _ = self.app.callbacks["perform_reclustering"](1, "2", 0, "all", self.rows,
                self.study, self.rows, "patient", "session-a")
            fit.assert_called_once()
            self.assertEqual(result["_study_key"], self.study)
            self.assertEqual(remember.call_args.args[1:3], (self.study, "session-a"))

    def test_initial_original_study_load_retains_its_initial_fit_behavior(self):
        self.data["_memory_draft"] = False
        with patch.object(callbacks, "load_study_parquet_data", return_value=self.data), \
             patch.object(callbacks, "_run_patient_clustering", return_value=(self.snapshot, ["100"])) as fit, \
             patch.object(drafts, "remember_patient_clustering") as remember:
            result, _ = self.app.callbacks["perform_initial_clustering"]({"study": self.study}, self.rows,
                self.study, "2", "session-a")
            fit.assert_called_once()
            self.assertEqual(result["_study_key"], self.study)
            remember.assert_called_once()

    def test_merge_submission_captures_current_assignments_before_alias_publication(self):
        from test_mapping_actions import MappingActionTests
        fixture = MappingActionTests("test_manual_merge_preserves_exact_ids_and_ignores_current_occurrence_for_scope")
        fixture.setUp()
        self.addCleanup(fixture.doCleanups)
        model = dict(self.snapshot, _study_key=fixture.study)
        sequence = []
        def remember(*args):
            sequence.append("remember")
        def merge(*args, **kwargs):
            sequence.append("merge")
            return fixture.merge_result(*args, **kwargs)
        with patch.object(drafts, "remember_patient_clustering", side_effect=remember, create=True) as saved, \
             patch.object(drafts, "merge_patient_study", side_effect=merge):
            result = fixture.app.callbacks["execute_mapping_operation"](fixture.request(), fixture.study,
                "patient", fixture.session, fixture.rows, model)
            self.assertEqual(result["status"], "success")
            self.assertEqual(sequence, ["remember", "merge"])
            self.assertEqual(saved.call_args.args[1:3], (fixture.study, fixture.session))
            self.assertEqual(saved.call_args.args[3]["patient_assignments"], model["patient_assignments"])

    def test_status_labels_do_not_present_old_silhouette_as_current_fit(self):
        from callbacks.view_state import register_view_state_callbacks
        app = App()
        register_view_state_callbacks(app)
        label = app.callbacks["update_silhouette_display"]
        self.assertIn("Assignments retained", label(self.result()))
        self.assertNotIn("0.700", label(self.result()))
        self.assertIn("Recluster", label(dict(_clustering_status="recluster_required")))

    def test_new_numbered_memory_views_do_not_use_the_original_disk_manifest(self):
        from callbacks.study import _available_study_occurrences
        with patch("callbacks.study.available_occurrences", side_effect=AssertionError("old disk views")):
            available, selected = _available_study_occurrences(Path("/unused"),
                dict(memory=True, occurrence_modes=["all", "first", "2", "3", "4"], occurrence_mode="2"))
        self.assertEqual(available, ["all", "first", "2", "3", "4"])
        self.assertEqual(selected, "2")
        with self.assertRaises(ValueError):
            _available_study_occurrences(Path("/unused"), dict(memory=True))

    def test_fixed_assignment_summary_matches_original_clustering_aggregation(self):
        from clustering.clustering import perform_patient_clustering, clear_clustering_cache
        from data.occurrences import project_occurrences, concept_row_key
        raw = self.data["data_patients"].copy(deep=True)
        raw.at[0, "TIME_TO_EVENT"] = [1, 3, 7]
        raw.loc[1, "PREVALENCE"] = 0  # Old cluster summaries count finite events, not this field.
        raw = pd.concat([raw, raw.iloc[[0]]], ignore_index=True)
        features = [dict(row, OCCURRENCE=None, IS_ORDINAL=False) for row in self.rows
                    if not row.get("IS_ORDINAL")]
        features.append(dict(self.rows[-1], OCCURRENCE=None, IS_ORDINAL=False))
        for mode, number in [("all", None), ("first", 1), ("2", 2)]:
            patients = project_occurrences(raw, mode)
            current_rows = [dict(row, OCCURRENCE=number) for row in features]
            selected = self.study.replace("/all/", f"/{mode}/")
            previous = dict(self.snapshot, _study_key=selected)
            clear_clustering_cache()
            fixed = dict(cluster_labels=np.asarray([0, 0, 1, 1]),
                         best_silhouette_score=.7, optimal_cluster_count=2)
            with patch("clustering.clustering.cluster_patient_features", return_value=fixed):
                original = perform_patient_clustering(patients, self.data["data_initial"], current_rows,
                    occurrence_mode=mode, named_comparison=True, k_value=2)
            refreshed = refresh_preserved_clustering(dict(self.data, data_patients=patients),
                                                     current_rows, previous, selected)
            from callbacks.clustering_callbacks import _summary_matrix_records
            lookup = {(concept_row_key(row), row["cluster"]): row for row in
                      _summary_matrix_records(pd.DataFrame(refreshed["summary_matrix"]))}
            for expected in _summary_matrix_records(original["summary_matrix"]):
                actual = lookup[(concept_row_key(expected), expected["cluster"])]
                self.assertTrue(set(expected).issubset(actual))
                for field in expected:
                    a, b = actual[field], expected[field]
                    if a is None or pd.isna(a):
                        self.assertTrue(b is None or pd.isna(b), (mode, field, a, b))
                    else:
                        self.assertEqual(a, b, (mode, field, actual, expected))


if __name__ == "__main__":
    unittest.main()
