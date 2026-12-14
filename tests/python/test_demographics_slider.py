"""Demographic support controls follow the released current population."""

from copy import deepcopy
from pathlib import Path
from types import SimpleNamespace
import sys
import unittest
from unittest.mock import patch

import pandas as pd
import numpy as np
from dash import Dash

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "inst" / "python"))
from callbacks import demographics_helpers as helpers
from callbacks.demographics_tabs import register_demographics_callbacks
from layout.app_shell import build_app_layout


class CallbackApp:
    def __init__(self):
        self.callbacks = {}
        self.definitions = {}
        self.clientside_callbacks = []

    def clientside_callback(self, *args, **kwargs):
        self.clientside_callbacks.append((args, kwargs))

    def callback(self, *args, **kwargs):
        def register(function):
            self.callbacks[function.__name__] = function
            self.definitions[function.__name__] = (args, kwargs)
            return function
        return register


def find(node, identifier):
    if getattr(node, "id", None) == identifier:
        return node
    children = getattr(node, "children", None)
    for child in children if isinstance(children, (list, tuple)) else [children]:
        if child is not None:
            found = find(child, identifier)
            if found is not None:
                return found
    return None


def context(population=120, cluster_population=30):
    concepts = pd.DataFrame([dict(CONCEPT_ID="1", CONCEPT_NAME="Example", patient_count=60,
                                 age_mean=61., male_proportion=.4)])
    cluster = concepts.assign(cluster="C1", patient_count=20,
                              total_cluster_patients=cluster_population)
    return dict(metadata={}, demo=dict(target_patients=population, age_mean=60., male_proportion=.5),
                overall={}, clusters={"C1": dict(patient_count=cluster_population)},
                concept_summaries=concepts, ordinal_summaries=pd.DataFrame(),
                cluster_summary_df=cluster, k_value=2, silhouette=.3)


class DemographicsSliderTests(unittest.TestCase):
    key = "study/occurrences/all/comparisons/self"

    def resolve(self, data_context, state=None, *, value=None, view=None, trigger=None,
                key=None, base="study", session="session"):
        return helpers._demographics_threshold_state(
            data_context, key or self.key, state, base_study=base, session_id=session,
            value=value, cluster_view=view, triggered={trigger} if trigger else set())

    def callbacks(self, data_context=None):
        selected_context = data_context if data_context is not None else context()
        self.addCleanup(patch.stopall)
        patch("callbacks.demographics_tabs.load_study_parquet_data", return_value={
            "_base_study": "study", "_mode": "summary", "_source_signature": "revision-1"
        }).start()
        patch("callbacks.demographics_tabs._prepare_demographics_context",
              return_value=selected_context).start()
        patch("callbacks.demographics_tabs.prepare_ordinal_progression_context",
              return_value=dict(selected_context, progression_note="")).start()
        app = CallbackApp()
        register_demographics_callbacks(app, data_dir=Path("/unused"), cache_store={},
                                       loaded_parquet_data_store={})
        return app.callbacks

    def test_small_population_controls_are_dynamic(self):
        callbacks = self.callbacks()
        tree = callbacks["update_demographics_plot"]("study/occurrences/all/comparisons/self", None, "summary")
        slider = find(tree, "demographics-min-patient-slider")
        self.assertEqual(slider.min, 0)
        self.assertEqual(slider.max, 120)
        self.assertEqual(slider.step, 1)
        self.assertEqual(slider.value, 6)
        self.assertTrue(find(tree, "demographics-age-delta-table").data)

    def test_unavailable_cluster_never_uses_overall_concept_rows(self):
        data_context = context()
        data_context["cluster_summary_df"] = pd.DataFrame()
        age, sex = helpers._build_demographics_concept_rows(data_context, 0, "C1")
        self.assertEqual(age, [])
        self.assertEqual(sex, [])

    def test_population_bounds_and_uncapped_five_percent_default(self):
        for n in (1, 3, 40, 120, 5000, 1000000, 0, None):
            with self.subTest(population=n):
                controls = self.resolve(context(n))
                self.assertEqual(controls["max"], n or 0)
                self.assertEqual(controls["value"], ((n + 19) // 20) if n else 0)
                self.assertEqual(controls["disabled"], not n)
                self.assertIn(0, controls["marks"])
                self.assertIn(n or 0, controls["marks"])
                self.assertLessEqual(len(controls["marks"]), 5)
                self.assertTrue(all(isinstance(tick, int) for tick in controls["marks"]))

    def test_automatic_threshold_changes_with_cluster_until_manual(self):
        data_context = context(500, 60)
        overall = self.resolve(data_context)
        cluster = self.resolve(data_context, overall["state"], value=25, view="C1",
                               trigger="demographics-concept-cluster-view")
        self.assertEqual((overall["value"], cluster["value"], cluster["max"]), (25, 3, 60))
        self.assertIsNone(cluster["state"]["studies"]["study"]["requested"])
        returned = self.resolve(data_context, cluster["state"], value=3, view="overall",
                                trigger="demographics-concept-cluster-view")
        self.assertEqual(returned["value"], 25)

    def test_manual_request_survives_clamp_echo_and_restores(self):
        data_context = context(500, 60)
        controls = self.resolve(data_context)
        manual = self.resolve(data_context, controls["state"], value=200, view="overall",
                              trigger="demographics-min-patient-slider")
        cluster = self.resolve(data_context, manual["state"], value=200, view="C1",
                               trigger="demographics-concept-cluster-view")
        self.assertEqual(cluster["value"], 60)
        echo = self.resolve(data_context, cluster["state"], value=60, view="C1",
                            trigger="demographics-min-patient-slider")
        self.assertEqual(echo["state"]["studies"]["study"]["requested"], 200)
        returned = self.resolve(data_context, echo["state"], value=60, view="overall",
                                trigger="demographics-concept-cluster-view")
        self.assertEqual(returned["value"], 200)

    def test_manual_zero_is_not_replaced_by_automatic_default(self):
        data_context = context(500, 60)
        controls = self.resolve(data_context)
        zero = self.resolve(data_context, controls["state"], value=0,
                            trigger="demographics-min-patient-slider")
        cluster = self.resolve(data_context, zero["state"], view="C1",
                               trigger="demographics-concept-cluster-view")
        self.assertEqual(cluster["value"], 0)
        self.assertEqual(cluster["state"]["studies"]["study"]["requested"], 0)

    def test_study_and_session_preferences_are_isolated_and_reversible(self):
        data_context = context(500, 60)
        controls = self.resolve(data_context)
        manual = self.resolve(data_context, controls["state"], value=30,
                              trigger="demographics-min-patient-slider")
        small = self.resolve(context(40, 10), manual["state"], key="small/comparisons/self",
                             base="small", value=30, trigger="selected-study-store")
        self.assertEqual(small["value"], 2)
        returned = self.resolve(data_context, small["state"], value=2,
                                trigger="selected-study-store")
        self.assertEqual(returned["value"], 30)
        other_session = self.resolve(data_context, returned["state"], session="other-session")
        self.assertEqual(other_session["value"], 25)
        self.assertIsNone(other_session["state"]["studies"]["study"]["requested"])

    def test_virtual_comparison_occurrence_and_tab_reload_preserve_manual_state(self):
        controls = self.resolve(context(500, 60))
        controls = self.resolve(context(500, 60), controls["state"], value=30,
                                trigger="demographics-min-patient-slider")
        for mode in ("first", "2", "10", "all"):
            data_context = context(119, 40)
            data_context["concept_summaries"]["patient_count"] = 1  # Nth support is not cohort N.
            key = f"study/occurrences/{mode}/comparisons/matched"
            controls = self.resolve(data_context, controls["state"], key=key, value=6,
                                    trigger="selected-study-store")
            self.assertEqual((controls["max"], controls["value"]), (119, 30))
            # JSON roundtrip represents sessionStorage and a tab/page reload.
            import json
            controls = self.resolve(data_context, json.loads(json.dumps(controls["state"])), key=key)
            self.assertEqual(controls["value"], 30)
        self.assertEqual(set(controls["state"]["studies"]), {"study"})

    def test_cluster_choice_survives_valid_k_change_and_resets_if_removed(self):
        data_context = context(500, 60)
        data_context["clusters"]["C2"] = dict(patient_count=20)
        data_context["cluster_summary_df"] = pd.concat([
            data_context["cluster_summary_df"],
            data_context["cluster_summary_df"].assign(cluster="C2", total_cluster_patients=20)])
        controls = self.resolve(data_context)
        controls = self.resolve(data_context, controls["state"], view="C2",
                                trigger="demographics-concept-cluster-view")
        data_context["k_value"] = 3
        kept = self.resolve(data_context, controls["state"], trigger="clustering-results-store")
        self.assertEqual(kept["cluster_view"], "C2")
        self.assertEqual(kept["max"], 20)
        data_context["k_value"] = 1
        data_context["clusters"].pop("C2")
        data_context["cluster_summary_df"] = data_context["cluster_summary_df"].loc[lambda f:f.cluster.eq("C1")]
        reset = self.resolve(data_context, kept["state"], trigger="clustering-results-store")
        self.assertEqual(reset["cluster_view"], "overall")
        self.assertEqual(reset["max"], 500)

    def test_population_rewrite_clamp_does_not_become_a_manual_request(self):
        controls = self.resolve(context(500, 60))
        controls = self.resolve(context(500, 60), controls["state"], value=200,
                                trigger="demographics-min-patient-slider")
        smaller = self.resolve(context(40, 10), controls["state"], value=40,
                               trigger="demographics-min-patient-slider")
        self.assertEqual(smaller["value"], 40)
        restored = self.resolve(context(500, 60), smaller["state"])
        self.assertEqual(restored["value"], 200)

    def test_pending_or_stale_model_does_not_erase_requested_cluster(self):
        controls = self.resolve(context(500, 60))
        controls = self.resolve(context(500, 60), controls["state"], value=30,
                                trigger="demographics-min-patient-slider")
        controls = self.resolve(context(500, 60), controls["state"], view="C1",
                                trigger="demographics-concept-cluster-view")
        pending = context(119)
        pending.update(clusters={}, cluster_summary_df=pd.DataFrame(), k_value=None, clusters_ready=False)
        for occurrence in ("first", "2", "all"):
            key = f"study/occurrences/{occurrence}/comparisons/matched"
            controls = self.resolve(pending, controls["state"], key=key, view="overall",
                                    trigger="clustering-results-store")
            self.assertEqual(controls["cluster_view"], "overall")
            self.assertEqual(controls["state"]["studies"]["study"]["cluster_view"], "C1")
            ready = context(119, 40)
            ready["clusters_ready"] = True
            controls = self.resolve(ready, controls["state"], key=key,
                                    trigger="clustering-results-store")
            self.assertEqual((controls["cluster_view"], controls["max"], controls["value"]), ("C1", 40, 30))

    def test_summary_unreleased_population_and_statistics_are_not_reconstructed(self):
        data_context = context(None, None)
        data_context["metadata"]["target_patients"] = 500
        data_context["concept_summaries"] = data_context["concept_summaries"].assign(
            patient_count=5, n_ages=999, age_mean=np.nan, male_proportion=np.nan)
        before = data_context["concept_summaries"].copy(deep=True)
        controls = self.resolve(data_context)
        self.assertTrue(controls["disabled"])
        self.assertEqual((controls["max"], controls["value"]), (0, 0))
        self.assertEqual(helpers._build_demographics_concept_rows(data_context, 0, "overall"), ([], []))
        cluster = self.resolve(data_context, controls["state"], view="C1",
                               trigger="demographics-concept-cluster-view")
        self.assertTrue(cluster["disabled"])
        self.assertEqual(cluster["max"], 0)
        pd.testing.assert_frame_equal(data_context["concept_summaries"], before)

    def test_invalid_or_conflicting_published_totals_disable_instead_of_guessing(self):
        for value in (np.nan, -1, np.inf, 1.5, True):
            with self.subTest(value=value):
                self.assertTrue(self.resolve(context(value))["disabled"])
        data_context = context()
        data_context["cluster_summary_df"] = pd.concat([
            data_context["cluster_summary_df"],
            data_context["cluster_summary_df"].assign(total_cluster_patients=31)])
        self.assertIsNone(helpers._demographics_population(data_context, "C1"))

    def test_selected_summary_k_uses_its_totals_not_best_k_metadata(self):
        data = dict(_metadata=dict(clustering={"2": dict(silhouette_score=.8),
                                               "3": dict(silhouette_score=.4)},
                    demographics=dict(target_patients=500, distributions=dict(
                        clusters={"C1": dict(patient_count=60)},
                        clusters_by_k={"2": {"C1": dict(patient_count=60)}}))),
                    clustering_k3_summary=context(500, 70)["cluster_summary_df"])
        selected = helpers._prepare_summary_demographics_context(data, dict(optimal_cluster_count=3))
        self.assertEqual(helpers._demographics_population(selected, "C1"), 70)
        data.pop("clustering_k3_summary")
        missing = helpers._prepare_summary_demographics_context(data, dict(optimal_cluster_count=3))
        self.assertIsNone(helpers._demographics_population(missing, "C1"))
        self.assertEqual(helpers._build_cluster_view_options(missing), [{"label":"Overall", "value":"overall"}])

    def test_registered_callback_updates_controls_tables_and_session_state_atomically(self):
        data_context = context(500, 60)
        callbacks = self.callbacks(data_context)
        initial = self.resolve(data_context)
        with patch("callbacks.demographics_tabs.callback_context", SimpleNamespace(
                triggered=[dict(prop_id="demographics-min-patient-slider.value")])):
            result = callbacks["update_demographics_concept_tables"](
                self.key, None, "summary", 30, "overall", initial["state"], "session")
        self.assertEqual(len(result), 10)
        self.assertEqual(result[3:5], (500, 30))
        self.assertTrue(result[0])
        self.assertEqual(result[9]["studies"]["study"]["requested"], 30)
        self.assertIn("500 patients", result[2])
        self.assertNotIn(".parquet", result[2])
        tree = callbacks["update_demographics_plot"](self.key, None, "summary", result[9], "session")
        self.assertEqual(find(tree, "demographics-min-patient-slider").value, 30)
        with patch("callbacks.demographics_tabs.callback_context", SimpleNamespace(
                triggered=[dict(prop_id="demographics-concept-cluster-view.value")])):
            cluster = callbacks["update_demographics_concept_tables"](
                self.key, None, "summary", 30, "C1", result[9], "session")
        self.assertEqual((cluster[3], cluster[4], cluster[8]), (60, 30, "C1"))
        tree = callbacks["update_demographics_plot"](self.key, None, "summary", cluster[9], "session")
        self.assertEqual(find(tree, "demographics-concept-cluster-view").value, "C1")

    def test_persistent_store_is_outside_rebuilt_tabs_and_dependency_graph_registers(self):
        app = Dash(__name__, suppress_callback_exceptions=True)
        app.layout = build_app_layout(None)
        store = find(app.layout, "demographics-preferences-store")
        self.assertIsNotNone(store)
        self.assertEqual(store.storage_type, "session")
        register_demographics_callbacks(app, data_dir=Path("/unused"), cache_store={},
                                       loaded_parquet_data_store={})
        response = app.server.test_client().get("/_dash-dependencies")
        self.assertEqual(response.status_code, 200)
        owners = [row for row in response.get_json() if "demographics-preferences-store.data" in row["output"]]
        self.assertEqual(len(owners), 1)
        self.assertIsNotNone(owners[0].get("clientside_function"))
        self.assertIn("ALL", owners[0]["inputs"][0]["id"])
        tables = next(row for row in response.get_json() if "demographics-age-delta-table.data" in row["output"])
        self.assertNotIn("demographics-preferences-store", tables["output"])
        self.assertIn("demographics-current-state", tables["output"])

    def test_fast_inner_state_and_manual_zero_survive_before_session_copy(self):
        data_context = context(500, 60)
        callbacks = self.callbacks(data_context)
        automatic = self.resolve(data_context)
        manual = self.resolve(data_context, automatic["state"], value=90,
                              trigger="demographics-min-patient-slider")
        outer = deepcopy(automatic["state"])
        outer["studies"]["other"] = dict(requested=17, cluster_view="overall")
        with patch("callbacks.demographics_tabs.callback_context", SimpleNamespace(
                triggered=[dict(prop_id="demographics-min-patient-slider.value")])):
            result = callbacks["update_demographics_concept_tables"](
                self.key, None, "summary", 0, "overall", outer, "session", manual["state"])
        self.assertEqual(result[4], 0)
        self.assertEqual(result[9]["studies"]["study"]["requested"], 0)
        self.assertEqual(result[9]["studies"]["other"]["requested"], 17)
        self.assertIn("Minimum: 0", result[2])
        self.assertTrue(result[0])

    def test_wrong_scope_or_session_inner_snapshot_cannot_replace_preferences(self):
        data_context = context(500, 60)
        callbacks = self.callbacks(data_context)
        initial = self.resolve(data_context)
        manual = self.resolve(data_context, initial["state"], value=30,
                              trigger="demographics-min-patient-slider")
        for field in ("scope", "session"):
            stale = deepcopy(manual["state"])
            stale["studies"]["study"]["requested"] = 99
            if field == "scope":
                stale["rendered"]["scope"][0] = "wrong/occurrences/all/comparisons/self"
            else:
                stale["session_id"] = "wrong-session"
            with patch("callbacks.demographics_tabs.callback_context", SimpleNamespace(
                    triggered=[dict(prop_id="selected-study-store.data")])):
                result = callbacks["update_demographics_concept_tables"](
                    self.key, None, "summary", 99, "overall", manual["state"], "session", stale)
            self.assertEqual(result[4], 30)

    def test_patient_assignment_keys_preserve_opaque_mixed_and_large_ids(self):
        big = 2**53 + 1
        assignments = helpers._extract_patient_assignments(dict(patient_assignments=[
            dict(patient_id=value, cluster="C1") for value in
            ("t001", 1, "1", big, str(big), big - 1, "t001.0", None)]))
        self.assertEqual(set(assignments.patient_id), {"t001", "1", str(big), str(big-1), "t001.0"})

    def test_population_deduplicates_mixed_representations_with_same_join_key(self):
        big = 2**53 + 1
        data = dict(data_initial=pd.DataFrame(dict(SUBJECT_ID=[1, "1", big, str(big)],
                    COHORT_DEFINITION_ID=["target"]*4)))
        self.assertEqual(helpers._get_target_control_counts(data), (2, 0))

    def test_patient_cluster_population_retains_full_target_membership_and_exact_joins(self):
        big = 2**53 + 1
        ids = ["t001", 1, big, str(big-1)]
        data = dict(_mode="patient", data_patients=pd.DataFrame([
            dict(PERSON_ID=pid, COHORT_DEFINITION_ID="target", CONCEPT_ID=1,
                 CONCEPT_NAME="Example", PREVALENCE=1, TIME_TO_EVENT=[1.]) for pid in ids]),
            data_person=pd.DataFrame(dict(PERSON_ID=["t001", "1", str(big), big-1, "no_nth"],
                YEAR_OF_BIRTH=[1940, 1980, 1960, 2000, 1950], GENDER_CONCEPT_ID=[8507]*5)),
            data_initial=pd.DataFrame(dict(SUBJECT_ID=ids+["no_nth"],
                COHORT_DEFINITION_ID=["target"]*5, COHORT_START_DATE=["2020-01-01"]*5)))
        originals = {name:frame.copy(deep=True) for name,frame in data.items() if isinstance(frame,pd.DataFrame)}
        assignments = [dict(patient_id=pid, cluster="C1" if i<2 or pid=="no_nth" else "C2")
                       for i,pid in enumerate(["t001", "1", str(big), big-1, "no_nth", "outside"])]
        selected = helpers._prepare_patient_demographics_context(data, dict(
            optimal_cluster_count=2, patient_assignments=assignments))
        self.assertEqual(selected["demo"]["target_patients"], 5)
        self.assertEqual(helpers._demographics_population(selected, "C1"), 3)
        self.assertEqual(helpers._demographics_population(selected, "C2"), 2)
        self.assertEqual(selected["clusters"]["C1"]["age_mean"], 60.)
        self.assertEqual(selected["clusters"]["C2"]["age_mean"], 40.)
        for name,frame in originals.items():
            pd.testing.assert_frame_equal(data[name], frame)


if __name__ == "__main__":
    unittest.main()
