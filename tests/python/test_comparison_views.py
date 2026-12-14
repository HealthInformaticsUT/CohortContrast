"""Named comparisons keep controls, statistics, sessions and delayed loads separate."""

import json
import logging
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import unittest
from unittest.mock import patch

import diskcache
import pandas as pd
from dash import no_update

PYTHON_DIR = Path(__file__).resolve().parents[2] / "inst" / "python"
sys.path.insert(0, str(PYTHON_DIR))
from callbacks.common import scoped_study_key, records_match_study, clustering_for_study
from callbacks.data_loading import register_data_loading_callbacks
from callbacks.study import comparison_selection, register_study_callbacks
from data.cache import get_or_load_parquet_data, get_or_load_clustering_file, _compute_cache_key
from data.comparisons import load_comparison_manifest, resolve_comparison, resolve_study_path
from data.loader import load_parquet_files, load_study_summaries
from data.occurrence_metrics import calculate_median_first_occurrence, calculate_ordinal_medians
from data.processing import calculate_concept_metrics_from_patients
from export_viewer_composite import export_viewer_composite


class CallbackApp:
    def __init__(self):
        self.callbacks = {}
        self.clientside_callbacks = []

    def clientside_callback(self, *args, **kwargs):
        self.clientside_callbacks.append((args, kwargs))

    def callback(self, *args, **kwargs):
        def register(function):
            self.callbacks[function.__name__] = function
            return function
        return register


def write_branch(folder, mode, control_count):
    folder.mkdir(parents=True)
    features = pd.DataFrame([dict(
        CONCEPT_ID="1", CONCEPT_NAME="Example condition", HERITAGE="condition_occurrence",
        ABSTRACTION_LEVEL=-1, TARGET_SUBJECT_COUNT=10, CONTROL_SUBJECT_COUNT=control_count,
        TARGET_SUBJECT_PREVALENCE=.5, CONTROL_SUBJECT_PREVALENCE=control_count / 20,
        PREVALENCE_DIFFERENCE_RATIO=10 / control_count, CHI2Y=control_count < 10,
        CHI2Y_P_VALUE=.001 if control_count < 10 else .9,
        LOGITTEST=False, LOGITTEST_P_VALUE=.8,
    )])
    if mode == "patient":
        patients = pd.DataFrame([
            dict(PERSON_ID=f"{cohort}{i}", CONCEPT_ID="1", CONCEPT_NAME="Example condition",
                 HERITAGE="condition_occurrence", ABSTRACTION_LEVEL=-1, COHORT_DEFINITION_ID=cohort,
                 PREVALENCE=1, TIME_TO_EVENT=json.dumps([0, 2]))
            for cohort, count in (("target", 10), ("control", control_count)) for i in range(count)
        ])
        initial = pd.DataFrame([
            dict(SUBJECT_ID=f"{cohort}{i}", COHORT_DEFINITION_ID=cohort, COHORT_START_DATE="2020-01-01")
            for cohort in ("target", "control") for i in range(20)
        ])
        people = pd.DataFrame(dict(PERSON_ID=initial.SUBJECT_ID, YEAR_OF_BIRTH=1980, GENDER_CONCEPT_ID=8507))
        for name, table in (("data_patients", patients), ("data_initial", initial),
                            ("data_person", people), ("data_features", features)):
            table.to_parquet(folder / f"{name}.parquet", index=False)
    else:
        concept = dict(features.iloc[0], CONTROL_SUBJECT_PREVALENCE=.9, PREVALENCE_DIFFERENCE_RATIO=999.,
                       patient_count=10, time_count=20, time_min=0., time_max=2.,
                       time_median=1., time_q1=0., time_q3=2., time_kde_x="[]", time_kde_y="[]")
        pd.DataFrame([concept]).to_parquet(folder / "concept_summaries.parquet", index=False)
        features.to_parquet(folder / "data_features_summary.parquet", index=False)
        pd.DataFrame([dict(concept, cluster="C1", prevalence=.5, total_cluster_patients=20,
                           ORDINAL=0, IS_ORDINAL=False)]).to_parquet(folder / "clustering_k2_summary.parquet", index=False)
    (folder / "metadata.json").write_text(json.dumps({
        "study_name": "A display label that is not the folder", "mode": mode,
        "demographics": {"target_patients": 20, "control_patients": 20},
    }))


def write_bundle(root, mode):
    for name, count in (("self", 20), ("matched", 5)):
        write_branch(root / "comparisons" / name, mode, count)
    manifest = dict(schema_version=2, active_comparison="self", mode=mode,
                    comparisons=[dict(name=name, path=f"comparisons/{name}", revision=1)
                                 for name in ("self", "matched")])
    (root / "comparison_manifest.json").write_text(json.dumps(manifest))
    for path in (root / "comparisons" / "self").iterdir():
        shutil.copy2(path, root / path.name)
    pd.DataFrame([dict(CONCEPT_ID="2", CONCEPT_NAME="Excluded", reason="Recording artifact",
                       sourceComparison="self", sourceRevision=1, operationId="remove-1",
                       OCCURRENCE=2,
                       evidence="patient-secret", PERSON_ID="patient-secret")]).to_parquet(root / "concept_log.parquet", index=False)
    return manifest


class ComparisonViewTests(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory(prefix="cc-comparison-views-")
        self.addCleanup(self.tmp.cleanup)
        self.data_dir = Path(self.tmp.name)
        self.patient = self.data_dir / "named_patient"
        self.summary = self.data_dir / "named_summary"
        write_bundle(self.patient, "patient")
        write_bundle(self.summary, "summary")
        self.cache = diskcache.Cache(str(self.data_dir / "cache"))
        self.addCleanup(self.cache.close)

    def test_discovery_lists_container_once_and_uses_actual_folder_names(self):
        with patch("warnings.warn"):
            studies = load_study_summaries(self.data_dir)
        self.assertEqual(set(studies.study), {"named_patient", "named_summary"})
        self.assertFalse(any("comparisons/" in study for study in studies.study))

    def test_patient_views_recompute_metrics_from_the_selected_control(self):
        for name, count in (("self", 20), ("matched", 5)):
            with self.subTest(comparison=name):
                data = load_parquet_files(self.patient, comparison=name)
                metrics = calculate_concept_metrics_from_patients(
                    data["data_patients"], data["data_initial"], data["data_features"]
                )
                self.assertEqual(metrics.iloc[0].CONTROL_SUBJECT_PREVALENCE, count / 20)
                self.assertEqual(metrics.iloc[0].TARGET_SUBJECT_PREVALENCE, .5)
                self.assertEqual(data["_comparison"], name)
                self.assertEqual(data["data_patients"].query("COHORT_DEFINITION_ID == 'control'").PERSON_ID.nunique(), count)

    def test_summary_views_preserve_independent_tests_and_timing(self):
        for name, prevalence, significant in (("self", 1., False), ("matched", .25, True)):
            data = load_parquet_files(self.summary, comparison=name)
            row = data["concept_summaries"].iloc[0]
            self.assertEqual(row.CONTROL_SUBJECT_PREVALENCE, prevalence)
            self.assertEqual(bool(row.CHI2Y), significant)
            self.assertEqual(row.time_median, 1.)
            self.assertEqual(row.PREVALENCE_DIFFERENCE_RATIO, .5 / prevalence)
            self.assertEqual(list(data["concept_log"].reason), ["Recording artifact"])
            self.assertIn("sourceComparison", data["concept_log"])
            self.assertEqual(data["concept_log"].iloc[0].OCCURRENCE, 2)
            self.assertNotIn("evidence", data["concept_log"])
            self.assertNotIn("PERSON_ID", data["concept_log"])

    def test_cache_namespaces_and_revisions_do_not_mix_comparisons(self):
        a = "named_summary/comparisons/self"
        b = "named_summary/comparisons/matched"
        left = get_or_load_parquet_data(a, self.data_dir, self.cache)
        right = get_or_load_parquet_data(b, self.data_dir, self.cache)
        self.assertNotEqual(_compute_cache_key(a, data_dir=self.data_dir), _compute_cache_key(b, data_dir=self.data_dir))
        self.assertEqual(left["concept_summaries"].iloc[0].CONTROL_SUBJECT_COUNT, 20)
        self.assertEqual(right["concept_summaries"].iloc[0].CONTROL_SUBJECT_COUNT, 5)
        old_cluster = get_or_load_clustering_file(b, self.data_dir, 2, "summary", self.cache)
        manifest = json.loads((self.summary / "comparison_manifest.json").read_text())
        manifest["comparisons"][1]["revision"] = 2
        manifest_stat = (self.summary / "comparison_manifest.json").stat()
        (self.summary / "comparison_manifest.json").write_text(json.dumps(manifest))
        # A writer preserving file timestamps must still invalidate by revision.
        os.utime(self.summary / "comparison_manifest.json", ns=(manifest_stat.st_atime_ns, manifest_stat.st_mtime_ns))
        revised = get_or_load_parquet_data(b, self.data_dir, self.cache)
        self.assertEqual(revised["_comparison_revision"], 2)
        self.assertNotEqual(revised["_source_signature"], right["_source_signature"])
        branch = self.summary / "comparisons" / "matched"
        stats = pd.read_parquet(branch / "data_features_summary.parquet")
        stats["CONTROL_SUBJECT_COUNT"] = 6
        stats.to_parquet(branch / "data_features_summary.parquet", index=False)
        cluster = old_cluster.copy()
        cluster["prevalence"] = .7
        cluster.to_parquet(branch / "clustering_k2_summary.parquet", index=False)
        refreshed = get_or_load_parquet_data(b, self.data_dir, self.cache)
        self.assertEqual(refreshed["_comparison_revision"], 2)
        self.assertNotEqual(refreshed["_source_signature"], revised["_source_signature"])
        self.assertEqual(refreshed["concept_summaries"].iloc[0].CONTROL_SUBJECT_COUNT, 6)
        self.assertEqual(get_or_load_clustering_file(b, self.data_dir, 2, "summary", self.cache).iloc[0].prevalence, .7)

    def test_manifest_validation_rejects_traversal_duplicates_and_missing_branches(self):
        path = self.patient / "comparison_manifest.json"
        original = json.loads(path.read_text())
        for mutation in (lambda m: m.update(schema_version=1),
                         lambda m: m.update(active_comparison="unknown"),
                         lambda m: m["comparisons"][0].update(name="../escape"),
                         lambda m: m["comparisons"][0].update(path="../escape"),
                         lambda m: m["comparisons"].append(m["comparisons"][0]),
                         lambda m: m["comparisons"][0].update(name="missing", path="comparisons/missing")):
            manifest = json.loads(json.dumps(original))
            mutation(manifest)
            path.write_text(json.dumps(manifest))
            with self.assertRaises(ValueError):
                load_comparison_manifest(self.patient)
        path.write_text(json.dumps(original))
        for selection in ("../named_patient", "/etc", "named_patient/comparisons/../self",
                          "named_patient/comparisons/unknown"):
            with self.assertRaises(ValueError):
                resolve_study_path(self.data_dir, selection)
        with self.assertRaisesRegex(ValueError, "Unknown comparison"):
            resolve_comparison(self.patient, "unknown")

    def test_selection_is_session_local_remembered_and_resets_old_data_together(self):
        app = CallbackApp()
        register_study_callbacks(app, pd.DataFrame(), None, data_dir=self.data_dir)
        select = app.callbacks["select_comparison"]
        first = select("named_patient", None, {}, None)
        self.assertEqual(first[5], "named_patient/occurrences/all/comparisons/self")
        second = select("named_patient", "matched", first[6], first[5])
        self.assertEqual(second[5], "named_patient/occurrences/all/comparisons/matched")
        self.assertEqual(second[7:11], (None, None, None, "all"))
        other_client = select("named_patient", None, {}, None)
        self.assertEqual(other_client[5], "named_patient/occurrences/all/comparisons/self")
        restored = comparison_selection(self.data_dir, "named_patient", None, second[6], None)
        self.assertEqual(restored[1], "matched")
        self.assertNotEqual(scoped_study_key(first[5], "session-one"), scoped_study_key(first[5], "session-two"))
        self.assertNotEqual(scoped_study_key(first[5], "session-one"), scoped_study_key(second[5], "session-one"))

    def test_legacy_selector_is_hidden_and_invalid_manifest_fails_closed(self):
        legacy = self.data_dir / "legacy"
        write_branch(legacy, "patient", 20)
        app = CallbackApp()
        register_study_callbacks(app, pd.DataFrame(), None, data_dir=self.data_dir)
        result = app.callbacks["select_comparison"]("legacy", None, {}, None)
        self.assertTrue(result[2])
        self.assertEqual(result[3]["display"], "none")
        self.assertEqual(result[5], "legacy/occurrences/all")
        (self.patient / "comparison_manifest.json").write_text("{}")
        result = app.callbacks["select_comparison"]("named_patient", None, {}, "legacy")
        self.assertIsNone(result[5])
        self.assertIn("schema_version", result[4])
        with self.assertRaisesRegex(ValueError, "no named"):
            resolve_comparison(legacy, "matched")

    def loading_callbacks(self):
        app = CallbackApp()
        register_data_loading_callbacks(
            app, data_dir=self.data_dir, cache_store=self.cache, loaded_parquet_data_store={},
            dashboard_show_state_store={}, build_help_tab_content_fn=lambda: "Help",
            logger_obj=logging.getLogger(__name__),
            calculate_median_first_occurrence_fn=calculate_median_first_occurrence,
            calculate_ordinal_medians_fn=calculate_ordinal_medians,
            apply_filters_to_data_fn=lambda *args: None,
            filter_ordinal_concepts_for_filtered_mains_fn=lambda *args: None,
            show_ordinals_for_active_mains_fn=lambda *args: None,
            hide_ordinals_for_active_mains_fn=lambda *args: None,
        )
        return app.callbacks

    def test_background_result_commit_rejects_old_branch_and_dashboard_has_tests(self):
        callbacks = self.loading_callbacks()
        load = callbacks["load_study_data"]
        commit = callbacks["commit_study_data"]
        for base in ("named_patient", "named_summary"):
            a, b = f"{base}/comparisons/self", f"{base}/comparisons/matched"
            first = load(a, [0, 100], [0, 100], None, [], "session-one")
            second = load(b, [0, 100], [0, 100], None, [], "session-one")
            self.assertTrue(all(value is no_update for value in commit(first, b)))
            applied = commit(second, b)
            main = next(row for row in applied[1] if not row.get("IS_ORDINAL"))
            self.assertEqual(main["CONTROL_SUBJECT_PREVALENCE"], .25)
            self.assertTrue(main["CHI2Y"])
            self.assertEqual(main["_study_key"], b)
            self.assertFalse(records_match_study(first["dashboard"], b))
            self.assertIsNone(clustering_for_study({"_study_key": a}, b))

    def test_empty_comparison_clears_previous_data_keeps_log_and_exports_html(self):
        callbacks = self.loading_callbacks()
        for root, mode in ((self.patient, "patient"), (self.summary, "summary")):
            branch = root / "comparisons" / "self"
            names = ("data_features", "data_patients") if mode == "patient" else ("data_features_summary", "concept_summaries")
            for name in names:
                path = branch / f"{name}.parquet"
                pd.read_parquet(path).iloc[:0].to_parquet(path, index=False)
            effective = f"{root.name}/comparisons/self"
            payload = callbacks["load_study_data"](effective, [0, 100], [0, 100], None, [], "session-one")
            applied = callbacks["commit_study_data"](payload, effective)
            self.assertEqual(applied[1], [])
            self.assertIsNone(applied[2])
            self.assertEqual(applied[3], mode)
            self.assertIn("No retained concepts", str(applied[0]))
            self.assertIn("Decision log", str(applied[0]))
            output = self.data_dir / f"empty-{mode}.html"
            result = export_viewer_composite(dict(study_path=str(root), comparison="self", output_path=str(output)))
            self.assertEqual(result["active_concepts"], 0)
            self.assertEqual(result["comparison"], "self")
            self.assertIn("No retained concepts", output.read_text())
            with self.assertRaisesRegex(ValueError, "No retained concepts"):
                export_viewer_composite(dict(study_path=str(root), comparison="self", output_path=str(output.with_suffix(".png"))))
            if mode == "patient":
                initial = pd.read_parquet(branch / "data_initial.parquet")
                self.assertEqual(initial.query("COHORT_DEFINITION_ID == 'target'").SUBJECT_ID.nunique(), 20)

    def test_export_resolves_named_patient_and_summary_branches_and_labels(self):
        for root in (self.patient, self.summary):
            for comparison, prevalence in (("self", 1.), ("matched", .25)):
                with patch("export_viewer_composite.pio.write_html") as write:
                    result = export_viewer_composite(dict(
                        study_path=str(root), comparison=comparison,
                        output_path=str(self.data_dir / "plot.html"), show_cluster_breakdown=False,
                    ))
                figure = write.call_args.args[0]
                self.assertEqual(result["comparison"], comparison)
                self.assertEqual(result["study"], root.name)
                self.assertEqual(figure.layout.meta["comparison"], comparison)
                comparison_point = next(trace for trace in figure.data
                                        if trace.type == "scatter" and trace.mode == "markers"
                                        and trace.marker.symbol == "circle-open")
                self.assertEqual(comparison_point.x[0], prevalence)
        with self.assertRaises(ValueError):
            export_viewer_composite(dict(study_path=str(self.patient), comparison="../escape", output_path="unused.html"))

    def test_flat_r_stages_retain_identity_without_rerouting_the_selected_branch(self):
        for root, mode in ((self.patient, "patient"), (self.summary, "summary")):
            flat = self.data_dir / f"flat-{mode}"
            shutil.copytree(root / "comparisons" / "matched", flat)
            metadata = json.loads((flat / "metadata.json").read_text())
            metadata.update(comparison_name="matched", comparison_revision=3, study_name="Base Study")
            (flat / "metadata.json").write_text(json.dumps(metadata))
            for options, revision, study in (({}, 3, "Base Study"),
                    ({"comparison_name": "matched", "comparison_revision": 4, "study_name": "Requested Study"}, 4, "Requested Study")):
                with patch("export_viewer_composite.pio.write_html") as write:
                    result = export_viewer_composite(dict(
                        study_path=str(flat), output_path=str(self.data_dir / "flat.html"),
                        show_cluster_breakdown=False, **options))
                self.assertEqual(result["comparison"], "matched")
                self.assertEqual(result["comparison_revision"], revision)
                self.assertEqual(result["study"], study)
                self.assertEqual(write.call_args.args[0].layout.meta["comparison"], "matched")
            name = "data_features" if mode == "patient" else "data_features_summary"
            path = flat / f"{name}.parquet"
            pd.read_parquet(path).iloc[:0].to_parquet(path, index=False)
            with patch("export_viewer_composite.pio.write_html"):
                empty = export_viewer_composite(dict(study_path=str(flat), comparison_name="matched",
                    comparison_revision=4, study_name="Requested Study", output_path=str(self.data_dir / "empty-flat.html")))
            self.assertEqual(empty["active_concepts"], 0)
            self.assertEqual(empty["comparison"], "matched")
        with patch("export_viewer_composite.pio.write_html"):
            declared = export_viewer_composite(dict(study_path=str(self.patient), comparison="self",
                comparison_name="matched", comparison_revision=999, study_name="Wrong identity",
                output_path=str(self.data_dir / "manifest.html"), show_cluster_breakdown=False))
        self.assertEqual(declared["comparison"], "self")
        self.assertEqual(declared["comparison_revision"], 1)
        self.assertEqual(declared["study"], self.patient.name)

    def test_manifest_and_branch_file_symlinks_are_rejected(self):
        manifest = self.patient / "comparison_manifest.json"
        real_manifest = self.patient / "manifest-source.json"
        manifest.rename(real_manifest)
        manifest.symlink_to(real_manifest)
        with self.assertRaisesRegex(ValueError, "symlink"):
            load_comparison_manifest(self.patient)
        manifest.unlink()
        real_manifest.rename(manifest)
        branch = self.patient / "comparisons" / "matched"
        path = branch / "data_features.parquet"
        stored = branch / "data_features-source.parquet"
        path.rename(stored)
        path.symlink_to(stored)
        with self.assertRaisesRegex(ValueError, "symlink"):
            resolve_comparison(self.patient, "matched")

    def test_real_dash_layout_and_callback_graph_register_without_browser(self):
        code = """import app
client = app.app.server.test_client()
layout = client.get('/_dash-layout')
dependencies = client.get('/_dash-dependencies')
assert layout.status_code == dependencies.status_code == 200
assert 'comparison-selector' in layout.get_data(as_text=True)
assert 'study-comparison-label' not in layout.get_data(as_text=True)
graph = dependencies.get_json()
assert any({item['id'] for item in entry['inputs']} == {'base-selected-study-store', 'comparison-selector', 'occurrence-selector', 'study-drafts-store', 'session-id-store'} for entry in graph)
assert any({item['id'] for item in entry['inputs']} == {'study-load-result', 'selected-study-store'} for entry in graph)
key, entry = next((key, entry) for key, entry in app.app.callback_map.items()
                  if {item['id'] for item in entry['inputs']} == {'base-selected-study-store', 'comparison-selector', 'occurrence-selector', 'study-drafts-store', 'session-id-store'})
response = client.post('/_dash-update-component', json={
    'output': key,
    'outputs': [{'id': output.component_id, 'property': output.component_property} for output in entry['output']],
    'inputs': [{'id': 'base-selected-study-store', 'property': 'data', 'value': 'named_patient'},
               {'id': 'comparison-selector', 'property': 'value', 'value': 'matched'},
               {'id': 'occurrence-selector', 'property': 'value', 'value': 'all'},
               {'id': 'study-drafts-store', 'property': 'data', 'value': {}},
               {'id': 'session-id-store', 'property': 'data', 'value': 'comparison-layout-test'}],
    'state': [{'id': 'comparison-selections-store', 'property': 'data', 'value': {}},
              {'id': 'selected-study-store', 'property': 'data', 'value': 'named_patient/comparisons/self'}],
    'changedPropIds': ['comparison-selector.value'],
})
assert response.status_code == 200, response.get_data(as_text=True)
assert response.get_json()['response']['selected-study-store']['data'] == 'named_patient/occurrences/all/comparisons/matched'
assert response.get_json()['response']['dashboard-data-store']['data'] is None
assert 'study-comparison-label' not in response.get_json()['response']
assert response.get_json()['response']['table-container']['children']['props']['children'] == 'Loading study…'
first_response = client.post('/_dash-update-component', json={
    'output': key,
    'outputs': [{'id': output.component_id, 'property': output.component_property} for output in entry['output']],
    'inputs': [{'id': 'base-selected-study-store', 'property': 'data', 'value': 'named_patient'},
               {'id': 'comparison-selector', 'property': 'value', 'value': 'matched'},
               {'id': 'occurrence-selector', 'property': 'value', 'value': 'first'},
               {'id': 'study-drafts-store', 'property': 'data', 'value': {}},
               {'id': 'session-id-store', 'property': 'data', 'value': 'comparison-layout-test'}],
    'state': [{'id': 'comparison-selections-store', 'property': 'data', 'value': {}},
              {'id': 'selected-study-store', 'property': 'data', 'value': 'named_patient/occurrences/all/comparisons/matched'}],
    'changedPropIds': ['occurrence-selector.value'],
})
assert first_response.status_code == 200, first_response.get_data(as_text=True)
assert first_response.get_json()['response']['selected-study-store']['data'] == 'named_patient/occurrences/first/comparisons/matched'
assert first_response.get_json()['response']['occurrence-selector']['value'] == 'first'
second_response = client.post('/_dash-update-component', json={
    'output': key,
    'outputs': [{'id': output.component_id, 'property': output.component_property} for output in entry['output']],
    'inputs': [{'id': 'base-selected-study-store', 'property': 'data', 'value': 'named_patient'},
               {'id': 'comparison-selector', 'property': 'value', 'value': 'matched'},
               {'id': 'occurrence-selector', 'property': 'value', 'value': '2'},
               {'id': 'study-drafts-store', 'property': 'data', 'value': {}},
               {'id': 'session-id-store', 'property': 'data', 'value': 'comparison-layout-test'}],
    'state': [{'id': 'comparison-selections-store', 'property': 'data', 'value': {}},
              {'id': 'selected-study-store', 'property': 'data', 'value': 'named_patient/occurrences/first/comparisons/matched'}],
    'changedPropIds': ['occurrence-selector.value'],
})
assert second_response.status_code == 200, second_response.get_data(as_text=True)
assert second_response.get_json()['response']['selected-study-store']['data'] == 'named_patient/occurrences/2/comparisons/matched'
assert second_response.get_json()['response']['occurrence-selector']['value'] == '2'
print('Dash comparison layout and callbacks registered')
"""
        env = dict(os.environ, PYTHONPATH=str(PYTHON_DIR), PYTHONDONTWRITEBYTECODE="1",
                   CONTRAST_VIEWER_DATA_DIR=str(self.data_dir))
        result = subprocess.run([sys.executable, "-c", code], cwd=self.data_dir, env=env,
                                stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True, timeout=30)
        self.assertEqual(result.returncode, 0, result.stdout)


if __name__ == "__main__":
    unittest.main()
