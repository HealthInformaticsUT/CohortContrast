"""Global occurrence views preserve presence and drive every consumer consistently."""

import io
import json
import logging
from pathlib import Path
import subprocess
import sys
import tempfile
from types import SimpleNamespace
import unittest
from unittest.mock import patch

import diskcache
import numpy as np
import pandas as pd
from dash import no_update

import test_comparison_views as fixtures
from callbacks.composite_plot import register_composite_plot_callbacks
from callbacks.study import register_study_callbacks
from data.cache import get_or_load_parquet_data, _compute_cache_key
from data.comparisons import resolve_comparison, resolve_study_path, available_occurrences
from data.loader import load_parquet_files, load_study_summaries
from data.occurrences import project_occurrences
from export_viewer_composite import export_viewer_composite


class OccurrenceViewTests(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory(prefix="cc-occurrence-views-")
        self.addCleanup(self.tmp.cleanup)
        self.data_dir = Path(self.tmp.name)
        self.patient = self.data_dir / "patient"
        fixtures.write_bundle(self.patient, "patient")
        target = pd.read_parquet(self.patient / "comparisons/self/data_patients.parquet")
        target = target[target.COHORT_DEFINITION_ID == "target"].copy()
        target["TIME_TO_EVENT"] = "[0,2,4]"
        target.loc[target.PERSON_ID == "target0", "TIME_TO_EVENT"] = "[-4,3]"
        target.loc[target.PERSON_ID == "target2", "TIME_TO_EVENT"] = "[null,null]"
        extra = target.iloc[:1].copy()
        extra["CONCEPT_ID"] = "999"  # An excluded concept in a retained patient.
        outsider = target.iloc[:1].copy()
        outsider["PERSON_ID"] = "outside-membership"
        target = pd.concat([target, extra, outsider], ignore_index=True)
        (self.patient / "target").mkdir()
        target.to_parquet(self.patient / "target/data_patients.parquet", index=False)
        for name in ("self", "matched"):
            branch = self.patient / "comparisons" / name
            data = pd.read_parquet(branch / "data_patients.parquet")
            data[data.COHORT_DEFINITION_ID == "control"].to_parquet(branch / "control_data_patients.parquet", index=False)
            initial = pd.read_parquet(branch / "data_initial.parquet")
            initial = initial[initial.SUBJECT_ID.isin([f"target{i}" for i in range(5)] + [f"control{i}" for i in range(10)])]
            initial.to_parquet(branch / "data_initial.parquet", index=False)
            data["TIME_TO_EVENT"] = "[0]"  # Saved active projection is already first.
            data.to_parquet(branch / "data_patients.parquet", index=False)
        manifest_path = self.patient / "comparison_manifest.json"
        manifest = json.loads(manifest_path.read_text())
        manifest["occurrence_mode"] = "first"
        manifest_path.write_text(json.dumps(manifest))
        self.cache = diskcache.Cache(str(self.data_dir / "cache"))
        self.addCleanup(self.cache.close)

    def summary_bundle(self):
        root = self.data_dir / "summary"
        fixtures.write_bundle(root, "summary")
        for mode, median in (("all", 10.), ("first", 2.)):
            view = root / "occurrences" / mode
            fixtures.write_bundle(view, "summary")
            path = view / "comparison_manifest.json"
            manifest = json.loads(path.read_text())
            manifest["occurrence_mode"] = mode
            path.write_text(json.dumps(manifest))
            for name in ("self", "matched"):
                branch = view / "comparisons" / name
                concept = pd.read_parquet(branch / "concept_summaries.parquet")
                concept["time_median"], concept["time_q1"], concept["time_q3"] = median, median - 1, median + 1
                concept.to_parquet(branch / "concept_summaries.parquet", index=False)
                concept["timing_basis"] = "first"
                concept.to_parquet(branch / "first_occurrence_summaries.parquet", index=False)
                cluster = pd.read_parquet(branch / "clustering_k2_summary.parquet")
                cluster["time_median"], cluster["time_q1"], cluster["time_q3"] = median, median - 1, median + 1
                cluster.to_parquet(branch / "clustering_k2_summary.parquet", index=False)
        path = root / "comparison_manifest.json"
        manifest = json.loads(path.read_text())
        manifest["occurrence_views"] = {mode: f"occurrences/{mode}" for mode in ("all", "first")}
        path.write_text(json.dumps(manifest))
        return root

    def loading_callbacks(self):
        return fixtures.ComparisonViewTests.loading_callbacks(SimpleNamespace(data_dir=self.data_dir, cache=self.cache))

    def test_projection_keys_negative_times_missing_presence_and_exact_ids(self):
        rows = [dict(COHORT_DEFINITION_ID=cohort, PERSON_ID=person, CONCEPT_ID="1", HERITAGE=heritage,
                     ABSTRACTION_LEVEL=level, PREVALENCE=1, TIME_TO_EVENT=times)
                for cohort, person, heritage, level, times in (
                    ("target", "9007199254740992", "Condition", -1, [5, -2, -2]),
                    ("target", "9007199254740992", "Condition", -1, [-4, 8]),
                    ("control", "9007199254740992", "Condition", -1, [-9, 0]),
                    ("target", "9007199254740993", "Condition", -1, [None, np.nan]),
                    ("target", "9007199254740992", "Drug", -1, [-1, 3]),
                    ("target", "9007199254740992", "Condition", 0, [-3, 5]),
                )]
        source = pd.DataFrame(rows)
        first = project_occurrences(source, "first")
        self.assertEqual(len(first), 5)
        self.assertEqual(first.iloc[0].TIME_TO_EVENT, [-4])
        self.assertEqual(first.iloc[1].TIME_TO_EVENT, [-9])
        self.assertTrue(np.isnan(first.iloc[2].TIME_TO_EVENT[0]))
        self.assertEqual(first.iloc[2].PREVALENCE, 1)
        self.assertEqual(set(first.PERSON_ID), {"9007199254740992", "9007199254740993"})
        self.assertTrue(first.OCCURRENCE.eq(1).all())
        self.assertEqual(source.iloc[0].TIME_TO_EVENT, [5, -2, -2])

    def test_canonical_records_restore_all_and_respect_branch_membership_and_exclusions(self):
        all_data = load_parquet_files(self.patient, comparison="matched", occurrence="all")
        first = load_parquet_files(self.patient, comparison="matched", occurrence="first")
        a = all_data["data_patients"]
        b = first["data_patients"]
        self.assertEqual(set(b.CONCEPT_ID), {"1"})
        self.assertFalse(b.PERSON_ID.str.contains("outside").any())
        self.assertEqual(b.query("COHORT_DEFINITION_ID=='target'").PERSON_ID.nunique(), 5)
        self.assertEqual(b.query("COHORT_DEFINITION_ID=='control'").PERSON_ID.nunique(), 5)
        self.assertEqual(list(a.loc[a.PERSON_ID == "target0", "TIME_TO_EVENT"].iloc[0]), [-4, 3])
        self.assertEqual(b.loc[b.PERSON_ID == "target0", "TIME_TO_EVENT"].iloc[0], [-4])
        self.assertEqual(b.loc[b.PERSON_ID == "target2", "PREVALENCE"].iloc[0], 1)
        self.assertTrue(b.OCCURRENCE.eq(1).all())
        self.assertTrue(a.OCCURRENCE.isna().all())
        self.assertTrue(first["data_features"].OCCURRENCE.eq(1).all())
        self.assertFalse(first["data_features"].IS_ORDINAL.any())
        self.assertEqual(len(first["data_features"].iloc[0].TIME_TO_EVENT), 5)
        for column in ("CHI2Y", "CHI2Y_P_VALUE", "TARGET_SUBJECT_COUNT", "CONTROL_SUBJECT_COUNT"):
            pd.testing.assert_series_equal(first["data_features"][column], all_data["data_features"][column])

    def test_mode_cache_and_late_results_are_isolated_and_tsv_has_occurrence(self):
        all_key = "patient/occurrences/all/comparisons/matched"
        first_key = "patient/occurrences/first/comparisons/matched"
        first = get_or_load_parquet_data(first_key, self.data_dir, self.cache)
        all_data = get_or_load_parquet_data(all_key, self.data_dir, self.cache)
        self.assertNotEqual(_compute_cache_key(all_key), _compute_cache_key(first_key))
        self.assertNotEqual(list(first["data_patients"].iloc[0].TIME_TO_EVENT), list(all_data["data_patients"].iloc[0].TIME_TO_EVENT))
        callbacks = self.loading_callbacks()
        load, commit = callbacks["load_study_data"], callbacks["commit_study_data"]
        old = load(all_key, [0, 100], [0, 100], None, ["show_ordinals"], "one")
        new = load(first_key, [0, 100], [0, 100], None, ["show_ordinals"], "one")
        self.assertTrue(all(value is no_update for value in commit(old, first_key)))
        rows = commit(new, first_key)[1]
        self.assertEqual(len(rows), 1)
        self.assertEqual(rows[0]["CONCEPT_ID"], "1")
        self.assertEqual(rows[0]["OCCURRENCE"], 1)
        self.assertFalse(rows[0]["IS_ORDINAL"])
        app = fixtures.CallbackApp()
        register_composite_plot_callbacks(app, data_dir=self.data_dir, cache_store=self.cache,
            loaded_parquet_data_store={}, plot_figure_cache_store={}, max_plot_cache_size=5,
            logger_obj=logging.getLogger(__name__))
        export = app.callbacks["export_active_concepts_tsv"]
        tsv = export(1, rows, rows, first_key, None, "patient")
        table = pd.read_csv(io.StringIO(tsv["content"]), sep="\t")
        self.assertEqual(table.loc[0, "OCCURRENCE"], 1)
        self.assertNotIn("Occurrence Mode", table)
        all_rows = commit(old, all_key)[1]
        self.assertTrue(any(row.get("IS_ORDINAL") for row in all_rows))
        tsv_all = export(1, all_rows, all_rows, all_key, None, "patient")
        all_table = pd.read_csv(io.StringIO(tsv_all["content"]), sep="\t")
        self.assertTrue(all_table.loc[all_table["Concept Name"] == "Example condition", "OCCURRENCE"].isna().all())
        self.assertEqual(set(all_table.OCCURRENCE.dropna().astype(int)), {1, 2})
        self.assertNotIn("Occurrence Mode", all_table)

    def test_selector_remembers_mode_across_comparisons_and_controls_ordinals(self):
        app = fixtures.CallbackApp()
        register_study_callbacks(app, pd.DataFrame(), None, data_dir=self.data_dir)
        select = app.callbacks["select_comparison"]
        first = select("patient", "self", "first", {}, "patient/comparisons/self")
        self.assertEqual(first[5], "patient/occurrences/first/comparisons/self")
        matched = select("patient", "matched", "first", first[6], first[5])
        self.assertEqual(matched[5], "patient/occurrences/first/comparisons/matched")
        self.assertEqual(matched[14], "first")
        self.assertNotIn("sync_occurrence_timing", app.callbacks)
        self.assertTrue(app.callbacks["ordinal_options_for_occurrence"]("first")[0]["disabled"])
        first_option = next(option for option in matched[13] if option["value"] == "first")
        self.assertIn("Occurrence 1", first_option["label"])

    def test_summary_sidecars_select_timings_clusters_and_identity(self):
        root = self.summary_bundle()
        self.assertEqual(available_occurrences(root)[0], ["all", "first"])
        for mode, median in (("all", 10.), ("first", 2.)):
            key = f"summary/occurrences/{mode}/comparisons/matched"
            folder, identity = resolve_study_path(self.data_dir, key)
            self.assertEqual(folder, (root / f"occurrences/{mode}/comparisons/matched").resolve())
            self.assertEqual(identity["root"], root.resolve())
            data = get_or_load_parquet_data(key, self.data_dir, self.cache)
            self.assertEqual(data["concept_summaries"].iloc[0].time_median, median)
            self.assertEqual(data["clustering_k2_summary"].iloc[0].time_median, median)
            with patch("export_viewer_composite.pio.write_html") as write:
                result = export_viewer_composite(dict(study_path=str(root), comparison="matched", occurrence=mode,
                    selected_cluster="C1", output_path=str(self.data_dir / "sidecar.html")))
            figure = write.call_args.args[0]
            self.assertEqual(result["occurrence"], mode)
            self.assertEqual(figure.layout.meta["occurrence_mode"], mode)
            self.assertTrue(any("Cluster" in (trace.name or "") for trace in figure.data))
        with patch("warnings.warn"):
            self.assertEqual(set(load_study_summaries(self.data_dir).study), {"patient", "summary"})

    def test_summary_table_and_tsv_use_first_medians_without_all_event_fallback(self):
        root = self.summary_bundle()
        branch = root / "occurrences/all/comparisons/matched"
        source = pd.read_parquet(branch / "concept_summaries.parquet").iloc[0].to_dict()
        concepts = pd.DataFrame([
            dict(source, CONCEPT_NAME="Supported first timing", time_median=100.),
            dict(source, HERITAGE="drug_exposure", CONCEPT_NAME="Withheld first timing", time_median=200.),
            dict(source, CONCEPT_ID="2", CONCEPT_NAME="Missing first timing", time_median=300.),
        ])
        concepts["MEDIAN_FIRST_OCCURRENCE"] = 999.  # Never trust a stale all-event alias.
        concepts.to_parquet(branch / "concept_summaries.parquet", index=False)
        feature_columns = pd.read_parquet(branch / "data_features_summary.parquet").columns
        concepts[feature_columns].to_parquet(branch / "data_features_summary.parquet", index=False)
        first = concepts.iloc[:2].copy()
        first["time_median"] = [2., np.nan]
        first["timing_basis"] = "first"
        first.to_parquet(branch / "first_occurrence_summaries.parquet", index=False)
        callbacks = self.loading_callbacks()
        load, commit = callbacks["load_study_data"], callbacks["commit_study_data"]
        key = "summary/occurrences/all/comparisons/matched"
        rows = commit(load(key, [0, 100], [0, 100], None, [], "one"), key)[1]
        by_name = {row["CONCEPT_NAME"]: row for row in rows}
        self.assertEqual(by_name["Supported first timing"]["MEDIAN_FIRST_OCCURRENCE"], 2.)
        for name in ("Withheld first timing", "Missing first timing"):
            self.assertTrue(pd.isna(by_name[name]["MEDIAN_FIRST_OCCURRENCE"]))
        app = fixtures.CallbackApp()
        register_composite_plot_callbacks(app, data_dir=self.data_dir, cache_store=self.cache,
            loaded_parquet_data_store={}, plot_figure_cache_store={}, max_plot_cache_size=5,
            logger_obj=logging.getLogger(__name__))
        exported = app.callbacks["export_active_concepts_tsv"](1, rows, rows, key, None, "summary")
        table = pd.read_csv(io.StringIO(exported["content"]), sep="\t").set_index("Concept Name")
        column = "Median occurrence time (days)"
        self.assertEqual(table.loc["Supported first timing", column], 100.)
        self.assertEqual(table.loc["Withheld first timing", column], 200.)
        self.assertEqual(table.loc["Missing first timing", column], 300.)
        (branch / "first_occurrence_summaries.parquet").unlink()
        old_rows = commit(load(key, [0, 100], [0, 100], None, [], "one"), key)[1]
        self.assertTrue(all(pd.isna(row["MEDIAN_FIRST_OCCURRENCE"]) for row in old_rows))

    def test_older_summaries_disable_global_first_even_with_timing_only_table(self):
        root = self.data_dir / "older"
        fixtures.write_bundle(root, "summary")
        self.assertEqual(available_occurrences(root)[0], ["all"])
        with self.assertRaisesRegex(ValueError, "Re-export"):
            resolve_comparison(root, "matched", "first")
        app = fixtures.CallbackApp()
        register_study_callbacks(app, pd.DataFrame(), None, data_dir=self.data_dir)
        selection = app.callbacks["select_comparison"]("older", "matched", "first", {}, "older/comparisons/self")
        self.assertEqual(selection[14], "all")
        self.assertTrue(selection[13][1]["disabled"])
        self.assertIn("re-export", selection[4])

    def test_export_and_cli_honor_global_first_from_canonical_and_flat_stages(self):
        output = self.data_dir / "first.html"
        config = dict(study_path=str(self.patient), comparison="matched", occurrence="first",
                      include_ordinals=True, timing="all", output_path=str(output), show_cluster_breakdown=False)
        with patch("export_viewer_composite.pio.write_html") as write:
            result = export_viewer_composite(config)
        self.assertEqual(result["timing"], "first")
        self.assertEqual(result["OCCURRENCE"], 1)
        self.assertEqual(result["occurrence"], "first")
        self.assertEqual(write.call_args.args[0].layout.meta["occurrence_mode"], "first")
        path = self.data_dir / "config.json"
        config.pop("occurrence")
        path.write_text(json.dumps(config))
        run = subprocess.run([sys.executable, str(fixtures.PYTHON_DIR / "export_viewer_composite.py"), str(path), "--occurrence", "first"],
                             stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True, timeout=30)
        self.assertEqual(run.returncode, 0, run.stdout)
        self.assertIn('"occurrence": "first"', run.stdout)
        self.assertTrue(output.exists())


if __name__ == "__main__":
    unittest.main()
