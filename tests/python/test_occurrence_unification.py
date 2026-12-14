"""One clinical ID and nullable occurrence field identify all/nth public views."""

import io
import json
import logging
from pathlib import Path
import unittest
from unittest.mock import patch

import numpy as np
import pandas as pd

import test_comparison_views as fixtures
import test_occurrence_views as occurrence_fixtures
from callbacks.composite_plot import register_composite_plot_callbacks
from callbacks.study import register_study_callbacks
import clustering.clustering as clustering_module
from data.cache import get_or_load_parquet_data
from data.loader import load_parquet_files
from data.comparisons import available_occurrences
from data.occurrences import (OCCURRENCE_MODES, normalize_occurrence, occurrence_number,
                              occurrence_columns, project_occurrences, row_identity)
from data.processing import patient_feature_rows
from export_viewer_composite import export_viewer_composite
from plots.composite import create_composite_plot, create_composite_plot_from_summary
from plots.prevalence import create_prevalence_plot
from utils.helpers import is_ordinal_concept


class OccurrenceUnificationTests(unittest.TestCase):
    def setUp(self):
        occurrence_fixtures.OccurrenceViewTests.setUp(self)
        canonical = self.patient / "target/data_patients.parquet"
        target = pd.read_parquet(canonical)
        target.loc[target.PERSON_ID == "target0", "TIME_TO_EVENT"] = json.dumps([-4, -4] + list(range(9)))
        target.to_parquet(canonical, index=False)

    def feature_views(self):
        frames = {}
        for mode in OCCURRENCE_MODES:
            for name in ("self", "matched"):
                loaded = load_parquet_files(self.patient, comparison=name, occurrence=mode)
                features = loaded["data_features"]
                n = occurrence_number(mode) or 0
                features["CHI2Y_P_VALUE"] = .001 + n / 1000
                features["CHI2Y"] = n % 2 == 0
                features["LOGITTEST_P_VALUE"] = .2 + n / 100
                features["LOGITTEST"] = False
                folder = self.patient / "occurrences" / mode / "comparisons" / name
                folder.mkdir(parents=True)
                features.to_parquet(folder / "data_features.parquet", index=False)
                frames[(mode, name)] = features.copy()
        path = self.patient / "comparison_manifest.json"
        manifest = json.loads(path.read_text())
        manifest["occurrence_views"] = {mode: f"occurrences/{mode}" for mode in OCCURRENCE_MODES}
        manifest["occurrence_view_type"] = "features"
        path.write_text(json.dumps(manifest))
        return frames

    def callbacks(self):
        return occurrence_fixtures.OccurrenceViewTests.loading_callbacks(self)

    def test_normalization_single_public_value_and_unique_row_identity(self):
        for value in (None, np.nan, pd.NA, "all"):
            self.assertEqual(normalize_occurrence(value), "all")
        for value in (1, 1., "1", "first"):
            self.assertEqual(normalize_occurrence(value), "first")
        for n in range(2, 11):
            self.assertEqual(normalize_occurrence(n), str(n))
        for value in (0, 11, -1, True, 2.5, "../2"):
            with self.assertRaises(ValueError):
                normalize_occurrence(value)
        source = pd.DataFrame([dict(CONCEPT_ID="9007199254740993", ABSTRACTION_LEVEL=-1,
                                    HERITAGE="condition_occurrence", OCCURRENCE=None, ORDINAL=8,
                                    IS_ORDINAL=False)])
        all_row = occurrence_columns(source).iloc[0].to_dict()
        self.assertTrue(pd.isna(all_row["ORDINAL"]))
        second = occurrence_columns(source, 2).iloc[0].to_dict()
        self.assertEqual(second["CONCEPT_ID"], "9007199254740993")
        self.assertEqual(second["ORDINAL"], second["OCCURRENCE"])
        self.assertFalse(is_ordinal_concept(second))
        identities = {row_identity(dict(second, OCCURRENCE=n), "study/comparisons/self") for n in range(1, 11)}
        self.assertEqual(len(identities), 10)
        self.assertNotEqual(row_identity(second, "self"), row_identity(second, "matched"))
        self.assertNotEqual(row_identity(second), row_identity(dict(second, ABSTRACTION_LEVEL=0)))

    def test_nth_projection_sorted_unique_across_records_and_missing_support(self):
        source = pd.DataFrame([dict(PERSON_ID="9007199254740993", CONCEPT_ID="1", HERITAGE="condition_occurrence",
                                  ABSTRACTION_LEVEL=-1, COHORT_DEFINITION_ID=role, PREVALENCE=1, TIME_TO_EVENT=times)
                               for role, times in (("target", [4, -3, -3]), ("target", [2, -1]),
                                                   ("control", [-8, 6]), ("target", [np.nan]))])
        second = project_occurrences(source, 2)
        self.assertEqual(second.loc[second.COHORT_DEFINITION_ID == "target", "TIME_TO_EVENT"].iloc[0], [-1])
        self.assertEqual(second.loc[second.COHORT_DEFINITION_ID == "control", "TIME_TO_EVENT"].iloc[0], [6])
        fourth = project_occurrences(source, 4)
        self.assertEqual(fourth.TIME_TO_EVENT.iloc[0], [4])
        self.assertEqual(len(fourth), 1)
        self.assertTrue(project_occurrences(source, 10).empty)
        pd.testing.assert_frame_equal(project_occurrences(second, 2), second)
        self.assertEqual(source.iloc[0].TIME_TO_EVENT, [4, -3, -3])

    def test_selected_clustering_keeps_zero_event_members_full_keys_and_exact_ids(self):
        identifiers = [9007199254740992, 9007199254740993, "alpha", "beta", "gamma"]
        initial = pd.DataFrame(dict(SUBJECT_ID=identifiers, COHORT_DEFINITION_ID="target"))
        patients = pd.DataFrame([
            dict(PERSON_ID=identifiers[i], COHORT_DEFINITION_ID="target", CONCEPT_ID="1",
                 ABSTRACTION_LEVEL=-1, HERITAGE=heritage, TIME_TO_EVENT=[time], PREVALENCE=1, OCCURRENCE=2)
            for i, heritage, time in ((0, "condition_occurrence", 4.), (1, "drug_exposure", 8.))
        ])
        features = [dict(CONCEPT_ID="1", CONCEPT_NAME=heritage, ABSTRACTION_LEVEL=-1,
                         HERITAGE=heritage, OCCURRENCE=2, ORDINAL=2, IS_ORDINAL=False)
                    for heritage in ("condition_occurrence", "drug_exposure")]
        matrices = []
        def fake_cluster(matrix, **kwargs):
            matrices.append(matrix.copy())
            return dict(cluster_labels=np.arange(len(matrix)) % 2, best_silhouette_score=.5,
                        optimal_cluster_count=2, sampled=False, algorithm="mock")
        clustering_module.clear_clustering_cache()
        self.addCleanup(clustering_module.clear_clustering_cache)
        with patch.object(clustering_module, "cluster_patient_features", side_effect=fake_cluster):
            result = clustering_module.perform_patient_clustering(patients, initial, features, k_value=2,
                occurrence_mode=2, named_comparison=True, comparison_scope="self")
            self.assertEqual(set(result["patient_assignments"].patient_id), set(identifiers))
            self.assertEqual(matrices[0].shape, (5, 6))
            self.assertTrue(matrices[0].iloc[2:].eq(0).all().all())
            self.assertEqual(set(result["summary_matrix"].CONCEPT_ID), {"1"})
            self.assertEqual(set(result["summary_matrix"].HERITAGE), {"condition_occurrence", "drug_exposure"})
            self.assertTrue(result["summary_matrix"].OCCURRENCE.eq(2).all())
            replaced = initial.copy()
            replaced.loc[4, "SUBJECT_ID"] = "different-zero-member"
            clustering_module.perform_patient_clustering(patients, replaced, features, k_value=2,
                occurrence_mode=2, named_comparison=True, comparison_scope="self")
            clustering_module.perform_patient_clustering(patients, initial, features, k_value=2,
                occurrence_mode=2, named_comparison=True, comparison_scope="matched")
            self.assertEqual(len(matrices), 3)

    def test_patient_sidecars_exact_statistics_denominators_and_nth_identity(self):
        frames = self.feature_views()
        callbacks = self.callbacks()
        for mode in ("all", "first", "2", "3", "10"):
            with self.subTest(mode=mode):
                key = f"patient/occurrences/{mode}/comparisons/matched"
                data = get_or_load_parquet_data(key, self.data_dir, self.cache)
                row = data["data_features"].iloc[0]
                self.assertEqual(row.CHI2Y_P_VALUE, frames[(mode, "matched")].iloc[0].CHI2Y_P_VALUE)
                self.assertEqual(len(data["data_initial"]), 15)
                self.assertEqual(row.TARGET_SUBJECT_COUNT, 5 if mode in ("all", "first") else 4 if mode == "2" else 4 if mode == "3" else 1)
                result = callbacks["load_study_data"](key, [0, 100], [0, 100], None, ["show_ordinals"], "one")
                rows = callbacks["commit_study_data"](result, key)[1]
                self.assertTrue(all(item["CONCEPT_ID"] == "1" for item in rows))
                if mode != "all":
                    self.assertEqual(len(rows), 1)
                    self.assertEqual(rows[0]["OCCURRENCE"], occurrence_number(mode))
                    self.assertEqual(rows[0]["ORDINAL"], rows[0]["OCCURRENCE"])
                    self.assertFalse(rows[0]["IS_ORDINAL"])
        all_data = load_parquet_files(self.patient, comparison="matched", occurrence="all")
        rows = patient_feature_rows(all_data["data_patients"], all_data["data_initial"], all_data["data_features"],
                                    occurrence_features=all_data["_occurrence_features"])
        self.assertEqual(set(rows.OCCURRENCE.dropna().astype(int)), set(range(1, 11)))
        self.assertEqual(len(set(rows._row_id)), 11)
        self.assertEqual(rows.loc[rows.OCCURRENCE.eq(10).fillna(False), "CHI2Y_P_VALUE"].iloc[0], .011)
        self.assertTrue(rows.loc[rows.OCCURRENCE.eq(10).fillna(False), "TARGET_SUBJECT_COUNT"].eq(1).all())
        legacy = self.data_dir / "legacy_patient"
        fixtures.write_branch(legacy, "patient", 5)
        old = load_parquet_files(legacy, occurrence=2)
        self.assertTrue(old["data_features"].CHI2Y_P_VALUE.isna().all())
        self.assertEqual(old["data_features"].iloc[0].TARGET_SUBJECT_PREVALENCE, .5)
        key = "patient/occurrences/2/comparisons/matched"
        before = get_or_load_parquet_data(key, self.data_dir, self.cache)
        feature_path = self.patient / "occurrences/2/comparisons/matched/data_features.parquet"
        rewritten = pd.read_parquet(feature_path)
        rewritten["CHI2Y_P_VALUE"] = .4321
        rewritten.to_parquet(feature_path, index=False)
        after = get_or_load_parquet_data(key, self.data_dir, self.cache)
        self.assertNotEqual(before["data_features"].iloc[0].CHI2Y_P_VALUE, after["data_features"].iloc[0].CHI2Y_P_VALUE)
        self.assertEqual(after["data_features"].iloc[0].CHI2Y_P_VALUE, .4321)
        manifest_path = self.patient / "comparison_manifest.json"
        manifest = json.loads(manifest_path.read_text())
        manifest["occurrence_views"].pop("10")
        manifest_path.write_text(json.dumps(manifest))
        self.assertNotIn("10", available_occurrences(self.patient)[0])

    def test_repeat_plots_and_tsv_match_public_occurrence_rows(self):
        self.feature_views()
        data = load_parquet_files(self.patient, comparison="matched", occurrence="all")
        rows = patient_feature_rows(data["data_patients"], data["data_initial"], data["data_features"],
                                    occurrence_features=data["_occurrence_features"])
        records = rows.assign(_show=True, _concept_id=rows.CONCEPT_ID).to_dict("records")
        _, labels, groups = create_composite_plot(records, data["data_patients"], records)
        items = [item for group in groups.values() for item in group]
        self.assertEqual(len(items), 11)
        self.assertEqual({item["OCCURRENCE"] for item in items if item["OCCURRENCE"]}, set(range(1, 11)))
        tenth = next(item for item in items if item["OCCURRENCE"] == 10)
        self.assertEqual(tenth["time_values"], [8])
        plot = create_prevalence_plot(records, records, labels, groups)
        points = [trace.x[0] for trace in plot.data if trace.hovertemplate == 'Target prevalence: %{x:.2%}<extra></extra>']
        expected = [next(row["TARGET_SUBJECT_PREVALENCE"] for row in records
                         if (None if pd.isna(row["OCCURRENCE"]) else row["OCCURRENCE"]) == item["OCCURRENCE"]) for item in items]
        self.assertEqual(points, expected)
        callbacks = self.callbacks()
        key = "patient/occurrences/2/comparisons/matched"
        dashboard = callbacks["commit_study_data"](callbacks["load_study_data"](key, [0, 100], [0, 100], None, [], "one"), key)[1]
        app = fixtures.CallbackApp()
        register_composite_plot_callbacks(app, data_dir=self.data_dir, cache_store=self.cache,
            loaded_parquet_data_store={}, plot_figure_cache_store={}, max_plot_cache_size=5,
            logger_obj=logging.getLogger(__name__))
        export = app.callbacks["export_active_concepts_tsv"](1, dashboard, dashboard, key, None, "patient")
        table = pd.read_csv(io.StringIO(export["content"]), sep="\t")
        self.assertEqual(table.loc[0, "Concept ID"], 1)
        self.assertEqual(table.loc[0, "OCCURRENCE"], 2)
        self.assertNotIn("Ordinal Index", table)
        self.assertEqual(table.loc[0, "Median occurrence time (days)"], dashboard[0]["MEDIAN_TIME_TO_EVENT"])

    def test_nth_export_labels_and_zero_support_are_clear(self):
        self.feature_views()
        for mode in ("2", "10"):
            with patch("export_viewer_composite.pio.write_html") as write:
                result = export_viewer_composite(dict(study_path=str(self.patient), comparison="matched", occurrence=mode,
                    include_ordinals=True, output_path=str(self.data_dir / "nth.html"), show_cluster_breakdown=False))
            figure = write.call_args.args[0]
            self.assertEqual(result["OCCURRENCE"], int(mode))
            self.assertEqual(figure.layout.meta["OCCURRENCE"], int(mode))
            self.assertEqual(figure.layout.meta["timing"], mode)
            self.assertEqual(result["timing"], mode)
            self.assertIn(f"Occurrence {mode}", figure.layout.xaxis.title.text)
        # Select a mode available elsewhere but unsupported by this comparator.
        canonical = self.patient / "target/data_patients.parquet"
        target = pd.read_parquet(canonical)
        target["TIME_TO_EVENT"] = "[0]"
        target.to_parquet(canonical, index=False)
        key = "patient/occurrences/10/comparisons/matched"
        data = load_parquet_files(self.patient, comparison="matched", occurrence=10)
        self.assertEqual(len(data["data_features"]), 1)
        self.assertEqual(data["data_features"].iloc[0].TARGET_SUBJECT_COUNT, 0)
        self.assertEqual(len(data["data_initial"]), 15)
        callbacks = self.callbacks()
        applied = callbacks["commit_study_data"](callbacks["load_study_data"](key, [0, 100], [0, 100], None, [], "one"), key)
        self.assertEqual(applied[1], [])
        self.assertIn("No supported target occurrences", str(applied[0]))
        output = self.data_dir / "zero.html"
        result = export_viewer_composite(dict(study_path=str(self.patient), comparison="matched", occurrence=10, output_path=str(output)))
        self.assertEqual(result["active_concepts"], 0)
        self.assertIn("No supported target occurrences", output.read_text())

    def test_summary_numbered_views_and_repeat_rows_share_original_ids(self):
        root = occurrence_fixtures.OccurrenceViewTests.summary_bundle(self)
        for mode in ("2", "10"):
            view = root / "occurrences" / mode
            fixtures.write_bundle(view, "summary")
            manifest_path = view / "comparison_manifest.json"
            manifest = json.loads(manifest_path.read_text())
            manifest["occurrence_mode"] = mode
            manifest_path.write_text(json.dumps(manifest))
            for name in ("self", "matched"):
                branch = view / "comparisons" / name
                concept = pd.read_parquet(branch / "concept_summaries.parquet")
                concept["time_median"], concept["time_q1"], concept["time_q3"] = 7., 6., 8.
                concept.to_parquet(branch / "concept_summaries.parquet", index=False)
                concept.assign(timing_basis="first").to_parquet(branch / "first_occurrence_summaries.parquet", index=False)
                cluster = pd.read_parquet(branch / "clustering_k2_summary.parquet")
                cluster["time_median"], cluster["time_q1"], cluster["time_q3"] = 7., 6., 8.
                cluster.to_parquet(branch / "clustering_k2_summary.parquet", index=False)
        manifest_path = root / "comparison_manifest.json"
        manifest = json.loads(manifest_path.read_text())
        manifest["occurrence_views"].update({mode: f"occurrences/{mode}" for mode in ("2", "10")})
        manifest_path.write_text(json.dumps(manifest))
        branch = root / "occurrences/all/comparisons/matched"
        concept = pd.read_parquet(branch / "concept_summaries.parquet")
        ordinal = concept.assign(CONCEPT_ID="1_2", ORIGINAL_CONCEPT_ID="1", OCCURRENCE=2, ORDINAL=2,
                                 IS_ORDINAL=True, CONCEPT_NAME="Example condition 2nd", time_median=7.,
                                 TARGET_SUBJECT_PREVALENCE=.9, CONTROL_SUBJECT_PREVALENCE=.8)
        ordinal.to_parquet(branch / "ordinal_summaries.parquet", index=False)
        # Exact saved occurrence statistics override stale timing-table estimates.
        second_stats_path = root / "occurrences/2/comparisons/matched/data_features_summary.parquet"
        second_stats = pd.read_parquet(second_stats_path).assign(
            TARGET_SUBJECT_COUNT=5, CONTROL_SUBJECT_COUNT=2,
            TARGET_SUBJECT_PREVALENCE=.25, CONTROL_SUBJECT_PREVALENCE=.1,
            PREVALENCE_DIFFERENCE_RATIO=2.5)
        second_stats.to_parquet(second_stats_path, index=False)
        clusters = pd.read_parquet(branch / "clustering_k2_summary.parquet")
        clusters = pd.concat([clusters, clusters.assign(CONCEPT_ID="1", ORIGINAL_CONCEPT_ID="1", OCCURRENCE=2,
                             ORDINAL=2, IS_ORDINAL=True, time_median=np.nan, prevalence=.25)], ignore_index=True)
        clusters.to_parquet(branch / "clustering_k2_summary.parquet", index=False)
        data = load_parquet_files(root, comparison="matched", occurrence="all")
        self.assertEqual(data["ordinal_summaries"].iloc[0].CONCEPT_ID, "1")
        callbacks = self.callbacks()
        key = "summary/occurrences/all/comparisons/matched"
        records = callbacks["commit_study_data"](callbacks["load_study_data"](key, [0, 100], [0, 100], None, ["show_ordinals"], "one"), key)[1]
        self.assertEqual(len(records), 2)
        _, labels, groups = create_composite_plot_from_summary(records, data["concept_summaries"], records,
                                                               ordinal_summaries=data["ordinal_summaries"])
        items = [item for group in groups.values() for item in group]
        self.assertEqual(len(items), 2)
        self.assertEqual({item["median"] for item in items}, {7., 10.})
        figure = create_prevalence_plot(records, records, labels, groups)
        targets = {trace.x[0] for trace in figure.data if trace.hovertemplate == 'Target prevalence: %{x:.2%}<extra></extra>'}
        self.assertEqual(targets, {.25, .5})
        app = fixtures.CallbackApp()
        register_composite_plot_callbacks(app, data_dir=self.data_dir, cache_store=self.cache,
            loaded_parquet_data_store={}, plot_figure_cache_store={}, max_plot_cache_size=5,
            logger_obj=logging.getLogger(__name__))
        exported = app.callbacks["export_active_concepts_tsv"](1, records, records, key, None, "summary")
        table = pd.read_csv(io.StringIO(exported["content"]), sep="\t")
        cluster_timing = "Cluster C1 Median occurrence time (days)"
        self.assertEqual(table.loc[table.OCCURRENCE.isna(), cluster_timing].iloc[0], 10.)
        self.assertTrue(table.loc[table.OCCURRENCE.eq(2), cluster_timing].isna().all())
        for mode in ("2", "10"):
            key = f"summary/occurrences/{mode}/comparisons/matched"
            records = callbacks["commit_study_data"](callbacks["load_study_data"](key, [0, 100], [0, 100], None, ["show_ordinals"], "one"), key)[1]
            self.assertEqual(len(records), 1)
            self.assertEqual(records[0]["CONCEPT_ID"], "1")
            self.assertEqual(records[0]["OCCURRENCE"], int(mode))
            self.assertEqual(records[0]["MEDIAN_TIME_TO_EVENT"], 7.)
            self.assertEqual(records[0]["MEDIAN_FIRST_OCCURRENCE"], 2.)
            with patch("export_viewer_composite.pio.write_html") as write:
                result = export_viewer_composite(dict(study_path=str(root), comparison="matched", occurrence=mode,
                    selected_cluster="C1", output_path=str(self.data_dir / "summary-nth.html")))
            self.assertEqual(result["OCCURRENCE"], int(mode))
            self.assertIn(f"Occurrence {mode}", write.call_args.args[0].layout.xaxis.title.text)


if __name__ == "__main__":
    unittest.main()
