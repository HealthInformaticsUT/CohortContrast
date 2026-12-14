"""First-analysis timing requires actual distinct-patient support."""
import json
from pathlib import Path
import sys
import tempfile
import unittest
from unittest.mock import patch

import numpy as np
import pandas as pd
from pandas.testing import assert_frame_equal

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "inst" / "python"))
from precompute import summarize


class OccurrenceSummarySupportTests(unittest.TestCase):
    def frames(self, duplicate_rare=False):
        rows = [dict(PERSON_ID=f"p{i}", COHORT_DEFINITION_ID="target", CONCEPT_ID="100",
                     CONCEPT_NAME="Common", HERITAGE="condition_occurrence",
                     PREVALENCE=1, TIME_TO_EVENT=[float(i)]) for i in range(40)]
        rows.extend(dict(PERSON_ID="p0", COHORT_DEFINITION_ID="target", CONCEPT_ID="200",
                         CONCEPT_NAME="Rare", HERITAGE="condition_occurrence", PREVALENCE=1,
                         TIME_TO_EVENT=[float(i)]) for i in range(10 if duplicate_rare else 1))
        # Presence with unknown time must not contribute to timing support.
        rows.append(dict(PERSON_ID="p1", COHORT_DEFINITION_ID="target", CONCEPT_ID="200",
                         CONCEPT_NAME="Rare", HERITAGE="condition_occurrence", PREVALENCE=1,
                         TIME_TO_EVENT=[None]))
        patients = pd.DataFrame(rows)
        features = pd.DataFrame(dict(CONCEPT_ID=["100", "200"], CONCEPT_NAME=["Common", "Rare"],
            HERITAGE="condition_occurrence", TARGET_SUBJECT_COUNT=[40, 2], CONTROL_SUBJECT_COUNT=0,
            TARGET_SUBJECT_PREVALENCE=[1., .05]))
        initial = pd.DataFrame(dict(SUBJECT_ID=[f"p{i}" for i in range(40)] + ["c0"],
            COHORT_DEFINITION_ID=["target"] * 40 + ["control"],
            COHORT_START_DATE=pd.to_datetime(["2020-01-01"] * 41)))
        return patients, features, pd.DataFrame(), initial

    def assert_timing_missing(self, row):
        for column in row.index:
            if column.startswith("time_"):
                if column in {"time_kde_x", "time_kde_y", "time_histogram_bins", "time_histogram_counts"}:
                    self.assertEqual(json.loads(row[column]), [], column)
                else:
                    self.assertTrue(pd.isna(row[column]), column)

    def test_main_support_uses_distinct_patients_before_rounding_or_event_counts(self):
        patients, features, people, initial = self.frames(duplicate_rare=True)
        prepared = summarize.preprocess_data(patients, features, people, initial)
        legacy = summarize.compute_concept_summaries_vectorized(prepared, features, 5)
        self.assertTrue(pd.notna(legacy.loc[legacy.CONCEPT_ID == "200", "time_median"].iloc[0]))
        prepared.occurrence_mode = "first"
        for minimum in (0, 1, 5, 8):
            with self.subTest(minimum=minimum):
                first = summarize.compute_concept_summaries_vectorized(prepared, features, minimum)
                rare = first.loc[first.CONCEPT_ID == "200"].iloc[0]
                self.assert_timing_missing(rare)
                self.assertEqual(rare.OCCURRENCE, 1)
                self.assertEqual(first.loc[first.CONCEPT_ID == "100", "time_median"].iloc[0], 19.5)
        prepared.occurrence_mode = "all"
        explicit_all = summarize.compute_concept_summaries_vectorized(prepared, features, 5)
        assert_frame_equal(legacy, explicit_all)

    def test_cluster_timing_is_withheld_using_actual_contributors_not_rounded_size(self):
        patients, features, people, initial = self.frames()
        prepared = summarize.preprocess_data(patients, features, people, initial)
        prepared.occurrence_mode = "first"
        def fixed_clusters(frame, **options):
            return dict(cluster_labels=np.arange(len(frame)) // 20, best_silhouette_score=.5)
        with patch.object(summarize, "cluster_patient_features", fixed_clusters):
            result = summarize.compute_clustering_for_k(prepared, features, initial, people,
                k=2, concept_limit=2, min_cell_count=5)
        self.assertIsNotNone(result)
        rare = result["summary_matrix"].loc[lambda table: table.CONCEPT_ID == "200"].iloc[0]
        self.assertEqual(rare.patient_count, 5)  # Legacy presence disclosure remains separate.
        self.assert_timing_missing(rare)
        common = result["summary_matrix"].loc[lambda table: table.CONCEPT_ID == "100"]
        self.assertTrue(common.time_median.notna().all())
        self.assertTrue((common.OCCURRENCE == 1).all())
        self.assertFalse(result["summary_matrix"].IS_ORDINAL.any())

    def test_written_first_tables_and_metadata_keep_the_floor_without_patient_arrays(self):
        patients, features, people, initial = self.frames()
        # Raw caller data contains repeated events; the Python mode must project it.
        patients.at[0, "TIME_TO_EVENT"] = [0., 17., 30.]
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            source = root / "input"
            source.mkdir()
            for name, table in (("data_patients", patients), ("data_features", features), ("data_initial", initial)):
                table.to_parquet(source / f"{name}.parquet", index=False)
            result = summarize.precompute_study_summary(str(source), str(root / "first"),
                cluster_k_values=[], min_cell_count=5, generator_tables=False, occurrence_mode="first")
            first = pd.read_parquet(root / "first" / "concept_summaries.parquet")
            self.assert_timing_missing(first.loc[first.CONCEPT_ID == "200"].iloc[0])
            common = first.loc[first.CONCEPT_ID == "100"].iloc[0]
            self.assertEqual(common.time_count, 40)
            self.assertEqual(common.time_max, 39)
            self.assertEqual(result["metadata"]["occurrence_mode"], "first")
            self.assertFalse((root / "first" / "ordinal_summaries.parquet").exists())
            self.assertEqual(patients.loc[patients.CONCEPT_ID == "200", "PREVALENCE"].sum(), 2)
            self.assertFalse(any(column in first for column in ("PERSON_ID", "TIME_TO_EVENT")))
            self.assertEqual(len(patients.at[0, "TIME_TO_EVENT"]), 3)
            implicit = summarize.precompute_study_summary(str(source), str(root / "implicit"),
                cluster_k_values=[], min_cell_count=5, generator_tables=False)
            explicit = summarize.precompute_study_summary(str(source), str(root / "explicit"),
                cluster_k_values=[], min_cell_count=5, generator_tables=False, occurrence_mode="all")
            self.assertNotIn("occurrence_mode", implicit["metadata"])
            self.assertNotIn("occurrence_mode", explicit["metadata"])
            assert_frame_equal(pd.read_parquet(root / "implicit" / "concept_summaries.parquet"),
                               pd.read_parquet(root / "explicit" / "concept_summaries.parquet"))

    def test_four_known_times_and_an_unknown_presence_do_not_meet_the_floor(self):
        patients, features, people, initial = self.frames()
        unknown = patients.iloc[0].copy()
        rows = []
        for i in range(5):
            row = unknown.copy()
            row["PERSON_ID"] = f"p{i}"
            row["CONCEPT_ID"] = "300"
            row["CONCEPT_NAME"] = "Unknown timing"
            row["TIME_TO_EVENT"] = [float(i)] if i < 4 else [None]
            rows.append(row)
        patients = pd.concat([patients, pd.DataFrame(rows)], ignore_index=True)
        features = pd.concat([features, pd.DataFrame([dict(CONCEPT_ID="300", CONCEPT_NAME="Unknown timing",
            HERITAGE="condition_occurrence", TARGET_SUBJECT_COUNT=5, CONTROL_SUBJECT_COUNT=0,
            TARGET_SUBJECT_PREVALENCE=.125)])], ignore_index=True)
        prepared = summarize.preprocess_data(patients, features, people, initial)
        prepared.occurrence_mode = "first"
        main = summarize.compute_concept_summaries_vectorized(prepared, features, 5)
        row = main.loc[main.CONCEPT_ID == "300"].iloc[0]
        self.assertEqual(row.patient_count, 5)  # Four actual contributors were rounded.
        self.assert_timing_missing(row)
        with patch.object(summarize, "cluster_patient_features", lambda frame, **options:
                          dict(cluster_labels=np.zeros(len(frame), dtype=int), best_silhouette_score=.5)):
            result = summarize.compute_clustering_for_k(prepared, features, initial, people,
                k=1, concept_limit=3, min_cell_count=5)
        self.assert_timing_missing(result["summary_matrix"].loc[lambda table: table.CONCEPT_ID == "300"].iloc[0])

    def test_unknown_occurrence_mode_fails_before_output(self):
        with self.assertRaisesRegex(ValueError, "occurrence_mode"):
            summarize.precompute_study_summary("missing-input", occurrence_mode="latest")

    def test_direct_raw_first_export_projects_occurrence_bands_and_pair_days(self):
        patients, features, people, initial = self.frames()
        patients = patients.loc[patients.CONCEPT_ID == "100"].copy()
        second = patients.copy()
        second["CONCEPT_ID"] = "300"
        second["CONCEPT_NAME"] = "Second concept"
        for i in range(40):
            patients.at[i, "TIME_TO_EVENT"] = json.dumps([i, i + 100])
            second.at[i, "TIME_TO_EVENT"] = json.dumps([i + 10, i + 100])
        patients = pd.concat([patients, second], ignore_index=True)
        features = features.iloc[[0]].copy()
        other = features.copy()
        other["CONCEPT_ID"] = "300"
        other["CONCEPT_NAME"] = "Second concept"
        features = pd.concat([features, other], ignore_index=True)
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            source = root / "raw"
            source.mkdir()
            for name, table in (("data_patients", patients), ("data_features", features), ("data_initial", initial)):
                table.to_parquet(source / f"{name}.parquet", index=False)
            summarize.precompute_study_summary(str(source), str(root / "first"),
                cluster_k_values=[], min_cell_count=5, generator_tables=True, occurrence_mode="first")
            bands = pd.read_parquet(root / "first" / "occurrence_counts.parquet")
            self.assertTrue((bands.occurrences_from == 1).all())
            self.assertTrue((bands.occurrences_to == 1).all())
            self.assertTrue((bands.patient_count == 40).all())
            self.assertTrue((bands.occurrence_sum == 40).all())
            pair = pd.read_parquet(root / "first" / "pairwise_timing.parquet").iloc[0]
            self.assertEqual(pair.n_both, 40)
            self.assertEqual(pair.n_days_1, 40)
            self.assertEqual(pair.n_days_2, 40)
            self.assertEqual(pair.n_shared_days, 0)
            self.assertEqual(pair.median_days_first_1_to_first_2, 10)


if __name__ == "__main__":
    unittest.main()
