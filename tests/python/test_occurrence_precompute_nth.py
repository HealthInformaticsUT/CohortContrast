"""Numbered summary views use unique timing ranks and complete cohort membership."""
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
from data.occurrences import project_occurrences
from precompute import summarize


class NthPrecomputeTests(unittest.TestCase):
    def frames(self, eligible=20, number=2):
        rows = [dict(PERSON_ID=f"p{i}", COHORT_DEFINITION_ID="target", CONCEPT_ID="100",
                     CONCEPT_NAME="Original concept", ABSTRACTION_LEVEL=-1,
                     HERITAGE="condition_occurrence", PREVALENCE=3,
                     TIME_TO_EVENT=json.dumps([20*i+j for j in range(number)] + [20*i, 20*i+number-1])
                         if i < eligible else "[0, 0, null]") for i in range(40)]
        patients = pd.DataFrame(rows)
        features = pd.DataFrame([dict(CONCEPT_ID="100", CONCEPT_NAME="Original concept",
            ABSTRACTION_LEVEL=-1, HERITAGE="condition_occurrence", TARGET_SUBJECT_COUNT=40,
            CONTROL_SUBJECT_COUNT=0, TARGET_SUBJECT_PREVALENCE=1.)])
        initial = pd.DataFrame(dict(SUBJECT_ID=[f"p{i}" for i in range(40)] + ["c0"],
            COHORT_DEFINITION_ID=["target"] * 40 + ["control"],
            COHORT_START_DATE=pd.to_datetime(["2020-01-01"] * 41)))
        return patients, features, initial

    def write_input(self, root, patients, features, initial):
        source = root / "input"
        source.mkdir()
        for name, table in (("data_patients", patients), ("data_features", features), ("data_initial", initial)):
            table.to_parquet(source / f"{name}.parquet", index=False)
        return source

    def test_raw_and_marked_second_views_agree_without_losing_denominators(self):
        patients, features, initial = self.frames()
        snapshot = patients.copy(deep=True)
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            source = self.write_input(root, patients, features, initial)
            result = summarize.precompute_study_summary(str(source), str(root / "raw-second"),
                cluster_k_values=[], min_cell_count=0, generator_tables=False, occurrence_mode=2)
            table = pd.read_parquet(root / "raw-second" / "concept_summaries.parquet")
            self.assertEqual(len(table), 1)
            row = table.iloc[0]
            self.assertEqual(row.CONCEPT_ID, "100")
            self.assertEqual(row.OCCURRENCE, 2)
            self.assertEqual(row.ORDINAL, 2)
            self.assertEqual(row.patient_count, 20)
            self.assertEqual(row.time_count, 20)
            self.assertEqual(row.time_median, 191)
            self.assertEqual(row.TARGET_SUBJECT_PREVALENCE, .5)
            self.assertEqual(result["metadata"]["demographics"]["target_patients"], 40)
            self.assertEqual(result["metadata"]["occurrence_mode"], "2")
            self.assertFalse((root / "raw-second" / "ordinal_summaries.parquet").exists())
            marked = project_occurrences(patients, 2)
            marked.to_parquet(source / "data_patients.parquet", index=False)
            features["TARGET_SUBJECT_COUNT"] = 20
            features.to_parquet(source / "data_features.parquet", index=False)
            summarize.precompute_study_summary(str(source), str(root / "marked-second"),
                cluster_k_values=[], min_cell_count=0, generator_tables=False, occurrence_mode="2")
            assert_frame_equal(table, pd.read_parquet(root / "marked-second" / "concept_summaries.parquet"))
        assert_frame_equal(patients, snapshot)

    def test_second_and_tenth_timing_require_five_actual_contributors(self):
        for number in (2, 10):
            with self.subTest(number=number), tempfile.TemporaryDirectory() as temporary:
                root = Path(temporary)
                patients, features, initial = self.frames(eligible=4, number=number)
                source = self.write_input(root, patients, features, initial)
                with patch.object(summarize, "cluster_patient_features", lambda frame, **options:
                                  dict(cluster_labels=np.zeros(len(frame), dtype=int), best_silhouette_score=.5)):
                    summarize.precompute_study_summary(str(source), str(root / "summary"),
                        cluster_k_values=[1], min_cell_count=5, generator_tables=False, occurrence_mode=number)
                for name in ("concept_summaries", "clustering_k1_summary"):
                    row = pd.read_parquet(root / "summary" / f"{name}.parquet").iloc[0]
                    self.assertEqual(row.patient_count, 5)  # Rounded count cannot establish support.
                    self.assertEqual(row.OCCURRENCE, number)
                    self.assertTrue(pd.isna(row.time_median))
                    self.assertTrue(pd.isna(row.time_min))
                    self.assertTrue(pd.isna(row.time_max))

    def test_named_all_repeats_keep_full_keys_every_observed_number_and_support_floor(self):
        patients, features, initial = self.frames(eligible=4)
        other = patients.copy()
        other["ABSTRACTION_LEVEL"] = 1
        other["TIME_TO_EVENT"] = "[100, 200]"
        other_features = features.copy()
        other_features["ABSTRACTION_LEVEL"] = 1
        patients = pd.concat([patients, other], ignore_index=True)
        features = pd.concat([features, other_features], ignore_index=True)
        prepared = summarize.preprocess_data(patients.assign(TIME_TO_EVENT=patients.TIME_TO_EVENT.map(json.loads)),
            features, pd.DataFrame(), initial, preserve_target_population=True)
        table = summarize.compute_ordinal_summaries_vectorized(prepared, features,
            patients.assign(TIME_TO_EVENT=patients.TIME_TO_EVENT.map(json.loads)), 0)
        self.assertEqual(len(table), 4)  # Both N1/N2 rows in both abstraction levels.
        self.assertEqual(set(table.CONCEPT_ID), {"100"})
        self.assertEqual(set(table.CONCEPT_NAME), {"Original concept"})
        self.assertEqual(set(table.OCCURRENCE), {1, 2})
        self.assertTrue(table.ORDINAL.equals(table.OCCURRENCE))
        self.assertFalse(table.duplicated(["CONCEPT_ID", "ABSTRACTION_LEVEL", "HERITAGE", "OCCURRENCE"]).any())
        rare = table.loc[(table.ABSTRACTION_LEVEL == -1) & (table.OCCURRENCE == 2)].iloc[0]
        self.assertEqual(rare.patient_count, 4)
        self.assertTrue(pd.isna(rare.time_median))
        supported = table.loc[(table.ABSTRACTION_LEVEL == 1) & (table.OCCURRENCE == 2)].iloc[0]
        self.assertEqual(supported.patient_count, 40)
        self.assertEqual(supported.time_median, 200)
        with patch.object(summarize, "cluster_patient_features", lambda frame, **options:
                          dict(cluster_labels=np.zeros(len(frame), dtype=int), best_silhouette_score=.5)):
            clustered = summarize.compute_clustering_for_k(prepared, features, initial, pd.DataFrame(),
                k=1, concept_limit=2, min_cell_count=0, generator_tables=False)["summary_matrix"]
        repeated = clustered.loc[clustered.IS_ORDINAL]
        self.assertEqual(len(repeated), 4)
        self.assertEqual(set(clustered.CONCEPT_ID), {"100"})
        self.assertEqual(set(clustered.CONCEPT_NAME), {"Original concept"})
        self.assertFalse(clustered.duplicated(["CONCEPT_ID", "ABSTRACTION_LEVEL", "HERITAGE", "OCCURRENCE", "cluster"]).any())
        self.assertTrue(pd.isna(repeated.loc[(repeated.ABSTRACTION_LEVEL == -1) &
                                           (repeated.OCCURRENCE == 2), "time_median"].iloc[0]))

    def test_marked_projection_cannot_claim_another_occurrence(self):
        patients, features, initial = self.frames()
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            source = self.write_input(root, project_occurrences(patients, 2), features, initial)
            with self.assertRaisesRegex(ValueError, "do not match"):
                summarize.precompute_study_summary(str(source), str(root / "invalid"),
                    cluster_k_values=[], occurrence_mode=3)


if __name__ == "__main__":
    unittest.main()
