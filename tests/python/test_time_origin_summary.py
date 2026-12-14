"""Summary exports retain shifted coordinates while modelling original index times."""
import json
import os
from pathlib import Path
import sys
import tempfile
import unittest
from unittest.mock import patch

import numpy as np
import pandas as pd
from pandas.testing import assert_frame_equal

sys.path.insert(0, os.environ.get("COHORTCONTRAST_PYTHON", str(Path(__file__).resolve().parents[2] / "inst" / "python")))
from precompute import summarize
from precompute.generator_tables import compute_patient_burden_values


class TimeOriginSummaryTests(unittest.TestCase):
    def source(self, root, name, origin=None):
        path = root / name
        path.mkdir()
        rows = []
        for role, size in (("target", 40), ("control", 20)):
            for i in range(size):
                for cid, delay in (("100", 0), ("200", 2)):
                    times = [delay + i % 3, delay + 6, delay + 7, delay + 90 + i]
                    rows.append(dict(PERSON_ID=f"{role}-{i}", COHORT_DEFINITION_ID=role,
                        CONCEPT_ID=cid, CONCEPT_NAME=f"Concept {cid}", HERITAGE="condition_occurrence",
                        ABSTRACTION_LEVEL=-1, PREVALENCE=len(times),
                        TIME_TO_EVENT=json.dumps([time - (origin or 0) for time in times])))
        patients = pd.DataFrame(rows)
        features = pd.DataFrame([dict(CONCEPT_ID=cid, CONCEPT_NAME=f"Concept {cid}",
            HERITAGE="condition_occurrence", ABSTRACTION_LEVEL=-1,
            TARGET_SUBJECT_COUNT=40, CONTROL_SUBJECT_COUNT=20,
            TARGET_SUBJECT_PREVALENCE=1., CONTROL_SUBJECT_PREVALENCE=1.) for cid in ("100", "200")])
        initial = pd.DataFrame([dict(SUBJECT_ID=f"{role}-{i}", COHORT_DEFINITION_ID=role,
            COHORT_START_DATE=pd.Timestamp("2020-01-01"))
            for role, size in (("target", 40), ("control", 20)) for i in range(size)])
        people = pd.DataFrame([dict(PERSON_ID=f"{role}-{i}", YEAR_OF_BIRTH=1960+i%20,
            GENDER_CONCEPT_ID=8507 if i%2 else 8532)
            for role, size in (("target", 40), ("control", 20)) for i in range(size)])
        for name, table in (("data_patients", patients), ("data_features", features),
                            ("data_initial", initial), ("data_person", people)):
            table.to_parquet(path / f"{name}.parquet", index=False)
        if origin is not None:
            (path / "metadata.json").write_text(json.dumps({"time_origin_days": origin}))
            (path / "config.json").write_text(json.dumps({"timeOriginDays": origin}))
        return path

    def generate(self, source, output, mode="all", clusters=()):
        return summarize.precompute_study_summary(str(source), str(output), cluster_k_values=list(clusters),
            min_cell_count=0, generator_tables=True, preserve_target_population=True, occurrence_mode=mode)

    def test_export_shifts_once_preserves_pair_support_and_original_clustering_inputs(self):
        matrices = []
        def fit(matrix, **options):
            matrices.append(matrix.copy())
            return dict(cluster_labels=np.arange(len(matrix)) % 2, best_silhouette_score=.5)
        with tempfile.TemporaryDirectory() as temporary, patch.object(summarize, "cluster_patient_features", side_effect=fit):
            root = Path(temporary)
            original = self.generate(self.source(root, "original"), root / "original-summary", clusters=[2])
            shifted = self.generate(self.source(root, "shifted", 90), root / "shifted-summary", clusters=[2])
            self.assertEqual(len(matrices), 2)
            assert_frame_equal(matrices[0], matrices[1])
            self.assertNotIn("time_origin_days", original["metadata"])
            self.assertEqual(shifted["metadata"]["time_origin_days"], 90)
            self.assertEqual(original["metadata"]["demographics"], shifted["metadata"]["demographics"])
            self.assertEqual(original["metadata"]["clustering"], shifted["metadata"]["clustering"])
            for name in ("concept_summaries", "ordinal_summaries", "first_occurrence_summaries", "clustering_k2_summary"):
                left = pd.read_parquet(root / "original-summary" / f"{name}.parquet")
                right = pd.read_parquet(root / "shifted-summary" / f"{name}.parquet")
                self.assertNotIn("time_origin_days", left.attrs)
                self.assertEqual(right.attrs["time_origin_days"], 90)
                self.assertEqual(len(left), len(right))
                for column in ("time_min", "time_max", "time_q1", "time_median", "time_q3"):
                    if column in left:
                        np.testing.assert_allclose(right[column], left[column] - 90, equal_nan=True)
                for column in ("patient_count", "time_count", "TARGET_SUBJECT_PREVALENCE", "male_proportion", "male_ci_low", "male_ci_high"):
                    if column in left:
                        pd.testing.assert_series_equal(left[column], right[column])
            for name in ("pairwise_timing", "occurrence_counts", "clustering_k2_pairwise_overlap"):
                left = pd.read_parquet(root / "original-summary" / f"{name}.parquet")
                right = pd.read_parquet(root / "shifted-summary" / f"{name}.parquet")
                self.assertEqual(right.attrs["time_origin_days"], 90)
                assert_frame_equal(left, right)
            for path in (root / "shifted-summary").glob("*.parquet"):
                self.assertEqual(pd.read_parquet(path).attrs["time_origin_days"], 90, path.name)

    def test_numbered_projection_and_explicit_zero_keep_origin_without_ranking_twice(self):
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            source = self.source(root, "source", 90)
            result = self.generate(source, root / "second", mode=2)
            self.assertEqual(result["metadata"]["time_origin_days"], 90)
            rows = pd.read_parquet(root / "second" / "concept_summaries.parquet").set_index("CONCEPT_ID")
            self.assertEqual(rows.loc["100", "time_median"], -84)
            self.assertEqual(rows.loc["200", "time_median"], -82)
            self.assertTrue(rows.OCCURRENCE.eq(2).all())
            self.assertTrue(rows.patient_count.eq(40).all())
            from data.occurrences import project_occurrences
            patients = summarize.deserialize_json_columns(pd.read_parquet(source / "data_patients.parquet"))
            marked = project_occurrences(patients, 2)
            marked.TIME_TO_EVENT = marked.TIME_TO_EVENT.map(json.dumps)
            marked.to_parquet(source / "data_patients.parquet", index=False)
            self.generate(source, root / "marked-second", mode=2)
            assert_frame_equal(rows, pd.read_parquet(root / "marked-second" / "concept_summaries.parquet").set_index("CONCEPT_ID"))
            zero = self.generate(self.source(root, "zero", 0), root / "zero-summary")
            self.assertEqual(zero["metadata"]["time_origin_days"], 0)
            self.assertEqual(pd.read_parquet(root / "zero-summary" / "concept_summaries.parquet").attrs["time_origin_days"], 0)

    def test_invalid_or_conflicting_origins_fail_before_output_mutation(self):
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            source = self.source(root, "source", 90)
            for invalid in (1.5, None, True, 80):
                (source / "config.json").write_text(json.dumps({"timeOriginDays": invalid}))
                output = root / "not-created"
                with self.assertRaises(ValueError):
                    self.generate(source, output)
                self.assertFalse(output.exists())
            (source / "config.json").write_text(json.dumps({"timeOriginDays": 90}))
            with self.assertRaisesRegex(ValueError, "Conflicting"):
                summarize.precompute_study_summary(str(source), str(root / "override"), time_origin_days=0)
            self.assertFalse((root / "override").exists())

    def test_week_bins_follow_shifted_zero_without_changing_event_counts(self):
        frame = pd.DataFrame(dict(PERSON_ID=["p", "p"], CONCEPT_ID=["1", "1"], TIME_TO_EVENT=[0., 6.]))
        original = compute_patient_burden_values(frame, ["p"]).iloc[0]
        moved = compute_patient_burden_values(frame.assign(TIME_TO_EVENT=frame.TIME_TO_EVENT - 1), ["p"]).iloc[0]
        self.assertEqual(original.n_records, moved.n_records)
        self.assertEqual(original.n_days, moved.n_days)
        self.assertEqual(original.n_weeks, 1)
        self.assertEqual(moved.n_weeks, 2)
        self.assertEqual(original.max_records_week, 2)
        self.assertEqual(moved.max_records_week, 1)


if __name__ == "__main__":
    unittest.main()
