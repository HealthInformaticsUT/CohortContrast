"""End-to-end summary-export checks using synthetic records only.

Run with: python -m unittest discover -s tests/python -p 'test_generator*.py'
Set COHORTCONTRAST_LEGACY_PYTHON to an old inst/python tree to compare exports.
"""
import importlib.util
import json
import os
import re
import shutil
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest
from unittest.mock import patch

import numpy as np
import pandas as pd
from pandas.testing import assert_frame_equal

PYTHON_DIR = Path(__file__).resolve().parents[2] / "inst" / "python"
if not PYTHON_DIR.exists():
    PYTHON_DIR = Path(os.environ["COHORTCONTRAST_PYTHON"])
sys.path.insert(0, str(PYTHON_DIR))
from precompute import summarize
from data.loader import load_parquet_files


MEASURES = ("n_concepts", "n_days", "n_records", "n_weeks",
            "max_records_day", "max_records_week")


def write_synthetic_study(folder):
    """200 invented patients, 15 concepts, duplicates, zeros and sparse tails."""
    folder.mkdir(parents=True)
    rng = np.random.default_rng(2718)
    rows = []
    for patient in range(199):
        for concept in range(15):
            if concept == 14:
                present = patient < 3
            else:
                present = concept == 0 or rng.random() < 0.6
            if not present:
                continue
            count = int(rng.integers(1, 11))
            if concept == 0 and patient < 3:
                count = (17, 53, 105)[patient]
            days = sorted(rng.choice(np.arange(-21, 365), size=count, replace=False).tolist())
            # Duplicate records on one day must count as one occurrence.
            days.append(days[0])
            rows.append((f"p{patient:03}", str(1001 + concept), "Condition", "target", json.dumps(days)))
    # A target patient with no retained concept must get zero burden.
    rows.append(("p199", "9999", "Condition", "target", "[0]"))
    # HERITAGE is part of occurrence grouping, but not a second burden concept.
    for patient in range(10):
        rows.append((f"p{patient:03}", "1001", "Observation", "target", "[0, 7, 7]"))
    for patient in range(40):
        rows.append((f"c{patient:03}", "1001", "Condition", "control", "[0, 7, 14]"))
    patients = pd.DataFrame(rows, columns=["PERSON_ID", "CONCEPT_ID", "HERITAGE", "COHORT_DEFINITION_ID", "TIME_TO_EVENT"])
    target = patients[patients.COHORT_DEFINITION_ID == "target"]
    counts = target.groupby("CONCEPT_ID").PERSON_ID.nunique()
    features = pd.DataFrame({
        "CONCEPT_ID": [str(1001 + i) for i in range(15)],
        "CONCEPT_NAME": [f"Synthetic concept {i + 1}" for i in range(15)],
        "HERITAGE": "Condition",
        "TARGET_SUBJECT_COUNT": [int(counts.get(str(1001 + i), 0)) for i in range(15)],
        "CONTROL_SUBJECT_COUNT": [20] * 15,
    })
    features["TARGET_SUBJECT_PREVALENCE"] = features.TARGET_SUBJECT_COUNT / 200
    initial = pd.DataFrame({"SUBJECT_ID": [f"p{i:03}" for i in range(200)] + [f"c{i:03}" for i in range(40)],
                            "COHORT_DEFINITION_ID": ["target"] * 200 + ["control"] * 40,
                            "COHORT_START_DATE": ["2020-01-01"] * 240})
    for name, frame in (("data_patients", patients), ("data_features", features), ("data_initial", initial)):
        frame.to_parquet(folder / f"{name}.parquet", engine="pyarrow", index=False)
    (folder / "desc.txt").write_text("Invented data for automated tests.\n")
    exploded = target.copy()
    exploded["TIME_TO_EVENT"] = exploded.TIME_TO_EVENT.map(json.loads)
    exploded = exploded.explode("TIME_TO_EVENT")
    exploded = exploded[exploded.CONCEPT_ID.isin(features.CONCEPT_ID)].copy()
    exploded["TIME_TO_EVENT"] = exploded.TIME_TO_EVENT.astype(float)
    return exploded


def fixed_clusters(feature_df, k_value, **kwargs):
    return {"cluster_labels": np.arange(len(feature_df)) % k_value,
            "best_silhouette_score": 0.5, "algorithm": "synthetic-test"}


def burden_values(events):
    """Independent, direct patient-by-patient calculation for the fixture."""
    out = []
    for patient in [f"p{i:03}" for i in range(200)]:
        pairs = {(row.CONCEPT_ID, round(row.TIME_TO_EVENT))
                 for row in events[events.PERSON_ID == patient].itertuples()}
        days = {day for _, day in pairs}
        weeks = {day // 7 for day in days}
        values = (len({concept for concept, _ in pairs}), len(days), len(pairs), len(weeks),
                  max((sum(day == d for _, day in pairs) for d in days), default=0),
                  max((sum(day // 7 == week for _, day in pairs) for week in weeks), default=0))
        out.extend((patient, measure, value) for measure, value in zip(MEASURES, values))
    return pd.DataFrame(out, columns=["patient", "measure", "value"])


class GeneratorExportTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.temp = tempfile.TemporaryDirectory(prefix="cohortcontrast-generator-test-")
        cls.root = Path(cls.temp.name)
        cls.study = cls.root / "synthetic_study"
        cls.events = write_synthetic_study(cls.study)
        cls.truth = burden_values(cls.events)
        cls.output = cls.root / "new" / "summary"
        with patch.object(summarize, "cluster_patient_features", fixed_clusters):
            cls.result = summarize.precompute_study_summary(
                str(cls.study), str(cls.output), cluster_k_values=[2], concept_limit=3,
                min_cell_count=5, generator_tables=True)

    @classmethod
    def tearDownClass(cls):
        cls.temp.cleanup()

    def assert_ordered_bands(self, table, group_cols, lower, upper):
        for _, rows in table.groupby(group_cols, dropna=False, sort=False):
            self.assertTrue(rows[lower].is_monotonic_increasing)
            previous = None
            for lo, hi in rows[[lower, upper]].itertuples(index=False, name=None):
                if previous is not None:
                    self.assertNotEqual(previous, -1)
                    self.assertGreater(lo, previous)
                self.assertTrue(hi == -1 or hi >= lo)
                previous = hi

    def test_histograms_preserve_counts_and_measure_sums(self):
        expected_files = {"occurrence_counts.parquet", "patient_burden.parquet",
                          "pairwise_timing.parquet", "clustering_k2_patient_burden.parquet"}
        self.assertEqual(set(self.result["metadata"]["generator_tables"]["files"]), expected_files)
        for name in expected_files:
            table = pd.read_parquet(self.output / name)
            self.assertFalse({"PERSON_ID", "SUBJECT_ID", "COHORT_START_DATE"} & set(table.columns))
            if "patient_count" in table:
                self.assertFalse(table.patient_count.between(1, 4).any())
                self.assertTrue(pd.api.types.is_integer_dtype(table.patient_count))
        occurrence = pd.read_parquet(self.output / "occurrence_counts.parquet")
        self.assertEqual(set(occurrence.columns), {"CONCEPT_ID", "HERITAGE", "occurrences_from", "occurrences_to", "patient_count", "occurrence_sum"})
        grouped = self.events.assign(DAY=self.events.TIME_TO_EVENT.round()).drop_duplicates(["PERSON_ID", "CONCEPT_ID", "HERITAGE", "DAY"])
        truth = grouped.groupby(["CONCEPT_ID", "HERITAGE"]).agg(patient_count=("PERSON_ID", "nunique"), occurrence_sum=("DAY", "size"))
        truth = truth[truth.patient_count >= 5]
        actual = occurrence.groupby(["CONCEPT_ID", "HERITAGE"])[["patient_count", "occurrence_sum"]].sum()
        self.assertEqual(actual.to_dict(), truth.to_dict())
        self.assert_ordered_bands(occurrence, ["CONCEPT_ID", "HERITAGE"], "occurrences_from", "occurrences_to")
        burden = pd.read_parquet(self.output / "patient_burden.parquet")
        self.assertEqual(set(burden.group), {"overall"})
        self.assertEqual(set(burden.measure), set(MEASURES))
        self.assertTrue((burden.groupby("measure").patient_count.sum() == 200).all())
        self.assertEqual(burden.groupby("measure").value_sum.sum().to_dict(), self.truth.groupby("measure").value.sum().to_dict())
        self.assert_ordered_bands(burden, ["measure", "group"], "value_from", "value_to")
        cluster = pd.read_parquet(self.output / "clustering_k2_patient_burden.parquet")
        # Only three concepts supplied to clustering, but burden uses all 15.
        expected = self.truth[self.truth.patient != "p199"].copy()
        expected["group"] = expected.patient.str[1:].astype(int).mod(2).add(1).map(lambda x: f"C{x}")
        actual_sums = cluster.groupby(["group", "measure"]).value_sum.sum().to_dict()
        self.assertEqual(actual_sums, expected.groupby(["group", "measure"]).value.sum().to_dict())
        self.assert_ordered_bands(cluster, ["measure", "group"], "value_from", "value_to")

    def test_repeated_export_and_viewer_loading(self):
        other = self.root / "repeat" / "summary"
        with patch.object(summarize, "cluster_patient_features", fixed_clusters):
            summarize.precompute_study_summary(str(self.study), str(other), cluster_k_values=[2], concept_limit=3, min_cell_count=5)
        self.assertEqual({p.name for p in self.output.iterdir()}, {p.name for p in other.iterdir()})
        for file in self.output.iterdir():
            self.assertEqual(file.read_bytes(), (other / file.name).read_bytes(), file.name)
        # Unknown aggregate files, including invalid bytes, must not be read by the viewer.
        (other / "unused_generator_table.parquet").write_bytes(b"not a parquet file")
        loaded = load_parquet_files(str(other))
        self.assertIsInstance(loaded, dict)
        self.assertNotIn("unused_generator_table", loaded)

    def test_small_cluster_is_omitted_without_aborting(self):
        def tiny_clusters(feature_df, **kwargs):
            return {"cluster_labels": np.r_[1, np.zeros(len(feature_df) - 1, dtype=int)],
                    "best_silhouette_score": 0.5}
        destination = self.root / "tiny" / "summary"
        destination.mkdir(parents=True)
        for suffix in ("summary", "pairwise_overlap", "patient_burden"):
            (destination / f"clustering_k2_{suffix}.parquet").write_bytes(b"stale output")
        with patch.object(summarize, "cluster_patient_features", tiny_clusters):
            with self.assertWarnsRegex(UserWarning, "below the minimum"):
                result = summarize.precompute_study_summary(str(self.study), str(destination), cluster_k_values=[2], min_cell_count=5)
        self.assertFalse(list(destination.glob("clustering_k2_*")))
        self.assertEqual(result["metadata"]["cluster_k_values"], [])
        self.assertEqual(result["metadata"]["clustering"], {})
        self.assertEqual(result["status"]["state"], "partial")
        skipped = {row["name"]: row for row in result["status"]["outputs"]}["clustering_k2"]
        self.assertEqual(skipped["status"], "skipped")
        self.assertIn("minimum", skipped["reason"])
        self.assertTrue((destination / "concept_summaries.parquet").exists())

    def test_no_merging_at_threshold_one(self):
        destination = self.root / "unmerged" / "summary"
        summarize.precompute_study_summary(str(self.study), str(destination), cluster_k_values=[], min_cell_count=1)
        occurrence = pd.read_parquet(destination / "occurrence_counts.parquet")
        burden = pd.read_parquet(destination / "patient_burden.parquet")
        occurrence_bands = {(i, i) for i in range(1, 11)} | {(11, 15), (16, 20), (21, 30), (31, 50), (51, 100), (101, -1)}
        burden_bands = {(i, i) for i in range(21)} | {(21, 25), (26, 30), (31, 40), (41, 50), (51, 75), (76, 100), (101, 150), (151, 200), (201, 300), (301, 500), (501, -1)}
        self.assertTrue(set(occurrence[["occurrences_from", "occurrences_to"]].itertuples(index=False, name=None)) <= occurrence_bands)
        self.assertTrue(set(burden[["value_from", "value_to"]].itertuples(index=False, name=None)) <= burden_bands)
        self.assertTrue(occurrence.patient_count.between(1, 4).any())
        zeros = burden[burden.value_from == 0]
        self.assertEqual(len(zeros), len(MEASURES))
        self.assertTrue((zeros.patient_count == 1).all())

    def test_pair_timing_keeps_five_patient_floor_when_other_suppression_is_disabled(self):
        source = self.root / "pair_floor_study"
        source.mkdir()
        rows = []
        for patient in range(5):
            for concept in ("A", "B", "rare"):
                if concept == "rare" and patient == 4:
                    continue
                # Four patients contribute many shared days. The fifth has
                # both A/B, but no shared days: day counts are not support.
                days = list(range(20)) if patient < 4 else ([0] if concept == "A" else [30])
                rows.append((f"p{patient}", concept, "Condition", "target", json.dumps(days)))
        patients = pd.DataFrame(rows, columns=["PERSON_ID", "CONCEPT_ID", "HERITAGE", "COHORT_DEFINITION_ID", "TIME_TO_EVENT"])
        features = pd.DataFrame({
            "CONCEPT_ID": ["A", "B", "rare"], "CONCEPT_NAME": ["A", "B", "Rare"],
            "TARGET_SUBJECT_COUNT": [5, 5, 4], "CONTROL_SUBJECT_COUNT": [0, 0, 0],
        })
        patients.to_parquet(source / "data_patients.parquet", index=False)
        features.to_parquet(source / "data_features.parquet", index=False)
        for label, options in (("default", {}), ("zero", {"min_cell_count": 0}),
                               ("one", {"min_cell_count": 1}), ("negative", {"min_cell_count": -5})):
            with self.subTest(suppression=label):
                destination = self.root / label / "pair_floor_summary"
                result = summarize.precompute_study_summary(
                    str(source), str(destination), cluster_k_values=[], **options
                )
                self.assertEqual(result["status"]["state"], "complete")
                pairs = pd.read_parquet(destination / "pairwise_timing.parquet")
                self.assertEqual(list(zip(pairs.concept_id_1, pairs.concept_id_2)), [("A", "B")])
                self.assertEqual(pairs.loc[0, "n_both"], 5)
                self.assertEqual(pairs.loc[0, "n_days_1"], 81)
                self.assertEqual(pairs.loc[0, "n_days_2"], 81)
                for column in ("n_first_same_day", "n_first_within_7_days",
                               "n_first_1_before_2", "n_shared_days"):
                    self.assertTrue(pd.isna(pairs.loc[0, column]), column)
                self.assertTrue(pd.isna(pairs.loc[0, "median_days_first_1_to_first_2"]))
                self.assertTrue(pd.isna(pairs.loc[0, "log_days_correlation"]))
                # The stronger pair rule does not change legacy count handling.
                concepts = pd.read_parquet(destination / "concept_summaries.parquet").set_index("CONCEPT_ID")
                self.assertEqual(concepts.loc["rare", "patient_count"], 4)

    def test_new_table_failure_leaves_other_exports_available(self):
        destination = self.root / "failure" / "summary"
        destination.mkdir(parents=True)
        (destination / "occurrence_counts.parquet").write_bytes(b"stale output")
        with patch.object(summarize, "compute_occurrence_counts", side_effect=RuntimeError("synthetic test failure")):
            with self.assertWarnsRegex(UserWarning, "synthetic test failure"):
                result = summarize.precompute_study_summary(str(self.study), str(destination), cluster_k_values=[], min_cell_count=5)
        self.assertFalse((destination / "occurrence_counts.parquet").exists())
        self.assertNotIn("occurrence_counts.parquet", result["metadata"]["generator_tables"]["files"])
        self.assertEqual(result["status"]["state"], "partial")
        self.assertEqual(result["status"], result["metadata"]["export_status"])
        failure = {row["name"]: row for row in result["status"]["outputs"]}["occurrence_counts"]
        self.assertEqual(failure["status"], "failed")
        for name in ("concept_summaries.parquet", "ordinal_summaries.parquet", "patient_burden.parquet", "pairwise_timing.parquet", "metadata.json"):
            self.assertTrue((destination / name).exists(), name)

    def test_first_timing_does_not_depend_on_repeated_occurrence_threshold(self):
        source = self.root / "first_only_study"
        source.mkdir()
        rows = []
        for i in range(6):
            days = [0.2, 100, 101, 102, 103, 104, 105] if i == 0 else ([1, 1] if i == 1 else [i])
            rows.append((f"p{i}", "a", "Condition", "target", json.dumps(days)))
        rows.extend((f"p{i}", "rare", "Condition", "target", json.dumps([i])) for i in range(2))
        patients = pd.DataFrame(rows, columns=["PERSON_ID", "CONCEPT_ID", "HERITAGE", "COHORT_DEFINITION_ID", "TIME_TO_EVENT"])
        features = pd.DataFrame({"CONCEPT_ID": ["a", "rare"], "CONCEPT_NAME": ["Common", "Rare"], "TARGET_SUBJECT_COUNT": [6, 2], "CONTROL_SUBJECT_COUNT": [0, 0]})
        patients.to_parquet(source / "data_patients.parquet", index=False)
        features.to_parquet(source / "data_features.parquet", index=False)
        destination = self.root / "first_only" / "summary"
        result = summarize.precompute_study_summary(str(source), str(destination), cluster_k_values=[], generator_tables=False, min_cell_count=5)
        self.assertFalse((destination / "ordinal_summaries.parquet").exists())
        first = pd.read_parquet(destination / "first_occurrence_summaries.parquet").set_index("CONCEPT_ID")
        self.assertEqual(set(first.index), {"a", "rare"})
        self.assertEqual(first.loc["a", "patient_count"], 6)
        self.assertEqual(first.loc["a", "time_count"], 6)
        self.assertEqual(first.loc["a", "time_min"], 0.2)
        self.assertEqual(first.loc["a", "time_median"], 2.5)
        self.assertEqual(first.loc["a", "time_q1"], 1.25)
        self.assertEqual(first.loc["a", "time_q3"], 3.75)
        self.assertEqual(first.loc["a", "timing_basis"], "first")
        self.assertTrue(pd.isna(first.loc["rare", "patient_count"]))
        self.assertTrue(pd.isna(first.loc["rare", "time_median"]))
        self.assertEqual(json.loads(first.loc["rare", "time_kde_x"]), [])
        self.assertFalse({"PERSON_ID", "SUBJECT_ID", "COHORT_START_DATE"} & set(first.columns))
        self.assertEqual(result["metadata"]["timing_views"], {"all": "concept_summaries.parquet", "first": "first_occurrence_summaries.parquet"})
        self.assertEqual(result["status"]["state"], "complete")
        summarize.precompute_study_summary(str(source), str(destination), cluster_k_values=[], generator_tables=False, min_cell_count=0)
        zero_threshold = pd.read_parquet(destination / "first_occurrence_summaries.parquet").set_index("CONCEPT_ID")
        self.assertTrue(pd.isna(zero_threshold.loc["rare", "patient_count"]))
        self.assertTrue(pd.isna(zero_threshold.loc["rare", "time_median"]))
        with patch.object(summarize, "compute_first_occurrence_summaries", side_effect=RuntimeError("first timing failed")):
            with self.assertWarnsRegex(UserWarning, "first timing failed"):
                failed = summarize.precompute_study_summary(str(source), str(destination), cluster_k_values=[], generator_tables=False, min_cell_count=5)
        self.assertEqual(failed["status"]["state"], "partial")
        self.assertNotIn("first", failed["metadata"]["timing_views"])
        self.assertFalse((destination / "first_occurrence_summaries.parquet").exists())
        self.assertTrue((destination / "concept_summaries.parquet").exists())

    def test_only_validated_metadata_csv_is_exported(self):
        source = self.root / "csv_study"
        shutil.copytree(self.study, source)
        allowed = source / "csv_study.csv"
        pd.DataFrame({"study": ["csv_study"], "target_patients": [200], "control_patients": [40], "chi2y_count": [15]}).to_csv(allowed, index=False)
        (source / "unrelated.csv").write_text("PERSON_ID,value\np000,123\n")
        destination = self.root / "csv_output" / "summary"
        result = summarize.precompute_study_summary(str(source), str(destination), cluster_k_values=[], generator_tables=False)
        self.assertEqual([path.name for path in destination.glob("*.csv")], ["summary.csv"])
        copied = pd.read_csv(destination / "summary.csv")
        self.assertEqual(list(copied.columns), ["study", "target_patients", "control_patients", "chi2y_count"])
        self.assertEqual(copied.loc[0, "study"], "summary")
        statuses = {row["name"]: row for row in result["status"]["outputs"]}
        self.assertEqual(statuses["csv"]["status"], "written")
        self.assertEqual(statuses["ancillary_csv"]["status"], "skipped")
        self.assertNotIn("unrelated.csv", json.dumps(result["metadata"]))
        invalid = pd.read_csv(allowed).assign(PERSON_ID="p000")
        invalid.to_csv(allowed, index=False)
        with self.assertWarnsRegex(UserWarning, "metadata CSV was not copied"):
            result = summarize.precompute_study_summary(str(source), str(destination), cluster_k_values=[], generator_tables=False)
        self.assertFalse((destination / "summary.csv").exists())
        self.assertEqual(result["status"]["state"], "partial")
        unexpected = destination / "existing.csv"
        unexpected.write_text("untouched")
        with self.assertRaisesRegex(ValueError, "empty output folder"):
            summarize.precompute_study_summary(str(source), str(destination), cluster_k_values=[])
        self.assertEqual(unexpected.read_text(), "untouched")
        with self.assertRaisesRegex(ValueError, "different folder"):
            summarize.precompute_study_summary(str(source), str(source), cluster_k_values=[])

    @unittest.skipUnless(os.environ.get("COHORTCONTRAST_PAIR_REFERENCE"), "optional comparison with supplied pair-timing reference")
    def test_pair_definitions_match_reference(self):
        spec = importlib.util.spec_from_file_location("pair_reference", os.environ["COHORTCONTRAST_PAIR_REFERENCE"])
        reference = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(reference)
        # The reference provides unsuppressed definitions. Pair exports now
        # always apply the user's five-patient floor, including at threshold 1.
        keys = ["concept_id_1", "concept_id_2"]
        expected = reference.compute_pairwise_timing(self.events, min_cell_count=1).set_index(keys)
        actual = summarize.compute_pairwise_timing(self.events, min_cell_count=1)
        protected = pd.read_parquet(self.output / "pairwise_timing.parquet")
        assert_frame_equal(actual, protected)
        self.assertEqual(list(protected.set_index(keys).columns), list(expected.columns))
        expected = expected.loc[expected.n_both >= 5]
        self.assertEqual(set(map(tuple, protected[keys].to_numpy())), set(expected.index))
        expected = expected.reindex(pd.MultiIndex.from_frame(protected[keys])).reset_index()
        for column in protected.columns:
            if column.startswith("n_"):
                self.assertFalse(protected[column].between(1, 4).any())
            # Published fields retain their reference values; additional nulls
            # protect actual patient support and small complementary subsets.
            present = protected[column].notna()
            pd.testing.assert_series_equal(protected.loc[present, column].reset_index(drop=True), expected.loc[present, column].reset_index(drop=True), check_dtype=False)

    @unittest.skipUnless(os.environ.get("COHORTCONTRAST_LEGACY_PYTHON"), "optional comparison with pre-change Python tree")
    def test_existing_statistics_match_legacy(self):
        old_output = self.root / "legacy" / "summary"
        new_output = self.root / "disabled" / "summary"
        legacy = Path(os.environ["COHORTCONTRAST_LEGACY_PYTHON"])
        code = """import sys
sys.path.insert(0, sys.argv[1])
from precompute.summarize import precompute_study_summary
precompute_study_summary(sys.argv[2], sys.argv[3], cluster_k_values=[2], concept_limit=3, min_cell_count=5)
"""
        subprocess.run([sys.executable, "-c", code, str(legacy), str(self.study), str(old_output)], check=True, stdout=subprocess.PIPE, stderr=subprocess.PIPE)
        result = summarize.precompute_study_summary(str(self.study), str(new_output), cluster_k_values=[2], concept_limit=3, min_cell_count=5, generator_tables=False)
        def assert_preserved(file, destination):
            additions = ({"overlap_coefficient", "co_occurrence_permitted", "smaller_concept_count", "patient_count_permitted",
                          "occurrence_1", "occurrence_2"}
                         if re.fullmatch(r"clustering_k[0-9]+_pairwise_overlap\.parquet", file.name)
                         else {"median_count"} if re.fullmatch(r"clustering_k[0-9]+_summary\.parquet", file.name) else None)
            if additions is None:
                self.assertEqual(file.read_bytes(), destination.read_bytes(), file.name)
                return
            previous = pd.read_parquet(file)
            current = pd.read_parquet(destination)
            self.assertEqual(set(current.columns) - set(previous.columns), additions, file.name)
            self.assertEqual([column for column in current.columns if column in previous.columns], list(previous.columns))
            if "overlap_coefficient" in additions:
                # The full retained family now extends the model-only export,
                # including saved ordinal views. Every original base pair and
                # every pre-existing field remain exact, in their old order.
                base = current.loc[current.occurrence_1.isna() & current.occurrence_2.isna()]
                keys = ["group", "concept_id_1", "concept_id_2"]
                self.assertFalse(base.duplicated(keys).any())
                source_keys = pd.MultiIndex.from_frame(previous[keys])
                current = base.set_index(keys).loc[source_keys].reset_index()
                current = current[list(previous.columns)]
            pd.testing.assert_frame_equal(current[list(previous.columns)], previous, check_exact=True)
            if "overlap_coefficient" in additions:
                self.assertEqual(current.attrs["overlap_count_policy"], "actual-permitted-v1")
                self.assertEqual(current.attrs["min_cell_count"], 5)
        self.assertNotIn("generator_tables", result["metadata"])
        self.assertEqual({p.name for p in new_output.iterdir()}, {p.name for p in old_output.iterdir()} | {"first_occurrence_summaries.parquet"})
        for file in old_output.iterdir():
            if file.name == "metadata.json":
                current = json.loads((new_output / file.name).read_text())
                current.pop("timing_views")
                current.pop("export_status")
                self.assertEqual(current.pop("overlap_coverage"),{"concept_limit":500,"occurrences":None})
                for values in current["clustering"].values():
                    coverage=values.pop("overlap_coverage")
                    self.assertEqual((coverage["selection"],coverage["limit"],coverage["requested_occurrences"]),("auto",500,None))
                self.assertEqual(json.loads(file.read_text()), current)
            else:
                assert_preserved(file, new_output / file.name)
        # Every preexisting value is retained; only the declared overlap and
        # frequency columns extend newly generated clustering summary tables.
        enabled_output = self.root / "enabled" / "summary"
        summarize.precompute_study_summary(str(self.study), str(enabled_output), cluster_k_values=[2], concept_limit=3, min_cell_count=5)
        for file in old_output.iterdir():
            if file.name == "metadata.json":
                enabled_metadata = json.loads((enabled_output / file.name).read_text())
                for name in ("generator_tables", "timing_views", "export_status"):
                    enabled_metadata.pop(name)
                self.assertEqual(enabled_metadata.pop("overlap_coverage"),{"concept_limit":500,"occurrences":None})
                for values in enabled_metadata["clustering"].values():
                    coverage=values.pop("overlap_coverage")
                    self.assertEqual((coverage["selection"],coverage["limit"],coverage["requested_occurrences"]),("auto",500,None))
                self.assertEqual(json.loads(file.read_text()), enabled_metadata)
            else:
                assert_preserved(file, enabled_output / file.name)


if __name__ == "__main__":
    unittest.main()
