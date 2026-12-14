"""Focused checks for aggregate timing counts and disclosure protection."""

import sys
import unittest
from pathlib import Path

import numpy as np
import pandas as pd
from pandas.testing import assert_frame_equal

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "inst" / "python"))
from precompute.pair_timing import compute_pairwise_timing


def events(rows):
    return pd.DataFrame(rows, columns=["PERSON_ID", "CONCEPT_ID", "TIME_TO_EVENT"])


class PairTimingTest(unittest.TestCase):
    def test_patient_day_counts_first_timing_and_log_correlation(self):
        rows = []
        for patient in range(25):
            count_a = patient % 4 + 1
            count_b = patient % 3 + 1
            offset = [-10, -3, 0, 2, 10][patient % 5]
            rows.extend((patient, "1.0", day) for day in range(count_a))
            rows.extend((patient, "2", offset + day) for day in range(count_b))
        # Same floored day, so this duplicate does not add another day.
        rows.append((0, "1", 0.9))
        result = compute_pairwise_timing(events(rows), min_cell_count=5)
        row = result.iloc[0]
        self.assertEqual((row.concept_id_1, row.concept_id_2), ("1", "2"))
        self.assertEqual(row.n_both, 25)
        self.assertEqual(row.n_first_same_day, 5)
        self.assertEqual(row.n_first_within_7_days, 15)
        self.assertEqual(row.n_first_1_before_2, 10)
        self.assertEqual(row.median_days_first_1_to_first_2, 0)
        a = np.array([p % 4 + 1 for p in range(25)])
        b = np.array([p % 3 + 1 for p in range(25)])
        self.assertEqual(row.n_days_1, a.sum())
        self.assertEqual(row.n_days_2, b.sum())
        expected_shared = sum(len(set(range(a[p])) & set(range(
            [-10, -3, 0, 2, 10][p % 5], [-10, -3, 0, 2, 10][p % 5] + b[p]
        ))) for p in range(25))
        self.assertEqual(row.n_shared_days, expected_shared)
        expected_correlation = round(np.corrcoef(np.log(a), np.log(b))[0, 1], 2)
        self.assertAlmostEqual(row.log_days_correlation, expected_correlation)
        for column in result.columns[result.columns.str.startswith("n_")]:
            self.assertTrue(pd.api.types.is_integer_dtype(result[column]))
        self.assertNotIn("PERSON_ID", result.columns)
        shuffled = compute_pairwise_timing(events(rows).sample(frac=1, random_state=8), 5)
        assert_frame_equal(result, shuffled)

    def test_negative_days_are_floored_and_shared_days_keep_patient_identity(self):
        # The old packed key aliased patient 0 day 100000 with patient 1 day 0.
        patterns = [
            (0, "A", 100000), (0, "B", 100001),
            (1, "A", 1), (1, "B", 0),
            (2, "A", -0.2), (2, "A", -0.8), (2, "B", -0.1),
        ]
        # Five independent patients support each pattern, including sharing.
        rows = [(patient + 3 * copy, concept, day) for copy in range(5)
                for patient, concept, day in patterns]
        result = compute_pairwise_timing(events(rows), 5).iloc[0]
        self.assertEqual(result.n_both, 15)
        self.assertEqual(result.n_days_1, 15)
        self.assertEqual(result.n_days_2, 15)
        self.assertEqual(result.n_shared_days, 5)
        self.assertEqual(result.n_first_same_day, 5)
        self.assertEqual(result.n_first_within_7_days, 15)

    def test_shared_days_require_distinct_patient_support(self):
        rows = [(0, concept, day) for concept in ["A", "B"] for day in range(20)]
        rows.extend((patient, concept, day) for patient in range(1, 10)
                    for concept, day in [("A", 0), ("B", 30)])
        result = compute_pairwise_timing(events(rows), 5)
        self.assertTrue(pd.isna(result.loc[0, "n_shared_days"]))
        self.assertEqual(result.loc[0, "n_days_1"], 29)
        self.assertEqual(result.loc[0, "n_days_2"], 29)
        self.assertEqual(str(result.n_shared_days.dtype), "Int64")
        for minimum in (-5, 0, 1, 4):
            with self.subTest(min_cell_count=minimum):
                assert_frame_equal(result, compute_pairwise_timing(events(rows), minimum))

    def test_five_actual_patients_are_required_even_with_lower_thresholds(self):
        for patient_count in (4, 5):
            # Many records per patient cannot replace distinct patient support.
            rows = [(p, c, day) for p in range(patient_count)
                    for c in ("A", "B") for day in range(20)]
            for minimum in (-5, 0, 1, 4, 5):
                with self.subTest(patients=patient_count, min_cell_count=minimum):
                    result = compute_pairwise_timing(events(rows), minimum, min_pair_for_summary=0)
                    if patient_count == 4:
                        self.assertTrue(result.empty)
                    else:
                        row = result.iloc[0]
                        self.assertEqual(row.n_both, 5)
                        self.assertEqual(row.n_first_same_day, 5)
                        self.assertEqual(row.n_first_within_7_days, 5)
                        self.assertEqual(row.n_shared_days, 100)
                        self.assertEqual(row.median_days_first_1_to_first_2, 0)

    def test_summary_statistics_honor_the_floor_and_stricter_thresholds(self):
        rows = [(p, c, offset + day) for p in range(5)
                for c, offset, count in (("A", 0, p + 1), ("B", 20, p + 2))
                for day in range(count)]
        expected = round(np.corrcoef(np.log(np.arange(1, 6)),
                                    np.log(np.arange(2, 7)))[0, 1], 2)
        for summary_minimum in (-5, 0, 1, 4, 5):
            with self.subTest(min_pair_for_summary=summary_minimum):
                row = compute_pairwise_timing(events(rows), 0, summary_minimum).iloc[0]
                self.assertEqual(row.median_days_first_1_to_first_2, 20)
                self.assertAlmostEqual(row.log_days_correlation, expected)
        for summary_minimum in (6, 20):
            row = compute_pairwise_timing(events(rows), 0, summary_minimum).iloc[0]
            self.assertTrue(pd.isna(row.median_days_first_1_to_first_2))
            self.assertTrue(pd.isna(row.log_days_correlation))
        self.assertTrue(compute_pairwise_timing(events(rows), 6, 0).empty)

        # Stricter count thresholds also protect subsets within a retained pair.
        rows = [(p, c, d) for p in range(12) for c, d in
                (("A", 0), ("B", 0 if p < 6 else 20))]
        at_six = compute_pairwise_timing(events(rows), 6, 0).iloc[0]
        self.assertEqual(at_six.n_first_same_day, 6)
        self.assertEqual(at_six.n_shared_days, 6)
        at_seven = compute_pairwise_timing(events(rows), 7, 0).iloc[0]
        for column in ("n_first_same_day", "n_first_within_7_days",
                       "n_first_1_before_2", "n_shared_days"):
            self.assertTrue(pd.isna(at_seven[column]), column)
        self.assertEqual(at_seven.n_both, 12)
        self.assertEqual(at_seven.median_days_first_1_to_first_2, 10)

    def test_subset_complements_and_unshared_remainders_are_withheld(self):
        # Six same-day, four nearby, ten later. The nearby-only subset has four.
        rows = [(p, c, d) for p in range(20) for c, d in [
            ("A", 0), ("B", 0 if p < 6 else (2 if p < 10 else 20))
        ]]
        result = compute_pairwise_timing(events(rows), 5).iloc[0]
        self.assertEqual(result.n_first_same_day, 6)
        self.assertTrue(pd.isna(result.n_first_within_7_days))
        self.assertEqual(result.n_first_1_before_2, 14)
        # Six earlier, ten same-day, four later. Total-same-earlier exposes four.
        rows = [(p, c, d) for p in range(20) for c, d in [
            ("A", 0), ("B", 20 if p < 6 else (0 if p < 16 else -20))
        ]]
        result = compute_pairwise_timing(events(rows), 5).iloc[0]
        self.assertTrue(pd.isna(result.n_first_1_before_2))
        # All ten share a day, but one has an extra day on A.
        rows = [(p, c, 0) for p in range(10) for c in ["A", "B"]]
        rows.append((0, "A", 1))
        result = compute_pairwise_timing(events(rows), 5).iloc[0]
        self.assertTrue(pd.isna(result.n_shared_days))
        self.assertEqual(result.n_days_1, 11)
        self.assertEqual(result.n_days_2, 10)

    def test_small_pairs_omitted_zero_retained_and_constant_correlation_missing(self):
        rows = [(p, c, 0 if c == "A" else 20) for p in range(20) for c in ["A", "B"]]
        rows.extend((p, "C", 0) for p in range(4))
        result = compute_pairwise_timing(events(rows), 5)
        self.assertEqual(len(result), 1)
        self.assertEqual(result.loc[0, "n_first_same_day"], 0)
        self.assertEqual(result.loc[0, "n_first_within_7_days"], 0)
        self.assertEqual(result.loc[0, "n_shared_days"], 0)
        self.assertEqual(result.loc[0, "median_days_first_1_to_first_2"], 20)
        self.assertTrue(pd.isna(result.loc[0, "log_days_correlation"]))
        # Constant counts above one can otherwise yield finite or infinite
        # correlations through cancellation in the moment calculations.
        nonunit = [(p, c, day) for p in range(20)
                   for c, count in [("A", 3), ("B", 7)] for day in range(count)]
        for minimum in [1, 5]:
            constant = compute_pairwise_timing(events(nonunit), minimum)
            self.assertTrue(pd.isna(constant.loc[0, "log_days_correlation"]))
        empty = compute_pairwise_timing(events([]), 5)
        self.assertEqual(list(empty.columns), list(result.columns))
        self.assertEqual(str(empty.n_shared_days.dtype), "Int64")
        self.assertEqual(str(empty.concept_id_1.dtype), "string")
        self.assertEqual(str(empty.concept_id_2.dtype), "string")


if __name__ == "__main__":
    unittest.main()
