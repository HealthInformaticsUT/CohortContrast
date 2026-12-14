"""Run with python -m unittest discover -s tests/python -p test_generator_tables.py."""

import sys
import unittest
from pathlib import Path

import numpy as np
import pandas as pd
from pandas.testing import assert_frame_equal

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "inst" / "python"))
from precompute.generator_tables import (
    BURDEN_MEASURES,
    compute_occurrence_counts,
    compute_patient_burden,
    compute_patient_burden_values,
)


def event_frame(rows):
    return pd.DataFrame(rows, columns=["PERSON_ID", "CONCEPT_ID", "HERITAGE", "TIME_TO_EVENT"])


class GeneratorTablesTest(unittest.TestCase):
    def assert_bands_safe(self, table, keys, lower, upper, minimum):
        self.assertTrue((table.patient_count >= minimum).all())
        for _, group in table.groupby(keys):
            lows = group[lower].to_numpy()
            highs = group[upper].to_numpy()
            self.assertTrue((np.diff(lows) > 0).all())
            self.assertTrue((highs[:-1] < lows[1:]).all())
            self.assertTrue((highs[:-1] >= lows[:-1]).all())
        self.assertTrue(pd.api.types.is_integer_dtype(table.patient_count))
        self.assertNotIn("PERSON_ID", table.columns)
        self.assertNotIn("DAY", table.columns)

    def test_occurrence_merge_preserves_patient_and_occurrence_totals(self):
        rows = []
        frequencies = [1, 1, 2, 2, 2, 3, 3, 3, 3, 3, 16]
        for i, count in enumerate(frequencies):
            rows.extend((str(i), "A", "Condition", day) for day in range(count))
        # Repeated records on the same rounded day do not count twice.
        rows.extend([("0", "A", "Condition", 0.1), ("0", "A", "Condition", 0.4)])
        # A separate heritage group and a separate concept each have too little support.
        rows.extend((str(i), "A", "Procedure", 0) for i in range(4))
        rows.extend((str(i), "B", "Condition", 0) for i in range(4))
        result = compute_occurrence_counts(event_frame(rows), min_cell_count=5)
        self.assertEqual(result.CONCEPT_ID.tolist(), ["A", "A"])
        self.assertEqual(result.HERITAGE.tolist(), ["Condition", "Condition"])
        self.assertEqual(result.occurrences_from.tolist(), [1, 3])
        self.assertEqual(result.occurrences_to.tolist(), [2, 20])
        self.assertEqual(result.patient_count.tolist(), [5, 6])
        self.assertEqual(result.occurrence_sum.tolist(), [8, 31])
        self.assertEqual(int(result.patient_count.sum()), len(frequencies))
        self.assertEqual(int(result.occurrence_sum.sum()), sum(frequencies))
        self.assert_bands_safe(result, ["CONCEPT_ID", "HERITAGE"],
                               "occurrences_from", "occurrences_to", 5)

    def test_lowest_sparse_band_merges_up_and_threshold_one_keeps_starting_bands(self):
        rows = [(str(i), "A", None, day) for i, count in enumerate([1, 1, 2, 2, 2, 2, 2])
                for day in range(count)]
        merged = compute_occurrence_counts(event_frame(rows), min_cell_count=5)
        self.assertNotIn("HERITAGE", merged.columns)
        self.assertEqual(merged[["occurrences_from", "occurrences_to", "patient_count"]].values.tolist(),
                         [[1, 2, 7]])
        rows = [(str(i), "A", None, day) for i, count in enumerate([1, 2, 11, 16, 101])
                for day in range(count)]
        unmerged = compute_occurrence_counts(event_frame(rows), min_cell_count=1)
        self.assertEqual(unmerged.occurrences_from.tolist(), [1, 2, 11, 16, 101])
        self.assertEqual(unmerged.occurrences_to.tolist(), [1, 2, 15, 20, -1])
        self.assertEqual(unmerged.patient_count.tolist(), [1] * 5)
        self.assertEqual(unmerged.occurrence_sum.tolist(), [1, 2, 11, 16, 101])

    def burden_input(self):
        return event_frame([
            ("p1", "A", "Condition", -1), ("p1", "B", "Condition", -1),
            ("p1", "A", "Condition", 0), ("p1", "B", "Condition", 7),
            ("p1", "A", "Condition", 0.1), ("p1", "A", "Procedure", 0),
            ("p2", "A", "Condition", -0.4), ("p2", "A", "Condition", -0.6),
            ("p3", "A", "Condition", None),
            ("outside", "A", "Condition", 1),
        ])

    def test_burden_uses_distinct_days_negative_weeks_and_zero_record_patients(self):
        values = compute_patient_burden_values(self.burden_input(), [f"p{i}" for i in range(1, 8)])
        indexed = values.set_index("PERSON_ID")
        self.assertEqual(indexed.loc["p1"].tolist(), [2, 3, 4, 3, 2, 2])
        self.assertEqual(indexed.loc["p2"].tolist(), [1, 2, 2, 2, 1, 1])
        self.assertEqual(indexed.loc["p3"].tolist(), [0] * 6)
        self.assertEqual(len(values), 7)
        overall = compute_patient_burden(values, min_cell_count=5)
        for measure in BURDEN_MEASURES:
            table = overall[overall.measure == measure]
            self.assertEqual(int(table.patient_count.sum()), len(values))
            self.assertEqual(int(table.value_sum.sum()), int(values[measure].sum()))
        self.assert_bands_safe(overall, ["measure", "group"], "value_from", "value_to", 5)
        self.assertTrue(overall.group.eq("overall").all())
        unmerged = compute_patient_burden(values, min_cell_count=1)
        concepts = unmerged[unmerged.measure == "n_concepts"]
        self.assertEqual(concepts.value_from.tolist(), [0, 1, 2])
        self.assertEqual(concepts.value_to.tolist(), [0, 1, 2])
        self.assertEqual(concepts.patient_count.tolist(), [5, 1, 1])

    def test_cluster_burden_uses_all_concepts_and_omits_unsupported_groups(self):
        values = compute_patient_burden_values(self.burden_input(), [f"p{i}" for i in range(1, 8)])
        assignments = pd.DataFrame({"PERSON_ID": values.PERSON_ID,
                                    "cluster": ["C1"] * 3 + ["C2"] * 3 + ["C3"]})
        clustered = compute_patient_burden(values, assignments, min_cell_count=3)
        self.assertEqual(set(clustered.group), {"C1", "C2"})
        for cluster in ["C1", "C2"]:
            ids = assignments.loc[assignments.cluster == cluster, "PERSON_ID"]
            expected = values[values.PERSON_ID.isin(ids)]
            for measure in BURDEN_MEASURES:
                table = clustered[(clustered.group == cluster) & (clustered.measure == measure)]
                self.assertEqual(int(table.patient_count.sum()), 3)
                self.assertEqual(int(table.value_sum.sum()), int(expected[measure].sum()))
        self.assert_bands_safe(clustered, ["measure", "group"], "value_from", "value_to", 3)
        conflict = pd.concat([assignments, pd.DataFrame({"PERSON_ID": ["p1"], "cluster": ["C2"]})])
        with self.assertRaisesRegex(ValueError, "only one cluster"):
            compute_patient_burden(values, conflict)

    def test_empty_results_keep_string_ids_and_integer_counts(self):
        empty = event_frame([])
        occurrences = compute_occurrence_counts(empty)
        self.assertEqual(occurrences.columns.tolist(), ["CONCEPT_ID", "occurrences_from", "occurrences_to",
                                                       "patient_count", "occurrence_sum"])
        self.assertEqual(str(occurrences.CONCEPT_ID.dtype), "string")
        self.assertTrue(pd.api.types.is_integer_dtype(occurrences.occurrence_sum))
        values = compute_patient_burden_values(empty, [])
        self.assertEqual(len(compute_patient_burden(values)), 0)

    def test_tables_do_not_depend_on_input_order(self):
        events = self.burden_input()
        ids = [f"p{i}" for i in range(1, 8)]
        shuffled = events.sample(frac=1, random_state=17)
        assert_frame_equal(compute_occurrence_counts(events, 1), compute_occurrence_counts(shuffled, 1))
        original_values = compute_patient_burden_values(events, ids)
        shuffled_values = compute_patient_burden_values(shuffled, ids[::-1])
        assert_frame_equal(original_values, shuffled_values)
        assert_frame_equal(compute_patient_burden(original_values, min_cell_count=1),
                           compute_patient_burden(shuffled_values, min_cell_count=1))


if __name__ == "__main__":
    unittest.main()
