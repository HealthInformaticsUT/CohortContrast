"""Clustering key batching preserves scalar, scope and copy semantics."""
import importlib.util
import json
import os
from pathlib import Path
import sys
import unittest
import warnings
from unittest.mock import patch

import numpy as np
import pandas as pd

PYTHON_ROOT = Path(os.environ.get("COHORTCONTRAST_PYTHON", Path(__file__).resolve().parents[2] / "inst/python"))
sys.path.insert(0, str(PYTHON_ROOT))
if os.environ.get("COHORTCONTRAST_CLUSTERING_KEYS_MODULE"):
    spec = importlib.util.spec_from_file_location("key_prototype", os.environ["COHORTCONTRAST_CLUSTERING_KEYS_MODULE"])
    clustering = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(clustering)
else:
    import clustering.clustering as clustering
from data.occurrences import concept_row_key


def clinical_key(row):
    return concept_row_key({**row, "OCCURRENCE": None})[:3]


def original_keys(table, key=clinical_key):
    return [key(row) for row in table.to_dict("records")]


def outcome(code):
    with warnings.catch_warnings(record=True) as seen:
        warnings.simplefilter("always")
        try:
            value = code()
            result = ("value", value)
        except Exception as exc:
            result = ("error", type(exc), str(exc))
    return result, [(type(item.message), str(item.message)) for item in seen]


class ClusteringKeyTests(unittest.TestCase):
    def test_plain_scoped_keys_only_normalize_distinct_triples(self):
        source = pd.DataFrame(dict(CONCEPT_ID=[1, 1, 1, 1, 2, 1],
            ABSTRACTION_LEVEL=[-1, -1, 1, -1, -1, -1],
            HERITAGE=["visit_occurrence", "visit_detail", "visit_occurrence", "visit_occurrence", "visit_occurrence", "visit_occurrence"],
            OCCURRENCE=[1, 2, 3, 10, 2, 2], TIME_TO_EVENT=[[1, 2]] * 6), index=[3, 1, 3, 0, 7, 0])
        before = source.copy(deep=True)
        with patch.object(source, "to_dict", side_effect=AssertionError("Whole rows were materialized")):
            calls = []
            actual = clustering._patient_clinical_keys(source, lambda row: calls.append(row) or clinical_key(row))
        self.assertEqual(actual, original_keys(source))
        self.assertEqual(len(calls), 4)
        self.assertTrue(all(set(row) == {"CONCEPT_ID", "ABSTRACTION_LEVEL", "HERITAGE"} for row in calls))
        pd.testing.assert_frame_equal(source, before, check_exact=True)
        self.assertEqual(actual[0], actual[3])
        self.assertNotEqual(actual[0], actual[1])
        self.assertNotEqual(actual[0], actual[2])

    def test_float_boxing_large_ids_unicode_and_boolean_values_match(self):
        for values in ([9007199254740992, 9007199254740993], [True, False],
                       np.array([1.234567, 2.5], dtype=np.float32),
                       [float("inf"), -float("inf")], ["1.0", "1", "Ångström", "a,b\"c\\d"]):
            with self.subTest(values=repr(values)):
                source = pd.DataFrame(dict(CONCEPT_ID=values, ABSTRACTION_LEVEL=-1, HERITAGE="measurement"))
                self.assertEqual(clustering._patient_clinical_keys(source, clinical_key), original_keys(source))

    def test_mixed_null_signed_zero_extension_and_custom_values_keep_reference(self):
        class Custom:
            def __str__(self):
                return "custom.0"
        cases = [[True, 1, "1"], [None, "None", "nan"], [np.nan, 1.0], [-0.0, 0.0],
                 pd.array([1, None], dtype="Int64"), [Custom(), Custom()],
                 [pd.Timestamp("2020-01-01"), pd.NaT], [[1, 2], [3, 4]]]
        for values in cases:
            source = pd.DataFrame(dict(CONCEPT_ID=values, ABSTRACTION_LEVEL=-1, HERITAGE="visit_detail"))
            with self.subTest(values=repr(values)):
                self.assertEqual(outcome(lambda: clustering._patient_clinical_keys(source, clinical_key)),
                                 outcome(lambda: original_keys(source)))

    def test_duplicate_physical_columns_and_legacy_aliases_preserve_warnings(self):
        source = pd.DataFrame([[1, 2, -1, "a"], [2, 3, 1, "b"]],
                              columns=["CONCEPT_ID", "CONCEPT_ID", "ABSTRACTION_LEVEL", "HERITAGE"])
        for table in (source, pd.DataFrame(dict(concept_id=[1, 2], heritage=["a", "b"])),
                      pd.DataFrame(dict(CONCEPT_ID=[None], concept_id=[8])), pd.DataFrame()):
            self.assertEqual(outcome(lambda: clustering._patient_clinical_keys(table, clinical_key)),
                             outcome(lambda: original_keys(table)))

    def test_full_named_analysis_input_matrix_result_and_membership_are_identical(self):
        ids = [9007199254740992, 9007199254740993, "alpha", "beta", "empty"]
        initial = pd.DataFrame(dict(SUBJECT_ID=ids, COHORT_DEFINITION_ID="target"))
        patients = pd.DataFrame([dict(PERSON_ID=ids[i], COHORT_DEFINITION_ID="target", CONCEPT_ID=cid,
            ABSTRACTION_LEVEL=level, HERITAGE=heritage, TIME_TO_EVENT=times, PREVALENCE=len(times))
            for i, cid, level, heritage, times in ((0, 1, -1, "visit_occurrence", [-82, -78]),
                (1, 1, -1, "visit_detail", [-80, -76]), (2, 1, 1, "visit_occurrence", [-79, -75]),
                (3, 2, -1, "measurement", [-77, -72]), (0, 1, -1, "visit_occurrence", [-82, -78]))])
        features = [dict(CONCEPT_ID=cid, CONCEPT_NAME=f"{cid}/{level}/{heritage}", ABSTRACTION_LEVEL=level,
            HERITAGE=heritage, IS_ORDINAL=False) for cid, level, heritage in
            [(1, -1, "visit_occurrence"), (1, -1, "visit_detail"), (1, 1, "visit_occurrence"), (2, -1, "measurement")]]
        before = patients.copy(deep=True)
        matrices = []
        def fit(matrix, **kwargs):
            matrices.append(matrix.copy())
            return dict(cluster_labels=np.arange(len(matrix)) % 2, best_silhouette_score=.5,
                        optimal_cluster_count=2, sampled=False, algorithm="mock")
        actual_helper = clustering._patient_clinical_keys
        for mode in ("all", "first", "2", "10"):
            results = []
            for helper in (original_keys, actual_helper):
                clustering.clear_clustering_cache()
                with patch.object(clustering, "_patient_clinical_keys", side_effect=helper), \
                     patch.object(clustering, "cluster_patient_features", side_effect=fit):
                    results.append(clustering.perform_patient_clustering(patients, initial, features,
                        k_value=2, occurrence_mode=mode, named_comparison=True, comparison_scope="self", time_origin_days=90))
            self.assertEqual(results[0].keys(), results[1].keys())
            for key, expected in results[0].items():
                if isinstance(expected, pd.DataFrame):
                    pd.testing.assert_frame_equal(expected, results[1][key], check_exact=True)
                else:
                    self.assertEqual(expected, results[1][key])
            pd.testing.assert_frame_equal(patients, before, check_exact=True)
        for first, second in zip(matrices[::2], matrices[1::2]):
            pd.testing.assert_frame_equal(first, second, check_exact=True)
        clustering.clear_clustering_cache()


if __name__ == "__main__":
    unittest.main()
