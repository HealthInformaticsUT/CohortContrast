"""Checks for summary missing values and displayed demographic ranges."""
import sys
from pathlib import Path
import unittest

import numpy as np
import pandas as pd

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "inst" / "python"))
from callbacks.composite_stats_helpers import build_summary_cluster_overlay_data, build_summary_age_stats
from plots.age import create_age_plot
from plots.male_proportion import create_male_prop_plot


class DemographicSummaryTests(unittest.TestCase):
    def setUp(self):
        self.heritage = "condition_occurrence"
        self.key = (self.heritage, 10, 0)
        self.groups = {self.heritage: [{"concept_id": "10", "concept_name": "Example", "ordinal": 0}]}

    def test_age_missing_ci_is_neutral_and_cluster_is_inside_range(self):
        overall = {self.key: {"mean_age": 60, "ci_low": np.nan, "ci_high": np.nan}}
        cluster = {self.key: {"mean_age": 90, "ci_low": 80, "ci_high": 100}}
        figure = create_age_plot(self.groups, overall, 50, cluster, True, True)
        low, high = figure.layout.xaxis.range
        self.assertLessEqual(low, 50)
        self.assertGreaterEqual(high, 100)
        self.assertEqual(figure.data[0].marker.color, "#666666")
        self.assertNotIn("95% CI", figure.data[0].hovertemplate)
        self.assertIsNone(figure.data[0].error_x.array)
        self.assertIn("95% CI", figure.data[1].hovertemplate)
        self.assertEqual(list(figure.data[1].error_x.array), [10])

    def test_zero_male_prevalence_and_missing_ci_are_preserved(self):
        overall = {self.key: {"mean_male_prop": 0, "ci_low": np.nan, "ci_high": np.nan}}
        cluster = {self.key: {"mean_male_prop": 0.95, "ci_low": 0.9, "ci_high": 1}}
        figure, low, high, _ = create_male_prop_plot(self.groups, overall, 0.4, cluster, True, True)
        self.assertEqual(low, 0)
        self.assertEqual(high, 1)
        self.assertEqual(list(figure.data[0].x), [0])
        self.assertEqual(figure.data[0].marker.color, "#666666")
        self.assertNotIn("95% CI", figure.data[0].hovertemplate)
        self.assertIsNone(figure.data[0].error_x.array)
        self.assertIn("95% CI", figure.data[1].hovertemplate)
        self.assertAlmostEqual(figure.data[1].error_x.array[0], 0.05)

    def test_summary_comparator_and_demographic_support_are_not_invented(self):
        cluster = pd.DataFrame([{"CONCEPT_ID": "10", "HERITAGE": self.heritage, "cluster": "C1", "prevalence": 0.25,
                                 "patient_count": 100, "age_mean": 70, "age_std": 5, "male_proportion": 0.2}])
        for comparator in (0, np.nan, 0.1):
            concept = pd.DataFrame([{"CONCEPT_ID": "10", "HERITAGE": self.heritage, "TARGET_SUBJECT_PREVALENCE": 0.5,
                                     "CONTROL_SUBJECT_PREVALENCE": comparator, "PREVALENCE_DIFFERENCE_RATIO": 100,
                                     "age_mean": 70, "age_std": 5, "patient_count": 100}])
            prevalence, age, male = build_summary_cluster_overlay_data(
                clustering_summary_matrix=cluster, selected_cluster="C1", concept_summaries=concept,
                ordinal_summaries=pd.DataFrame())
            entry = prevalence[(self.heritage, "10", 0)]
            self.assertEqual(entry["prevalence"], 0.25)
            if comparator == 0.1:
                self.assertEqual(entry["enrichment"], 2.5)
            elif comparator == 0:
                self.assertEqual(entry["enrichment"], np.inf)
            else:
                self.assertTrue(pd.isna(entry["enrichment"]))
            self.assertTrue(pd.isna(age[self.key]["ci_low"]))
            self.assertTrue(pd.isna(male[self.key]["ci_low"]))
            all_age = build_summary_age_stats([{"CONCEPT_ID": "10"}], concept, pd.DataFrame())
            self.assertTrue(pd.isna(all_age[self.key]["ci_low"]))

    def test_available_male_proportion_survives_missing_age(self):
        concept = pd.DataFrame([{"CONCEPT_ID": "10", "HERITAGE": self.heritage,
                                 "age_mean": np.nan, "male_proportion": 0.0}])
        values = build_summary_age_stats([{"CONCEPT_ID": "10"}], concept, pd.DataFrame())
        self.assertEqual(values[self.key]["male_proportion"], 0.0)
        self.assertTrue(pd.isna(values[self.key]["mean_age"]))
        self.assertTrue(pd.isna(values[self.key]["ci_low"]))


if __name__ == "__main__":
    unittest.main()
