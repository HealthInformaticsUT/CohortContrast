"""First-record timing must agree between raw plots and aggregate summaries."""

import sys
import unittest
from pathlib import Path

import numpy as np
import pandas as pd

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "inst" / "python"))
from data.timing import first_occurrence_events
from plots.composite import create_composite_plot, create_composite_plot_from_summary


class FirstTimingTests(unittest.TestCase):
    def setUp(self):
        self.main = dict(CONCEPT_ID="1", CONCEPT_NAME="Example condition",
                         HERITAGE="condition_occurrence", IS_ORDINAL=False)
        self.ordinal = dict(self.main, CONCEPT_ID="1__1", IS_ORDINAL=True,
                            ORIGINAL_CONCEPT_ID="1", ORDINAL=1,
                            CONCEPT_NAME="Example condition first")
        self.concepts = [self.main, self.ordinal]
        self.patients = pd.DataFrame([
            dict(PERSON_ID=person, CONCEPT_ID="1", HERITAGE="condition_occurrence",
                 COHORT_DEFINITION_ID="target", TIME_TO_EVENT=times)
            for person, times in [("p1", [8, 10]), ("p1", [-2.2, 4]),
                                  ("p2", [6.25]), ("p3", [2, 3])]
        ])

    def test_helper_retains_actual_first_dates_and_distinct_heritages(self):
        frame = pd.DataFrame([
            ("p", "A", "condition", "-0.1", "late"),
            ("p", "A", "condition", -0.7, "first"),
            ("p", "A", "procedure", 0.4, "procedure"),
            ("p", "A", None, 1.25, "missing heritage"),
            ("p", "A", None, 5, "later missing heritage"),
            ("q", "A", "condition", np.inf, "invalid"),
            ("q", "A", "condition", "unknown", "invalid"),
        ], columns=["PERSON_ID", "CONCEPT_ID", "HERITAGE", "TIME_TO_EVENT", "source"])
        frame.index = [1] * len(frame)
        result = first_occurrence_events(frame)
        self.assertEqual(list(result.columns), list(frame.columns))
        self.assertEqual(result.TIME_TO_EVENT.tolist(), [-0.7, 0.4, 1.25])
        self.assertEqual(result.source.tolist(), ["first", "procedure", "missing heritage"])
        no_heritage = first_occurrence_events(frame.drop(columns="HERITAGE"))
        self.assertEqual(no_heritage.TIME_TO_EVENT.tolist(), [-0.7])
        self.assertTrue(first_occurrence_events(frame.iloc[0:0]).empty)

    def test_raw_first_mode_merges_patient_rows_and_excludes_ordinals(self):
        figure, labels, groups = create_composite_plot(
            self.concepts, self.patients, self.concepts, timing="first"
        )
        items = groups["condition_occurrence"]
        self.assertEqual(len(items), 1)
        self.assertEqual(labels, ["Example condition"])
        self.assertCountEqual(items[0]["time_values"], [-2.2, 6.25, 2])
        self.assertEqual(items[0]["median_time"], 2)
        self.assertEqual(set(items[0]["patient_time_map"]), {"p1", "p2", "p3"})
        self.assertEqual(figure.layout.meta["timing"], "first")
        # Every patient contributes their first record, regardless of how many
        # have second or third occurrences or the ordinal retention threshold.
        self.assertEqual(len(items[0]["time_values"]), 3)
        overlay, _, _ = create_composite_plot(
            self.concepts, self.patients, self.concepts,
            cluster_patient_ids={"p1"}, show_all_background=True, timing="first"
        )
        cluster_trace = next(trace for trace in overlay.data
                             if trace.type == "violin" and "Cluster" in trace.name)
        self.assertEqual(list(cluster_trace.x), [-2.2])
        self.assertLessEqual(overlay.layout.xaxis.range[0], -2.2)
        self.assertGreaterEqual(overlay.layout.xaxis.range[1], 4.125)

    def test_summary_first_view_matches_raw_quantiles_and_requires_its_own_table(self):
        values = [-2.2, 6.25, 2]
        summary = pd.DataFrame([dict(
            CONCEPT_ID="1", HERITAGE="condition_occurrence", timing_basis="first",
            time_median=np.median(values), time_q1=np.quantile(values, .25),
            time_q3=np.quantile(values, .75), time_min=min(values), time_max=max(values),
            time_count=3, patient_count=3, time_kde_x=[], time_kde_y=[]
        )])
        raw, _, _ = create_composite_plot(self.concepts, self.patients,
                                         self.concepts, timing="first")
        aggregate, labels, groups = create_composite_plot_from_summary(
            self.concepts, summary, self.concepts, timing="first",
            selected_cluster="C1", clustering_summary_matrix=pd.DataFrame({"invalid": [1]})
        )
        self.assertEqual(labels, ["Example condition"])
        self.assertEqual(groups["condition_occurrence"][0]["median"], 2)
        for figure in [raw, aggregate]:
            self.assertTrue(any(trace.type == "scatter" and len(trace.x) == 2
                                and np.allclose(trace.x, [-0.1, 4.125])
                                for trace in figure.data))
            self.assertTrue(any(trace.type == "scatter" and tuple(trace.x) == (2.,)
                                for trace in figure.data))
        with self.assertRaisesRegex(ValueError, "first_occurrence_summaries"):
            create_composite_plot_from_summary(
                self.concepts, summary.drop(columns="timing_basis"), self.concepts, timing="first"
            )
        withheld = summary.assign(time_median=pd.NA, time_q1=pd.NA, time_q3=pd.NA)
        _, labels, groups = create_composite_plot_from_summary(
            self.concepts, withheld, self.concepts, timing="first"
        )
        self.assertEqual(labels, [])
        self.assertEqual(groups, {})

    def test_default_all_occurrence_view_is_unchanged_and_rejects_unknown_modes(self):
        implicit, labels, groups = create_composite_plot(self.concepts, self.patients, self.concepts)
        explicit, explicit_labels, _ = create_composite_plot(
            self.concepts, self.patients, self.concepts, timing="all"
        )
        self.assertEqual(implicit.to_json(), explicit.to_json())
        self.assertEqual(labels, explicit_labels)
        main = next(item for item in groups["condition_occurrence"] if not item["is_ordinal"])
        self.assertEqual(main["median_time"], 4)
        self.assertEqual(len(main["time_values"]), 7)
        self.assertEqual(len(labels), 2)
        with self.assertRaisesRegex(ValueError, "timing must"):
            create_composite_plot(self.concepts, self.patients, self.concepts, timing="latest")


if __name__ == "__main__":
    unittest.main()
