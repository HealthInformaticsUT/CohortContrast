"""Cluster detail uses the exact displayed family/occurrence and recorded support."""

import copy
import os
from pathlib import Path
import sys
import unittest
from unittest.mock import patch

import numpy as np
import pandas as pd
from plotly.subplots import make_subplots

sys.path.insert(0, os.environ.get("COHORTCONTRAST_PYTHON", str(Path(__file__).resolve().parents[2] / "inst/python")))
from callbacks.composite_cluster_columns import add_cluster_columns_to_figure
from clustering import clustering
from data.occurrences import project_occurrences
from plots.composite import (create_composite_plot, create_composite_plot_from_summary,
                             _mapping_lookup, _mapping_is_merge)
from precompute import summarize


def concept(cid="10", occurrence=None, heritage="condition_occurrence", level=-1, prevalence=.2):
    return dict(CONCEPT_ID=cid, CONCEPT_NAME="Mapped condition", HERITAGE=heritage,
                ABSTRACTION_LEVEL=level, OCCURRENCE=occurrence, ORDINAL=occurrence,
                ORIGINAL_CONCEPT_ID=cid, IS_ORDINAL=occurrence is not None,
                TARGET_SUBJECT_PREVALENCE=prevalence, _show=True)


def cells(concepts, summary, patients=None, assignments=None, width=None):
    groups = {}
    for row in concepts:
        groups.setdefault(row["HERITAGE"], []).append(dict(row, concept_id=row["CONCEPT_ID"],
            concept_name=row["CONCEPT_NAME"], heritage=row["HERITAGE"]))
    figure = make_subplots(rows=len(groups), cols=3)
    if width is not None:
        figure.update_layout(width=width, margin=dict(l=0, r=0))
    add_cluster_columns_to_figure(figure,
        clustering_results=dict(summary_matrix=summary, patient_assignments=assignments or []),
        heritage_groups_order=groups, heritages_with_data=list(groups), base_cols=2, optimal_k=1,
        dashboard_data=concepts, data_patients=pd.DataFrame() if patients is None else patients)
    return figure, [trace for trace in figure.data if trace.type == "scatter"]


class ClusterCellDetailTests(unittest.TestCase):
    def test_percentage_points_frequency_timing_and_narrow_wide_cells(self):
        row = concept()
        summary = [dict(row, cluster="C1", prevalence=.3, median_count=2.5, time_median=-17)]
        narrow, traces = cells([row], summary, width=350)
        hover = traces[0].hovertext[0]
        self.assertIn("Cluster prevalence: 30.00%", hover)
        self.assertIn("Overall target prevalence: 20.00%", hover)
        self.assertIn("Difference: +10 percentage points", hover)
        self.assertIn("Median occurrence count: 2.5", hover)
        self.assertIn("Median timing: -17 days", hover)
        self.assertEqual(list(traces[0].text), ["30%"])
        self.assertAlmostEqual(narrow.data[0].z[0][0], .1)
        self.assertEqual(narrow.data[0].colorscale,
                         ((0, "#377AA8"), (.5, "#F7F7F4"), (1, "#D47B32")))
        _, wide = cells([row], summary, width=1600)
        self.assertIn("2.5×", wide[0].text[0])
        self.assertIn("-17 d", wide[0].text[0])

    def test_numbered_rows_never_borrow_main_detail_or_withheld_aliases(self):
        rows = [concept(), concept(occurrence=2), concept(occurrence=3),
                concept(heritage="procedure_occurrence"), concept(level=1)]
        summary = [dict(rows[0], cluster="C1", prevalence=.8, median_count=7, time_median=99),
                   dict(rows[1], cluster="C1", prevalence=.3, median_count=1, time_median=-5),
                   dict(rows[2], cluster="C1", prevalence=np.nan, median_count=np.nan,
                        median_occurrence_count=88, time_median=np.nan, median_days=999),
                   dict(rows[3], cluster="C1", prevalence=0, count_category="3+", median_days=0),
                   dict(rows[4], cluster="C1", prevalence=.1, median_count=2, time_median=50)]
        _, traces = cells(rows, list(reversed(summary)))
        main, second, withheld, level = traces[0].hovertext
        self.assertIn("Median occurrence count: 7", main)
        self.assertIn("Median timing: 99 days", main)
        self.assertIn("Median occurrence count: 1", second)
        self.assertIn("Median timing: -5 days", second)
        self.assertIn("Median occurrence count: NA", withheld)
        self.assertIn("Median timing: NA", withheld)
        self.assertIn("Difference: NA", withheld)
        self.assertNotIn("999", withheld)
        self.assertIn("Median occurrence count: 2", level)
        legacy = traces[1].hovertext[0]
        self.assertIn("Cluster prevalence: 0.00%", legacy)
        self.assertIn("Difference: -20 percentage points", legacy)
        self.assertIn("Median occurrence count: NA", legacy)
        self.assertIn("Median timing: 0 days", legacy)

    def test_patient_detail_projects_unique_occurrences_and_current_time_origin(self):
        rows = [concept(prevalence=2/3), concept(occurrence=2, prevalence=2/3)]
        patients = pd.DataFrame([
            dict(PERSON_ID=person, CONCEPT_ID="10", COHORT_DEFINITION_ID="target",
                 ABSTRACTION_LEVEL=-1, HERITAGE=heritage, PREVALENCE=len(times), TIME_TO_EVENT=times)
            for person, heritage, times in [
                ("9007199254740992", "condition_occurrence", [-10, -10, 0, 10]),
                ("9007199254740992", "condition_occurrence", [20]),
                ("9007199254740993", "condition_occurrence", [-20, -1]),
                ("without-concept", "procedure_occurrence", [999]),
            ]])
        assignments = [dict(patient_id=person, cluster="C1")
                       for person in ("9007199254740992", "9007199254740993", "without-concept")]
        before = copy.deepcopy(patients)
        _, traces = cells(rows, [], patients, assignments)
        self.assertIn("Median occurrence count: 3", traces[0].hovertext[0])
        self.assertIn("Median timing: -1 days", traces[0].hovertext[0])
        self.assertIn("Median occurrence count: 1", traces[0].hovertext[1])
        self.assertIn("Median timing: -0.5 days", traces[0].hovertext[1])
        shifted = patients.copy(deep=True)
        shifted.TIME_TO_EVENT = shifted.TIME_TO_EVENT.map(lambda times: [time-90 for time in times])
        _, shifted_traces = cells(rows, [], shifted, assignments)
        self.assertIn("Median occurrence count: 3", shifted_traces[0].hovertext[0])
        self.assertIn("Median timing: -91 days", shifted_traces[0].hovertext[0])
        self.assertIn("Median timing: -90.5 days", shifted_traces[0].hovertext[1])
        pd.testing.assert_frame_equal(patients, before)

    def test_summary_suppression_remains_authoritative_with_patient_tables_present(self):
        row = concept(occurrence=2)
        patients = pd.DataFrame([dict(row, PERSON_ID="one", COHORT_DEFINITION_ID="target",
                                     PREVALENCE=1, TIME_TO_EVENT=[20])])
        _, traces = cells([row], [dict(row, cluster="C1", prevalence=.3,
            median_count=np.nan, time_median=np.nan)], patients, [dict(patient_id="one", cluster="C1")])
        self.assertIn("Median occurrence count: NA", traces[0].hovertext[0])
        self.assertIn("Median timing: NA", traces[0].hovertext[0])
        self.assertIn("Difference: +10 percentage points", traces[0].hovertext[0])


class MergedRowLabelTests(unittest.TestCase):
    def history(self):
        return pd.DataFrame([
            dict(CONCEPT_ID="9007199254740992", CONCEPT_NAME="Same source label", NEW_CONCEPT_ID="10",
                 ABSTRACTION_LEVEL=-1, HERITAGE="condition_occurrence"),
            dict(CONCEPT_ID="9007199254740993", CONCEPT_NAME="Same source label", NEW_CONCEPT_ID="10",
                 ABSTRACTION_LEVEL=-1, HERITAGE="condition_occurrence"),
            dict(CONCEPT_ID="one", CONCEPT_NAME="Old name", NEW_CONCEPT_ID="10",
                 ABSTRACTION_LEVEL=-1, HERITAGE="procedure_occurrence"),
            dict(CONCEPT_ID="one", CONCEPT_NAME="New spelling", NEW_CONCEPT_ID="10",
                 ABSTRACTION_LEVEL=-1, HERITAGE="procedure_occurrence"),
            dict(CONCEPT_ID="another-level", CONCEPT_NAME="Abstract name", NEW_CONCEPT_ID="10",
                 ABSTRACTION_LEVEL=1, HERITAGE="condition_occurrence"),
        ])

    def test_marker_requires_distinct_source_ids_in_the_same_scope(self):
        lookup = _mapping_lookup(self.history())
        self.assertTrue(_mapping_is_merge(lookup, "10", "condition_occurrence", -1))
        self.assertFalse(_mapping_is_merge(lookup, "10", "procedure_occurrence", -1))
        self.assertFalse(_mapping_is_merge(lookup, "10", "condition_occurrence", 1))
        no_ids = pd.DataFrame([dict(NEW_CONCEPT_ID=10, CONCEPT_NAME=name) for name in ("A", "B")])
        self.assertFalse(_mapping_is_merge(_mapping_lookup(no_ids), "10", "condition_occurrence"))

    def test_patient_and_summary_labels_share_marker_and_existing_mapping_hover(self):
        rows = [concept(), concept(occurrence=2), concept(heritage="procedure_occurrence"), concept(level=1)]
        patients = pd.DataFrame([dict(row, PERSON_ID="p1", COHORT_DEFINITION_ID="target",
            TIME_TO_EVENT=[-3, 5], PREVALENCE=2) for row in rows if not row["IS_ORDINAL"]])
        summaries = [dict(row, time_median=5, time_q1=1, time_q3=9, time_min=-3, time_max=11,
            time_kde_x="[]", time_kde_y="[]", patient_count=10) for row in rows]
        for figure, labels, groups in [
            create_composite_plot(rows, patients, rows, mapping_data=self.history()),
            create_composite_plot_from_summary(rows, pd.DataFrame(summaries), pd.DataFrame(), rows,
                                               mapping_data=self.history()),
        ]:
            condition = groups["condition_occurrence"]
            self.assertTrue(condition[0]["concept_name"].endswith("[merged]"))
            self.assertTrue(condition[1]["concept_name"].endswith("[merged]"))
            self.assertNotIn("[merged]", condition[2]["concept_name"])
            self.assertNotIn("[merged]", groups["procedure_occurrence"][0]["concept_name"])
            hover = " ".join(str(trace.hovertemplate or "") for trace in figure.data)
            self.assertIn("Mapped from:", hover)
            self.assertIn("Same source label", hover)
            self.assertIn("9007199254740992", hover)
            self.assertIn("9007199254740993", hover)
            self.assertIn("multiple mapped source concepts", hover)


class ClusterFrequencyProducerTests(unittest.TestCase):
    def frames(self, offset=0, mode="all"):
        people = [f"p{i}" for i in range(40)]
        rows = []
        for index, person in enumerate(people):
            for cid, heritage, level, times in [
                ("10", "condition_occurrence", -1, [-3,4,11,101]),
                ("10", "procedure_occurrence", -1, [100]),
                ("10", "condition_occurrence", 1, [50,60]),
            ] + ([("20", "condition_occurrence", -1, [1,9])]
                 if index < 4 or 20 <= index < 25 else []):
                rows.append(dict(PERSON_ID=person, COHORT_DEFINITION_ID="target", CONCEPT_ID=cid,
                    CONCEPT_NAME=f"Concept {cid}", HERITAGE=heritage, ABSTRACTION_LEVEL=level,
                    TIME_TO_EVENT=[time-offset for time in times], PREVALENCE=len(times)))
        patients = project_occurrences(pd.DataFrame(rows), mode)
        initial = pd.DataFrame(dict(SUBJECT_ID=people, COHORT_DEFINITION_ID="target",
            COHORT_START_DATE=pd.Timestamp("2020-01-01"), COHORT_END_DATE=pd.Timestamp("2021-01-01")))
        persons = pd.DataFrame(dict(PERSON_ID=people, YEAR_OF_BIRTH=1970, GENDER_CONCEPT_ID=8507))
        features = pd.DataFrame([dict(CONCEPT_ID=cid, CONCEPT_NAME=f"Concept {cid}", HERITAGE=heritage,
            ABSTRACTION_LEVEL=level, TARGET_SUBJECT_COUNT=count, CONTROL_SUBJECT_COUNT=0,
            TARGET_SUBJECT_PREVALENCE=count/40, CONTROL_SUBJECT_PREVALENCE=0,
            PREVALENCE_DIFFERENCE_RATIO=100) for cid,heritage,level,count in [
                ("10","condition_occurrence",-1,40), ("10","procedure_occurrence",-1,40),
                ("10","condition_occurrence",1,40), ("20","condition_occurrence",-1,9)]])
        if offset:
            patients.attrs["time_origin_days"] = offset
            features.attrs["time_origin_days"] = offset
        return patients, initial, persons, features

    @staticmethod
    def fixed_clusters(frame, **options):
        labels = [0 if int(str(person).removeprefix("p")) < 20 else 1 for person in frame.index]
        return dict(cluster_labels=np.asarray(labels), best_silhouette_score=.5, optimal_cluster_count=2)

    def result(self, offset=0, mode="all", minimum=5):
        patients, initial, people, features = self.frames(offset, mode)
        prepared = summarize.preprocess_data(patients, features, people, initial, preserve_target_population=True)
        prepared.occurrence_mode = mode
        with patch.object(summarize, "cluster_patient_features", self.fixed_clusters):
            return summarize.compute_clustering_for_k(prepared, features, initial, people,
                k=2, concept_limit=4, min_cell_count=minimum, generator_tables=False)["summary_matrix"]

    @staticmethod
    def row(table, cid="10", occurrence=None, heritage="condition_occurrence", level=-1, cluster="C1"):
        selected = table.loc[table.CONCEPT_ID.eq(cid) & table.HERITAGE.eq(heritage)
            & table.ABSTRACTION_LEVEL.eq(level) & table.cluster.eq(cluster)]
        selected = selected.loc[selected.OCCURRENCE.isna() if occurrence is None else selected.OCCURRENCE.eq(occurrence)]
        return selected.iloc[0]

    def test_named_cluster_summary_main_and_ordinal_frequency_preserve_actual_support(self):
        table = self.result()
        main = self.row(table)
        self.assertEqual(main.median_count, 4)
        self.assertEqual(main.time_median, 7.5)
        self.assertEqual(self.row(table, occurrence=2).median_count, 1)
        self.assertEqual(self.row(table, occurrence=2).time_median, 4)
        self.assertEqual(self.row(table, heritage="procedure_occurrence").median_count, 1)
        self.assertEqual(self.row(table, level=1).median_count, 2)
        rare = self.row(table, cid="20")
        self.assertEqual(rare.patient_count, 5)  # Rounded support cannot authorize detail.
        self.assertTrue(pd.isna(rare.median_count))
        self.assertTrue(pd.isna(self.row(table, cid="20", occurrence=2).median_count))
        self.assertEqual(self.row(table, cid="20", cluster="C2").median_count, 2)
        self.assertTrue(pd.isna(self.row(self.result(minimum=8), cid="20", cluster="C2").median_count))

    def test_frequency_support_uses_known_counts_not_presence_or_rounded_patient_count(self):
        events = pd.DataFrame([dict(CONCEPT_ID="20", cluster="C1", PERSON_ID=f"p{i}", TIME_TO_EVENT=time)
            for i in range(5) for time in ([1,2,2] if i < 4 else [np.nan])])
        table = pd.DataFrame([dict(CONCEPT_ID="20", cluster="C1", patient_count=5)])
        protected = summarize.add_cluster_frequency_statistics(table, events, ["CONCEPT_ID","cluster"], 5)
        self.assertTrue(pd.isna(protected.median_count.iloc[0]))
        known = pd.concat([events, pd.DataFrame([dict(CONCEPT_ID="20", cluster="C1", PERSON_ID="p4", TIME_TO_EVENT=9)])])
        supported = summarize.add_cluster_frequency_statistics(table, known, ["CONCEPT_ID","cluster"], 5)
        self.assertEqual(supported.median_count.iloc[0], 2)

    def test_new_unflagged_legacy_summary_also_exports_supported_frequency(self):
        patients, initial, people, features = self.frames()
        patients = patients.loc[patients.HERITAGE.eq("condition_occurrence") & patients.ABSTRACTION_LEVEL.eq(-1)]
        features = features.loc[features.HERITAGE.eq("condition_occurrence") & features.ABSTRACTION_LEVEL.eq(-1)]
        prepared = summarize.preprocess_data(patients, features, people, initial)
        with patch.object(summarize, "cluster_patient_features", self.fixed_clusters):
            table = summarize.compute_clustering_for_k(prepared, features, initial, people,
                k=2, concept_limit=2, min_cell_count=5, generator_tables=False)["summary_matrix"]
        main = table.loc[table.CONCEPT_ID.eq("10") & table.cluster.eq("C1") & ~table.IS_ORDINAL].iloc[0]
        numbered = table.loc[table.CONCEPT_ID.eq("10_2") & table.cluster.eq("C1")].iloc[0]
        self.assertEqual(main.median_count, 4)
        self.assertEqual(numbered.median_count, 1)

    def test_selected_occurrence_and_origin_have_independent_frequency_and_shifted_timing(self):
        selected = self.row(self.result(mode="2"), occurrence=2)
        shifted = self.row(self.result(offset=90, mode="2"), occurrence=2)
        self.assertEqual(selected.median_count, 1)
        self.assertEqual(shifted.median_count, 1)
        self.assertEqual(selected.time_median, 4)
        self.assertEqual(shifted.time_median, -86)
        self.assertEqual(selected.prevalence, shifted.prevalence)
        _, traces = cells([concept(occurrence=2, prevalence=1)], [shifted.to_dict()])
        self.assertIn("Median occurrence count: 1", traces[0].hovertext[0])
        self.assertIn("Median timing: -86 days", traces[0].hovertext[0])

    def test_patient_cluster_summary_publishes_numeric_frequency_in_current_view(self):
        self.addCleanup(clustering.clear_clustering_cache)
        for mode, expected_frequency, expected_time in (("all", 4, 7.5), ("2", 1, 4)):
            clustering.clear_clustering_cache()
            patients, initial, _, features = self.frames(offset=90, mode=mode)
            before = copy.deepcopy(patients)
            with patch.object(clustering, "cluster_patient_features", self.fixed_clusters):
                result = clustering.perform_patient_clustering(patients, initial,
                    features.to_dict("records"), concept_limit=4, cluster_range=(2,2),
                    pca_components=2, k_value=2, occurrence_mode=mode,
                    named_comparison=True, time_origin_days=90)
            table = result["summary_matrix"]
            row = self.row(table, occurrence=None if mode == "all" else 2)
            self.assertEqual(row.median_count, expected_frequency)
            self.assertEqual(row.time_median, expected_time-90)
            pd.testing.assert_frame_equal(patients, before)

    def test_legacy_patient_frequency_deduplicates_records_without_changing_coarse_category(self):
        self.addCleanup(clustering.clear_clustering_cache)
        clustering.clear_clustering_cache()
        patients, initial, _, features = self.frames()
        patients = patients.loc[patients.HERITAGE.eq("condition_occurrence") & patients.ABSTRACTION_LEVEL.eq(-1)].copy()
        features = features.loc[features.HERITAGE.eq("condition_occurrence") & features.ABSTRACTION_LEVEL.eq(-1)]
        patients.PERSON_ID = patients.PERSON_ID.str.removeprefix("p").astype(int)
        initial.SUBJECT_ID = initial.SUBJECT_ID.str.removeprefix("p").astype(int)
        patients.loc[patients.CONCEPT_ID.eq("10"), "TIME_TO_EVENT"] = pd.Series(
            [[4] for _ in range(patients.CONCEPT_ID.eq("10").sum())],
            index=patients.index[patients.CONCEPT_ID.eq("10")])
        duplicates = patients.loc[patients.CONCEPT_ID.eq("10") & patients.PERSON_ID.lt(20)]
        patients = pd.concat([patients, duplicates], ignore_index=True)
        with patch.object(clustering, "cluster_patient_features", self.fixed_clusters):
            result = clustering.perform_patient_clustering(patients, initial,
                features.to_dict("records"), concept_limit=2, cluster_range=(2,2), pca_components=2, k_value=2)
        row = result["summary_matrix"].loc[lambda table: table.concept_id.eq("10") & table.cluster.eq("C1")].iloc[0]
        self.assertEqual(row.median_count, 1)
        self.assertEqual(row.count_category, "2")


if __name__ == "__main__":
    unittest.main()
