"""Cluster display matches exact clinical scope and all/numbered source rows."""

import json
from pathlib import Path
import sys
import unittest

import numpy as np
import pandas as pd
import plotly.graph_objects as go
from plotly.subplots import make_subplots

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "inst/python"))
from callbacks.composite_cluster_columns import add_cluster_columns_to_figure, _value
from plots.composite_layout import assemble_composite


class ClusterColumnLookupTests(unittest.TestCase):
    @staticmethod
    def render(concepts, summary, groups=None, patients=None, assignments=None, k=1):
        if groups is None:
            groups = {}
            for row in concepts:
                groups.setdefault(row["HERITAGE"], []).append(dict(row, concept_id=row["CONCEPT_ID"],
                    concept_name=row["CONCEPT_NAME"], heritage=row["HERITAGE"]))
        figure = make_subplots(rows=len(groups), cols=k + 2)
        add_cluster_columns_to_figure(figure,
            clustering_results=dict(summary_matrix=summary, patient_assignments=assignments or []),
            heritage_groups_order=groups, heritages_with_data=list(groups), base_cols=2, optimal_k=k,
            dashboard_data=concepts, data_patients=patients if patients is not None else pd.DataFrame())
        return figure

    @staticmethod
    def cells(figure):
        return [trace for trace in figure.data if trace.type == "scatter" and trace.customdata is not None]

    def test_weighted_main_and_numbered_prevalence_survive_late_floor_rows(self):
        sizes = [142, 70, 105, 127]
        counts = [138, 68, 102, 123]
        overall = sum(counts) / sum(sizes)
        concepts = [dict(CONCEPT_ID="10", CONCEPT_NAME="CT brain", HERITAGE="procedure_occurrence",
                         ABSTRACTION_LEVEL=-1, OCCURRENCE=None, ORDINAL=None, IS_ORDINAL=False,
                         TARGET_SUBJECT_PREVALENCE=overall),
                    dict(CONCEPT_ID="10", CONCEPT_NAME="CT brain 2nd", HERITAGE="procedure_occurrence",
                         ABSTRACTION_LEVEL=-1, OCCURRENCE=2, ORDINAL=2, IS_ORDINAL=True,
                         TARGET_SUBJECT_PREVALENCE=20 / sum(sizes))]
        summary = []
        for number, (size, count) in enumerate(zip(sizes, counts), 1):
            summary.extend([
                dict(concepts[0], cluster=f"C{number}", prevalence=count / size, time_median=0.),
                # New standalone numbered analyses mark these as main rows.
                dict(concepts[1], IS_ORDINAL=False, cluster=f"C{number}", prevalence=5 / size, time_median=9.),
            ])
        for ordered in (summary, list(reversed(summary))):
            figure = self.render(concepts, ordered, k=4)
            cells = self.cells(figure)
            self.assertEqual(len(cells), 4)
            actual = [cell.customdata[0][0] for cell in cells]
            self.assertEqual(actual, [count / size for count, size in zip(counts, sizes)])
            self.assertAlmostEqual(sum(value * size for value, size in zip(actual, sizes)) / sum(sizes), overall)
            for cell, size in zip(cells, sizes):
                self.assertEqual(cell.customdata[0][1], overall)
                self.assertEqual(cell.customdata[1][0], 5 / size)
                self.assertEqual(cell.customdata[1][1], 20 / sum(sizes))
            decoded = json.loads(figure.to_json())
            json_cells = [trace for trace in decoded["data"] if trace["type"] == "scatter"]
            self.assertEqual(json_cells[0]["customdata"][0], [counts[0] / sizes[0], overall])

    def test_raw_legacy_and_normalized_rows_share_one_occurrence_key(self):
        concepts = [dict(CONCEPT_ID="1", CONCEPT_NAME="Repeated", HERITAGE="condition_occurrence",
                         OCCURRENCE=None, TARGET_SUBJECT_PREVALENCE=.8),
                    dict(CONCEPT_ID="1", CONCEPT_NAME="Repeated 1st", HERITAGE="condition_occurrence",
                         OCCURRENCE=1, IS_ORDINAL=True, TARGET_SUBJECT_PREVALENCE=.7),
                    dict(CONCEPT_ID="1", CONCEPT_NAME="Repeated 2nd", HERITAGE="condition_occurrence",
                         OCCURRENCE=2, IS_ORDINAL=True, TARGET_SUBJECT_PREVALENCE=.2)]
        all_row = dict(CONCEPT_ID="1", CONCEPT_NAME="Repeated", cluster="C1", prevalence=.8)
        raw = [all_row, dict(CONCEPT_ID="1_1", ORIGINAL_CONCEPT_ID="1", IS_ORDINAL=True,
                            cluster="C1", prevalence=.7),
               dict(CONCEPT_ID="1_2", ORIGINAL_CONCEPT_ID="1", ORDINAL=2, IS_ORDINAL=True,
                    cluster="C1", prevalence=0.)]
        normalized = [all_row, dict(CONCEPT_ID="1", OCCURRENCE=1, IS_ORDINAL=False, cluster="C1", prevalence=.7),
                      dict(CONCEPT_ID="1", OCCURRENCE=2, IS_ORDINAL=False, cluster="C1", prevalence=0.)]
        for summary in (raw, normalized):
            cell = self.cells(self.render(concepts, summary))[0]
            self.assertEqual(list(cell.text), ["80%", "70%", "0%"])
            self.assertEqual([row[0] for row in cell.customdata], [.8, .7, 0.])
        # Numeric synthetic IDs require exact matching dashboard metadata.
        legacy = [dict(concepts[0], CONCEPT_ID="1"),
                  dict(concepts[2], CONCEPT_ID="1002", ORIGINAL_CONCEPT_ID="1", OCCURRENCE=2, ORDINAL=2)]
        legacy_summary = [all_row, dict(CONCEPT_ID="1002", cluster="C1", prevalence=.1)]
        self.assertEqual(list(self.cells(self.render(legacy, legacy_summary))[0].text), ["80%", "10%"])
        self.assertEqual(_value(dict(time_median=0., median_days=9.), "time_median", "median_days"), 0.)

    def test_scope_and_exact_concept_ids_prevent_domain_level_and_name_collisions(self):
        scopes = [("9007199254740992", "visit_occurrence", -1, None, .8),
                  ("9007199254740992", "visit_detail", -1, None, .6),
                  ("9007199254740992", "visit_occurrence", 1, None, .4),
                  ("9007199254740993", "visit_occurrence", -1, None, .2),
                  ("9007199254740992", "visit_occurrence", -1, 2, .1)]
        concepts = [dict(CONCEPT_ID=cid, CONCEPT_NAME="Shared name", HERITAGE=heritage,
                         ABSTRACTION_LEVEL=level, OCCURRENCE=occurrence, TARGET_SUBJECT_PREVALENCE=value)
                    for cid, heritage, level, occurrence, value in scopes]
        summary = [dict(row, cluster="C1", prevalence=row["TARGET_SUBJECT_PREVALENCE"]) for row in reversed(concepts)]
        figure = self.render(concepts, summary)
        cells = self.cells(figure)
        self.assertEqual([row[0] for row in cells[0].customdata], [.8, .4, .2, .1])
        self.assertEqual([row[0] for row in cells[1].customdata], [.6])
        self.assertTrue(all(value[0] == value[1] for cell in cells for value in cell.customdata))

    def test_missing_and_withheld_nth_values_never_borrow_main_or_shared_name(self):
        concepts = [dict(CONCEPT_ID="1", CONCEPT_NAME="Shared", HERITAGE="observation", OCCURRENCE=None,
                         TARGET_SUBJECT_PREVALENCE=.8),
                    dict(CONCEPT_ID="1", CONCEPT_NAME="Shared", HERITAGE="observation", OCCURRENCE=2,
                         TARGET_SUBJECT_PREVALENCE=.2),
                    dict(CONCEPT_ID="1", CONCEPT_NAME="Shared", HERITAGE="observation", OCCURRENCE=3,
                         TARGET_SUBJECT_PREVALENCE=.1)]
        summary = [dict(concepts[0], cluster="C1", prevalence=.8),
                   dict(concepts[1], cluster="C1", prevalence=np.nan)]
        cell = self.cells(self.render(concepts, summary))[0]
        self.assertEqual(list(cell.text), ["80%", "NA", "NA"])
        self.assertEqual([row[0] for row in cell.customdata], [.8, None, None])

    def test_legacy_missing_scope_is_used_only_when_unambiguous(self):
        concept = dict(CONCEPT_ID="1", CONCEPT_NAME="Shared", HERITAGE="visit_occurrence",
                       ABSTRACTION_LEVEL=-1, OCCURRENCE=None, TARGET_SUBJECT_PREVALENCE=.6)
        legacy = [dict(CONCEPT_ID="1", cluster="C1", prevalence=.6)]
        self.assertEqual(self.cells(self.render([concept], legacy))[0].text[0], "60%")
        multiple = [concept, dict(concept, HERITAGE="visit_detail", TARGET_SUBJECT_PREVALENCE=.1)]
        self.assertTrue(all(cell.text[0] == "NA" for cell in self.cells(self.render(multiple, legacy))))

    def test_patient_fallback_projects_exact_occurrence_and_retains_cluster_denominators(self):
        concepts = [dict(CONCEPT_ID="1", CONCEPT_NAME="Repeated", HERITAGE="visit_occurrence",
                         ABSTRACTION_LEVEL=-1, OCCURRENCE=None, TARGET_SUBJECT_PREVALENCE=3 / 5),
                    dict(CONCEPT_ID="1", CONCEPT_NAME="Repeated 2nd", HERITAGE="visit_occurrence",
                         ABSTRACTION_LEVEL=-1, OCCURRENCE=2, TARGET_SUBJECT_PREVALENCE=2 / 5),
                    dict(CONCEPT_ID="1", CONCEPT_NAME="Different scope", HERITAGE="visit_detail",
                         ABSTRACTION_LEVEL=-1, OCCURRENCE=None, TARGET_SUBJECT_PREVALENCE=1 / 5)]
        ids = ["9007199254740992", "9007199254740993", "third", "without-events", "fifth"]
        assignments = [dict(patient_id=person, cluster="C1" if index < 3 else "C2") for index, person in enumerate(ids)]
        patients = pd.DataFrame([
            dict(PERSON_ID=ids[index], COHORT_DEFINITION_ID="target", CONCEPT_ID="1", HERITAGE=heritage,
                 ABSTRACTION_LEVEL=level, PREVALENCE=1, TIME_TO_EVENT=times)
            for index, heritage, level, times in ((0, "visit_occurrence", -1, [0, 0]),
                (0, "visit_occurrence", -1, [2]), (1, "visit_occurrence", -1, [1]),
                (4, "visit_occurrence", -1, [-2, 4]), (0, "visit_detail", -1, [0]),
                (2, "visit_occurrence", 1, [1, 2]))])
        # An unrelated summary row keeps the shared assembler's cluster columns active.
        summary = [dict(CONCEPT_ID="99", cluster="C1", prevalence=.1)]
        cells = self.cells(self.render(concepts, summary, patients=patients, assignments=assignments, k=2))
        self.assertEqual([row[0] for row in cells[0].customdata], [2 / 3, 1 / 3])
        self.assertEqual([row[0] for row in cells[1].customdata], [1 / 2, 1 / 2])
        self.assertEqual(cells[2].customdata[0][0], 1 / 3)
        self.assertEqual(cells[3].customdata[0][0], 0.)
        self.assertAlmostEqual((cells[0].customdata[0][0] * 3 + cells[1].customdata[0][0] * 2) / 5, 3 / 5)

    def test_interactive_and_exported_assembler_use_identical_prevalence_cells(self):
        concept = dict(CONCEPT_ID="1", CONCEPT_NAME="Common concept", HERITAGE="condition_occurrence",
                       ABSTRACTION_LEVEL=-1, OCCURRENCE=None, TARGET_SUBJECT_PREVALENCE=.9)
        groups = {"condition_occurrence": [dict(concept, concept_id="1", concept_name="Common concept")]}
        clusters = dict(optimal_cluster_count=1, summary_matrix=[dict(concept, cluster="C1", prevalence=.9),
                        dict(concept, cluster="C1", OCCURRENCE=2, prevalence=.05)])
        figure = assemble_composite(go.Figure(), go.Figure(), groups, dashboard_data=[concept],
                                    data_patients=pd.DataFrame(), clustering_results=clusters)
        cell = self.cells(figure)[0]
        decoded = json.loads(figure.to_json())
        serialized = next(trace for trace in decoded["data"] if trace["type"] == "scatter" and "customdata" in trace)
        self.assertEqual(cell.customdata[0][0], .9)
        self.assertEqual(serialized["customdata"], [[.9, .9]])


if __name__ == "__main__":
    unittest.main()
