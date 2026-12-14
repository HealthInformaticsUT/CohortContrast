"""Row-rule batching preserves the complete public Plotly figure contract."""
import json
from pathlib import Path
import sys
import unittest
from unittest.mock import patch

import pandas as pd
import plotly.graph_objects as go
from plotly.subplots import make_subplots
from plotly.utils import PlotlyJSONEncoder

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "inst/python"))
import plots.composite_layout as layout


class SequentialShapes:
    """Independent reference: the public calls used before batching."""
    def __init__(self, figure):
        self.figure = figure

    def add_vline(self, **options):
        self.figure.add_vline(**options)

    def add_hlines(self, values, **options):
        for value in values:
            self.figure.add_hline(y=value, **options)

    def apply(self):
        pass


def canonical(figure):
    return json.dumps(figure.to_plotly_json(), cls=PlotlyJSONEncoder,
                      sort_keys=True, allow_nan=True)


def mixed_axes():
    figure = make_subplots(rows=2, cols=3)
    for row, column in [(1, 1), (1, 2), (2, 1)]:
        figure.add_trace(go.Scatter(x=[0, 1], y=[0, 1]), row=row, col=column)
    return figure


def apply_rules(figure, batch_type):
    batch = batch_type(figure)
    batch.add_vline(x=0, row=1, col=1, line=dict(color="grey", dash="dot"))
    batch.add_hlines([.5, 1.5, 2.5], row=1, col=1,
                    line=dict(color="#E8ECEF", width=.5))
    batch.add_hlines([.5, 1.5], row=1, col=2,
                    line=dict(color="#E8ECEF", width=.5))
    # These cells have no traces; public Plotly must continue to omit rules.
    batch.add_vline(x=0, row=1, col=3)
    batch.add_hlines([.5, 1.5, 2.5], row=1, col=3)
    batch.add_vline(x=42, row=2, col=1)
    batch.add_hlines([.5], row=2, col=1)
    batch.add_hlines([.5, 1.5], row=2, col=2)
    batch.apply()
    return figure


def composite_fixture(*, demographics=False, clusters=False, overlay=False,
                      single=False, summary=False):
    counts = [1] if single else [4, 2, 1]
    domains = ["condition_occurrence", "drug_exposure", "observation"][:len(counts)]
    groups, rows = {}, []
    for domain, count in zip(domains, counts):
        items = []
        for index in range(count):
            occurrence = index if index in (1, 2) else None
            item = dict(CONCEPT_ID="100", concept_id="100",
                        CONCEPT_NAME=f"{domain} concept {index}",
                        concept_name=f"{domain} concept {index}",
                        HERITAGE=domain, ABSTRACTION_LEVEL=-1 if index != 3 else 1,
                        OCCURRENCE=occurrence, IS_ORDINAL=occurrence is not None,
                        TARGET_SUBJECT_PREVALENCE=.4)
            items.append(item)
            rows.append(item)
        groups[domain] = items
    panels = [make_subplots(rows=len(counts), cols=1) for _ in range(4)]
    for row, count in enumerate(counts, 1):
        # Entire timing and male panels are empty for row2. Some intervals and
        # timing values are absent; zero-valued recorded intervals stay present.
        if row != 2:
            panels[0].add_trace(go.Scatter(x=[None if row == 3 else 0], y=[0]), row=row, col=1)
            panels[3].add_trace(go.Scatter(x=[0], y=[0],
                error_x=dict(array=[] if row == 3 else [0], visible=True)), row=row, col=1)
        panels[1].add_trace(go.Scatter(x=[.4, .2], y=[0, 0]), row=row, col=1)
        panels[2].add_trace(go.Scatter(x=[None if row == 2 else 50], y=[0],
            error_x=dict(array=[], visible=False)), row=row, col=1)
    matrix = [dict(item, cluster=cluster, prevalence=.3, patient_count=6,
                   total_cluster_patients=20, median_count=2, time_median=None)
              for item in rows for cluster in ["C1", "C2"]]
    clustering = dict(summary_matrix=matrix, optimal_cluster_count=2,
                      cluster_counts={"C1": 20, "C2": 20}) if clusters else None
    patients = pd.DataFrame() if summary else pd.DataFrame(columns=[
        "PERSON_ID", "CONCEPT_ID", "HERITAGE", "ABSTRACTION_LEVEL", "TIME_TO_EVENT"])
    return layout.assemble_composite(
        panels[0], panels[1], groups, dashboard_data=rows, data_patients=patients,
        clustering_results=clustering, show_clusters=clusters,
        age=panels[2] if demographics else None,
        male=panels[3] if demographics else None,
        time_range=[-2, 4], age_range=[20, 80], overall_age=50,
        overall_male=0, show_cluster_overlay=overlay,
    )


class ShapeBatchTests(unittest.TestCase):
    def test_public_oracle_preserves_order_refs_and_empty_axes(self):
        expected = apply_rules(mixed_axes(), SequentialShapes)
        actual = apply_rules(mixed_axes(), layout._ShapeBatch)
        self.assertEqual(canonical(actual), canonical(expected))

    def test_preexisting_shapes_keep_their_layering_and_properties(self):
        first, second = mixed_axes(), mixed_axes()
        for figure in [first, second]:
            figure.add_shape(type="rect", xref="paper", yref="paper",
                             x0=0, x1=1, y0=0, y1=1, layer="below")
        self.assertEqual(canonical(apply_rules(first, layout._ShapeBatch)),
                         canonical(apply_rules(second, SequentialShapes)))

    def test_empty_figure_does_not_gain_a_shapes_property(self):
        figure = make_subplots(rows=1, cols=1)
        expected = canonical(figure)
        batch = layout._ShapeBatch(figure)
        batch.add_hlines([.5, 1.5], row=1, col=1)
        batch.apply()
        self.assertEqual(canonical(figure), expected)

    def assert_public_assembler_oracle(self, **options):
        actual = composite_fixture(**options)
        with patch.object(layout, "_ShapeBatch", SequentialShapes):
            expected = composite_fixture(**options)
        self.assertEqual(canonical(actual), canonical(expected))

    def test_patient_and_summary_empty_panels_and_ordinal_labels(self):
        for summary in [False, True]:
            with self.subTest(summary=summary):
                self.assert_public_assembler_oracle(summary=summary)

    def test_optional_demographics_zero_and_missing_ci_and_clusters(self):
        for summary in [False, True]:
            for overlay in [False, True]:
                with self.subTest(summary=summary, overlay=overlay):
                    self.assert_public_assembler_oracle(
                        demographics=True, clusters=True, overlay=overlay, summary=summary)

    def test_single_item_keeps_only_the_existing_vertical_references(self):
        self.assert_public_assembler_oracle(demographics=True, clusters=True, single=True)

    def test_public_hline_work_is_bounded_by_cells_instead_of_row_rules(self):
        original, calls = go.Figure.add_hline, []
        def counted(figure, *args, **options):
            calls.append((options.get("row"), options.get("col")))
            return original(figure, *args, **options)
        with patch.object(go.Figure, "add_hline", counted):
            composite_fixture(demographics=True, clusters=True)
        # Two multi-item domain rows × timing/prevalence columns, including an
        # empty timing cell whose public call deliberately produces no shape.
        self.assertEqual(len(calls), 4)


if __name__ == "__main__":
    unittest.main()
