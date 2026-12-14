"""Cluster colours require the same scoped occurrence's recorded global reference."""

import copy
import os
from pathlib import Path
import sys
import unittest

import numpy as np
import pandas as pd
from plotly.subplots import make_subplots

sys.path.insert(0, os.environ.get('COHORTCONTRAST_PYTHON', str(Path(__file__).resolve().parents[2] / 'inst/python')))
from callbacks.composite_cluster_columns import add_cluster_columns_to_figure
from data.occurrences import project_occurrences, row_occurrence
from data.processing import patient_feature_rows
from plots.composite import create_composite_plot, create_composite_plot_from_summary
from plots.composite_layout import assemble_composite
from plots.prevalence import create_prevalence_plot


class ClusterColourReferenceTests(unittest.TestCase):
    families = [('condition_occurrence', -1, (8, 6, 3)),
                ('procedure_occurrence', -1, (6, 4, 2)),
                ('condition_occurrence', 1, (5, 3, 1))]

    def setUp(self):
        rows = []
        for heritage, level, counts in self.families:
            for role in ('target', 'control'):
                for person in range(counts[0]):
                    times = [-10 + level]
                    if person < counts[1]: times.append(10 + level)
                    if person < counts[2]: times.append(30 + level)
                    rows.append(dict(PERSON_ID=str(9007199254740992 + person),
                        COHORT_DEFINITION_ID=role, CONCEPT_ID='100', CONCEPT_NAME=f'{heritage} {level}',
                        HERITAGE=heritage, ABSTRACTION_LEVEL=level, PREVALENCE=len(times), TIME_TO_EVENT=times))
        self.patients = pd.DataFrame(rows)
        self.initial = pd.DataFrame([dict(SUBJECT_ID=str(9007199254740992 + person),
            COHORT_DEFINITION_ID=role) for role in ('target', 'control') for person in range(10)])
        self.features = self.patients[['CONCEPT_ID', 'CONCEPT_NAME', 'HERITAGE', 'ABSTRACTION_LEVEL']].drop_duplicates()
        self.assignments = [dict(patient_id=str(9007199254740992 + person), cluster='C1' if person < 5 else 'C2')
                            for person in range(10)]

    def cluster_rows(self, selected=None):
        rows = []
        for heritage, level, counts in self.families:
            for number in ([selected] if selected else [None, 1, 2, 3]):
                count = counts[0 if number is None else number - 1]
                for cluster, start in [('C1', 0), ('C2', 5)]:
                    cluster_count = max(0, min(5, count - start))
                    rows.append(dict(CONCEPT_ID='100', HERITAGE=heritage, ABSTRACTION_LEVEL=level,
                        OCCURRENCE=number, IS_ORDINAL=number is not None, cluster=cluster,
                        prevalence=cluster_count / 5, median_days=0, median_count=1))
        return rows

    @staticmethod
    def key(row, heritage=None):
        return (str(row.get('CONCEPT_ID', row.get('concept_id'))),
                heritage or row.get('HERITAGE', row.get('heritage')),
                int(row.get('ABSTRACTION_LEVEL', -1)), row_occurrence(row))

    def figure(self, mode, selected=None, withhold=False):
        source = project_occurrences(self.patients, selected) if selected else self.patients
        dashboard = patient_feature_rows(source, self.initial, self.features,
            selected or 'all', canonical_patients=self.patients,
            occurrence_features={mode:self.features.copy() for mode in ('first','2','3')}).to_dict('records')
        for row in dashboard:
            row['_show'] = True
            if withhold and row['HERITAGE'] == 'condition_occurrence' and row['ABSTRACTION_LEVEL'] == -1 and row_occurrence(row) in (2, 3):
                row['TARGET_SUBJECT_PREVALENCE'] = None
                row['CONTROL_SUBJECT_PREVALENCE'] = None
        if mode == 'patient':
            timing, labels, groups = create_composite_plot(dashboard, source, dashboard)
        else:
            summaries = []
            for row in dashboard:
                number = row_occurrence(row)
                median = [-10, -10, 10, 30][number or 0] + row['ABSTRACTION_LEVEL']
                summaries.append(dict(row, time_median=median, time_q1=median-1, time_q3=median+1,
                    time_min=median-2, time_max=median+2, time_kde_x='[]', time_kde_y='[]', patient_count=10))
            table = pd.DataFrame(summaries)
            if selected:
                concepts, ordinals = table, pd.DataFrame()
            else:
                concepts, ordinals = table.loc[table.OCCURRENCE.isna()], table.loc[table.OCCURRENCE.notna()]
            timing, labels, groups = create_composite_plot_from_summary(dashboard, concepts, dashboard, ordinal_summaries=ordinals)
        prevalence = create_prevalence_plot(dashboard, dashboard, labels, groups)
        cluster = dict(optimal_cluster_count=2, summary_matrix=self.cluster_rows(selected), patient_assignments=self.assignments)
        figure = assemble_composite(timing, prevalence, groups, dashboard_data=dashboard,
            data_patients=source if mode == 'patient' else pd.DataFrame(), clustering_results=cluster)
        return figure, groups

    def cells(self, figure, groups):
        result = {}
        for row, (heritage, items) in enumerate(groups.items(), 1):
            for column, cluster in [(3, 'C1'), (4, 'C2')]:
                axes = figure.get_subplot(row, column)
                xref, yref = axes.xaxis.plotly_name.replace('axis', ''), axes.yaxis.plotly_name.replace('axis', '')
                heatmap = next(t for t in figure.data if t.type == 'heatmap' and t.xaxis == xref and t.yaxis == yref)
                text = next(t for t in figure.data if t.type == 'scatter' and t.xaxis == xref and t.yaxis == yref and t.customdata is not None)
                for position, item in enumerate(items):
                    result[self.key(item, heritage) + (cluster,)] = dict(difference=heatmap.z[position][0],
                        value=text.customdata[position][0], overall=text.customdata[position][1],
                        hover=text.hovertext[position], text=text.text[position], xref=xref, yref=yref, position=position)
        return result

    def test_summary_missing_nth_reference_is_explicitly_unavailable_without_changing_numbers(self):
        figure, groups = self.figure('summary', withhold=True)
        cells = self.cells(figure, groups)
        for number in (2, 3):
            for cluster in ('C1', 'C2'):
                cell = cells[('100', 'condition_occurrence', -1, number, cluster)]
                self.assertIsNone(cell['difference'])
                self.assertIsNone(cell['overall'])
                expected_count = (6 if number == 2 else 3) - (0 if cluster == 'C1' else 5)
                self.assertEqual(cell['value'], max(0, min(5, expected_count)) / 5)
                self.assertIn('Colour unavailable: overall target prevalence unavailable or withheld.', cell['hover'])
                rectangle = next(shape for shape in figure.layout.shapes
                    if shape.name == 'cluster-reference-unavailable' and shape.xref == cell['xref']
                    and shape.yref == cell['yref'] and shape.y0 == cell['position'] - .5)
                self.assertEqual(rectangle.layer, 'below')
                self.assertEqual(rectangle.fillcolor, '#E3E7EA')
                self.assertEqual((rectangle.x0, rectangle.x1), (-.5, .5))
                self.assertEqual(rectangle.y1, cell['position'] + .5)
        self.assertEqual(sum(shape.name == 'cluster-reference-unavailable' for shape in figure.layout.shapes), 4)
        self.assertTrue(any('Unavailable' in str(annotation.text) for annotation in figure.layout.annotations))
        # Main and first still have their own measured references.
        for number in (None, 1):
            self.assertEqual(cells[('100', 'condition_occurrence', -1, number, 'C1')]['overall'], .8)

    def test_all_numbered_rows_colour_against_their_own_full_scope_in_patient_and_summary(self):
        before = copy.deepcopy(self.patients)
        for mode in ('patient', 'summary'):
            figure, groups = self.figure(mode)
            cells = self.cells(figure, groups)
            self.assertEqual(len(cells), 24)
            for heritage, level, counts in self.families:
                for number in (None, 1, 2, 3):
                    count = counts[0 if number is None else number - 1]
                    for cluster, start in [('C1', 0), ('C2', 5)]:
                        cell = cells[('100', heritage, level, number, cluster)]
                        expected = max(0, min(5, count-start)) / 5
                        self.assertEqual(cell['overall'], count/10)
                        self.assertEqual(cell['value'], expected)
                        self.assertAlmostEqual(cell['difference'], expected-count/10)
                        self.assertNotIn('Colour unavailable', cell['hover'])
            self.assertFalse(any(shape.name == 'cluster-reference-unavailable' for shape in figure.layout.shapes))
        pd.testing.assert_frame_equal(self.patients, before)

    def test_global_numbered_views_keep_their_own_reference_without_child_flags(self):
        for selected in (1, 2, 3):
            for mode in ('patient', 'summary'):
                figure, groups = self.figure(mode, selected)
                cells = self.cells(figure, groups)
                self.assertEqual(len(cells), 6)
                for heritage, level, counts in self.families:
                    for cluster, start in [('C1', 0), ('C2', 5)]:
                        cell = cells[('100', heritage, level, selected, cluster)]
                        self.assertEqual(cell['overall'], counts[selected-1]/10)
                        self.assertAlmostEqual(cell['difference'], max(0,min(5,counts[selected-1]-start))/5-counts[selected-1]/10)

    def test_cluster_heading_clearance_on_short_and_tall_plots(self):
        for selected in (2, None):
            figure, _ = self.figure('summary', selected, withhold=True)
            annotations = figure.layout.annotations
            counts = next(a for a in annotations if str(a.text).startswith('<b>C1</b>'))
            legend = next(a for a in annotations if 'target prevalence' in str(a.text))
            title = next(a for a in annotations if a.text == '<b>Patient clusters</b>')
            plot_height = figure.layout.height - figure.layout.margin.t - figure.layout.margin.b
            # Include Plotly's padding around the two-line count and legend.
            self.assertGreaterEqual((legend.y - counts.y) * plot_height, 44 - 1e-8)
            self.assertGreaterEqual((title.y - legend.y) * plot_height, 24 - 1e-8)

    def test_real_zero_reference_is_known_and_missing_cluster_is_not_zero(self):
        rows = [dict(CONCEPT_ID=str(index), HERITAGE='condition_occurrence', ABSTRACTION_LEVEL=-1,
            OCCURRENCE=2, TARGET_SUBJECT_PREVALENCE=overall) for index, overall in enumerate((0, .4, None))]
        summary = [dict(row, cluster='C1', prevalence=value) for row,value in zip(rows,(0,None,0))]
        figure = make_subplots(rows=1, cols=3)
        groups = {'condition_occurrence':[dict(row, concept_id=row['CONCEPT_ID']) for row in rows]}
        add_cluster_columns_to_figure(figure, clustering_results={'summary_matrix':summary},
            heritage_groups_order=groups, heritages_with_data=['condition_occurrence'], base_cols=2, optimal_k=1,
            dashboard_data=rows, data_patients=pd.DataFrame())
        heatmap, text = figure.data
        self.assertEqual(list(heatmap.z), [[0], [None], [None]])
        self.assertEqual(list(text.text), ['0%', 'NA', '0%'])
        self.assertNotIn('Colour unavailable', text.hovertext[0])
        self.assertNotIn('Colour unavailable', text.hovertext[1])
        self.assertIn('Colour unavailable', text.hovertext[2])
        self.assertEqual([shape.y0 for shape in figure.layout.shapes], [1.5])


if __name__ == '__main__':
    unittest.main()
