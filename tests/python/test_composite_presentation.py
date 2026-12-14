"""Checks for the shared display without a browser or patient-level fixtures."""
import sys
import unittest
import logging
from collections import OrderedDict
from types import SimpleNamespace
from unittest.mock import patch
from pathlib import Path

import pandas as pd
import plotly.graph_objects as go

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / 'inst' / 'python'))
from plots.composite import create_composite_plot, create_composite_plot_from_summary
from plots.composite_layout import assemble_composite
from plots.prevalence import create_prevalence_plot
from data.processing import calculate_concept_metrics_from_patients
import callbacks.composite_plot as composite_callbacks


class CompositePresentationTests(unittest.TestCase):
    def setUp(self):
        self.concepts = [dict(CONCEPT_ID='1', CONCEPT_NAME='Example condition',
                              HERITAGE='condition_occurrence', TARGET_SUBJECT_PREVALENCE=0.204,
                              COMPARATOR_SUBJECT_PREVALENCE=0.00102,
                              PREVALENCE_DIFFERENCE_RATIO=200., IS_ORDINAL=False)]
        self.patients = pd.DataFrame([dict(CONCEPT_ID='1', HERITAGE='condition_occurrence',
                                         COHORT_DEFINITION_ID='target', PERSON_ID='1',
                                         TIME_TO_EVENT=[0, 1, 2, 3, 4])])
        self.clusters = dict(optimal_cluster_count=2, cluster_counts={'C1': 100, 'C2': 100},
                             summary_matrix=[dict(CONCEPT_ID='1', CONCEPT_NAME='Example condition',
                                                  cluster='C1', prevalence=0.004),
                                             dict(CONCEPT_ID='1', CONCEPT_NAME='Example condition',
                                                  cluster='C2', prevalence=0.404)])

    def test_rounding_preserves_values_and_relative_cluster_colours(self):
        timing, labels, groups = create_composite_plot(self.concepts, self.patients, self.concepts)
        prevalence = create_prevalence_plot(self.concepts, self.concepts, labels, groups)
        figure = assemble_composite(timing, prevalence, groups, dashboard_data=self.concepts,
                                    data_patients=pd.DataFrame(), clustering_results=self.clusters)
        self.assertEqual(figure.layout.meta['columns'], ['events', 'prevalence'])
        self.assertFalse(figure.layout.title.text)
        self.assertIn(0.204, [x for trace in prevalence.data for x in trace.x])
        self.assertIn('200×', [text for trace in prevalence.data for text in (trace.text or [])])
        heatmaps = [t for t in figure.data if t.type == 'heatmap']
        self.assertAlmostEqual(heatmaps[0].z[0][0], -0.2)
        self.assertAlmostEqual(heatmaps[1].z[0][0], 0.2)
        cell = next(t for t in figure.data if t.type == 'scatter' and t.customdata is not None)
        self.assertEqual(cell.text[0], '0%')
        self.assertEqual(cell.customdata[0][0], 0.004)
        self.assertTrue(any(t.type == 'scatter' and tuple(t.x) == (1., 3.) for t in timing.data))

    def test_summary_quartiles_and_optional_demographic_panels(self):
        summary = pd.DataFrame([dict(CONCEPT_ID='1', HERITAGE='condition_occurrence',
                                    time_median=20., time_q1=10., time_q3=40.,
                                    time_min=-15., time_max=90., time_count=50,
                                    time_kde_x=[], time_kde_y=[])])
        timing, labels, groups = create_composite_plot_from_summary(self.concepts, summary, self.concepts)
        self.assertTrue(any(t.type == 'scatter' and tuple(t.x) == (10., 40.) for t in timing.data))
        self.assertTrue(any(t.type == 'scatter' and tuple(t.x) == (20.,) for t in timing.data))
        prevalence = create_prevalence_plot(self.concepts, self.concepts, labels, groups)
        optional = go.Figure(go.Scatter(x=[50], y=[0]))
        figure = assemble_composite(timing, prevalence, groups, dashboard_data=self.concepts,
                                    data_patients=pd.DataFrame(), age=optional, male=optional)
        self.assertEqual(figure.layout.meta['columns'], ['events', 'prevalence', 'age', 'male'])
        self.assertIn('Mean', [a.text for a in figure.layout.annotations])
        self.assertIn('Proportion', [a.text for a in figure.layout.annotations])
        self.assertFalse(any('95% CI' in a.text for a in figure.layout.annotations))

    def test_zero_control_sentinel_and_small_prevalence_labels(self):
        record = dict(self.concepts[0], TARGET_SUBJECT_PREVALENCE=0.002,
                      CONTROL_SUBJECT_PREVALENCE=0., PREVALENCE_DIFFERENCE_RATIO=100.)
        timing, labels, groups = create_composite_plot([record], self.patients, [record])
        figure = create_prevalence_plot([record], [record], labels, groups)
        open_marker = next(t for t in figure.data if t.mode == 'markers' and t.marker.symbol == 'circle-open')
        self.assertEqual(open_marker.x[0], 0.)
        text = next(t for t in figure.data if t.mode == 'text')
        self.assertEqual(tuple(text.x), (0.002, 0.002))
        self.assertIn('∞×', text.text)
        del record['CONTROL_SUBJECT_PREVALENCE']
        del record['COMPARATOR_SUBJECT_PREVALENCE']
        legacy = create_prevalence_plot([record], [record], labels, groups)
        self.assertFalse(any(t.marker.symbol == 'circle-open' for t in legacy.data if t.mode == 'markers'))

    def test_computed_control_prevalence_is_retained_for_ordinals(self):
        records = pd.DataFrame([
            dict(PERSON_ID=person, CONCEPT_ID='1', HERITAGE='condition_occurrence',
                 COHORT_DEFINITION_ID=cohort, TIME_TO_EVENT=times, PREVALENCE=1)
            for person, cohort, times in [(0,'target',[1,2,3]), (1,'target',[1,2,3]),
                                          (4,'control',[1]), (5,'control',[1,2,3])]])
        initial = pd.DataFrame(dict(SUBJECT_ID=range(8), COHORT_DEFINITION_ID=['target']*4+['control']*4))
        concepts = pd.DataFrame([
            dict(self.concepts[0], ORIGINAL_CONCEPT_ID='1', ORDINAL=0, CONTROL_SUBJECT_PREVALENCE=0.5),
            dict(self.concepts[0], CONCEPT_ID='1002', ORIGINAL_CONCEPT_ID='1', ORDINAL=2,
                 IS_ORDINAL=True, CONTROL_SUBJECT_PREVALENCE=0.5)])
        calculated = calculate_concept_metrics_from_patients(records, initial, concepts)
        self.assertEqual(calculated.loc[calculated.CONCEPT_ID == '1', 'CONTROL_SUBJECT_PREVALENCE'].iloc[0], 0.5)
        self.assertEqual(calculated.loc[calculated.CONCEPT_ID == '1002', 'CONTROL_SUBJECT_PREVALENCE'].iloc[0], 0.25)


    def test_ordinal_zero_and_missing_prevalence_never_inherit_parent(self):
        concepts = [dict(self.concepts[0], TARGET_SUBJECT_PREVALENCE=0.6),
                    dict(self.concepts[0], CONCEPT_ID='10002', CONCEPT_NAME='Second occurrence',
                         TARGET_SUBJECT_PREVALENCE=0.2, IS_ORDINAL=True, ORIGINAL_CONCEPT_ID='1', ORDINAL=2),
                    dict(self.concepts[0], CONCEPT_ID='10003', CONCEPT_NAME='Example condition',
                         TARGET_SUBJECT_PREVALENCE=0.1, IS_ORDINAL=True, ORIGINAL_CONCEPT_ID='1', ORDINAL=3)]
        groups = {'condition_occurrence': [
            dict(concept_id=c['CONCEPT_ID'], concept_name=c['CONCEPT_NAME'],
                 is_ordinal=c['IS_ORDINAL'], original_concept_id='1', ordinal=c.get('ORDINAL', 0))
            for c in concepts]}
        clusters = dict(optimal_cluster_count=1, summary_matrix=[
            dict(CONCEPT_ID='1', CONCEPT_NAME='Example condition', cluster='C1', prevalence=0.6),
            dict(CONCEPT_ID='10002', CONCEPT_NAME='Second occurrence', cluster='C1', prevalence=0.)])
        figure = assemble_composite(go.Figure(), go.Figure(), groups,
                                    dashboard_data=concepts, data_patients=pd.DataFrame(),
                                    clustering_results=clusters)
        cells = next(t for t in figure.data if t.type == 'scatter' and t.customdata is not None)
        colours = next(t for t in figure.data if t.type == 'heatmap')
        self.assertEqual(list(cells.text), ['60%', '0%', 'NA'])
        self.assertEqual(list(cells.customdata[1]), [0., 0.2])
        self.assertEqual(colours.z[1][0], -0.2)
        self.assertIsNone(colours.z[2][0])
        self.assertIn('unavailable', cells.hovertext[2])

    def test_gui_loaded_occurrence_scope_controls_timing_cache_and_age_ci_range(self):
        class App:
            def __init__(self):
                self.callbacks = {}

            def callback(self, *args, **kwargs):
                def register(function):
                    self.callbacks[function.__name__] = function
                    return function
                return register

        app = App()
        figures = OrderedDict()
        composite_callbacks.register_composite_plot_callbacks(
            app, data_dir=Path('/tmp'), cache_store=None, loaded_parquet_data_store={},
            plot_figure_cache_store=figures, max_plot_cache_size=10,
            logger_obj=logging.getLogger(__name__))
        all_key = 'synthetic/occurrences/all/comparisons/self'
        first_key = 'synthetic/occurrences/first/comparisons/self'
        second_key = 'synthetic/occurrences/2/comparisons/self'
        concepts = [dict(self.concepts[0], _show=True, OCCURRENCE=None, _study_key=all_key)]
        summary = pd.DataFrame([dict(
            concepts[0], time_min=0., time_max=80., time_q1=10., time_median=30., time_q3=50.,
            time_count=20, time_kde_x=[], time_kde_y=[], age_mean=65., age_std=12.,
            n_ages=3, patient_count=3, male_proportion=0.5)])
        first = summary.copy()
        first[['time_q1', 'time_median', 'time_q3']] = [1., 2., 3.]
        first['timing_basis'] = 'first'
        first['OCCURRENCE'] = 1
        first['ORDINAL'] = 1
        first_concepts = [dict(concepts[0], OCCURRENCE=1, ORDINAL=1, _study_key=first_key)]
        second = summary.copy()
        second[['time_q1', 'time_median', 'time_q3']] = [10., 12., 14.]
        second['OCCURRENCE'] = 2
        second['ORDINAL'] = 2
        second_concepts = [dict(concepts[0], OCCURRENCE=2, ORDINAL=2, _study_key=second_key)]
        parquet = {'_mode': 'summary', '_occurrence_mode': 'all', 'concept_summaries': summary,
                   'first_occurrence_summaries': first,
                   'clustering_k2_summary': pd.DataFrame(self.clusters['summary_matrix'])}
        draw = app.callbacks['update_composite_plot']
        context = SimpleNamespace(triggered=[{'prop_id': 'selected-study-store.data'}])
        with patch.object(composite_callbacks, 'load_study_parquet_data', return_value=parquet) as load, \
             patch.object(composite_callbacks, 'callback_context', context):
            all_figure, _, _ = draw(1, all_key, concepts, self.clusters, 'all', ['clusters'], concepts, 0, 0, None, [])
            self.assertTrue(any(t.type == 'scatter' and tuple(t.x) == (30.,)
                                for t in all_figure.data))
            self.assertEqual(all_figure.layout.meta['occurrence_mode'], 'all')
            # A new sidebar selection can arrive before the old table rows are replaced.
            # Those stamped all-mode rows must never be rendered as the first-mode view.
            calls_before_switch = load.call_count
            loading, _, _ = draw(1, first_key, first_concepts, self.clusters, 'all', [], concepts, 0, 0, None, [])
            self.assertEqual(load.call_count, calls_before_switch)
            self.assertTrue(any('Loading the selected comparison' in a.text for a in loading.layout.annotations))
            hidden = [dict(first_concepts[0], _show=False)]
            empty, _, _ = draw(1, first_key, hidden, None, 'all', [], hidden, 0, 0, None, [])
            self.assertTrue(any('No active concepts' in a.text for a in empty.layout.annotations))

            parquet.update(_occurrence_mode='first', concept_summaries=first)
            first_figure, _, _ = draw(1, first_key, first_concepts, self.clusters, 'all', ['age', 'male'], first_concepts, 0, 0, None, [])
            self.assertEqual(all_figure.layout.meta['columns'], ['events', 'prevalence'])
            self.assertTrue(any(t.type == 'heatmap' for t in all_figure.data))
            self.assertFalse(any(t.type == 'heatmap' for t in first_figure.data))
            self.assertEqual(first_figure.layout.meta['columns'], ['events', 'prevalence', 'age', 'male'])
            self.assertEqual(first_figure.layout.meta['timing'], 'first')
            self.assertIn('Proportion', [a.text for a in first_figure.layout.annotations])
            self.assertFalse(any(t.xaxis == 'x4' and t.error_x.array is not None for t in first_figure.data if t.type == 'scatter'))
            self.assertEqual(first_figure.layout.xaxis.title.text, 'Occurrence 1 within extracted window (days)')
            self.assertTrue(any(t.type == 'scatter' and tuple(t.x) == (1., 3.)
                                for t in first_figure.data))
            age = next(t for t in first_figure.data if t.xaxis == 'x3' and t.error_x.array is not None)
            age_range = first_figure.layout.xaxis3.range
            self.assertLessEqual(age_range[0], age.x[0] - age.error_x.arrayminus[0])
            self.assertGreaterEqual(age_range[1], age.x[0] + age.error_x.array[0])
            self.assertEqual(len(figures), 2)

            parquet.update(_occurrence_mode='2', concept_summaries=second)
            second_figure, _, _ = draw(1, second_key, second_concepts, None, 'all', [], second_concepts, 0, 0, None, [])
            self.assertEqual(second_figure.layout.meta['occurrence_mode'], '2')
            self.assertEqual(second_figure.layout.meta['timing'], '2')
            self.assertEqual(second_figure.layout.meta['OCCURRENCE'], 2)
            self.assertTrue(any(t.type == 'scatter' and tuple(t.x) == (12.,)
                                for t in second_figure.data))
            self.assertFalse(any(t.type == 'scatter' and tuple(t.x) == (2.,)
                                 for t in second_figure.data))
            self.assertIn('Occurrence 2', second_figure.layout.xaxis.title.text)
            self.assertEqual(len(figures), 3)

            # Returning to all mode reuses its own figure, including its median.
            parquet.update(_occurrence_mode='all', concept_summaries=summary)
            restored, _, _ = draw(1, all_key, concepts, self.clusters, 'all', ['clusters'], concepts, 0, 0, None, [])
            self.assertEqual(restored.to_json(), all_figure.to_json())
            self.assertEqual(len(figures), 3)
            # Raw timing rows have time_values rather than stored quartile fields.
            # Their heritage panels must still use the same horizontal scale.
            raw_concepts = [dict(concepts[0], _study_key='raw')] + [dict(concepts[0], CONCEPT_ID='2', _study_key='raw',
                                             CONCEPT_NAME='Other measurement', HERITAGE='measurement')]
            raw_patients = pd.concat([self.patients, pd.DataFrame([dict(
                CONCEPT_ID='2', HERITAGE='measurement', COHORT_DEFINITION_ID='target',
                PERSON_ID='1', TIME_TO_EVENT=[100, 101, 102, 103, 104])])], ignore_index=True)
            parquet.clear()
            parquet.update(_mode='patient', data_patients=raw_patients)
            raw, _, _ = draw(1, 'raw', raw_concepts, None, 'all', [], raw_concepts, 0, 0, None, [])
            self.assertIsNotNone(raw.layout.xaxis.range[0])
            self.assertEqual(raw.layout.xaxis.range, raw.layout.xaxis3.range)

if __name__ == '__main__':
    unittest.main()
