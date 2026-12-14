"""Hidden demographics should not delay clinical viewing or reset its controls."""
import json
from pathlib import Path
import sys
import tempfile
import unittest
from unittest.mock import patch

import diskcache
from dash import Dash, dcc, html, no_update

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / 'inst/python'))
from callbacks.demographics_tabs import register_demographics_callbacks, _demographics_render_scope
from test_comparison_views import CallbackApp, write_bundle


def find(node, identifier):
    if getattr(node, 'id', None) == identifier:
        return node
    children = getattr(node, 'children', None)
    for child in children if isinstance(children, (list, tuple)) else [children]:
        if child is not None:
            value = find(child, identifier)
            if value is not None:
                return value
    return None


class LazyDemographicsTests(unittest.TestCase):
    def setUp(self):
        temporary = tempfile.TemporaryDirectory()
        self.addCleanup(temporary.cleanup)
        self.root = Path(temporary.name)
        write_bundle(self.root / 'summary', 'summary')
        self.cache = diskcache.Cache(str(self.root / 'cache'))
        self.addCleanup(self.cache.close)
        app = CallbackApp()
        register_demographics_callbacks(app, data_dir=self.root, cache_store=self.cache,
                                       loaded_parquet_data_store={})
        self.draw = app.callbacks['update_demographics_plot']
        self.tables = app.callbacks['update_demographics_concept_tables']
        self.progression = app.callbacks['update_demographics_ordinal_figures']
        self.key = 'summary/occurrences/all/comparisons/matched'

    def test_hidden_tabs_skip_loading_and_all_demographic_calculations(self):
        with patch('callbacks.demographics_tabs.load_study_parquet_data') as load:
            for mode in ('patient', 'summary'):
                for tab in ('dashboard', 'trajectories', 'overlap', 'mappings', 'help'):
                    with self.subTest(mode=mode, tab=tab):
                        self.assertIs(self.draw(self.key, None, mode, active_tab=tab), no_update)
            load.assert_not_called()

    def test_previously_mounted_controls_do_not_prepare_hidden_view_switches(self):
        with patch('callbacks.demographics_tabs.load_study_parquet_data') as load:
            for mode in ('patient', 'summary'):
                result = self.tables(self.key, None, mode, 20, 'C1', active_tab='dashboard')
                self.assertEqual(len(result), 10)
                self.assertTrue(all(value is no_update for value in result))
                result = self.progression(self.key, mode, 'family:any', active_tab='overlap')
                self.assertTrue(all(value is no_update for value in result))
            load.assert_not_called()

    def test_first_open_builds_all_controls_and_an_unchanged_return_keeps_subtree(self):
        tree = self.draw(self.key, None, 'summary', active_tab='demographics')
        scope = find(tree, {'type': 'demographics-render-scope', 'index': 'view'}).data
        self.assertIsNotNone(find(tree, 'demographics-min-patient-slider'))
        self.assertIsNotNone(find(tree, 'demographics-concept-cluster-view'))
        self.assertIsNotNone(find(tree, 'demographics-ordinal-concept-dropdown'))
        with patch('callbacks.demographics_tabs.load_study_parquet_data') as load:
            self.assertIs(self.draw(self.key, None, 'summary', active_tab='dashboard',
                                    render_scopes=[scope]), no_update)
            self.assertIs(self.draw(self.key, None, 'summary', active_tab='demographics',
                                    render_scopes=[scope]), no_update)
            load.assert_not_called()

    def test_study_comparison_occurrence_and_changed_same_k_model_invalidate_scope(self):
        model = {'optimal_cluster_count': 2, 'patient_assignments': [dict(patient_id='large-id', cluster='C1')]}
        old = _demographics_render_scope(self.key, model, 'summary')
        changed = dict(model, patient_assignments=[dict(patient_id='large-id', cluster='C2')])
        with patch('callbacks.demographics_tabs.load_study_parquet_data', return_value=None) as load:
            for key, current in [(self.key.replace('summary/', 'other/', 1), model),
                                 (self.key.replace('matched', 'self'), model),
                                 (self.key.replace('/all/', '/2/'), model), (self.key, changed)]:
                result = self.draw(key, current, 'summary', active_tab='demographics', render_scopes=[old])
                self.assertIsNot(result, no_update)
            self.assertEqual(load.call_count, 4)

    def test_scope_model_mapping_order_does_not_reset_controls_and_legacy_direct_call_works(self):
        first = {'optimal_cluster_count': 2, 'patient_assignments': []}
        second = {'patient_assignments': [], 'optimal_cluster_count': 2}
        self.assertEqual(_demographics_render_scope(self.key, first, 'summary'),
                         _demographics_render_scope(self.key, second, 'summary'))
        tree = self.draw(self.key, None, 'summary')
        self.assertIsNotNone(find(tree, 'demographics-age-hist-fig'))

    def test_real_dash_dependency_and_dispatch_are_safe_before_dynamic_controls_mount(self):
        app = Dash(__name__, suppress_callback_exceptions=True)
        app.layout = html.Div([dcc.Store(id='selected-study-store'), dcc.Store(id='clustering-results-store'),
            dcc.Store(id='data-mode-store'), dcc.Store(id='demographics-preferences-store'),
            dcc.Store(id='session-id-store'), dcc.Tabs(id='main-tabs', value='dashboard'),
            html.Div(id='demographics-plot-container')])
        register_demographics_callbacks(app, data_dir=self.root, cache_store=self.cache,
                                       loaded_parquet_data_store={})
        client = app.server.test_client()
        dependencies = client.get('/_dash-dependencies').get_json()
        dependency = next(row for row in dependencies if row['output'] == 'demographics-plot-container.children')
        self.assertIn({'id': 'main-tabs', 'property': 'value'}, dependency['inputs'])
        self.assertTrue(any('ALL' in row['id'] for row in dependency['state']))
        inputs = [dict(id=row['id'], property=row['property'], value=value) for row, value in
                  zip(dependency['inputs'], [self.key, None, 'summary', 'dashboard'])]
        state = [dict(id=row['id'], property=row['property'], value=value) for row, value in
                 zip(dependency['state'], [None, 'session', []])]
        payload = dict(output=dependency['output'], outputs=dict(id='demographics-plot-container', property='children'),
                       inputs=inputs, state=state, changedPropIds=['selected-study-store.data'])
        with patch('callbacks.demographics_tabs.load_study_parquet_data') as load:
            response = client.post('/_dash-update-component', json=payload)
            self.assertIn(response.status_code, (200, 204))
            if response.status_code == 200:
                self.assertEqual(response.get_json()['response'], {})
            load.assert_not_called()
        inputs[-1]['value'] = 'demographics'
        payload['changedPropIds'] = ['main-tabs.value']
        response = client.post('/_dash-update-component', json=payload)
        self.assertEqual(response.status_code, 200)
        value = response.get_json()['response']['demographics-plot-container']['children']
        self.assertIn('demographics-min-patient-slider', json.dumps(value))
        self.assertIn('demographics-render-scope', json.dumps(value))


if __name__ == '__main__':
    unittest.main()
