"""Same-value cluster selection feedback must not cause another expensive plot."""
from collections import OrderedDict
import logging
from pathlib import Path
import sys
from types import SimpleNamespace
import unittest
from unittest.mock import patch

from dash import Dash, html, no_update

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / 'inst' / 'python'))
import callbacks.view_state as state
from callbacks.composite_plot import register_composite_plot_callbacks


class App:
    def __init__(self):
        self.callbacks = {}
    def callback(self, *args, **kwargs):
        def register(fn):
            self.callbacks[fn.__name__] = fn
            return fn
        return register


def model(mode, k=3):
    return dict(_mode=mode, optimal_cluster_count=k,
                cluster_counts={f'C{i}':i*10 for i in range(1,k+1)})


def options(k):
    return [dict(label='All', value='all')]+[
        dict(label=f'Cluster {i}', value=f'C{i}') for i in range(1,k+1)]


class ClusterViewRedrawTests(unittest.TestCase):
    def setUp(self):
        self.app=App();state.register_view_state_callbacks(self.app)
        self.update=self.app.callbacks['update_cluster_view_options']
        self.sync=self.app.callbacks['sync_cluster_view_to_store']

    def call_sync(self, mode, summary, patient, current=None, k=3):
        ctx=SimpleNamespace(triggered=[dict(prop_id=f'cluster-view-selector-{mode}.value')])
        with patch.object(state.dash,'callback_context',ctx):
            return self.sync(summary,patient,current,options(k),options(k))

    def test_model_refresh_preserves_valid_store_without_republishing_it(self):
        for mode in ('patient','summary'):
            for selected in ('all','C1','C3'):
                with self.subTest(mode=mode, selected=selected):
                    result=self.update(model(mode),selected,['C1','C8'])
                    self.assertIs(result[2],no_update)
                    self.assertEqual(result[0],result[1])
                    self.assertEqual([o['value'] for o in result[0]],['all','C1','C2','C3'])
                    self.assertIn('n=30',result[0][-1]['label'])
                    self.assertEqual(result[4],['C1'])

    def test_initial_invalid_or_disappeared_cluster_still_initializes_all(self):
        for mode in ('patient','summary'):
            for selected in (None,'','C4','invalid'):
                with self.subTest(mode=mode, selected=selected):
                    self.assertEqual(self.update(model(mode,2),selected,['C1','C3'])[2],'all')
            self.assertEqual(self.update(None,'C1',['C1'])[2],'all')
            self.assertIs(self.update(None,'all',[])[2],no_update)

    def test_manual_visible_selector_changes_store_despite_hidden_selector(self):
        self.assertEqual(self.call_sync('patient','all','C2','all'),'C2')
        self.assertEqual(self.call_sync('summary','C2','all','all'),'C2')
        self.assertEqual(self.call_sync('patient','C1','all','C1'),'all')
        self.assertEqual(self.call_sync('summary','all','C1','C1'),'all')

    def test_valid_selector_feedback_stops_at_already_current_store(self):
        for mode in ('patient','summary'):
            for selected in ('all','C1','C3'):
                with self.subTest(mode=mode, selected=selected):
                    self.assertIs(self.call_sync(mode,selected,selected,selected),no_update)

    def test_unavailable_selector_value_is_not_mistaken_for_valid_feedback(self):
        for mode in ('patient','summary'):
            self.assertEqual(self.call_sync(mode,'C3','C3','C3',k=2),'C3')
        ctx=SimpleNamespace(triggered=[dict(prop_id='cluster-view-selector-patient.value')])
        with patch.object(state.dash,'callback_context',ctx):
            self.assertEqual(self.sync('C1','C1','C1',None,None),'C1')

    def test_legacy_direct_call_and_no_trigger_fallback_keep_original_choices(self):
        with patch.object(state.dash,'callback_context',SimpleNamespace(triggered=[])):
            self.assertEqual(self.sync('all','C2'),'C2')
            self.assertEqual(self.sync(None,None),'all')
            self.assertIs(self.sync('all','C2','C2',options(3),options(3)),no_update)

    def test_sequential_manual_cluster_and_k_changes_keep_same_effective_state(self):
        for mode in ('patient','summary'):
            current='all'
            result=self.update(model(mode),current,['C1','C3'])
            self.assertIs(result[2],no_update)
            change=self.call_sync(mode,'C3' if mode=='summary' else 'all',
                                  'C3' if mode=='patient' else 'all',current)
            self.assertEqual(change,'C3');current=change
            selected=self.app.callbacks['sync_store_to_cluster_view'](current)
            self.assertEqual(selected,('C3','C3'))
            self.assertIs(self.call_sync(mode,*selected,current),no_update)
            result=self.update(model(mode,2),current,['C1','C3'])
            self.assertEqual(result[2],'all');current=result[2]
            self.assertEqual(result[4],['C1'])
            self.assertIs(self.update(model(mode,2),current,['C1'])[2],no_update)

    def test_real_dash_graph_still_redraws_for_model_study_and_data_changes(self):
        app=Dash(__name__,suppress_callback_exceptions=True)
        app.layout=html.Div()
        state.register_view_state_callbacks(app)
        register_composite_plot_callbacks(app, data_dir='.', cache_store=None,
            loaded_parquet_data_store={}, plot_figure_cache_store=OrderedDict(),
            max_plot_cache_size=32, logger_obj=logging.getLogger(__name__))
        response=app.server.test_client().get('/_dash-dependencies')
        self.assertEqual(response.status_code,200)
        graph=next(item for item in response.get_json() if 'composite-plot.figure' in item['output'])
        inputs={item['id'] for item in graph['inputs']}
        self.assertTrue({'clustering-results-store','selected-study-store','dashboard-data-store','cluster-view-store'}<=inputs)


if __name__=='__main__':unittest.main()
