"""One persistent cluster selector per mode survives dynamic tab and study content."""
from collections import Counter
from pathlib import Path
import sys
import unittest
from unittest.mock import patch
from types import SimpleNamespace
import pandas as pd
from dash import Dash,dcc,html,no_update
sys.path[:0]=[str(Path(__file__).resolve().parents[2]/'inst/python'),str(Path(__file__).resolve().parent)]
from layout.app_shell import build_app_layout
from layout.dashboard_tab import build_dashboard_table,build_dashboard_tab
from callbacks.view_state import register_view_state_callbacks
import callbacks.view_state as state
from test_dashboard_selection import App


def find(node,identifier):
    if getattr(node,'id',None)==identifier:return node
    children=getattr(node,'children',[])
    if not isinstance(children,list):children=[children]
    for child in children:
        value=find(child,identifier)
        if value is not None:return value


def ids(node):
    result=Counter()
    if isinstance(node,dict):
        if 'id' in node.get('props',{}):result[str(node['props']['id'])]+=1
        for value in node.values():result.update(ids(value))
    elif isinstance(node,list):
        for value in node:result.update(ids(value))
    return result


def dashboard(mode):
    rows=[dict(CONCEPT_ID='1',CONCEPT_NAME='Example',HERITAGE='condition_occurrence',OCCURRENCE=None,_row_id='example',_show=True)]
    return build_dashboard_tab(build_dashboard_table(rows,summary_mode=mode=='summary'),
        study_description='Test study',concept_count=1,summary_mode=mode=='summary')


class ClusterSelectorLifecycleTests(unittest.TestCase):
    def test_real_app_layout_has_one_selector_each_across_tab_and_study_replacements(self):
        layout=build_app_layout(None)
        controls=[find(layout,key) for key in ('cluster-view-selector-summary','cluster-view-selector-patient')]
        for control in controls:
            control.options=[{'label':'All','value':'all'},{'label':'Cluster 2','value':'C2'}]
            control.value='C2'
        app=Dash(__name__,suppress_callback_exceptions=True)
        for mode,tab in [('patient','dashboard'),('patient','demographics'),('patient','dashboard'),('summary','dashboard')]:
            tabs=dcc.Tabs(id='main-tabs',value=tab,children=[dashboard(mode),dcc.Tab(label='Demographics',value='demographics',children=html.Div('Details'))])
            find(layout,'table-container').children=tabs
            app.layout=layout
            response=app.server.test_client().get('/_dash-layout')
            self.assertEqual(response.status_code,200,(mode,tab,response.get_data(as_text=True)))
            counts=ids(response.get_json())
            for key,control in zip(('cluster-view-selector-summary','cluster-view-selector-patient'),controls):
                self.assertEqual(counts[key],1,(mode,tab,key))
                self.assertIs(find(layout,key),control)
                self.assertEqual(control.value,'C2')
                self.assertEqual(len(control.options),2)

    def test_mode_visibility_does_not_replace_values_and_store_keeps_valid_cluster(self):
        app=App();register_view_state_callbacks(app)
        visible=app.callbacks['show_cluster_view_controls']
        for mode in ('patient','summary','patient'):
            container,summary,patient=visible(mode)
            self.assertNotEqual(container['display'],'none')
            self.assertEqual(summary['display']=='none',mode!='summary')
            self.assertEqual(patient['display']=='none',mode!='patient')
        self.assertEqual(visible(None)[0]['display'],'none')
        options=app.callbacks['update_cluster_view_options'](dict(optimal_cluster_count=3,
            cluster_counts={'C1':10,'C2':20,'C3':30}),'C2',['C1','C2'])
        self.assertIs(options[2],no_update)
        self.assertEqual(app.callbacks['sync_store_to_cluster_view']('C2'),('C2','C2'))
        for mode in ('patient','summary'):
            trigger=SimpleNamespace(triggered=[{'prop_id':f'cluster-view-selector-{mode}.value'}])
            with patch.object(state.dash,'callback_context',trigger):
                self.assertEqual(app.callbacks['sync_cluster_view_to_store']('C2','C2'),'C2')


if __name__=='__main__':unittest.main()
