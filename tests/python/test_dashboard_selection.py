"""Manual, bulk and criteria-based selections have distinct, scoped semantics."""
from collections import OrderedDict
import copy
import json
import logging
import os
from pathlib import Path
import shutil
import subprocess
import sys
from types import SimpleNamespace
import unittest
from unittest.mock import patch

import pandas as pd
from dash import no_update

sys.path.insert(0, os.environ.get('COHORTCONTRAST_PYTHON', str(Path(__file__).resolve().parents[2] / 'inst/python')))
import callbacks.dashboard_table as table
import callbacks.composite_plot as composite
from data import dashboard_filters as filters
from data.occurrences import concept_row_key
from utils.helpers import normalize_concept_id
from test_top_n_sd import concept, cluster_rows


class App:
    def __init__(self):
        self.callbacks = {}
        self.clientside = []
    def callback(self, *args, **kwargs):
        def register(fn):
            self.callbacks[fn.__name__] = fn
            return fn
        return register
    def clientside_callback(self, *args, **kwargs):
        self.clientside.append((args, kwargs))


def row(cid, prevalence, show=True, heritage='visit_occurrence', level=-1, occurrence=None, derived=False):
    value = concept(cid, heritage, level, occurrence, derived)
    value.update(_show=show, TARGET_SUBJECT_PREVALENCE=prevalence / 100,
                 TARGET_SUBJECT_PREVALENCE_PCT=prevalence, PREVALENCE_DIFFERENCE_RATIO_DISPLAY=5.,
                 _row_id=json.dumps([str(cid), level, heritage, occurrence]), _study_key='study/matched/all')
    return value


class DashboardSelectionTests(unittest.TestCase):
    def setUp(self):
        self.store = {}
        filters.configure_dashboard_show_state(self.store)
        self.app = App()
        table.register_dashboard_table_callbacks(self.app, dashboard_show_state_store=self.store,
            normalize_concept_id_fn=normalize_concept_id, apply_filters_to_data_fn=filters.apply_filters_to_data,
            filter_ordinal_concepts_for_filtered_mains_fn=filters.filter_ordinal_concepts_for_filtered_mains,
            show_ordinals_for_active_mains_fn=filters.show_ordinals_for_active_mains,
            hide_ordinals_for_active_mains_fn=filters.hide_ordinals_for_active_mains)

    def apply(self, action, rows, source=None, minimum=50, study='study/matched/all', ordinals=None):
        trigger = SimpleNamespace(triggered=[{'prop_id': action + '.n_clicks'}])
        with patch.object(table, 'callback_context', trigger):
            return self.app.callbacks['update_dashboard_table'](1,1,1,rows,source or rows,[minimum,100],
                [0,100],[],study,ordinals or [],'selection-test')

    def test_manual_keeps_two_and_intersection_keeps_only_the_one_passing_sidebar(self):
        rows = [row('7',20),row('8',80),row('9',90,False)]
        before = copy.deepcopy(rows)
        manual, event = self.apply('apply-table-selection-btn',rows)
        self.assertEqual([r['_show'] for r in manual],[True,True,False])
        self.assertEqual(event['action'],'manual')
        narrowed, event = self.apply('apply-filters-selection-btn',rows)
        self.assertEqual([r['_show'] for r in narrowed],[False,True,False])
        self.assertEqual(event['action'],'intersect')
        global_rows,event = self.apply('apply-filters-btn',rows)
        self.assertEqual([r['_show'] for r in global_rows],[False,True,True])
        self.assertEqual(event['action'],'global')
        self.assertEqual(rows,before)

    def test_manual_does_not_restore_stale_top_n_or_force_other_parent_rows(self):
        parent = row('7',80,False)
        ordinal = row('7',70,True,occurrence=2,derived=True)
        other_domain = row('7',90,False,heritage='visit_detail')
        other_level = row('7',90,False,level=1)
        rows = [parent,ordinal,other_domain,other_level]
        for r in rows:
            r.update(_top_n_base_show=True,_top_n_show=r['_show'])
        result,_ = self.apply('apply-table-selection-btn',rows)
        self.assertEqual([r['_show'] for r in result],[False,True,False,False])
        self.assertTrue(all('_top_n_base_show' not in r for r in result))
        saved = self.store['selection-test::study/matched/all']
        self.assertEqual(len(saved),4)
        self.assertEqual(sum(saved.values()),1)

    def test_global_ordinal_parent_links_include_domain_and_level(self):
        rows = [row('7',80),row('7',20,level=1),row('7',80,occurrence=2,derived=True),
                row('7',80,level=1,occurrence=2,derived=True),
                row('7',80,heritage='visit_detail',occurrence=2,derived=True)]
        result,_ = self.apply('apply-filters-btn',rows,ordinals=['show_ordinals'])
        self.assertEqual([r['_show'] for r in result],[True,False,True,False,False])

    def test_intersection_does_not_cross_occurrence_or_scope(self):
        rows = [row('7',80,False,occurrence=1),row('7',80,True,occurrence=2)]
        result,_ = self.apply('apply-filters-selection-btn',rows)
        self.assertEqual([r['_show'] for r in result],[False,True])
        stale = [dict(rows[0],_study_key='study/self/all')]
        for action in ('apply-filters-selection-btn','apply-table-selection-btn','apply-filters-btn'):
            result,event = self.apply(action,stale)
            self.assertIs(result,no_update)
            self.assertIs(event,no_update)

    def draw(self, mode, action, selected, top_n=1, threshold=95):
        app = App()
        composite.register_composite_plot_callbacks(app,data_dir=Path('/tmp'),cache_store=None,
            loaded_parquet_data_store={},plot_figure_cache_store=OrderedDict(),max_plot_cache_size=5,
            logger_obj=logging.getLogger(__name__))
        rows = [row('7',20),row('8',80)] if selected is None else selected
        patients = pd.DataFrame([dict(PERSON_ID=str(p),COHORT_DEFINITION_ID='target',CONCEPT_ID=r['CONCEPT_ID'],
            HERITAGE=r['HERITAGE'],ABSTRACTION_LEVEL=-1,CONCEPT_NAME=r['CONCEPT_NAME'],PREVALENCE=2,
            TIME_TO_EVENT=[1.,3.]) for r in rows if not r['IS_ORDINAL'] for p in range(10)])
        summary = pd.DataFrame([dict(r,time_min=1.,time_max=3.,time_q1=1.,time_q3=3.,time_median=2.,
            time_count=20,patient_count=10,time_kde_x='[]',time_kde_y='[]') for r in rows if not r['IS_ORDINAL']])
        ordinals = pd.DataFrame([dict(r,time_min=3.,time_max=3.,time_q1=3.,time_q3=3.,time_median=3.,
            time_count=10,patient_count=10,time_kde_x='[]',time_kde_y='[]') for r in rows if r['IS_ORDINAL']])
        matrix = pd.DataFrame(sum([cluster_rows(r,[.2,.9]) for r in rows],[]))
        payload = dict(_mode=mode,data_patients=patients,data_initial=pd.DataFrame(dict(SUBJECT_ID=[str(p) for p in range(10)],
            COHORT_DEFINITION_ID='target',COHORT_START_DATE=pd.Timestamp('2020-01-01'))),
            concept_summaries=summary,ordinal_summaries=ordinals,clustering_k2_summary=matrix)
        cluster = dict(summary_matrix=matrix.to_dict('records'),optimal_cluster_count=2,cluster_counts={'C1':5,'C2':5})
        context = SimpleNamespace(triggered=[{'prop_id':'plots-update-trigger-store.data'}])
        with patch.object(composite,'load_study_parquet_data',return_value=payload),patch.object(composite,'callback_context',context):
            return app.callbacks['update_composite_plot'](dict(action=action,study='study/matched/all'),
                'study/matched/all',rows,cluster,'C1',['clusters'],rows,threshold,top_n,None,['show_ordinals'])

    def test_manual_plot_skips_top_n_and_cluster_threshold_in_both_modes(self):
        for mode in ('patient','summary'):
            with self.subTest(mode=mode):
                figure,_,_ = self.draw(mode,'manual',None)
                self.assertEqual(figure.layout.meta['plotted_concept_rows'],2)
                figure,_,_ = self.draw(mode,'intersect',None,threshold=0)
                self.assertEqual(figure.layout.meta['plotted_concept_rows'],1)
        figure,_,_ = self.draw('summary','intersect',None,threshold=95)
        self.assertFalse((figure.layout.meta or {}).get('plotted_concept_rows',0))

    def test_count_uses_rendered_rows_including_ordinals_and_empty(self):
        counter = self.app.callbacks['update_plotted_concept_count']
        rows = [row('7',80),row('7',80,occurrence=2,derived=True),row('8',80,False)]
        for mode in ('patient','summary'):
            with self.subTest(mode=mode):
                figure,_,_ = self.draw(mode,'manual',rows)
                self.assertEqual(counter(figure),'Plotted concept rows: 2.')
                figure,_,_ = self.draw(mode,'manual',[dict(r,_show=False) for r in rows])
                self.assertEqual(counter(figure),'Plotted concept rows: 0.')
        self.assertEqual(counter(None),'Plotted concept rows: 0.')

    def test_summary_manual_selection_cache_separates_levels_and_occurrences(self):
        app = App()
        cache = OrderedDict()
        composite.register_composite_plot_callbacks(app,data_dir=Path('/tmp'),cache_store=None,
            loaded_parquet_data_store={},plot_figure_cache_store=cache,max_plot_cache_size=10,
            logger_obj=logging.getLogger(__name__))
        rows = [row('7',80),row('7',80,level=1),
                row('7',80,occurrence=1,derived=True),row('7',80,occurrence=2,derived=True)]
        before = copy.deepcopy(rows)
        summaries = [dict(record,time_min=median,time_max=median,time_q1=median,time_q3=median,
                          time_median=median,time_count=10,patient_count=10,time_kde_x='[]',time_kde_y='[]')
                     for record,median in zip(rows,[1.,100.,11.,22.])]
        payload = dict(_mode='summary',_occurrence_mode='all',
                       concept_summaries=pd.DataFrame(summaries[:2]),
                       ordinal_summaries=pd.DataFrame(summaries[2:]))
        context = SimpleNamespace(triggered=[{'prop_id':'plots-update-trigger-store.data'}])

        def draw(indices):
            selected = [dict(record,_show=index in indices) for index,record in enumerate(rows)]
            with patch.object(composite,'load_study_parquet_data',return_value=payload),patch.object(composite,'callback_context',context):
                return app.callbacks['update_composite_plot'](dict(action='manual',study='study/matched/all'),
                    'study/matched/all',rows,None,'all',[],selected,0,0,None,['show_ordinals'])[0]

        first = draw({0})
        for indices,expected in [({1},[100.]),({0,2},[1.,11.]),({0,3},[1.,22.])]:
            with self.subTest(indices=indices):
                figure = draw(indices)
                medians = [float(trace.x[0]) for trace in figure.data
                           if trace.xaxis == 'x' and trace.mode == 'markers']
                self.assertEqual(medians,expected)
        self.assertEqual(len(cache),4)
        self.assertIs(draw({0}),first)
        self.assertEqual(rows,before)

    @unittest.skipUnless(shutil.which('node'),'Node needed to execute production clientside callback')
    def test_bulk_matches_all_pages_and_preserves_nonmatches_and_source(self):
        script = r'''
const assert = require('assert');
const fn = eval('('+__CALLBACK__+')');
let rows=Array.from({length:45},(_,i)=>({_row_id:'scope-'+i,_show:i%3===0,CONCEPT_ID:'7',
    HERITAGE:i%2?'visit_detail':'visit_occurrence',OCCURRENCE:i%11}));
rows[1]._top_n_base_show=true;rows[1]._top_n_show=false;
const before=JSON.stringify(rows);
let matches=new Set(['scope-1','scope-44']);
const nodes=rows.map(r=>({id:r._row_id,data:r}));
const api={forEachNodeAfterFilter:f=>nodes.filter(n=>matches.has(n.id)).forEach(f),forEachNode:f=>nodes.forEach(f)};
global.window={dash_clientside:{callback_context:{triggered_id:'select-filtered-rows-btn'},no_update:{}},
    dash_ag_grid:{getApiAsync:async()=>api}};
(async()=>{
const selected=await fn(1,0);
assert.equal(selected.length,45);
for(let i=0;i<45;i++)assert.equal(selected[i]._show,matches.has(rows[i]._row_id)?true:rows[i]._show);
assert.equal(selected[1]._top_n_base_show,true);
assert.equal(JSON.stringify(rows),before);
window.dash_clientside.callback_context.triggered_id='deselect-filtered-rows-btn';
const deselected=await fn(1,1);
for(let i=0;i<45;i++)assert.equal(deselected[i]._show,matches.has(rows[i]._row_id)?false:rows[i]._show);
assert.equal(deselected[1]._top_n_base_show,false);
assert.equal(deselected[1]._top_n_show,false);
console.log('all filtered rows selected and deselected across pages; unrelated checks and input preserved');
})().catch(error=>{console.error(error);process.exit(1)});
'''.replace('__CALLBACK__',json.dumps(table._BULK_FILTERED_ROWS_JS))
        result=subprocess.run(['node','-e',script],capture_output=True,text=True,timeout=15)
        self.assertEqual(result.returncode,0,result.stderr)


if __name__ == '__main__':
    unittest.main()
