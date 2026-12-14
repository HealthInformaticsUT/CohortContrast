"""Dynamic grids supply a persistent snapshot without triggering plot updates."""
from pathlib import Path
import json,logging,shutil,subprocess,sys,unittest
from collections import OrderedDict
from types import SimpleNamespace
from unittest.mock import patch
import pandas as pd
sys.path[:0]=[str(Path(__file__).resolve().parents[2]/'inst/python'),str(Path(__file__).resolve().parent)]
from callbacks.dashboard_table import _SNAPSHOT_TABLE_ROWS_JS,register_dashboard_table_callbacks
from callbacks.composite_plot import register_composite_plot_callbacks
from callbacks.clustering_callbacks import register_clustering_callbacks
from layout.app_shell import build_app_layout
from layout.dashboard_tab import build_dashboard_table
from test_cluster_selector_lifecycle import find
from test_dashboard_selection import App,row
import test_dashboard_selection as selection_fixture
import callbacks.composite_plot as composite


class Capture:
    def __init__(self):self.calls=[];self.clientside=[]
    def callback(self,*args,**kwargs):
        self.calls.append(args)
        return lambda function:function
    def clientside_callback(self,*args,**kwargs):self.clientside.append(args)


class DashboardTableLifecycleTests(unittest.TestCase):
    def test_committed_action_rows_win_over_delayed_grid_mirror_without_edit_render_trigger(self):
        selection=selection_fixture.DashboardSelectionTests();selection.setUp()
        old=[row('7',20),row('8',80)]
        selected,event=selection.apply('apply-filters-selection-btn',old)
        self.assertEqual([record['_show'] for record in selected],[False,True])
        for mode in ('summary','patient'):
            app=App();composite.register_composite_plot_callbacks(app,data_dir=Path('/tmp'),cache_store=None,
                loaded_parquet_data_store={},plot_figure_cache_store=OrderedDict(),max_plot_cache_size=5,logger_obj=logging.getLogger(__name__))
            summary=pd.DataFrame([dict(record,time_min=1.,time_max=2.,time_q1=1.,time_q3=2.,time_median=1.5,
                time_count=10,patient_count=10,time_kde_x='[]',time_kde_y='[]') for record in old])
            patients=pd.DataFrame([dict(PERSON_ID=str(person),COHORT_DEFINITION_ID='target',CONCEPT_ID=record['CONCEPT_ID'],
                HERITAGE=record['HERITAGE'],ABSTRACTION_LEVEL=-1,TIME_TO_EVENT=[1.,2.],PREVALENCE=2) for record in old for person in range(5)])
            payload=dict(_mode=mode,_occurrence_mode='all',concept_summaries=summary,ordinal_summaries=pd.DataFrame(),
                data_patients=patients,data_initial=pd.DataFrame(dict(SUBJECT_ID=list(map(str,range(5))),COHORT_DEFINITION_ID='target')))
            context=SimpleNamespace(triggered=[{'prop_id':'plots-update-trigger-store.data'}])
            with patch.object(composite,'load_study_parquet_data',return_value=payload),patch.object(composite,'callback_context',context):
                figure,_,_=app.callbacks['update_composite_plot'](event,'study/matched/all',old,None,'all',[],old,0,0,None,[])
            self.assertEqual(figure.layout.meta['plotted_concept_rows'],1,mode)

    def test_persistent_store_replaces_every_dynamic_grid_state_and_is_not_plot_input(self):
        app=Capture();kwargs=dict(data_dir=Path('/tmp'),cache_store=None,loaded_parquet_data_store={},logger_obj=logging.getLogger(__name__))
        register_composite_plot_callbacks(app,**kwargs,plot_figure_cache_store={},max_plot_cache_size=5)
        register_clustering_callbacks(app,**kwargs)
        register_dashboard_table_callbacks(app,dashboard_show_state_store={},normalize_concept_id_fn=str,
            apply_filters_to_data_fn=lambda *args:None,filter_ordinal_concepts_for_filtered_mains_fn=lambda *args:None,
            show_ordinals_for_active_mains_fn=lambda *args:None,hide_ordinals_for_active_mains_fn=lambda *args:None)
        states=[];inputs=[]
        for call in app.calls:
            if len(call)>1:inputs.extend(call[1] if isinstance(call[1],list) else [call[1]])
            if len(call)>2:states.extend(call[2] if isinstance(call[2],list) else [call[2]])
        self.assertFalse(any(value.component_id=='dashboard-table' for value in states))
        self.assertEqual(sum(value.component_id=='dashboard-table-state' for value in states),4)
        self.assertFalse(any(value.component_id=='dashboard-table-state' for value in inputs))
        self.assertIsNone(find(build_app_layout(None),'dashboard-table-state').data)
        mirrors=[call for call in app.clientside if call[1].component_id=='dashboard-table-state']
        self.assertEqual(len(mirrors),1)
        self.assertEqual({value.component_property for value in mirrors[0][2]},{'rowData','cellValueChanged'})

    @unittest.skipUnless(shutil.which('node'),'Node needed to execute production snapshot')
    def test_snapshot_uses_new_props_for_replacements_and_all_current_rows_for_edits(self):
        script=r'''
const assert=require('node:assert/strict');const snapshot=__CALLBACK__;
const stale=[{_row_id:'old',_show:true,_study_key:'old'}];
let current=[{_row_id:'1',_show:false,_study_key:'new',OCCURRENCE:null},{_row_id:'2',_show:true,_study_key:'new',OCCURRENCE:2}];
global.window={dash_clientside:{callback_context:{triggered:[{prop_id:'dashboard-table.rowData'}]}},
 dash_ag_grid:{getApiAsync:async()=>({forEachNode:fn=>current.forEach(data=>fn({data}))})}};
(async()=>{
 let rows=await snapshot(current,null);assert.deepEqual(rows,current);assert.notEqual(rows[0],current[0]);
 window.dash_clientside.callback_context.triggered=[{prop_id:'dashboard-table.cellValueChanged'}];
 rows=await snapshot(stale,[{colId:'_show'}]);assert.deepEqual(rows,current);assert.equal(rows.length,2);
 rows[0]._show=true;assert.equal(current[0]._show,false);
 window.dash_clientside.callback_context.triggered=[{prop_id:'dashboard-table.rowData'}];
 assert.equal(await snapshot(null,null),null);
 console.log('snapshot preserved current full scoped rows without changing source');
})().catch(error=>{console.error(error);process.exit(1)});
'''.replace('__CALLBACK__','('+_SNAPSHOT_TABLE_ROWS_JS+')')
        result=subprocess.run(['node','-e',script],capture_output=True,text=True,timeout=15)
        self.assertEqual(result.returncode,0,result.stderr)

    def test_show_uses_community_text_filter_and_preserves_boolean_editing_and_level(self):
        for mode in (False,True):
            grid=build_dashboard_table([dict(_show=True,ABSTRACTION_LEVEL=-1,OCCURRENCE=None)],summary_mode=mode)
            show=next(column for column in grid.columnDefs if column['field']=='_show')
            self.assertEqual(show['filter'],'agTextColumnFilter')
            self.assertIs(show['cellDataType'],False)
            self.assertEqual(show['cellRenderer'],'agCheckboxCellRenderer')
            self.assertTrue(show['editable'])
            self.assertEqual(show['filterParams']['defaultOption'],'equals')
            self.assertTrue(show['filterParams']['trimInput'])
            self.assertIn('ABSTRACTION_LEVEL',[column.get('field') for column in grid.columnDefs])


if __name__=='__main__':unittest.main()
