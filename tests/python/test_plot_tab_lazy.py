"""Hidden expensive plot tabs do no data work and open on the current context."""
import json,os,sys,unittest
from pathlib import Path
from unittest.mock import patch
import pandas as pd
from dash import no_update
sys.path.insert(0,os.environ.get('COHORTCONTRAST_PYTHON',str(Path(__file__).resolve().parents[2]/'inst/python')))
import callbacks.plot_tabs as tabs

class App:
 def __init__(self):self.callbacks={};self.inputs={}
 def callback(self,*args,**kwargs):
  def register(f):self.callbacks[f.__name__]=f;self.inputs[f.__name__]=args[1];return f
  return register

class PlotTabLazyTests(unittest.TestCase):
 def setUp(self):
  self.app=App();tabs.register_plot_tab_callbacks(self.app,data_dir=Path('/not-read'),cache_store=None,loaded_parquet_data_store={},normalize_concept_id_fn=str)
  self.overlap=self.app.callbacks['update_overlap_plot'];self.trajectory=self.app.callbacks['update_trajectory_plot']
  self.rows=[dict(CONCEPT_ID='1',CONCEPT_NAME='Same clinical ID',HERITAGE=h,ABSTRACTION_LEVEL=-1,OCCURRENCE=2,IS_ORDINAL=False,_show=True) for h in ('condition_occurrence','drug_exposure')]
  self.patients=pd.DataFrame([dict(row,PERSON_ID=str(i),COHORT_DEFINITION_ID='target',PREVALENCE=1,TIME_TO_EVENT=[2 if row['HERITAGE']=='condition_occurrence' else 40]) for row,count in zip(self.rows,(10,5)) for i in range(count)])
  self.clustering=dict(optimal_cluster_count=2,patient_assignments=[dict(patient_id=str(i),cluster='C1' if i<5 else 'C2') for i in range(10)])
  self.payload=dict(_mode='patient',_occurrence_mode='2',data_patients=self.patients)

 def test_hidden_tabs_return_before_loader_or_clustering_processing(self):
  with patch.object(tabs,'load_study_parquet_data',side_effect=AssertionError('hidden loader')),patch.object(tabs,'clustering_for_study',side_effect=AssertionError('hidden clustering')):
   for tab in ('dashboard','demographics','trajectories','mappings'):
    self.assertIs(self.overlap(None,None,None,'overall','combined',None,tab,'latest','patient'),no_update)
   for tab in ('dashboard','demographics','overlap','mappings'):
    self.assertIs(self.trajectory(None,None,None,'order','all',tab,'latest','patient',0),no_update)

 def test_tab_activation_is_an_ordinary_dash2_input(self):
  for name in ('update_overlap_plot','update_trajectory_plot'):
   inputs=self.app.inputs[name]
   self.assertEqual([(i.component_id,i.component_property) for i in inputs].count(('main-tabs','value')),1)

 def test_open_overlap_reads_latest_selected_occurrence_domain_and_group(self):
  with patch.object(tabs,'load_study_parquet_data',return_value=self.payload) as loader:
   self.assertIs(self.overlap(self.clustering,1,self.rows,'overall','combined',None,'dashboard','old','patient'),no_update)
   ui=self.overlap(self.clustering,2,self.rows,'cluster_2','combined',None,'overlap','latest_2','patient')
   loader.assert_called_once();self.assertEqual(loader.call_args.args[0],'latest_2')
  table=ui.children[-1].data
  self.assertEqual(len(table),1);self.assertEqual(table[0]['Co-occur'],0);self.assertEqual(table[0]['Smaller concept'],0)
  self.assertIsNone(table[0]['Overlap coefficient'])
  self.assertTrue(all(json.loads(identity)[3]==2 for identity in ui.children[0].figure.layout.meta['overlap_concept_ids']))

 def test_open_trajectory_reads_latest_scope_and_old_direct_calls_still_compute(self):
  with patch.object(tabs,'load_study_parquet_data',return_value=self.payload) as loader:
   self.assertIs(self.trajectory(self.clustering,1,self.rows,'order','all','dashboard','old','patient',0),no_update)
   new=self.trajectory(self.clustering,2,self.rows,'order','all','trajectories','latest_2','patient',0)
   old=self.trajectory(self.clustering,2,self.rows,'order','all','latest_2','patient',0)
   explicit_none=self.trajectory(self.clustering,2,self.rows,'order','all',None,'latest_2','patient',0)
   self.assertEqual(loader.call_count,3);self.assertTrue(all(call.args[0]=='latest_2' for call in loader.call_args_list))
  for ui in (new,old,explicit_none):
   rows=ui.figure.layout.meta['trajectory_columns']['Overall']
   self.assertEqual(len(rows),2);self.assertEqual({row['OCCURRENCE'] for row in rows},{2})
   self.assertEqual({row['median'] for row in rows},{2,40})
  with patch.object(tabs,'load_study_parquet_data',return_value=self.payload):
   legacy=self.overlap(self.clustering,2,self.rows,'overall','combined',None,'latest_2','patient')
   self.assertEqual(len(legacy.children[-1].data),1)

if __name__=='__main__':unittest.main()
