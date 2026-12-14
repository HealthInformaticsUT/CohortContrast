"""Trajectories retain clinical family/occurrence identity in real callbacks."""
import copy,json,os
from pathlib import Path
import sys,tempfile,unittest
import numpy as np
import pandas as pd
sys.path.insert(0,os.environ.get('COHORTCONTRAST_PYTHON',str(Path(__file__).resolve().parents[2]/'inst/python')))
from callbacks.plot_tabs import register_plot_tab_callbacks
from data.occurrences import project_occurrences
from plots.clustering_plots import create_trajectory_plot,create_trajectory_plot_from_summary


def identity(row):
 return str(row['CONCEPT_ID']),str(row['ABSTRACTION_LEVEL']).removesuffix('.0'),row['HERITAGE'],None if pd.isna(row.get('OCCURRENCE')) else int(row['OCCURRENCE'])

class App:
 def __init__(self):self.callbacks={}
 def callback(self,*args,**kwargs):
  def register(fn):self.callbacks[fn.__name__]=fn;return fn
  return register

class TrajectoryScopeTests(unittest.TestCase):
 def setUp(self):
  self.tmp=tempfile.TemporaryDirectory(prefix='cc-trajectory-scope-');self.addCleanup(self.tmp.cleanup);self.root=Path(self.tmp.name)
  self.assignments=pd.DataFrame(dict(patient_id=[str(i) for i in range(100)],cluster=['C1']*60+['C2']*40))
  self.definitions=[('2001','condition_occurrence',-1,range(50),[-10,20,40]),
   ('2001','visit_detail',-1,range(30,70),[-30,-20]),('2001','visit_occurrence',-1,list(range(10,20))+list(range(60,80)),[5,15,25]),
   ('2003','measurement',-1,range(40,90),[50,70,100]),('2003','measurement',1,range(5,25),[100,110])]
  self.raw=pd.DataFrame([dict(PERSON_ID=str(p),COHORT_DEFINITION_ID='target',CONCEPT_ID=cid,HERITAGE=h,
   ABSTRACTION_LEVEL=level,PREVALENCE=len(times),TIME_TO_EVENT=[t+p%2 for t in times])
   for cid,h,level,people,times in self.definitions for p in people])
  app=App();register_plot_tab_callbacks(app,data_dir=self.root,cache_store=None,loaded_parquet_data_store={},normalize_concept_id_fn=lambda v:str(v).removesuffix('.0'))
  self.callback=app.callbacks['update_trajectory_plot']

 def data(self,mode='all'):
  number=None if mode=='all' else 1 if mode=='first' else int(mode)
  patients=project_occurrences(self.raw,mode)
  rows=[dict(CONCEPT_ID=cid,CONCEPT_NAME='Shared concept '+cid,HERITAGE=h,ABSTRACTION_LEVEL=l,OCCURRENCE=number,
             IS_ORDINAL=False,_show=True) for cid,h,l,_,_ in self.definitions]
  matrix=[]
  for row in rows:
   for group in ('C1','C2'):
    members=set(self.assignments.loc[self.assignments.cluster.eq(group),'patient_id'])
    p=patients.loc[patients.CONCEPT_ID.eq(row['CONCEPT_ID'])&patients.HERITAGE.eq(row['HERITAGE'])&patients.ABSTRACTION_LEVEL.eq(row['ABSTRACTION_LEVEL'])&patients.PERSON_ID.isin(members)]
    times=[t for values in p.TIME_TO_EVENT for t in values if np.isfinite(t)]
    matrix.append(dict(row,cluster=group,time_median=float(np.median(times)) if times else np.nan,prevalence=p.PERSON_ID.nunique()/len(members)))
  return patients,rows,pd.DataFrame(matrix)

 def store(self,kind,mode,patients,rows,matrix):
  key=f'{kind}_{mode}';folder=self.root/key;folder.mkdir()
  features=pd.DataFrame([dict(row,TARGET_SUBJECT_COUNT=10,CONTROL_SUBJECT_COUNT=0,TARGET_SUBJECT_PREVALENCE=.1,CONTROL_SUBJECT_PREVALENCE=0.) for row in rows])
  if kind=='patient':
   p=patients.copy();p.TIME_TO_EVENT=p.TIME_TO_EVENT.map(json.dumps)
   initial=pd.DataFrame(dict(SUBJECT_ID=[str(i) for i in range(100)],COHORT_DEFINITION_ID='target',COHORT_START_DATE='2020-01-01'))
   people=pd.DataFrame(dict(PERSON_ID=[str(i) for i in range(100)],YEAR_OF_BIRTH=1970))
   tables=dict(data_patients=p,data_features=features,data_initial=initial,data_person=people)
  else:
   tables=dict(concept_summaries=features.assign(time_median=0.),data_features_summary=features,clustering_k2_summary=matrix)
  for name,frame in tables.items():frame.to_parquet(folder/f'{name}.parquet',index=False)
  (folder/'metadata.json').write_text(json.dumps(dict(mode=kind,occurrence_mode=mode,clustering={'2':dict(cluster_sizes={'C1':60,'C2':40})})))
  return key

 def check_cells(self,figure,matrix,rows,ordering):
  columns=figure.layout.meta['trajectory_columns'];expected={}
  for label in ('C1','C2'):
   expected[label]={identity(r):(float(r['time_median']),float(r['prevalence'])*100) for r in matrix.loc[matrix.cluster.eq(label)].to_dict('records') if pd.notna(r['time_median']) and pd.notna(r['prevalence'])}
  expected['Overall']={}
  for row in rows:
   k=identity(row);values=[(expected[label][k],n) for label,n in (('C1',60),('C2',40)) if k in expected[label]]
   if values:expected['Overall'][k]=(sum(v[0]*n for v,n in values)/sum(n for _,n in values),sum(v[1]*n for v,n in values)/sum(n for _,n in values))
  annotations=[a for a in figure.layout.annotations if '| ' in a.text]
  xs=sorted({a.x for a in annotations})
  for x,label in zip(xs,('Overall','C1','C2')):
   records=columns[label];keys=[identity(r) for r in records]
   self.assertEqual(len(keys),len(set(keys)))
   wanted=set(expected[label]) if ordering=='cluster' else set(expected['Overall'])|set(expected['C1'])|set(expected['C2'])
   self.assertEqual(set(keys),wanted)
   cells=sorted([a for a in annotations if a.x==x],key=lambda a:-a.y)
   self.assertEqual(len(cells),len(records))
   for record,annotation in zip(records,cells):
    k=identity(record);value=expected[label].get(k)
    if value is None:
     self.assertIsNone(record['median']);self.assertIsNone(record['prevalence']);self.assertIn('NA | NA',annotation.text)
    else:
     self.assertAlmostEqual(record['median'],value[0]);self.assertAlmostEqual(record['prevalence'],value[1])
     self.assertIn(f'{value[0]:.0f}d | {value[1]:.0f}%',annotation.text)
   if ordering=='cluster':
    ordered=sorted(expected[label],key=lambda k:(expected[label][k][0],'Shared concept '+k[0],str(k)))
    self.assertEqual(keys,ordered)
  if ordering=='order':self.assertEqual([identity(r) for r in columns['Overall']],sorted(expected['Overall'],key=lambda k:(expected['Overall'][k][0],'Shared concept '+k[0],str(k))))

 def test_registered_patient_and_summary_callbacks_preserve_all_full_keys_and_recorded_values(self):
  for mode in ('all','first','2'):
   patients,rows,matrix=self.data(mode)
   for kind in ('patient','summary'):
    study=self.store(kind,mode,patients,rows,matrix)
    clustering=dict(optimal_cluster_count=2,cluster_counts={'C1':60,'C2':40},patient_assignments=self.assignments.to_dict('records'),summary_matrix=matrix.to_dict('records'),_study_key=study)
    for ordering in ('order','movers','stable','cluster'):
     with self.subTest(mode=mode,kind=kind,ordering=ordering):
      result=self.callback(clustering,1,rows,ordering,'all',study,kind,0)
      self.assertTrue(hasattr(result,'figure'),str(result));self.check_cells(result.figure,matrix,rows,ordering)
      self.assertEqual(len(result.figure.layout.meta['trajectory_columns']['Overall']),5)

 def test_identical_names_have_human_scope_in_cells_including_cluster_order(self):
  _,rows,matrix=self.data()
  for ordering in ('order','cluster'):
   fig=create_trajectory_plot_from_summary(dict(optimal_cluster_count=2,cluster_counts={'C1':60,'C2':40}),matrix,{'mixed':rows},{'2001','2003'},ordering_mode=ordering)
   labels=[r['label'] for r in fig.layout.meta['trajectory_columns']['Overall']]
   self.assertEqual(len(set(labels)),5)
   self.assertTrue(all('level ' in label and 'occurrence All' in label for label in labels))
   rendered=' '.join(a.text for a in fig.layout.annotations)
   self.assertIn('level -1',rendered);self.assertIn('level 1',rendered)
   self.assertNotIn('["2001"',rendered)

 def test_ordinal_and_standalone_flags_do_not_change_public_rank_or_borrow_other_rank(self):
  rows=[dict(CONCEPT_ID='1',CONCEPT_NAME='One',HERITAGE='condition_occurrence',ABSTRACTION_LEVEL=-1,OCCURRENCE=n,IS_ORDINAL=n is not None,ORIGINAL_CONCEPT_ID='1') for n in (None,1,2,10)]
  matrix=pd.DataFrame([dict(row,IS_ORDINAL=False,cluster=label,time_median=(row['OCCURRENCE'] or 0)*10+i,prevalence=.8-i*.1) for row in rows for i,label in enumerate(('C1','C2'))])
  for order in ('order','movers','stable','cluster'):
   fig=create_trajectory_plot_from_summary(dict(optimal_cluster_count=2,cluster_counts={'C1':50,'C2':50}),matrix,{'condition_occurrence':rows},{'1'},ordering_mode=order)
   self.assertEqual({r['OCCURRENCE'] for r in fig.layout.meta['trajectory_columns']['Overall']},{None,1,2,10})
   for r in fig.layout.meta['trajectory_columns']['Overall']:self.assertEqual(r['median'],(r['OCCURRENCE'] or 0)*10+.5)
  legacy=matrix.copy();legacy['ORDINAL']=legacy.OCCURRENCE;legacy['IS_ORDINAL']=legacy.OCCURRENCE.notna();legacy['ORIGINAL_CONCEPT_ID']='1'
  legacy['CONCEPT_ID']=['1' if pd.isna(n) else f'1_{int(n)}' for n in legacy.OCCURRENCE];legacy=legacy.drop(columns='OCCURRENCE')
  fig=create_trajectory_plot_from_summary(dict(optimal_cluster_count=2,cluster_counts={'C1':50,'C2':50}),legacy,{'condition_occurrence':rows},{'1'})
  self.assertEqual(len(fig.layout.meta['trajectory_columns']['Overall']),4)

 def test_unknown_prevalence_is_not_zero_and_conflicting_rows_are_unavailable(self):
  _,rows,matrix=self.data();matrix.loc[(matrix.CONCEPT_ID=='2001')&(matrix.HERITAGE=='condition_occurrence')&(matrix.cluster=='C1'),'prevalence']=np.nan
  duplicate=matrix.loc[(matrix.CONCEPT_ID=='2003')&(matrix.ABSTRACTION_LEVEL==1)&(matrix.cluster=='C1')].copy();duplicate.time_median+=100
  matrix=pd.concat([matrix,duplicate],ignore_index=True)
  fig=create_trajectory_plot_from_summary(dict(optimal_cluster_count=2,cluster_counts={'C1':60,'C2':40}),matrix,{'mixed':rows},{'2001','2003'})
  c1={identity(r):r for r in fig.layout.meta['trajectory_columns']['C1']}
  for row in rows:
   if row['HERITAGE']=='condition_occurrence' or row['ABSTRACTION_LEVEL']==1:
    if identity(row) in c1:self.assertIsNone(c1[identity(row)]['prevalence'])

 def test_legacy_missing_scope_is_used_only_for_an_unambiguous_displayed_family(self):
  _,rows,matrix=self.data();legacy=matrix.drop(columns=['HERITAGE','ABSTRACTION_LEVEL'])
  allfig=create_trajectory_plot_from_summary(dict(optimal_cluster_count=2),legacy,{'mixed':rows},{'2001','2003'})
  self.assertFalse(allfig.data);self.assertNotIn('trajectory_columns',allfig.layout.meta or {})
  single=rows[:1];one=legacy.loc[legacy.CONCEPT_ID.eq('2001')].drop_duplicates('cluster').copy()
  fig=create_trajectory_plot_from_summary(dict(optimal_cluster_count=2),one,{'condition_occurrence':single},{'2001'})
  self.assertEqual(len(fig.layout.meta['trajectory_columns']['Overall']),1)

 def test_patient_fallback_has_exact_scope_nth_rank_role_and_assignment_denominators(self):
  patients,rows,_=self.data('2');controls=patients.copy();controls.COHORT_DEFINITION_ID='control';controls.TIME_TO_EVENT=controls.TIME_TO_EVENT.map(lambda value:[900])
  patients=pd.concat([patients,patients,controls],ignore_index=True)
  before=patients.copy(deep=True);original_rows=copy.deepcopy(rows)
  clustering=dict(optimal_cluster_count=2,patient_assignments=self.assignments.to_dict('records'))
  fig=create_trajectory_plot(clustering,patients,{'mixed':rows},{'2001','2003'},occurrence_mode='2')
  expected={}
  for row in rows:
   source=patients.loc[patients.COHORT_DEFINITION_ID.eq('target')&patients.CONCEPT_ID.eq(row['CONCEPT_ID'])&patients.HERITAGE.eq(row['HERITAGE'])&patients.ABSTRACTION_LEVEL.eq(row['ABSTRACTION_LEVEL'])].drop_duplicates('PERSON_ID')
   expected[identity(row)]=(float(np.median([v[0] for v in source.TIME_TO_EVENT])),len(source))
  for row in fig.layout.meta['trajectory_columns']['Overall']:
   median,count=expected[identity(row)];self.assertEqual(row['median'],median);self.assertEqual(row['prevalence'],count)
  pd.testing.assert_frame_equal(before,patients);self.assertEqual(rows,original_rows)

if __name__=='__main__':unittest.main()
