"""Explicit Overlap coverage is complete or fails before touching saved output."""
import copy,hashlib,json,os
from pathlib import Path
import sys,tempfile,unittest
from unittest.mock import patch
import numpy as np
import pandas as pd
sys.path.insert(0,os.environ.get('COHORTCONTRAST_PYTHON',str(Path(__file__).resolve().parents[2]/'inst/python')))
from precompute import summarize
from data.loader import load_parquet_files,load_clustering_file
from data.occurrences import occurrence_number
from callbacks.plot_tabs import register_plot_tab_callbacks
from test_overlap_coverage import write_source,CallbackApp


def diagonal(frame):
 mask=frame.concept_id_1.eq(frame.concept_id_2)
 for name in ('occurrence','heritage','abstraction_level'):
  a,b=f'{name}_1',f'{name}_2'
  if a in frame and b in frame:mask &= frame[a].eq(frame[b]) | frame[a].isna() & frame[b].isna()
 return mask


def hashes(folder):
 return {str(path.relative_to(folder)):hashlib.sha256(path.read_bytes()).hexdigest() for path in folder.rglob('*') if path.is_file()}

class OverlapSelectionTests(unittest.TestCase):
 def setUp(self):
  self.tmp=tempfile.TemporaryDirectory(prefix='cc-overlap-options-');self.addCleanup(self.tmp.cleanup);self.root=Path(self.tmp.name)
  self.source=self.root/'patient_source';write_source(self.source)
  self.matrix=pd.DataFrame({'A':[1]*20+[0]*80,'B':[1]*50+[0]*50},index=[str(i) for i in range(100)])
  self.presence={('A',None):set(self.matrix.index[:20]),('B',None):set(self.matrix.index[:50]),('A',1):set(self.matrix.index[:20]),('A',2):set(self.matrix.index[:10]),('A',3):set(self.matrix.index[:3])}

 def generate(self,**kwargs):
  return summarize.precompute_study_summary(str(self.source),str(self.root/kwargs.pop('folder','summary')),
   cluster_k_values=kwargs.pop('cluster_k_values',[2]),concept_limit=2,min_cell_count=5,
   preserve_target_population=True,generator_tables=kwargs.pop('generator_tables',False),**kwargs)

 def test_options_validate_before_reads_or_output_and_normalize_without_mutation(self):
  bad=[dict(overlap_concept_limit=v) for v in (0,-1,True,np.bool_(False),1.5,np.nan,np.inf,'500')]
  bad += [dict(overlap_occurrences=v) for v in ([0],[11],[-1],[True],[1,np.nan],[1.5],['1'],np.array([[1]]),'1,2')]
  with patch.object(summarize.pd,'read_parquet',side_effect=AssertionError('invalid options read input')):
   for kwargs in bad:
    with self.subTest(kwargs=kwargs),self.assertRaises(ValueError):self.generate(**kwargs)
  self.assertFalse((self.root/'summary').exists())
  ranks=[3,1,3,2];before=ranks[:]
  self.assertEqual(summarize.validate_overlap_options(2**80,ranks),(2**80,[1,2,3]))
  self.assertEqual(ranks,before)
  self.assertEqual(summarize.validate_overlap_options(None,[]),(None,[]))
  self.assertEqual(summarize.validate_overlap_options(500.,np.array([2,1])),(500,[1,2]))

 def test_auto_cap_and_unlimited_keep_old_counts_but_unlimited_contains_all_pairs(self):
  capped=summarize.compute_pairwise_overlap_vectorized(self.matrix,list(self.matrix),None,5,self.presence,overlap_concept_limit=2)
  full=summarize.compute_pairwise_overlap_vectorized(self.matrix,list(self.matrix),None,5,self.presence,overlap_concept_limit=None)
  self.assertEqual(len(capped.loc[diagonal(capped)]),5)
  self.assertEqual(len(capped.loc[~diagonal(capped)]),1)
  self.assertEqual(len(full.loc[~diagonal(full)]),10)
  coverage=capped.attrs['pairwise_coverage']
  self.assertEqual((coverage['selection'],coverage['limit'],coverage['truncated'],coverage['requested_complete']),('auto',2,True,False))
  self.assertEqual(coverage['effective_occurrences'],[])
  self.assertEqual(coverage['uncomputed_pairs'],9)
  self.assertEqual(coverage['excluded_by_selection'],0)
  self.assertTrue(full.attrs['pairwise_coverage']['complete']);self.assertIsNone(full.attrs['pairwise_coverage']['limit'])
  columns=['concept_id_1','concept_id_2','occurrence_1','occurrence_2','jaccard','phi_correlation','co_occurrence','union','group']
  a=capped.loc[~diagonal(capped),columns].reset_index(drop=True)
  b=full.loc[~diagonal(full)&full.occurrence_1.isna()&full.occurrence_2.isna(),columns].reset_index(drop=True)
  pd.testing.assert_frame_equal(a,b,check_exact=True)

 def test_explicit_main_plus_requested_ranks_preserves_every_diagonal_and_actual_privacy(self):
  table=summarize.compute_pairwise_overlap_vectorized(self.matrix,list(self.matrix),None,5,self.presence,overlap_concept_limit=4,overlap_occurrences=[2,1,1])
  self.assertEqual(len(table.loc[diagonal(table)]),5)
  off=table.loc[~diagonal(table)]
  self.assertEqual(len(off),6)
  self.assertTrue(off.occurrence_1.dropna().isin([1,2]).all() and off.occurrence_2.dropna().isin([1,2]).all())
  coverage=table.attrs['pairwise_coverage']
  self.assertEqual((coverage['selection'],coverage['requested_occurrences'],coverage['effective_occurrences']),('explicit',[1,2],[1,2]))
  self.assertTrue(coverage['requested_complete']);self.assertFalse(coverage['truncated']);self.assertFalse(coverage['complete'])
  self.assertEqual((coverage['excluded_by_selection'],coverage['required_count'],coverage['uncomputed_pairs']),(1,4,4))
  rare=table.loc[diagonal(table)&table.occurrence_1.eq(3)].iloc[0]
  self.assertEqual(rare.patient_count,5);self.assertTrue(pd.isna(rare.patient_count_permitted))
  rare_pairs=summarize.compute_pairwise_overlap_vectorized(self.matrix,list(self.matrix),None,5,self.presence,overlap_concept_limit=None,overlap_occurrences=[3])
  protected=rare_pairs.loc[~diagonal(rare_pairs)&(rare_pairs.occurrence_1.eq(3)|rare_pairs.occurrence_2.eq(3))]
  self.assertTrue(protected.overlap_coefficient.isna().all());self.assertTrue(protected.smaller_concept_count.isna().all())

 def test_main_only_is_distinct_from_auto_and_absent_rank_is_not_invented(self):
  main=summarize.compute_pairwise_overlap_vectorized(self.matrix,list(self.matrix),None,5,self.presence,overlap_occurrences=[])
  self.assertEqual(len(main.loc[~diagonal(main)]),1);self.assertEqual(len(main.loc[diagonal(main)]),5)
  self.assertEqual(main.attrs['pairwise_coverage']['requested_occurrences'],[])
  self.assertEqual(main.attrs['pairwise_coverage']['excluded_by_selection'],3)
  absent=summarize.compute_pairwise_overlap_vectorized(self.matrix,list(self.matrix),None,5,self.presence,overlap_occurrences=[10])
  self.assertEqual(absent.attrs['pairwise_coverage']['unavailable_occurrences'],[10])
  self.assertEqual(absent.attrs['pairwise_coverage']['effective_occurrences'],[])
  self.assertTrue(absent.attrs['pairwise_coverage']['requested_complete'])

 def test_capacity_failure_preserves_existing_complete_folder_and_does_not_create_new_parent(self):
  self.generate(generator_tables=True)
  folder=self.root/'summary';(folder/'summary.csv').write_text('study,target_patients,control_patients,chi2y_count\nsummary,100,0,6\n')
  before=hashes(folder)
  for jobs in (1,2):
   with self.subTest(jobs=jobs),self.assertRaisesRegex(ValueError,'needs 12 concept rows.*overlap_concept_limit=11.*Inf in R / None in Python'):
    self.generate(overlap_concept_limit=11,overlap_occurrences=[1],cluster_k_values=[2,3],max_parallel_jobs=jobs)
   self.assertEqual(hashes(folder),before)
  absent=self.root/'new_parent'/'summary'
  with self.assertRaises(ValueError):self.generate(folder='new_parent/summary',overlap_concept_limit=5,overlap_occurrences=[])
  self.assertFalse(absent.parent.exists())

 def test_explicit_success_preflight_fits_once_per_k_and_preserves_every_model_statistic(self):
  with patch.object(summarize,'cluster_patient_features',wraps=summarize.cluster_patient_features) as fitting:
   selected=self.generate(folder='explicit',overlap_concept_limit=12,overlap_occurrences=[1],cluster_k_values=[2,3])
   self.assertEqual(fitting.call_count,2)
  baseline=self.generate(folder='default',cluster_k_values=[2,3])
  for k in (2,3):
   self.assertEqual(selected['metadata']['clustering'][k]['cluster_sizes'],baseline['metadata']['clustering'][k]['cluster_sizes'])
   a=pd.read_parquet(self.root/f'explicit/clustering_k{k}_summary.parquet');b=pd.read_parquet(self.root/f'default/clustering_k{k}_summary.parquet')
   pd.testing.assert_frame_equal(a,b,check_exact=True)
  self.assertEqual(selected['metadata']['overlap_coverage'],{'concept_limit':12,'occurrences':[1]})

 def test_threaded_and_sequential_full_key_exports_are_exact_and_numbered_view_stays_numbered(self):
  first=self.generate(folder='sequential',overlap_concept_limit=None,overlap_occurrences=[1,2],cluster_k_values=[2,3],max_parallel_jobs=1)
  second=self.generate(folder='threaded',overlap_concept_limit=None,overlap_occurrences=[2,1,1],cluster_k_values=[2,3],max_parallel_jobs=2)
  for k in (2,3):
   for suffix in ('summary','pairwise_overlap'):
    a=pd.read_parquet(self.root/f'sequential/clustering_k{k}_{suffix}.parquet');b=pd.read_parquet(self.root/f'threaded/clustering_k{k}_{suffix}.parquet')
    pd.testing.assert_frame_equal(a,b,check_exact=True);self.assertEqual(a.attrs,b.attrs)
  numbered=self.generate(folder='second',occurrence_mode='2',overlap_concept_limit=6,overlap_occurrences=[1])
  table=pd.read_parquet(self.root/'second/clustering_k2_pairwise_overlap.parquet')
  self.assertTrue(table.occurrence_1.eq(2).all() and table.occurrence_2.eq(2).all())
  self.assertEqual(table.attrs['pairwise_coverage']['effective_occurrences'],[2]);self.assertTrue(table.attrs['pairwise_coverage']['requested_complete'])
  self.assertEqual(table.attrs['pairwise_coverage']['excluded_by_selection'],0)

 def test_real_producer_loader_and_registered_ui_distinguish_selected_ranks_and_unlimited(self):
  self.generate(folder='explicit',overlap_concept_limit=12,overlap_occurrences=[1])
  self.generate(folder='unlimited',overlap_concept_limit=None)
  app=CallbackApp();register_plot_tab_callbacks(app,data_dir=self.root,cache_store=None,loaded_parquet_data_store={},normalize_concept_id_fn=str)
  loaded=load_parquet_files(self.root/'explicit')
  base=loaded['concept_summaries'];ordinal=loaded['ordinal_summaries']
  base=base.loc[base.CONCEPT_ID.eq('3')&base.HERITAGE.eq('procedure_occurrence')&base.ABSTRACTION_LEVEL.eq(-1)]
  ordinal=ordinal.loc[ordinal.CONCEPT_ID.eq('3')&ordinal.HERITAGE.eq('procedure_occurrence')&ordinal.ABSTRACTION_LEVEL.eq(-1)&ordinal.OCCURRENCE.isin([1,2])]
  rows=[dict(row,_show=True) for row in pd.concat([base,ordinal],ignore_index=True).to_dict('records')]
  self.assertEqual(len(rows),3)
  before=copy.deepcopy(rows)
  callback=app.callbacks['update_overlap_plot']
  ui=callback(dict(optimal_cluster_count=2),1,rows,'overall','combined',None,'overlap','explicit','summary')
  pairs=ui.children[-1].data
  self.assertEqual(sum(pair['Availability']=='Available' for pair in pairs),1)
  self.assertEqual(sum(pair['Availability']=='Not computed in saved summary' for pair in pairs),2)
  self.assertEqual(ui.children[0].figure.layout.meta['overlap_not_computed_concepts'],0)
  self.assertIn('Other occurrence rows were not requested',str(ui));self.assertNotIn('limited to',str(ui))
  full=callback(dict(optimal_cluster_count=2),2,rows,'overall','combined',None,'overlap','unlimited','summary')
  self.assertTrue(all(pair['Availability']=='Available' for pair in full.children[-1].data))
  self.assertNotIn('limited to',str(full));self.assertNotIn('not requested',str(full))
  pd.testing.assert_frame_equal(pd.DataFrame(rows),pd.DataFrame(before),check_exact=True)
  metadata=json.loads((self.root/'unlimited/metadata.json').read_text())
  self.assertEqual(metadata['overlap_coverage'],{'concept_limit':None,'occurrences':None})
  self.assertNotIn('Infinity',json.dumps(metadata))

if __name__=='__main__':unittest.main()
