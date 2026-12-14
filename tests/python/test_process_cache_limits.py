"""Process view ownership is bounded without changing payloads or disk state."""
import copy,gc,importlib.util,os,sys,tempfile,threading,unittest,weakref
from pathlib import Path
from unittest.mock import patch
import diskcache
import pandas as pd
sys.path.insert(0,str(Path(os.environ.get('COHORTCONTRAST_PYTHON',Path(__file__).resolve().parents[2]/'inst/python'))))
if os.environ.get('COHORTCONTRAST_CACHE_MODULE'):
 spec=importlib.util.spec_from_file_location('measured_cache',os.environ['COHORTCONTRAST_CACHE_MODULE']);cache=importlib.util.module_from_spec(spec);spec.loader.exec_module(cache)
else:
 from data import cache

class ProcessCacheLimitTests(unittest.TestCase):
 def setUp(self):
  self.tmp=tempfile.TemporaryDirectory();self.addCleanup(self.tmp.cleanup);self.root=Path(self.tmp.name);self.data=self.root/'data';self.data.mkdir();self.disk=diskcache.Cache(str(self.root/'cache'));self.addCleanup(self.disk.close)
  self.env=patch.dict(os.environ,{'CONTRAST_VIEWER_PROCESS_CACHE_VIEWS':'1'});self.env.start();self.addCleanup(self.env.stop)
  cache._in_memory_cache.clear();cache._in_memory_signatures.clear()
  for name in ('_process_view_lru','_complete_memory_views','_process_mirrors'):
   if hasattr(cache,name):getattr(cache,name).clear()
  cache._disk_cache=self.disk;self.payloads={};self.calls=[]
  def resolve(base,name):
   folder=Path(base)/name;folder.mkdir(parents=True,exist_ok=True)
   return folder,dict(study=name.split('/')[0],occurrence_mode='all')
  def load(folder,**kwargs):self.calls.append(str(folder));return copy.deepcopy(self.payloads[str(folder)])
  self.resolve=patch.object(cache,'resolve_study_path',side_effect=resolve);self.resolve.start();self.addCleanup(self.resolve.stop)
  self.loader=patch.object(cache,'load_parquet_files',side_effect=load);self.loader.start();self.addCleanup(self.loader.stop)
 def add(self,name,base=None,summary=False,empty=False):
  base=base or self.data;folder=Path(base)/name;folder.mkdir(parents=True,exist_ok=True)
  frame=pd.DataFrame({'value':pd.Series([],dtype='int64') if empty else [1,2],'text':pd.Series([],dtype='object') if empty else ['a','b']})
  self.payloads[str(folder)]=dict(_mode='summary',concept_summaries=frame,scalar=3,identity=str(folder)) if summary else dict(_mode='patient',data_patients=frame,data_initial=frame.copy(),scalar=3,identity=str(folder))
  return name
 def get(self,name,base=None,force=False):return cache.get_or_load_parquet_data(name,base or self.data,self.disk,force_reload=force)
 def mirror(self,base=None):return cache.ProcessViewMirror(base or self.data) if hasattr(cache,'ProcessViewMirror') else {}
 def key(self,name,base=None):return cache._compute_memory_key(name,base or self.data)
 def test_all22_sequential_views_bound_raw_and_both_mirror_owners(self):
  one=self.mirror();two=self.mirror();held=[];self.disk.set('patient-study-drafts:keep',{'edited':'unchanged'})
  for cmp in ('self','matched'):
   for mode in ('all','first',*map(str,range(2,11))):
    name=self.add(f'study/occurrences/{mode}/comparisons/{cmp}');value=self.get(name);one[name]=value;two[name]=value
    held.append(value);self.assertLessEqual(len(cache._in_memory_cache),1);self.assertEqual(list(one),[name]);self.assertEqual(list(two),[name]);self.assertIs(one[name],value);self.assertEqual(value['identity'],str(self.data/name))
  self.assertEqual(self.disk.get('patient-study-drafts:keep'),{'edited':'unchanged'});self.assertEqual(len(held),22)
  for value in held:self.assertEqual(value['data_patients'].value.tolist(),[1,2])
 def test_lru_touch_config_and_full_namespace_alias_identity(self):
  with patch.dict(os.environ,{'CONTRAST_VIEWER_PROCESS_CACHE_VIEWS':'2'}):
   a=self.add('study/occurrences/all/comparisons/self');b=self.add('study/occurrences/2/comparisons/self');c=self.add('private-alias/occurrences/2/comparisons/self')
   mirror=self.mirror();av=self.get(a);mirror[a]=av;bv=self.get(b);mirror[b]=bv;self.assertIs(mirror[a],av);self.get(c)
   self.assertIn(self.key(a),cache._in_memory_cache);self.assertNotIn(self.key(b),cache._in_memory_cache)
   other=self.root/'other';other.mkdir();self.add(a,base=other);self.get(a,base=other)
   self.assertNotEqual(self.key(a),self.key(a,other));self.assertIn(self.key(a,other),cache._in_memory_cache);self.assertLessEqual(len(cache._in_memory_cache),2)
 def test_evicted_local_payload_explicit_update_and_disk_rehydration_are_exact(self):
  a=self.add('a');b=self.add('b');mirror=self.mirror();value=self.get(a);mirror[a]=value;before=copy.deepcopy(value);self.get(b)
  pd.testing.assert_frame_equal(value['data_patients'],before['data_patients'],check_exact=True)
  value['data_patients'].loc[0,'value']=42;value['scalar']='updated';cache.update_cache(a,value,self.disk,data_dir=self.data);self.get(b);restored=self.get(a)
  self.assertEqual(restored['scalar'],'updated');pd.testing.assert_frame_equal(restored['data_patients'],value['data_patients'],check_exact=True);self.assertEqual(len(self.calls),2)
 def test_force_reload_and_signature_replacement_remove_old_mirror_owners(self):
  a=self.add('a');mirror=self.mirror();old=self.get(a);mirror[a]=old
  self.payloads[str(self.data/a)]['scalar']=4;fresh=self.get(a,force=True)
  self.assertIsNot(old,fresh);self.assertNotIn(a,mirror);self.assertEqual(old['scalar'],3);self.assertEqual(fresh['scalar'],4)
  mirror[a]=fresh;mirror[a]=old;self.assertIs(mirror[a],fresh);self.payloads[str(self.data/a)]['scalar']=5
  (self.data/a/'metadata.json').write_text('{"changed":true}')
  changed=self.get(a);self.assertEqual(changed['scalar'],5);self.assertNotIn(a,mirror);self.assertEqual(fresh['scalar'],4)
 def test_clustering_only_memory_and_disk_entries_never_satisfy_full_reads(self):
  a=self.add('a');partial={'clustering_k2_summary':pd.DataFrame({'count':[2]})};key=self.key(a);folder=self.data/a;sig=cache._compute_study_signature(folder)
  cache._in_memory_cache[key]=partial;cache._in_memory_signatures[key]=sig
  self.disk.set(cache._compute_cache_key(a,'all',self.data),{'data':partial,'signature':sig})
  result=self.get(a);self.assertIn('data_patients',result);self.assertEqual(len(self.calls),1)
 def test_standalone_clustering_stays_disk_only_and_empty_legacy_views_cache(self):
  a=self.add('a',empty=True);frame=pd.DataFrame({'count':[2]})
  with patch.object(cache,'load_clustering_file',return_value=frame):
   pd.testing.assert_frame_equal(cache.get_or_load_clustering_file(a,self.data,2,disk_cache=self.disk),frame)
  self.assertNotIn(self.key(a),cache._in_memory_cache);value=self.get(a);self.assertTrue(value['data_patients'].empty);self.assertIs(self.get(a),value)
  b=self.add('summary',summary=True,empty=True);summary=self.get(b);self.assertIs(self.get(b),summary);self.assertTrue(summary['concept_summaries'].empty)
 def test_late_mirror_publication_cannot_resurrect_an_evicted_payload(self):
  a=self.add('a');b=self.add('b');mirror=self.mirror();ready=threading.Event();done=threading.Event();errors=[];held={}
  def first():
   try:held['a']=self.get(a);ready.set();self.assertTrue(done.wait(2));mirror[a]=held['a']
   except Exception as exc:errors.append(exc)
  def second():
   try:self.assertTrue(ready.wait(2));held['b']=self.get(b);mirror[b]=held['b'];done.set()
   except Exception as exc:errors.append(exc);done.set()
  threads=[threading.Thread(target=first),threading.Thread(target=second)]
  for thread in threads:thread.start()
  for thread in threads:thread.join(3);self.assertFalse(thread.is_alive())
  self.assertEqual(errors,[]);self.assertEqual(list(mirror),[b]);self.assertEqual(list(cache._in_memory_cache),[self.key(b)]);self.assertEqual(held['a']['scalar'],3)
 def test_different_study_loads_and_clear_keep_complete_local_results(self):
  a=self.add('a');b=self.add('b');mirror=self.mirror();errors=[];results=[];barrier=threading.Barrier(2)
  def work(name):
   try:
    barrier.wait(2)
    for _ in range(8):
     value=self.get(name);mirror[name]=value;self.assertEqual(value['identity'],str(self.data/name));results.append(value)
     cache.clear_cache(name,self.data)
   except Exception as exc:errors.append(exc)
  threads=[threading.Thread(target=work,args=(name,)) for name in (a,b)]
  for thread in threads:thread.start()
  for thread in threads:thread.join(4);self.assertFalse(thread.is_alive())
  self.assertEqual(errors,[]);self.assertEqual(len(results),16);self.assertLessEqual(len(cache._in_memory_cache),1);self.assertLessEqual(len(mirror),1)
 def test_weak_mirror_registration_and_clear_do_not_mutate_values(self):
  a=self.add('a');mirror=self.mirror();value=self.get(a);mirror[a]=value;ref=weakref.ref(mirror) if hasattr(cache,'ProcessViewMirror') else None
  if ref is not None:
   del mirror;gc.collect();self.assertIsNone(ref())
  mirror=self.mirror();mirror[a]=value;self.disk.set('registry-keep','unchanged');cache.clear_cache(a,self.data)
  self.assertEqual(dict(mirror),{});self.assertNotIn(self.key(a),cache._in_memory_cache);self.assertEqual(value['scalar'],3);self.assertEqual(self.disk.get('registry-keep'),'unchanged')
 def test_capacity_is_positive_and_mirror_bulk_operations_cannot_bypass_admission(self):
  if not hasattr(cache,'ProcessViewMirror'):self.skipTest('Prototype API is not present in reference')
  for value in ('0','-1','1.5','none','','١'):
   with patch.dict(os.environ,{'CONTRAST_VIEWER_PROCESS_CACHE_VIEWS':value}),self.assertRaisesRegex(ValueError,'positive integer'):self.mirror()
  a=self.add('a');b=self.add('b');av=self.get(a);bv=self.get(b);mirror=self.mirror();mirror.update({a:av,b:bv});self.assertEqual(list(mirror),[b]);mirror|={a:av};self.assertEqual(list(mirror),[b]);self.assertIs(mirror.setdefault(b,None),bv)

if __name__=='__main__':unittest.main()
