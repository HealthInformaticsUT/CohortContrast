"""Concurrent cold reads should behave like the existing warm cache reuse."""
import collections
import concurrent.futures
import os
from pathlib import Path
import pickle
import sys
import tempfile
import threading
import time
import unittest
from unittest.mock import patch

import numpy as np
import pandas as pd
import diskcache

sys.path.insert(0,str(Path(__file__).resolve().parents[2]/'inst/python'))
from data import cache
from test_comparison_views import write_bundle


def prototype(reader):
    guard=threading.Lock();locks={}
    def read(study_name,data_dir,disk_cache=None,force_reload=False):
        key=cache._compute_memory_key(study_name,data_dir)
        with guard:lock=locks.setdefault(key,threading.RLock())
        with lock:return reader(study_name,data_dir,disk_cache,force_reload)
    return read


class CacheSingleFlightTests(unittest.TestCase):
    def setUp(self):
        temporary=tempfile.TemporaryDirectory();self.addCleanup(temporary.cleanup)
        self.root=Path(temporary.name);self.other=self.root/'other';self.other.mkdir()
        self.signature='a';self.version=1;self.loads=0
        self.records={};self.calls=collections.Counter();self.guard=threading.Lock()
        self.decode_started=None;self.decode_release=None;self.failure=None
        self.original_cache=cache._in_memory_cache;self.original_signatures=cache._in_memory_signatures
        cache._in_memory_cache={};cache._in_memory_signatures={}
        self.addCleanup(lambda:setattr(cache,'_in_memory_cache',self.original_cache))
        self.addCleanup(lambda:setattr(cache,'_in_memory_signatures',self.original_signatures))
        for name,value in [('resolve_study_path',lambda root,study:(self.root,dict(study=study.split('/')[0],occurrence_mode=study.split('/')[2]))),
                           ('_compute_study_signature',lambda path:self.signature),('load_parquet_files',self.load)]:
            mocked=patch.object(cache,name,side_effect=value);mocked.start();self.addCleanup(mocked.stop)
        self.reader=(prototype(cache.get_or_load_parquet_data) if os.environ.get('COHORTCONTRAST_SINGLEFLIGHT_PROTOTYPE')=='1'
                     else cache.get_or_load_parquet_data)
        self.study='study/occurrences/2/comparisons/matched'

    def payload(self):
        return {'frame':pd.DataFrame({'value':[self.version,self.version+1],
            'TIME_TO_EVENT':[np.array([1.]),np.array([1.])]})}

    def get(self,key):
        with self.guard:
            self.calls[key]+=1;first=sum(self.calls.values())==1
        if self.failure is not None:
            error,self.failure=self.failure,None;raise error
        if first and self.decode_started is not None:
            self.decode_started.set();self.decode_release.wait(3)
        time.sleep(.04)
        return pickle.loads(self.records.get(key,pickle.dumps(dict(data=self.payload(),signature='a'))))

    def set(self,key,value,**kwargs):self.records[key]=pickle.dumps(value)

    def load(self,*args,**kwargs):self.loads+=1;return self.payload()

    def test_three_concurrent_readers_decode_once_and_share_existing_warm_payload(self):
        barrier=threading.Barrier(3)
        def call(_):barrier.wait();return self.reader(self.study,self.root,self)
        with concurrent.futures.ThreadPoolExecutor(3) as pool:values=list(pool.map(call,range(3)))
        self.assertEqual(sum(self.calls.values()),1)
        self.assertTrue(all(value is values[0] for value in values))
        self.assertIs(self.reader(self.study,self.root,self),values[0])
        frame=values[0]['frame'];self.assertIsNot(frame.TIME_TO_EVENT.iloc[0],frame.TIME_TO_EVENT.iloc[1])
        frame.TIME_TO_EVENT.iloc[0][0]=42
        self.assertEqual(frame.TIME_TO_EVENT.iloc[1][0],1)
        self.assertEqual(self.reader(self.study,self.root,self)['frame'].TIME_TO_EVENT.iloc[0][0],42)

    def test_namespaces_comparisons_and_occurrences_keep_separate_payloads(self):
        studies=[self.study,'study/occurrences/all/comparisons/matched','study/occurrences/2/comparisons/self']
        values=[self.reader(study,self.root,self) for study in studies]
        values.append(self.reader(self.study,self.other,self))
        self.assertEqual(len({id(value) for value in values}),4)
        self.assertEqual(len(self.calls),4)

    def test_force_reload_still_loads_each_time_and_refreshes_warm_reuse(self):
        first=self.reader(self.study,self.root,self)
        for version in (2,3):
            self.version=version
            loaded=self.reader(self.study,self.root,self,force_reload=True)
            self.assertEqual(loaded['frame'].value.iloc[0],version)
            self.assertIs(self.reader(self.study,self.root,self),loaded)
        self.assertEqual(self.loads,2)
        self.assertEqual(sum(self.calls.values()),1)
        self.assertEqual(first['frame'].value.iloc[0],1)

    def test_signature_is_rechecked_after_waiting_for_another_cold_reader(self):
        self.decode_started=threading.Event();self.decode_release=threading.Event()
        with concurrent.futures.ThreadPoolExecutor(2) as pool:
            first=pool.submit(self.reader,self.study,self.root,self)
            self.assertTrue(self.decode_started.wait(2))
            self.signature='b';self.version=2
            second=pool.submit(self.reader,self.study,self.root,self)
            self.decode_release.set();first.result();current=second.result()
        self.assertEqual(current['_source_signature'],'b')
        self.assertEqual(current['frame'].value.iloc[0],2)
        self.assertIs(self.reader(self.study,self.root,self),current)

    def test_interrupted_decode_releases_the_key_for_a_retry(self):
        self.failure=KeyboardInterrupt('synthetic interrupted decode')
        with self.assertRaises(KeyboardInterrupt):self.reader(self.study,self.root,self)
        result=self.reader(self.study,self.root,self)
        self.assertEqual(result['frame'].value.tolist(),[1,2])


class SummaryCacheSingleFlightTests(unittest.TestCase):
    def test_real_summary_bundle_loads_once_and_preserves_exact_summary_frames(self):
        with tempfile.TemporaryDirectory() as temporary:
            root=Path(temporary);write_bundle(root/'summary','summary')
            disk=diskcache.Cache(str(root/'cache'))
            self.addCleanup(disk.close)
            original=cache.load_parquet_files;count=[];barrier=threading.Barrier(3)
            def physical(*args,**kwargs):
                count.append(1);time.sleep(.04);return original(*args,**kwargs)
            reader=(prototype(cache.get_or_load_parquet_data) if os.environ.get('COHORTCONTRAST_SINGLEFLIGHT_PROTOTYPE')=='1'
                    else cache.get_or_load_parquet_data)
            def call(_):barrier.wait();return reader('summary/occurrences/all/comparisons/matched',root,disk)
            with patch.object(cache,'_in_memory_cache',{}),patch.object(cache,'_in_memory_signatures',{}),\
                 patch.object(cache,'load_parquet_files',side_effect=physical):
                with concurrent.futures.ThreadPoolExecutor(3) as pool:values=list(pool.map(call,range(3)))
            self.assertEqual(len(count),1)
            self.assertTrue(all(value is values[0] for value in values))
            self.assertEqual(values[0]['_mode'],'summary')
            expected=original(root/'summary',comparison='matched',occurrence='all')
            for name in ['concept_summaries','ordinal_summaries']:
                if name in expected:
                    pd.testing.assert_frame_equal(values[0][name],expected[name],check_exact=True)


if __name__=='__main__':unittest.main()
