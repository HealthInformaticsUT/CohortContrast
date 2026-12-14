"""Unsaved state must cross fresh workers without being persisted."""
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest
import uuid

sys.path.insert(0,str(Path(__file__).resolve().parents[2]/'inst/python'))
from data.working_memory import MemoryCache


class WorkingMemoryTests(unittest.TestCase):
    def test_comparator_named_target_does_not_replace_shared_target_role(self):
        from data.incremental_mapping import role_paths
        root=Path('/source')
        paths=role_paths(root,{'comparisons':[{'name':'target','path':'comparisons/target'}]})
        self.assertEqual(paths['target'],root/'target/data_patients.parquet')
        self.assertEqual(paths['comparison:target'],root/'comparisons/target/control_data_patients.parquet')

    def test_fresh_process_reads_ram_and_disk_contains_no_edit(self):
        with tempfile.TemporaryDirectory() as directory:
            cache=MemoryCache(directory)
            cache.set('patient-edit',{'patient':'9007199254740993','changed':True})
            code="from data.working_memory import MemoryCache; import sys; c=MemoryCache(sys.argv[1]); assert c.get('patient-edit')['patient']=='9007199254740993'; c.set('worker-edit',17)"
            env=dict(os.environ,PYTHONPATH=str(Path(__file__).resolve().parents[2]/'inst/python'),PYTHONDONTWRITEBYTECODE='1')
            subprocess.run([sys.executable,'-c',code,directory],env=env,check=True,capture_output=True,timeout=15)
            self.assertEqual(cache.get('worker-edit'),17)
            self.assertEqual(list(Path(directory).iterdir()),[])

    def test_separate_viewer_cannot_restore_unsaved_state(self):
        namespace='viewer-'+uuid.uuid4().hex
        cache=MemoryCache(namespace);cache.set('edit',42)
        env=dict(os.environ,PYTHONPATH=str(Path(__file__).resolve().parents[2]/'inst/python'),PYTHONDONTWRITEBYTECODE='1')
        env.pop('CONTRAST_VIEWER_WORKING_MEMORY',None)
        subprocess.run([sys.executable,'-c',"from data.working_memory import MemoryCache; import sys; assert MemoryCache(sys.argv[1]).get('edit') is None",namespace],env=env,check=True,capture_output=True,timeout=15)
        self.assertEqual(cache.get('edit'),42)

    def test_nested_transactions_and_namespace_isolation(self):
        first=MemoryCache('first-'+uuid.uuid4().hex);second=MemoryCache('second-'+uuid.uuid4().hex)
        with first.transact():
            first.set('key',1)
            with first.transact():self.assertEqual(first.get('key'),1)
        self.assertIsNone(second.get('key'))
        self.assertEqual(list(first.iterkeys()),['key'])
        first.delete('key');self.assertIsNone(first.get('key'))


if __name__=='__main__':unittest.main()
