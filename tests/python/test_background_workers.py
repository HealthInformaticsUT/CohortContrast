"""Spawned Dash jobs preserve protocol and never inherit active SQLite handles."""
import os
from pathlib import Path
import sys
import tempfile
import threading
import time
import unittest
import uuid

import diskcache
import multiprocess
from dash import ctx

sys.path.insert(0, os.environ.get('COHORTCONTRAST_PYTHON', str(Path(__file__).resolve().parents[2] / 'inst/python')))
from utils.background import SpawnDiskcacheManager
from data.study_drafts import StudyDraftRegistry


class BackgroundWorkerTests(unittest.TestCase):
    def setUp(self):
        self.temporary = tempfile.TemporaryDirectory(prefix='cc-background-workers-')
        self.addCleanup(self.temporary.cleanup)
        self.cache = diskcache.Cache(str(Path(self.temporary.name) / 'cache'))
        self.addCleanup(self.cache.close)
        self.manager = SpawnDiskcacheManager(self.cache)
        self.jobs = []
        self.addCleanup(self.cleanup_jobs)

    def cleanup_jobs(self):
        for pid in self.jobs:
            self.manager.terminate_job(pid)

    def launch(self, callback, arguments, progress=False, context=None):
        key = 'qa-' + uuid.uuid4().hex
        function = self.manager.make_job_fn(callback, progress)
        pid = self.manager.call_job_fn(key, function, arguments, context or {})
        self.assertIsInstance(pid, int)
        self.assertNotEqual(pid, os.getpid())
        self.jobs.append(pid)
        return key, pid

    def ready(self, key):
        deadline = time.monotonic() + 20
        while time.monotonic() < deadline:
            if self.manager.result_ready(key):
                return
            time.sleep(.02)
        self.fail('Spawned callback did not publish its result before the deadline.')

    def test_real_nested_job_context_progress_result_and_global_start_method(self):
        original = multiprocess.get_start_method()
        offset = 3
        def callback(set_progress, value):
            set_progress({'phase': 'working'})
            return {'value': value + offset, 'trigger': ctx.triggered_id,
                    'method': multiprocess.get_start_method(), 'pid': os.getpid()}
        key, pid = self.launch(callback, [7], progress=True,
            context={'triggered_inputs': [{'prop_id': 'control.value', 'value': 7}]})
        self.ready(key)
        self.assertEqual(self.manager.get_progress(key), [{'phase': 'working'}])
        result = self.manager.get_result(key, pid)
        self.assertEqual(result, {'value': 10, 'trigger': 'control', 'method': 'spawn', 'pid': pid})
        self.assertEqual(multiprocess.get_start_method(), original)
        self.assertFalse(self.manager.result_ready(key))

    def test_callback_error_uses_Dash_error_protocol(self):
        def callback(value):
            raise ValueError('Expected test failure: ' + value)
        key, pid = self.launch(callback, {'value': 'safe'})
        self.ready(key)
        result = self.manager.get_result(key, pid)
        self.assertEqual(result['background_callback_error']['msg'], 'Expected test failure: safe')
        self.assertIn('ValueError', result['background_callback_error']['tb'])

    def test_existing_job_cancellation_still_terminates_spawned_worker(self):
        def callback(set_progress):
            set_progress('running')
            time.sleep(20)
            return 'should not finish'
        key, pid = self.launch(callback, [], progress=True)
        deadline = time.monotonic() + 20
        progress = None
        while progress is None and time.monotonic() < deadline:
            progress = self.manager.get_progress(key)
            if progress is None:
                time.sleep(.02)
        self.assertEqual(progress, ['running'])
        self.manager.terminate_job(pid)
        self.assertFalse(self.manager.job_running(pid))
        self.assertFalse(self.manager.result_ready(key))

    def test_concurrent_parent_registry_writes_do_not_deadlock_spawned_jobs(self):
        registry = StudyDraftRegistry(self.cache, Path(self.temporary.name) / 'data')
        self.addCleanup(registry.cache.close)
        registry.touch('parent')
        stop = threading.Event()
        errors = []
        def writer():
            while not stop.is_set():
                try:
                    registry.touch('parent')
                    self.cache.set('parent-write', time.time())
                except Exception as error:
                    errors.append(str(error))
                    return
                time.sleep(.001)
        threads = [threading.Thread(target=writer, daemon=True) for _ in range(3)]
        for thread in threads:
            thread.start()
        def callback(value):
            registry.touch('child-' + str(value))
            return {'value': value, 'method': multiprocess.get_start_method()}
        try:
            jobs = [self.launch(callback, [value]) for value in range(3)]
            for value, (key, pid) in enumerate(jobs):
                self.ready(key)
                self.assertEqual(self.manager.get_result(key, pid), {'value': value, 'method': 'spawn'})
        finally:
            stop.set()
            for thread in threads:
                thread.join(3)
        self.assertFalse(errors)
        self.assertTrue(all(not thread.is_alive() for thread in threads))


if __name__ == '__main__':
    unittest.main(verbosity=2)
