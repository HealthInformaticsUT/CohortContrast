"""Dash's real spawned result/progress protocol, without disk-backed values."""
import os
from pathlib import Path
import sys
import tempfile
import time
import unittest
import uuid
from unittest.mock import patch

import dill
import diskcache
from dash import ctx
from dash.exceptions import PreventUpdate

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "inst/python"))
from utils.background import MemoryBackgroundCache, SpawnDiskcacheManager


class CannotSerialize:
    def __reduce__(self):
        raise AssertionError("RAW_WORKING_MEMORY_CAPTURED")


class RamBackgroundResultTests(unittest.TestCase):
    def setUp(self):
        self.cache = MemoryBackgroundCache()
        self.manager = SpawnDiskcacheManager(self.cache)
        self.jobs = []
        self.addCleanup(self.cleanup)

    def cleanup(self):
        for job in self.jobs:
            self.manager.terminate_job(job)
        for key in self.cache.memory.iterkeys():
            self.cache.delete(key)

    def launch(self, callback, args=(), progress=False):
        key = uuid.uuid4().hex
        job = self.manager.call_job_fn(key, self.manager.make_job_fn(callback, progress), args,
            {"triggered_inputs": [{"prop_id": "edited-study.data", "value": "mapped"}]})
        self.jobs.append(job)
        return key, job

    def ready(self, key):
        for _ in range(1000):
            if self.manager.result_ready(key):
                return
            time.sleep(.02)
        self.fail("RAM-backed spawned callback did not finish")

    def test_adapter_never_initializes_diskcache_or_creates_value_files(self):
        with tempfile.TemporaryDirectory() as temporary, \
             patch.object(diskcache.Cache, "__init__", side_effect=AssertionError("SQLite initialized")):
            before = list(Path(temporary).rglob("*"))
            cache = MemoryBackgroundCache()
            cache.set("edited", {"rows": [{"CONCEPT_ID": "-9007199254740993"}], "payload": "x" * 100000})
            self.assertEqual(cache.get("edited")["rows"][0]["CONCEPT_ID"], "-9007199254740993")
            self.assertEqual(before, list(Path(temporary).rglob("*")))
            cache.delete("edited")

    def test_local_default_identity_and_updated_properties_are_preserved(self):
        marker = object()
        self.assertIs(self.cache.get("missing", marker), marker)
        self.assertIs(self.manager.get_result("missing", None), self.manager.UNDEFINED)
        self.assertEqual(self.manager.get_updated_props("missing"), {})
        self.cache.set("none", None)
        self.assertIsNone(self.cache.get("none", marker))
        self.cache.set("test-set_props", {"dashboard": {"children": "Edited"}})
        self.assertEqual(self.manager.get_updated_props("test"), {"dashboard": {"children": "Edited"}})
        self.assertEqual(self.manager.get_updated_props("test"), {})

    def test_namespace_only_serialization_ignores_proxy_and_threadlocal_payloads(self):
        self.cache.memory.local.payload = CannotSerialize()
        self.cache.set("current", {"changed": True})
        state = self.cache.__getstate__()
        self.assertEqual(state, {"namespace": self.cache.namespace})
        encoded = dill.dumps(self.cache)
        self.assertLess(len(encoded), 2048)
        restored = dill.loads(encoded)
        self.assertEqual(restored.get("current"), {"changed": True})
        callback = lambda value: value
        dill.dumps(self.manager.make_job_fn(callback, False))

    def test_real_spawned_job_keeps_context_progress_result_and_cleanup(self):
        def callback(set_progress, rows):
            set_progress({"stage": "edited"})
            return {"rows": rows, "trigger": ctx.triggered_id, "pid": os.getpid()}
        rows = [{"CONCEPT_ID": "-9007199254740993", "OCCURRENCE": 2, "prevalence": .75}]
        key, job = self.launch(callback, [rows], progress=True)
        self.ready(key)
        self.assertEqual(self.manager.get_progress(key), [{"stage": "edited"}])
        self.assertEqual(self.manager.get_result(key, job), {"rows": rows, "trigger": "edited-study", "pid": job})
        self.assertFalse(self.manager.result_ready(key))

    def test_errors_preventupdate_and_cancellation_keep_dash_protocol(self):
        def failure():
            raise ValueError("controlled callback error")
        key, job = self.launch(failure)
        self.ready(key)
        self.assertEqual(self.manager.get_result(key, job)["background_callback_error"]["msg"], "controlled callback error")
        def unchanged():
            raise PreventUpdate
        key, job = self.launch(unchanged)
        self.ready(key)
        self.assertEqual(self.manager.get_result(key, job), {"_dash_no_update": "_dash_no_update"})
        def wait_for_cancel(set_progress):
            set_progress("running")
            time.sleep(20)
            return "unexpected"
        key, job = self.launch(wait_for_cancel, progress=True)
        for _ in range(1000):
            if self.manager.get_progress(key):
                break
            time.sleep(.02)
        else:
            self.fail("No progress before cancellation")
        self.manager.terminate_job(job)
        self.assertFalse(self.manager.job_running(job))
        self.assertFalse(self.manager.result_ready(key))

    def test_namespace_isolation_and_expiry_touch_work_without_sqlite(self):
        other = MemoryBackgroundCache()
        self.cache.set("same", "edited")
        self.assertIsNone(other.get("same"))
        self.assertFalse(self.cache.touch("missing", expire=1))
        self.assertTrue(self.cache.touch("same", expire=.01))
        time.sleep(.03)
        self.assertIsNone(self.cache.get("same"))


if __name__ == "__main__":
    unittest.main()
