"""A spawned study reader must not serialize the foreground clinical mirror."""
import json
import logging
from pathlib import Path
import sys
import tempfile
import time
import unittest
from unittest.mock import patch

import dill
import diskcache
from plotly.utils import PlotlyJSONEncoder

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / 'inst/python'))
from callbacks.data_loading import register_data_loading_callbacks
from data.occurrence_metrics import calculate_median_first_occurrence, calculate_ordinal_medians
from utils.background import SpawnDiskcacheManager
from test_comparison_views import CallbackApp, write_bundle


class NonSerializableClinicalPayload:
    def __reduce__(self):
        raise AssertionError('FOREGROUND_CLINICAL_MIRROR_SERIALIZED')


def help_content():
    return 'Help'


def unchanged(*args):
    return args[0] if args else None


class BackgroundLoaderIsolationTests(unittest.TestCase):
    def setUp(self):
        temporary = tempfile.TemporaryDirectory()
        self.addCleanup(temporary.cleanup)
        self.root = Path(temporary.name)
        self.cache = diskcache.Cache(str(self.root / 'cache'))
        self.addCleanup(self.cache.close)

    def callbacks(self, mirror):
        app = CallbackApp()
        register_data_loading_callbacks(app, data_dir=self.root, cache_store=self.cache,
            loaded_parquet_data_store=mirror, dashboard_show_state_store={},
            build_help_tab_content_fn=help_content, logger_obj=logging.getLogger(__name__),
            calculate_median_first_occurrence_fn=calculate_median_first_occurrence,
            calculate_ordinal_medians_fn=calculate_ordinal_medians,
            apply_filters_to_data_fn=unchanged,
            filter_ordinal_concepts_for_filtered_mains_fn=unchanged,
            show_ordinals_for_active_mains_fn=unchanged,
            hide_ordinals_for_active_mains_fn=unchanged)
        return app.callbacks

    def test_function_and_real_dash_job_ignore_nonserializable_foreground_payload(self):
        mirror = {'old/comparisons/matched': NonSerializableClinicalPayload()}
        callback = self.callbacks(mirror)['load_study_data']
        self.assertNotIn('loaded_parquet_data', callback.__code__.co_freevars)
        self.assertNotIn('loaded_parquet_data_store', callback.__code__.co_freevars)
        dill.dumps(callback)
        manager = SpawnDiskcacheManager(self.cache)
        job = manager.make_job_fn(callback, False)
        dill.dumps(job)
        self.assertEqual(list(mirror), ['old/comparisons/matched'])

    def test_actual_spawned_loader_keeps_welcome_result_protocol_with_parent_payload(self):
        mirror = {'old': NonSerializableClinicalPayload()}
        callback = self.callbacks(mirror)['load_study_data']
        manager = SpawnDiskcacheManager(self.cache)
        key = 'isolated-reader-welcome'
        pid = manager.call_job_fn(key, manager.make_job_fn(callback, False),
                                  [None, None, None, None, None, None], {})
        self.addCleanup(manager.terminate_job, pid)
        deadline = time.monotonic() + 20
        while time.monotonic() < deadline and not manager.result_ready(key):
            time.sleep(.02)
        self.assertTrue(manager.result_ready(key))
        value = manager.get_result(key, pid)
        self.assertEqual(set(value), {'study', 'table', 'dashboard', 'trigger', 'mode'})
        for field in ('study', 'dashboard', 'trigger', 'mode'):
            self.assertIsNone(value[field])
        self.assertEqual(list(mirror), ['old'])

    def test_patient_and_summary_results_use_a_local_mirror_and_preserve_rows(self):
        from callbacks.common import load_study_parquet_data
        shared = {'old': NonSerializableClinicalPayload()}
        callback = self.callbacks(shared)['load_study_data']
        clean = self.callbacks({})['load_study_data']
        observed = []
        def read(study, data_dir, cache, mirror):
            observed.append(mirror)
            self.assertIsNot(mirror, shared)
            return load_study_parquet_data(study, data_dir, cache, mirror)
        with patch('callbacks.data_loading.load_study_parquet_data', side_effect=read):
            for mode in ('patient', 'summary'):
                write_bundle(self.root / mode, mode)
                key = mode + '/comparisons/matched'
                args = (key, [0, 100], [0, 100], None, [], 'session')
                loaded = callback(*args)
                reference = clean(*args)
                for field in ('study', 'dashboard', 'mode'):
                    self.assertEqual(json.dumps(loaded[field], cls=PlotlyJSONEncoder, sort_keys=True),
                                     json.dumps(reference[field], cls=PlotlyJSONEncoder, sort_keys=True))
                self.assertEqual(json.dumps(loaded['table'], cls=PlotlyJSONEncoder, sort_keys=True),
                                 json.dumps(reference['table'], cls=PlotlyJSONEncoder, sort_keys=True))
        self.assertEqual(list(shared), ['old'])
        self.assertEqual(len({id(value) for value in observed}), 4)


if __name__ == '__main__':
    unittest.main()
