"""Large exact study payloads remain shareable under a bounded disk policy."""
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest
from unittest.mock import patch

import diskcache

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / 'inst/python'))
from data import cache
from data.study_drafts import StudyDraftRegistry
from data.working_memory import MemoryCache


class CacheCapacityTests(unittest.TestCase):
    def test_default_override_and_invalid_capacity_are_explicit_bounded_bytes(self):
        with patch.dict(os.environ):
            os.environ.pop('CONTRAST_VIEWER_CACHE_SIZE_BYTES', None)
            self.assertEqual(cache._configured_cache_size_bytes(), 8 * 1024 ** 3)
            for text, expected in [('1048576', 1048576), (' 0002097152 ', 2097152),
                                   ('1', 1), (str(2 ** 63 - 1), 2 ** 63 - 1)]:
                os.environ['CONTRAST_VIEWER_CACHE_SIZE_BYTES'] = text
                self.assertEqual(cache._configured_cache_size_bytes(), expected)
            for text in ('', ' ', '0', '-1', '+1', '1.0', '1e9', 'nan', 'inf', 'none',
                         'true', '１２３', str(2 ** 63), '9' * 100):
                with self.subTest(value=text):
                    os.environ['CONTRAST_VIEWER_CACHE_SIZE_BYTES'] = text
                    with self.assertRaisesRegex(ValueError, 'CONTRAST_VIEWER_CACHE_SIZE_BYTES'):
                        cache._configured_cache_size_bytes()

    def test_real_batch_cull_loses_new_entry_but_configured_single_cull_preserves_it(self):
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            old = diskcache.Cache(str(root / 'old'), size_limit=1024 ** 2)
            self.addCleanup(old.close)
            old.set('previous-view', b'a' * (600 * 1024))
            old.set('new-view', b'b' * (700 * 1024))
            self.assertIsNone(old.get('new-view'))
            with patch.object(cache, '_disk_cache', None), patch.dict(os.environ,
                    {'CONTRAST_VIEWER_CACHE_SIZE_BYTES': str(1024 ** 2)}):
                configured = cache.initialize_disk_cache(str(root / 'configured'))
            self.addCleanup(configured.close)
            configured.set('previous-view', b'a' * (600 * 1024))
            configured.set('new-view', b'b' * (700 * 1024))
            self.assertIsNone(configured.get('previous-view'))
            self.assertEqual(configured.get('new-view'), b'b' * (700 * 1024))
            self.assertEqual(configured.cull_limit, 1)
            self.assertLessEqual(configured.volume(), configured.size_limit)

    def test_main_cache_culling_and_clear_do_not_remove_private_registry_state(self):
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            with patch.object(cache, '_disk_cache', None), patch.dict(os.environ,
                    {'CONTRAST_VIEWER_CACHE_SIZE_BYTES': str(1024 ** 2)}):
                main = cache.initialize_disk_cache(str(root / 'cache'))
            self.addCleanup(main.close)
            registry = StudyDraftRegistry(main, root / 'data')
            self.addCleanup(registry.cache.close)
            self.assertIsInstance(registry.cache, MemoryCache)
            marker = b'UNSAVED_RAM_ONLY_685d3420'
            registry.cache.set(('qa', 'payload'), marker)
            registry.cache.set(('qa', 'alias'), 'retained-draft')
            registry.cache.set(('qa', 'job'), {'request_id': 'current', 'status': 'running'})
            self.assertEqual(registry.cache.eviction_policy, 'none')
            self.assertEqual(registry.cache.cull_limit, 0)
            for number in range(3):
                main.set('view-' + str(number), bytes([number]) * (700 * 1024))
            main.clear()
            self.assertEqual(registry.cache.get(('qa', 'alias')), 'retained-draft')
            self.assertEqual(registry.cache.get(('qa', 'job'))['status'], 'running')

    def test_actual_app_keeps_configured_data_cache_and_ram_background_results_separate(self):
        source = Path(cache.__file__).resolve().parents[1]
        code = "import app;from data import cache;from utils.background import MemoryBackgroundCache;import json;assert app.cache is cache._disk_cache;assert isinstance(app.app._background_manager.handle,MemoryBackgroundCache);assert app.app._background_manager.handle is not app.cache;print(json.dumps({'limit':app.cache.size_limit,'cull':app.cache.cull_limit}))"
        with tempfile.TemporaryDirectory() as temporary:
            environment = dict(os.environ, PYTHONPATH=str(source), PYTHONDONTWRITEBYTECODE='1',
                CONTRAST_VIEWER_MODE='server', CONTRAST_VIEWER_DATA_DIR=temporary,
                CONTRAST_VIEWER_LOG_FILE=str(Path(temporary) / 'viewer.log'),
                CONTRAST_VIEWER_CACHE_SIZE_BYTES='2097152')
            completed = subprocess.run([sys.executable, '-c', code], cwd=temporary, env=environment,
                                       capture_output=True, text=True, timeout=30)
            self.assertEqual(completed.returncode, 0, completed.stderr)
            settings = json.loads(completed.stdout.strip().splitlines()[-1])
            self.assertEqual(settings, {'limit': 2097152, 'cull': 1})


if __name__ == '__main__':
    unittest.main()
