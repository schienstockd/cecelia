"""RESULT-REVIEW: result-2ca630b8

An Overwrite pooled SUPPORT retrain onto a name that already holds a pooled model, failing after the
new `.pt` is written but before its manifest is (any error while writing the JSON). The vault was left
with the NEW weights beside the OLD `<name>.json`, so the picker and `cleanupImages.denoise` applied
them with the old channels and arch, and no error was raised. The right result is the old pair intact.
Here the failure is a manifest that cannot be serialised.

Skipped without torch + coastal.support (the runner imports them at module scope).
"""
import importlib.util
import json
import os
import shutil
import tempfile
import unittest
from pathlib import Path

_RUNNER = (Path(__file__).resolve().parents[3]
           / 'app' / 'src' / 'tasks' / 'opticalFlow' / 'train_support_denoise_run.py')

try:
    import torch  # noqa: F401
    from coastal.support import train_support  # noqa: F401
    _HAS_TORCH = True
except Exception:
    _HAS_TORCH = False


def _load_runner():
    spec = importlib.util.spec_from_file_location('train_support_denoise_run_pair', _RUNNER)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


@unittest.skipUnless(_RUNNER.is_file(), f'runner not present at {_RUNNER}')
@unittest.skipUnless(_HAS_TORCH, 'torch + coastal.support required')
class PooledManifestPairTest(unittest.TestCase):
    def setUp(self):
        self.dir = tempfile.mkdtemp()
        self.pt = os.path.join(self.dir, 'supX.pt')
        self.json = os.path.join(self.dir, 'supX.json')
        with open(self.pt, 'w', encoding='utf-8') as f:
            f.write('OLD weights (trained on ch A)')
        with open(self.json, 'w', encoding='utf-8') as f:
            json.dump({'channels': ['A']}, f)

    def tearDown(self):
        shutil.rmtree(self.dir, ignore_errors=True)

    def test_failed_manifest_write_keeps_the_old_pair(self):
        def save_pt(p):
            with open(p, 'w', encoding='utf-8') as f:
                f.write('NEW weights (trained on ch B)')

        with self.assertRaises(TypeError):
            _load_runner().land_pooled(self.pt, os.path.join(self.dir, 'supX'), save_pt,
                                       {'channels': ['B'], 'bad': object()})
        with open(self.pt, encoding='utf-8') as f:
            self.assertEqual(f.read(), 'OLD weights (trained on ch A)')
        with open(self.json, encoding='utf-8') as f:
            self.assertEqual(json.load(f), {'channels': ['A']})
        self.assertEqual(sorted(os.listdir(self.dir)), ['supX.json', 'supX.pt'])


if __name__ == '__main__':
    unittest.main()
