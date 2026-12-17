"""How a SUPPORT (denoise) retrain replaces a model in the vault — `land_pooled` / `land_bundle`.

`app/src/tasks/opticalFlow/train_support_denoise_run.py`. An Overwrite retrain must leave the old
model in place until the new one is complete: a refused, failed or cancelled run used to find the
vault already emptied (the Julia target resolver deleted it before training). And one name is one
model: when the run lands, the other shape (a pooled `<name>.pt` vs a perChannel `<name>/` bundle)
goes too, without ever leaving the new `.pt` beside the old bundle, which `denoise_model_resolve`
would prefer, serving the old weights under the new name.

Skipped without torch + coastal.support (the runner imports them at module scope).
"""
import importlib.util
import json
import os
import shutil
import tempfile
import unittest
from pathlib import Path
from unittest import mock

import cecelia.utils.zarr_utils as zarr_utils

_RUNNER = (Path(__file__).resolve().parents[3]
           / 'app' / 'src' / 'tasks' / 'opticalFlow' / 'train_support_denoise_run.py')

try:
    import torch  # noqa: F401
    from coastal.support import train_support  # noqa: F401
    _HAS_TORCH = True
except Exception:
    _HAS_TORCH = False


def _load_runner():
    spec = importlib.util.spec_from_file_location('train_support_denoise_run_landing', _RUNNER)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def _write(path, data):
    with open(path, 'w', encoding='utf-8') as f:
        f.write(data)


def _read(path):
    with open(path, encoding='utf-8') as f:
        return f.read()


@unittest.skipUnless(_RUNNER.is_file(), f'runner not present at {_RUNNER}')
@unittest.skipUnless(_HAS_TORCH, 'torch + coastal.support required')
class DenoiseVaultLandingTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.runner = _load_runner()

    def setUp(self):
        self.dir = tempfile.mkdtemp()
        self.pt = os.path.join(self.dir, 'supX.pt')
        self.json = os.path.join(self.dir, 'supX.json')
        self.bundle = os.path.join(self.dir, 'supX')

    def tearDown(self):
        shutil.rmtree(self.dir, ignore_errors=True)

    def _old_bundle(self):
        os.makedirs(self.bundle)
        _write(os.path.join(self.bundle, 'a.pt'), 'old-a')
        _write(os.path.join(self.bundle, 'manifest.json'), '{"mode": "perChannel"}')

    def _old_pooled(self):
        _write(self.pt, 'old-pt')
        _write(self.json, '{"v": "old"}')

    # ── pooled ────────────────────────────────────────────────────────────

    def test_pooled_over_bundle_retires_the_bundle(self):
        self._old_bundle()
        self.runner.land_pooled(self.pt, self.bundle, lambda p: _write(p, 'new-pt'), {'v': 'new'})
        self.assertEqual(_read(self.pt), 'new-pt')
        self.assertEqual(json.loads(_read(self.json)), {'v': 'new'})
        self.assertEqual(sorted(os.listdir(self.dir)), ['supX.json', 'supX.pt'])

    def test_failed_pooled_write_keeps_the_old_bundle_and_writes_nothing(self):
        self._old_bundle()

        def boom(p):
            _write(p, 'trunc')
            raise RuntimeError('killed mid-save')

        with self.assertRaises(RuntimeError):
            self.runner.land_pooled(self.pt, self.bundle, boom, {'v': 'new'})
        self.assertEqual(_read(os.path.join(self.bundle, 'a.pt')), 'old-a')
        self.assertEqual(sorted(os.listdir(self.dir)), ['supX'])

    def test_bundle_that_cannot_move_aside_leaves_no_new_pt_beside_it(self):
        # The mixed state: new `.pt` next to the old bundle, which the resolver would serve.
        self._old_bundle()
        with mock.patch.object(zarr_utils, 'rename_store', side_effect=PermissionError('held open')):
            with self.assertRaises(PermissionError):
                self.runner.land_pooled(self.pt, self.bundle, lambda p: _write(p, 'new-pt'),
                                        {'v': 'new'})
        self.assertFalse(os.path.exists(self.pt))
        self.assertEqual(_read(os.path.join(self.bundle, 'a.pt')), 'old-a')

    # ── perChannel ────────────────────────────────────────────────────────

    def test_failed_bundle_run_keeps_the_old_model(self):
        self._old_bundle()
        self._old_pooled()

        def refuse(root):
            _write(str(root / 'b.pt'), 'half')
            raise SystemExit(1)       # the runner's slug / no-channels refusals

        with self.assertRaises(SystemExit):
            self.runner.land_bundle(self.pt, self.bundle, refuse)
        self.assertEqual(sorted(os.listdir(self.bundle)), ['a.pt', 'manifest.json'])
        self.assertEqual(_read(self.pt), 'old-pt')
        self.assertEqual(sorted(os.listdir(self.dir)), ['supX', 'supX.json', 'supX.pt'])

    def test_bundle_retrain_replaces_the_whole_bundle_and_the_pooled_pair(self):
        self._old_bundle()
        self._old_pooled()

        def write(root):
            _write(str(root / 'b.pt'), 'new-b')
            _write(str(root / 'manifest.json'), '{"mode": "perChannel"}')

        self.runner.land_bundle(self.pt, self.bundle, write)
        self.assertEqual(sorted(os.listdir(self.bundle)), ['b.pt', 'manifest.json'])  # no stale a.pt
        self.assertEqual(sorted(os.listdir(self.dir)), ['supX'])


if __name__ == '__main__':
    unittest.main()
