"""An optical-flow retrain must not destroy the old model when the save fails.

`app/src/tasks/opticalFlow/train_run.py::save_flow_model`. `coastal.train.save_model` `torch.save`s
straight onto the path it is given; called on the vault path, a run killed mid-save (or a saver that
raises) left a truncated `.pt` where the user's previous model was. The fake saver below mimics that:
it writes part of the file at the path it was handed, then fails.

Skipped when `app/` is absent — an external `pip install cecelia` consumer gets the IO library only.
"""
import importlib.util
import json
import os
import tempfile
import unittest
from pathlib import Path

_RUNNER = (Path(__file__).resolve().parents[3]
           / 'app' / 'src' / 'tasks' / 'opticalFlow' / 'train_run.py')


def _load_runner():
    """Load the runner from its path, exactly as `run_py` does (it is not an importable module)."""
    spec = importlib.util.spec_from_file_location('flow_train_run_save', _RUNNER)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def _partial_then_fail(model, path, metadata=None):
    with open(path, 'wb') as f:
        f.write(b'trunc')
    raise RuntimeError('killed mid-save')


def _good_saver(model, path, metadata=None):
    with open(path, 'wb') as f:
        f.write(b'new-model')


@unittest.skipUnless(_RUNNER.is_file(), 'app/ not present (IO-library-only install)')
class SaveFlowModelTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.runner = _load_runner()

    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.pt = os.path.join(self.tmp.name, 'gcMemTom.pt')
        with open(self.pt, 'wb') as f:
            f.write(b'old-model')
        self.sidecar = self.runner.coastal_utils.manifest_path(self.pt)
        with open(self.sidecar, 'w', encoding='utf-8') as f:
            json.dump({'v': 'old'}, f)

    def tearDown(self):
        self.tmp.cleanup()

    def test_failed_save_keeps_the_old_model_and_sidecar(self):
        with self.assertRaises(RuntimeError):
            self.runner.save_flow_model(_partial_then_fail, object(), self.pt, {'v': 'new'})
        with open(self.pt, 'rb') as f:
            self.assertEqual(f.read(), b'old-model')
        with open(self.sidecar, encoding='utf-8') as f:
            self.assertEqual(json.load(f), {'v': 'old'})
        self.assertEqual(sorted(os.listdir(self.tmp.name)),
                         sorted([os.path.basename(self.pt), os.path.basename(self.sidecar)]))

    def test_failed_sidecar_keeps_the_old_pair(self):
        # New weights must not land under the old sidecar (its channels/metrics would label them).
        with self.assertRaises(TypeError):
            self.runner.save_flow_model(_good_saver, object(), self.pt, {'v': 'new', 'bad': object()})
        with open(self.pt, 'rb') as f:
            self.assertEqual(f.read(), b'old-model')
        with open(self.sidecar, encoding='utf-8') as f:
            self.assertEqual(json.load(f), {'v': 'old'})
        self.assertEqual(sorted(os.listdir(self.tmp.name)),
                         sorted([os.path.basename(self.pt), os.path.basename(self.sidecar)]))

    def test_successful_save_replaces_both(self):
        self.runner.save_flow_model(_good_saver, object(), self.pt, {'v': 'new'})
        with open(self.pt, 'rb') as f:
            self.assertEqual(f.read(), b'new-model')
        with open(self.sidecar, encoding='utf-8') as f:
            self.assertEqual(json.load(f), {'v': 'new'})


if __name__ == '__main__':
    unittest.main()
