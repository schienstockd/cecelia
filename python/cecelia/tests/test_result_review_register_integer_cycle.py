"""RESULT-REVIEW: result-f710c37e

A staining cycle registered on the whole-plane path lost over a third of a dim integer channel: ITK had cut the
fractions off before the result was rounded.

Part of the Python (analysis-env) suite — run with `pixi run test-py`.
"""
import importlib.util
import unittest
from pathlib import Path

import numpy as np

_RUNNER = Path(__file__).resolve().parents[3] / 'app' / 'src' / 'tasks' / 'editImages' / 'register_run.py'


@unittest.skipUnless(_RUNNER.is_file(), f'runner not present at {_RUNNER}')
class RegisterIntegerCycleTest(unittest.TestCase):
    def test_a_dim_integer_channel_keeps_its_mean(self):
        try:
            import SimpleITK as sitk
        except Exception as e:                # pragma: no cover - see register_run.py's import note
            raise unittest.SkipTest(f'SimpleITK unavailable: {e}')
        spec = importlib.util.spec_from_file_location('register_run', _RUNNER)
        runner = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(runner)
        mov = np.random.default_rng(0).poisson(1.0, (4, 128, 128)).astype(np.uint16)
        fixed = sitk.GetImageFromArray(np.zeros(mov.shape, np.float32))
        out = runner._resample_moving(fixed, mov, sitk.TranslationTransform(3, (0.5, 0.5, 0.0)), np.uint16)
        self.assertEqual(out.dtype, np.uint16)
        self.assertAlmostEqual(out[:, 2:-2, 2:-2].mean() / mov.mean(), 1.0, delta=0.05)


if __name__ == '__main__':
    unittest.main()
