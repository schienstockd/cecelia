"""Computed pixels go into an integer store rounded and clipped (`zarr_utils.cast_to_store`), in every step
that interpolates, averages or sums: a bare `astype` cuts the fraction off and wraps past the range.

Part of the Python (analysis-env) suite — run with `pixi run test-py`.
"""
import importlib.util
import unittest
from pathlib import Path

import numpy as np

import cecelia.utils.correction_utils as cu
from cecelia.tests.test_stack_alignment import _dim_utils_for
from cecelia.utils.zarr_utils import cast_to_store

_EDIT = Path(__file__).resolve().parents[3] / 'app' / 'src' / 'tasks' / 'editImages'


def _load(name):
    spec = importlib.util.spec_from_file_location(name, _EDIT / f'{name}.py')
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


class CastToStoreTest(unittest.TestCase):
    def test_rounds_and_clips_integers_and_leaves_floats(self):
        v = np.array([-3.0, 0.4, 0.6, 1.8, 254.7, 300.0], np.float32)
        np.testing.assert_array_equal(cast_to_store(v, np.uint8), [0, 0, 1, 2, 255, 255])
        np.testing.assert_array_equal(cast_to_store(v, np.float32), v)
        self.assertEqual(cast_to_store(np.array([5e9], np.float32), np.uint32)[0], 2 ** 32 - 1)
        self.assertEqual(cast_to_store(np.array([5e9], np.float32), np.int32)[0], 2 ** 31 - 1)
        self.assertEqual(cast_to_store(np.array([70000], np.uint64), np.uint16)[0], 65535)

    def test_stack_alignment_keeps_the_mean_of_a_dim_plane(self):
        im = np.random.default_rng(0).poisson(1.0, (1, 1, 2, 64, 64)).astype(np.uint16)
        al = cu.StackAlignment(shifts=np.array([[[0, 0], [0.5, 0.5]]], float), confidence=np.ones((1, 2)),
                               applied=np.ones((1, 2), bool), ref_idx=np.zeros(1, int))
        out = cu.apply_stack_alignment(im, al, _dim_utils_for(1, 1, 2, 64, 64))
        inner = (0, 0, 1, slice(4, -4), slice(4, -4))
        self.assertAlmostEqual(out[inner].mean() / im[inner].mean(), 1.0, delta=0.1)


@unittest.skipUnless(_EDIT.is_dir(), f'runners not present at {_EDIT}')
class EditImagesCastTest(unittest.TestCase):
    PAIR = np.array([[1, 2], [2, 2]], np.uint8)               # mean 1.75

    def test_bin(self):
        f = _load('bin_run')._bin_frame
        self.assertEqual(f(self.PAIR, 0, 1, 2, 2, np.mean, np.uint8).item(), 2)
        self.assertEqual(f(self.PAIR * 100, 0, 1, 2, 2, np.sum, np.uint8).item(), 255)

    def test_z_projection(self):
        f = _load('zProject_run')._project_frame
        z = self.PAIR.reshape(4, 1, 1)
        self.assertEqual(f(z, 0, np.mean, np.uint8).item(), 2)
        self.assertEqual(f(z * 100, 0, np.sum, np.uint8).item(), 255)

    def test_t_projection(self):
        f = _load('tProject_run')._finalise
        self.assertEqual(f('mean', {'acc': np.array([7.0])}, 4, np.uint8).item(), 2)
        self.assertEqual(f('std', {'m2': np.array([8.0])}, 4, np.uint8).item(), 2)      # sqrt(8/3) = 1.63
        self.assertEqual(f('sum', {'acc': np.array([700.0])}, 4, np.uint8).item(), 255)

    def test_resample_z(self):
        f = _load('resampleZ_run')._resample_z_frame
        ramp = np.array([0, 3], np.uint8).reshape(2, 1)
        np.testing.assert_array_equal(f(ramp, 0, 2.5, 1, np.uint8).ravel(), [0, 1, 2, 2, 3])   # 0 .75 1.5 2.25 3
        edge = np.array([0, 0, 0, 200, 200, 200], np.uint8).reshape(6, 1)
        up = f(edge, 0, 3.0, 3, np.uint8).ravel()
        self.assertTrue((up[:6] < 30).all(), up)               # the spline undershoots 0: no wrap to 255

    def test_dtype_conversion(self):
        m = _load('dtype_run')
        v = np.array([[0.0, 0.6, 10.0]], np.float32)               # one channel
        np.testing.assert_array_equal(m._cast_frame(v, np.uint8, 0, 255), [[0, 1, 10]])
        out = m._rescale_frame(v, 0, np.array([0.0]), np.array([10.0]), np.uint8, 0, 255)
        np.testing.assert_array_equal(out, [[0, 15, 255]])         # 0.6 / 10 * 255 = 15.3

    def test_dtype_float_cast_keeps_the_source_range(self):
        """`rescale='none'` to float32 is a cast, not a clip: _TARGETS' [0, 1] is what `auto` maps
        INTO. Clipping there flattened every uint16 value above 1 to 1.0."""
        m = _load('dtype_run')
        src = np.array([[0, 1, 37, 4095, 65535]], np.uint16)
        out = m._cast_frame(src, np.float32, 0.0, 1.0)
        self.assertEqual(out.dtype, np.float32)
        np.testing.assert_array_equal(out, [[0, 1, 37, 4095, 65535]])
        # negatives survive too — the reason a float target exists (dtype.json useWhen)
        signed = np.array([[-12.5, 0.0, 900.25]], np.float32)
        np.testing.assert_array_equal(m._cast_frame(signed, np.float32, 0.0, 1.0), signed)

    def test_dtype_saturation_is_counted_for_integer_targets(self):
        m = _load('dtype_run')
        src = np.array([[0, 255, 256, 70000]], np.int32)
        self.assertEqual(m._n_saturated(src, np.uint8, 0, 255), 2)
        self.assertEqual(m._n_saturated(src, np.uint16, 0, 65535), 1)
        self.assertEqual(m._n_saturated(src, np.float32, 0.0, 1.0), 0)   # a float target never clips
        # a source that fits inside the target answers 0 without scanning (no frame-sized temporaries)
        self.assertEqual(m._n_saturated(np.array([[0, 255]], np.uint8), np.uint16, 0, 65535), 0)


if __name__ == '__main__':
    unittest.main()
