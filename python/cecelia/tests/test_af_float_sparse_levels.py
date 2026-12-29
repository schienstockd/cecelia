"""RESULT-REVIEW: result-b0a7a68e

A 16-bit image rescaled to 0-1 float32 (*Bit depth*), with a narrow background and a few very bright voxels:
its levels are recognised, so its background is that of the uint16 image."""
import unittest

import numpy as np

import cecelia.utils.correction_utils as cu
from cecelia.tests.test_correction_utils import _dim_utils


class SparseLevelsTest(unittest.TestCase):
    def test_a_few_bright_voxels_do_not_hide_the_levels(self):
        du = _dim_utils(size_t=2, size_z=2, size_c=2, size_y=128, size_x=129)
        c = du.dim_idx('C')
        # a high background: its float32 steps are rounded more coarsely than those near 0
        for top, level in ((15_480, 100), (40_000, 100), (60_737, 100), (60_860, 100), (65_535, 100),
                           (60_737, 2000), (65_535, 5000)):
            rng = np.random.default_rng(top)
            im = rng.poisson(level, (2, 2, 2, 128, 129))
            im[:, 0, :, 20:40, 20:40] += 300
            im[:, :, :, 60:66, 60:66] = rng.integers(top // 2, top, (2, 2, 2, 6, 6))
            im[0, :, 0, 60, 60] = top
            im[0, :, 0, 0, :] = 0                       # a drift border: the range starts at 0
            im = im.transpose(['TCZYX'.index(a) for a in du.im_dim_order]).astype(np.uint16)
            axes = tuple(i for i in range(im.ndim) if i != c)
            lo, hi = (f(axis=axes, keepdims=True).astype(float) for f in (im.min, im.max))
            f32 = np.float32((im - lo) / (hi - lo))
            want = cu.af_weight_stats((im - lo).astype(np.uint16), du, [0, 1]).backgrounds
            got = cu.af_weight_stats(f32, du, [0, 1])
            for ch in (0, 1):
                span = float((hi - lo).ravel()[ch])
                with self.subTest(top=top, level=level, ch=ch):
                    self.assertEqual(got.bins[ch][2:], (span + 1, False))
                    self.assertAlmostEqual(got.backgrounds[ch] * span, want[ch], delta=0.5)


if __name__ == '__main__':
    unittest.main()
