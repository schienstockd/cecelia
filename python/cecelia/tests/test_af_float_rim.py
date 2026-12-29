"""RESULT-REVIEW: result-ad3ceb1c

A small drift-corrected movie rescaled to 0-1 float32 and then smoothed strongly: the rim smoothing leaves
along the border is not taken for the background, which is that of the same pixels as uint16."""
import unittest

import numpy as np
from scipy.ndimage import gaussian_filter

import cecelia.utils.correction_utils as cu
from cecelia.tests.test_correction_utils import _dim_utils

N = 256


class RimTest(unittest.TestCase):
    def test_the_rim_is_not_the_background(self):
        du = _dim_utils(size_t=2, size_z=2, size_c=2, size_y=N, size_x=N + 1)
        inside = np.zeros((N, N + 1), bool)
        inside[20:-20, 20:-20] = True
        for sigma, level, top in ((3, 100, 1000), (3, 400, 1000), (4, 100, 1000), (4, 100, 4000)):
            rng = np.random.default_rng(3)
            mean = np.full((2, 2, 2, N, N + 1), float(level))
            mean[..., 128:140, 128:140] = top
            mean[..., 192:212, 30:50] += 3 * level
            im = (rng.poisson(mean) * inside).astype(float).transpose(
                ['TCZYX'.index(a) for a in du.im_dim_order])
            im = gaussian_filter(im, [sigma if a in 'YX' else 0 for a in du.im_dim_order])
            want = cu.af_weight_stats(np.rint(im).astype(np.uint16), du, [0]).backgrounds[0]
            got = cu.af_weight_stats(np.float32(im / im.max()), du, [0]).backgrounds[0] * im.max()
            with self.subTest(sigma=sigma, level=level, top=top):
                self.assertAlmostEqual(got, want, delta=0.25 * level)


if __name__ == '__main__':
    unittest.main()
