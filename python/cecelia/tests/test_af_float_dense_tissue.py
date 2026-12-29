"""RESULT-REVIEW: result-a19e65dc

A 0-1 float32 image smoothed after rescaling, whose tissue fills more than half the field and is far
brighter than the background: the background is that of the same pixels as uint16, not the tissue."""
import unittest

import numpy as np
from scipy.ndimage import gaussian_filter

import cecelia.utils.correction_utils as cu
from cecelia.tests.test_correction_utils import _dim_utils


class DenseTissueTest(unittest.TestCase):
    def test_the_tissue_is_not_taken_for_the_background(self):
        du = _dim_utils(size_t=2, size_z=2, size_c=2, size_y=160, size_x=161)
        order = ['TCZYX'.index(a) for a in du.im_dim_order]
        sig = [1 if a in 'YX' else 0 for a in du.im_dim_order]
        for low, tissue, top in ((100, 5000, 60_000), (5, 500, 4000)):
            for spread in (0.0, 0.2):
                for fill in (0.3, 0.55, 0.7):
                    for border in (0, 8):
                        rng = np.random.default_rng(6)
                        mean = np.full((2, 2, 2, 160, 161), float(low))
                        rows = int(160 * fill)
                        blotch = gaussian_filter(rng.normal(size=(rows, 161)), 4)
                        mean[..., :rows, :] = tissue * np.clip(1 + spread * blotch / blotch.std(), 0.2, None)
                        mean[..., 40:46, 40:46] = top
                        im = rng.poisson(mean).astype(float)
                        if border:
                            keep = np.zeros((160, 161), bool)
                            keep[border:-border, border:-border] = True
                            im *= keep
                        im = gaussian_filter(im.transpose(order), sig)
                        peak = im.max()
                        want = cu.af_weight_stats(np.rint(im).astype(np.uint16), du, [0]).backgrounds[0]
                        got = cu.af_weight_stats(np.float32(im / peak), du, [0]).backgrounds[0] * peak
                        with self.subTest(low=low, spread=spread, fill=fill, border=border):
                            self.assertAlmostEqual(got, want, delta=max(0.02 * tissue, 0.5 * want))


if __name__ == '__main__':
    unittest.main()
