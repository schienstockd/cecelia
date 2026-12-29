"""RESULT-REVIEW: result-d15a4342

A 0-1 float32 image that was smoothed after rescaling, with voxels far brighter than its background: the
background and the cells kept are those of the same pixels as uint16."""
import unittest

import numpy as np
from scipy.ndimage import gaussian_filter

import cecelia.utils.correction_utils as cu
from cecelia.tests.test_correction_utils import _dim_utils


class BrightVoxelTest(unittest.TestCase):
    def test_dim_cells_survive_bright_ones(self):
        du = _dim_utils(size_t=2, size_z=3, size_c=2, size_y=128, size_x=129)
        for bright in (3000, 30_000, 60_000):
            rng = np.random.default_rng(4)
            mean = np.full((2, 2, 3, 128, 129), 100.0)
            cell = np.zeros(mean.shape, bool)
            for k, level in enumerate((300, 1000, 3000)):
                mean[:, 0, :, 20 + 30 * k:32 + 30 * k, 20:60] += level
                cell[:, 0, :, 22 + 30 * k:30 + 30 * k, 22:58] = True
            mean[:, 0, :, 60:66, 100:106] = bright
            order = ['TCZYX'.index(a) for a in du.im_dim_order]
            sig = [1 if a in 'YX' else 0 for a in du.im_dim_order]
            im = gaussian_filter(rng.poisson(mean).astype(float).transpose(order), sig)
            cell = cell.transpose(order)
            top = im.max()

            def run(x):
                stats = {}
                out = cu.af_correct_image(x, {0: {'competingChannels': [1]}}, du,
                                          type('L', (), {'log': lambda *_a: None})(), output_stats=stats)
                return np.asarray(out, float)[cell], stats['0']['background']
            want, want_bg = run(np.rint(im).astype(np.uint16))
            got, bg = run(np.float32(im / top))
            with self.subTest(bright=bright):
                self.assertAlmostEqual(bg * top, want_bg, delta=max(20, 0.25 * want_bg))
                self.assertLess(abs((got == 0).mean() - (want == 0).mean()), 0.01)
                self.assertAlmostEqual(got.mean() * top, want.mean(), delta=0.05 * want.mean())


if __name__ == '__main__':
    unittest.main()
