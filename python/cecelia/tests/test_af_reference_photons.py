"""RESULT-REVIEW: result-f71bf253

An AF reference where few photons are counted, so most of the background is 0 in every channel: those zeros
are its background, and the AF granules are masked. Photon-counted movies are like this before smoothing
(83-100% zeros in the ones measured)."""
import unittest

import numpy as np

import cecelia.utils.correction_utils as cu
from cecelia.tests.test_correction_utils import _dim_utils

N = 200


class PhotonReferenceTest(unittest.TestCase):
    def test_granules_are_removed_and_the_cell_kept(self):
        du = _dim_utils(size_t=2, size_z=4, size_c=2, size_y=N, size_x=N + 1)
        order = ['TCZYX'.index(a) for a in du.im_dim_order]
        yy, xx = np.mgrid[:N, :N + 1]
        granule = np.hypot(yy % 40 - 20, xx % 40 - 20) < 7            # 9% of the field
        cell = (yy < 12) & (xx > 60) & (xx < 140)
        for rate in (0.01, 0.05):
            rng = np.random.default_rng(1)
            shape = (2, 4, N, N + 1)
            im = np.stack([rng.poisson(rate + 3 * granule + 6 * cell, shape),
                           rng.poisson(rate + 7 * granule, shape)], 1).transpose(order).astype(np.uint16) * 30
            out = np.take(np.asarray(cu.af_correct_image(
                im, {0: {'competingChannels': [], 'afChannels': [1]}}, du,
                type('L', (), {'log': lambda *_a: None})()), float), 0, du.dim_idx('C'))
            target = np.take(im, 0, du.dim_idx('C')).astype(float)
            with self.subTest(rate=rate):
                self.assertLess(out[..., granule].mean(), 0.1 * target[..., granule].mean())
                # the background is one photon, 30 counts, and comes off the cell too
                self.assertGreater(out[..., cell].mean(), 0.95 * (target[..., cell].mean() - 30))


if __name__ == '__main__':
    unittest.main()
