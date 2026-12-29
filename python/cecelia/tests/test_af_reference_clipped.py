"""RESULT-REVIEW: result-08291808

An AF reference whose background is clipped to 0 inside the tissue, with large AF structures over up to
nearly half the field: its zeros are its background, so the structures are masked."""
import unittest

import numpy as np

import cecelia.utils.correction_utils as cu
from cecelia.tests.test_correction_utils import _dim_utils

N = 256


class ClippedReferenceTest(unittest.TestCase):
    def test_large_af_structures_are_removed(self):
        du = _dim_utils(size_t=2, size_z=2, size_c=2, size_y=N, size_x=N + 1)
        order = ['TCZYX'.index(a) for a in du.im_dim_order]
        yy, xx = np.mgrid[:N, :N + 1]
        for offset in (-40, -20):
            for n in (4,):                                    # n x n discs of 20 px radius: 30%
                gap = N / n
                r = np.hypot((yy % gap) - gap / 2, (xx % gap) - gap / 2)
                af = r < 20
                rng = np.random.default_rng(n)
                im = np.zeros((2, 2, 2, N, N + 1))
                marker = 100.0 + 500 * af
                marker[(yy % 16 < 6) & (xx % 16 < 6) & ~af] += 2000        # cells, not in the reference
                im[:, 0] = rng.poisson(marker, im[:, 0].shape)
                im[:, 1] = np.clip(rng.normal(offset + 300 * af, 8, im[:, 1].shape), 0, None)
                im = np.rint(im).transpose(order).astype(np.uint16)
                out = cu.af_correct_image(im, {0: {'competingChannels': [], 'afChannels': [1]}}, du,
                                          type('L', (), {'log': lambda *_a: None})())
                left = np.take(np.asarray(out, float), 0, du.dim_idx('C'))[..., r < 15].mean()
                with self.subTest(offset=offset, covered=round(float(af.mean()), 2)):
                    self.assertLess(left, 0.1 * 500)


if __name__ == '__main__':
    unittest.main()
