"""The AF reference's threshold does not follow how much of the image is empty (#3312).

Part of the Python (analysis-env) suite: run with `pixi run test-py`.
"""
import unittest

import numpy as np

import cecelia.utils.correction_utils as cu
from cecelia.tests.test_correction_utils import _dim_utils

N = 160


def _shape(kind):
    if kind == 'full':
        return np.ones((N, N + 1), bool)
    m = np.zeros((N, N + 1), bool)
    pad = {'border 30%': 13, 'border 60%': 29, 'border 80%': 44}[kind]
    m[pad:-pad, pad:-pad] = True
    return m


def _levels(kind, leak=0.0):
    """`(thresholds, leaks)` of the reference, channel 1. Outside the tissue every channel is 0."""
    du = _dim_utils(size_t=2, size_z=2, size_c=2, size_y=N, size_x=N + 1)
    rng = np.random.default_rng(5)
    tissue = _shape(kind)
    im = np.zeros((2, 2, 2, N, N + 1))
    marker = np.full((N, N + 1), 100.0)
    marker[60:100, 60:80] += 1500
    im[:, 0] = np.where(tissue, rng.poisson(marker, im[:, 0].shape), 0)
    im[:, 1] = np.where(tissue, rng.poisson(20, im[:, 1].shape) * 10 + leak * im[:, 0], 0)
    im = np.rint(im).transpose(['TCZYX'.index(a) for a in du.im_dim_order]).astype(np.uint16)
    s = cu.af_weight_stats(im, du, [0], af_channels=[1])
    return [lv + cu.AF_MASK_K * sd for lv, sd in s.af_levels[1]], s.af_leaks[1]


class EmptyReferenceTest(unittest.TestCase):
    def test_the_threshold_is_that_of_the_tissue(self):
        for leak in (0.0, 0.09):
            want, want_leak = _levels('full', leak=leak)
            for kind in ('border 30%', 'border 60%', 'border 80%'):
                with self.subTest(kind=kind, leak=leak):
                    got, got_leak = _levels(kind, leak)
                    np.testing.assert_allclose(got, want, rtol=0.2)
                    self.assertAlmostEqual(got_leak.get(0, 0.0), want_leak.get(0, 0.0), delta=0.02)

    def test_a_reference_of_single_photons_does_not_erase_the_cells(self):
        """Background exactly 0 inside the tissue, a few AF granules and stray dark counts. The zeros are
        that channel's background here: without them the "noise" is the faint edge of each blurred count,
        and one stray count erased the cell under it."""
        du = _dim_utils(size_t=2, size_z=4, size_c=2, size_y=256, size_x=257)
        for rate in (0.0002, 0.0003):
            rng = np.random.default_rng(3)
            im = np.zeros((2, 2, 4, 256, 257))
            im[:, 0] = rng.poisson(100, im[:, 0].shape)
            im[:, 0, :, 40:220, 40:120] += 400
            im[:, 1] = rng.random(im[:, 1].shape) < rate
            for _ in range(8):                                # granules, all away from the cell
                y, x = rng.integers(20, 236), rng.integers(150, 236)
                im[:, 1, 1:3, y:y + 6, x:x + 6] += 60
            im = im.transpose(['TCZYX'.index(a) for a in du.im_dim_order]).astype(np.uint16)
            out = cu.af_correct_image(im, {0: {'competingChannels': [], 'afChannels': [1]}}, du,
                                      type('L', (), {'log': lambda *_a: None})())
            cell = np.zeros((2, 2, 4, 256, 257), bool)
            cell[:, 0, :, 40:220, 40:120] = True
            cell = cell.transpose(['TCZYX'.index(a) for a in du.im_dim_order])
            with self.subTest(rate=rate):
                self.assertLess((np.asarray(out)[cell] == 0).mean(), 0.001)


if __name__ == '__main__':
    unittest.main()
