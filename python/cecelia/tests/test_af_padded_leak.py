"""AF correction: the bleedthrough fit on a drift-corrected movie, whose frames sit in an empty border.

The coefficient belongs to the optics, so the expected value is the one the same pixels give without a
border. Part of the Python (analysis-env) suite — run with `pixi run test-py`.
"""
import unittest

import numpy as np

import cecelia.utils.correction_utils as cu
from cecelia.tests.test_correction_utils import _dim_utils

N = 96


def _frames():
    """T C Z Y X counts: cells in channel 1 leaking a tenth of themselves into channel 0, which has
    its own cells elsewhere."""
    rng = np.random.default_rng(1)
    src = rng.normal(100, 8, (2, 3, N, N))
    src[:, :, 10:40, 10:40] += rng.uniform(200, 1500, (2, 3, 30, 30))
    dst = rng.normal(100, 8, src.shape) + 0.1 * (src - 100)
    dst[:, :, 50:80, 50:80] += rng.uniform(100, 500, (2, 3, 30, 30))
    return np.stack([dst, src], axis=1)


def _alphas(im, exclusive=None):
    du = _dim_utils(*im.shape)
    im = np.transpose(im, ['TCZYX'.index(a) for a in du.im_dim_order])
    return cu.af_weight_stats(im.astype(np.uint16), du, [0, 1], exclusive=exclusive).alphas


def _bordered(size, corner):
    """`corner(t, z)` is where each plane sits, different per frame and plane as drift correction does."""
    im = np.zeros((2, 2, 3, size, size + 1))
    frames = _frames()
    for t in range(2):
        for z in range(3):
            y, x = corner(t, z)
            im[t, :, z, y:y + N, x:x + N] = frames[t, :, z]
    return im


class AfBorderLeakTest(unittest.TestCase):
    def test_the_leak_does_not_depend_on_the_border(self):
        want = _alphas(_bordered(N, lambda t, z: (0, z % 2)))
        self.assertIn((1, 0), want)
        for size in (120, 140, 300):                                      # 37, 53 and 90% empty
            with self.subTest(size=size):
                got = _alphas(_bordered(size, lambda t, z: (5 * t + 2 * z, 9 - 3 * z)))
                self.assertEqual(set(got), set(want))
                self.assertAlmostEqual(got[(1, 0)], want[(1, 0)], delta=0.001)

    def test_a_third_channel_with_counts_in_the_border_changes_nothing(self):
        """The preview fits a pair on its own, the run among every channel: one coefficient."""
        pair = _bordered(140, lambda t, z: (5 * t, 9))
        dark = np.random.default_rng(2).poisson(5, pair[:, :1].shape) + 1
        im = np.concatenate([pair, dark], axis=1)
        du = _dim_utils(*im.shape)
        im = np.transpose(im, ['TCZYX'.index(a) for a in du.im_dim_order]).astype(np.uint16)
        alone = cu.af_weight_stats(im, du, [0, 1]).alphas[(1, 0)]
        self.assertAlmostEqual(cu.af_weight_stats(im, du, [0, 1, 2]).alphas[(1, 0)], alone, places=9)
        self.assertAlmostEqual(cu.af_weight_stats(im, du, [0, 1], af_channels=[2]).alphas[(1, 0)], alone,
                               places=9)

    def test_zeros_inside_the_image_still_count(self):
        """Most voxels of a photon-counted background are 0 in both channels; they are its background."""
        im = np.maximum(_frames() - 110, 0)
        self.assertGreater((im == 0).all(axis=1).mean(), 0.5)
        im[..., 0, 0] = im[..., -1, -1] = 1                               # nothing here is border
        du = _dim_utils(*im.shape)
        stats = cu.af_weight_stats(
            np.transpose(im, ['TCZYX'.index(a) for a in du.im_dim_order]).astype(np.uint16), du, [0, 1])
        every_voxel = {ch: im.astype(np.uint16)[:, ch].ravel() for ch in (0, 1)}
        self.assertEqual(set(stats.alphas), {(1, 0)})
        self.assertAlmostEqual(stats.alphas[(1, 0)],
                               cu.af_bleedthrough_alphas(every_voxel, stats.backgrounds)[(1, 0)], places=9)

    def test_an_empty_image_has_no_leak(self):
        for exclusive in (None, {0: False, 1: False}):
            self.assertEqual(_alphas(np.zeros((2, 2, 3, 20, 21)), exclusive), {})


if __name__ == '__main__':
    unittest.main()
