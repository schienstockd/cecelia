"""AF correction on a floating-point image gives what the same pixels give as uint16, in the image's own
units: #3221 (values above 255 were cut off) and #3332 (no background was subtracted from a 0-1 image).

Part of the Python (analysis-env) suite: run with `pixi run test-py`.
"""
import unittest

import numpy as np
from scipy.ndimage import gaussian_filter

import cecelia.utils.correction_utils as cu
from cecelia.tests.test_correction_utils import _dim_utils

SIZES = dict(size_t=2, size_z=3, size_c=2, size_y=96, size_x=97)


class _Log:
    def log(self, *_a, **_k):
        pass


def _scene(du, level=100, cells=3000, gain=1):
    """`(counts, cell mask, background mask)`: Poisson background, one bright block per channel."""
    rng = np.random.default_rng(1)
    mean = np.full([SIZES[f'size_{a.lower()}'] for a in 'TCZYX'], float(level))
    mean[:, 0, :, 20:40, 20:40] += cells
    mean[:, 1, :, 60:80, 60:80] += cells
    cell, back = np.zeros(mean.shape, bool), np.zeros(mean.shape, bool)
    cell[:, 0, :, 20:40, 20:40] = True
    back[:, 0, :, :15] = True
    order = ['TCZYX'.index(a) for a in du.im_dim_order]
    return (np.ascontiguousarray((rng.poisson(mean) * gain).transpose(order)),
            cell.transpose(order), back.transpose(order))


class FloatImageTest(unittest.TestCase):
    def setUp(self):
        self.du = _dim_utils(**SIZES)

    def _run(self, im, method='triangle'):
        stats = {}
        out = cu.af_correct_image(im, {0: {'competingChannels': [1]}}, self.du, _Log(),
                                  background_method=method, output_stats=stats)
        return np.asarray(out, dtype=float), stats['0']

    def test_counts_as_float_match_the_integer_image(self):
        for method in ('triangle', 'otsu'):
            for level, gain in ((100, 1), (3, 1), (3, 30)):      # the last: a photon is 30 counts
                with self.subTest(method=method, level=level, gain=gain):
                    im, cell, _ = _scene(self.du, level, cells=1000, gain=gain)
                    want, ws = self._run(im.astype(np.uint16), method)
                    got, gs = self._run(im.astype(np.float32), method)
                    self.assertGreater(got[cell].min(), 255)
                    self.assertEqual(gs['background'], ws['background'])
                    np.testing.assert_allclose(got, want, atol=0.51)     # the integer output is rounded

    def test_an_image_rescaled_to_0_1_is_corrected_in_its_own_units(self):
        """What *Bit depth* writes for float32: each channel from its lowest value to its highest."""
        im, cell, back = _scene(self.du)
        c = self.du.dim_idx('C')
        axes = tuple(i for i in range(im.ndim) if i != c)
        top = im.max(axis=axes, keepdims=True)
        same_scale = np.float32(im / top.max())
        want, ws = self._run(im.astype(np.uint16))
        got, gs = self._run(same_scale)
        self.assertAlmostEqual(gs['background'] * top.max(), ws['background'], delta=0.01)
        np.testing.assert_allclose(got * top.max(), want, atol=0.52)
        self.assertLess((got[back] > 0).mean(), 0.05)
        self.assertEqual(gs['saturatedFrac'], 0.0)
        self.assertAlmostEqual(gs['trueMax'], float(got[cell].max()), delta=0.01)

    def test_a_smoothed_image_keeps_its_background_on_any_scale(self):
        """Continuous values, with the border drift correction adds and the rim smoothing leaves around it,
        at the size of a real frame: on a tiny one that rim is a fifth of the image."""
        du = _dim_utils(**{**SIZES, 'size_y': 3 * SIZES['size_y'], 'size_x': 3 * SIZES['size_x']})
        for level in (20, 100):
            im = np.tile(_scene(self.du, level, cells=60)[0], [3 if a in 'YX' else 1 for a in du.im_dim_order])
            sig = [1 if a in 'YX' else 0 for a in self.du.im_dim_order]
            edge = np.zeros(im.shape, bool)
            sl = [slice(12, -12) if a in 'YX' else slice(None) for a in self.du.im_dim_order]
            edge[tuple(sl)] = True
            smooth = gaussian_filter((im * edge).astype(np.float64), sig)
            for scale in (1.0, 5.0, 1 / smooth.max()):
                with self.subTest(level=level, scale=scale):
                    counts = max(scale, 1.0)
                    want = {ch: v / counts for ch, v in cu.af_weight_stats(
                        np.rint(smooth * counts).astype(np.uint16), du, [0, 1]).backgrounds.items()}
                    got = cu.af_weight_stats(np.float32(smooth * scale), du, [0, 1]).backgrounds
                    for ch in (0, 1):
                        self.assertAlmostEqual(got[ch] / scale, want[ch], delta=0.6 * level ** 0.5 + 1)

    def test_unusual_values_do_not_stop_the_run(self):
        im, _, _ = _scene(self.du)
        f = im.astype(np.float32)
        f.flat[::997] = np.nan
        out, stats = self._run(f)
        self.assertGreater(stats['background'], 90)
        self.assertGreater(np.nanmax(out), 1000)
        flat, _ = self._run(np.zeros(im.shape, np.float32))
        self.assertEqual(flat.max(), 0.0)
        neg = cu.af_weight_stats(f - 100, self.du, [0, 1]).backgrounds       # background around 0
        self.assertAlmostEqual(neg[0], stats['background'] - 100, delta=15)

    def test_whole_counts_get_one_bin_each_below_zero_too(self):
        im, _, _ = _scene(self.du)
        f = im.astype(np.float32) - 1000
        for ch in (0, 1):
            v = np.take(f, ch, self.du.dim_idx('C'))
            lo, width, n, _ = cu._float_bins(f, self.du, [ch], [0, 1])[ch]
            self.assertEqual((lo, width, n), (v.min(), 1.0, v.max() - v.min() + 1))

    def test_whole_counts_with_gaps_are_still_counts(self):
        im = (np.random.default_rng(0).poisson(3, self._shape()) * 10).astype(np.float32)
        self.assertEqual(cu._float_bins(im, self.du, [0], [0, 1])[0], (0.0, 1.0, im.max() + 1, False))

    def test_values_between_levels_are_continuous(self):
        im = np.random.default_rng(0).random(self._shape(), np.float32)
        self.assertTrue(cu._float_bins(im, self.du, [0], [0, 1])[0][3])

    def test_a_background_at_the_lowest_value_counts(self):
        """Bin 0 is the lowest value, here 100 counts and the commonest, not the ignored 0."""
        im = 100 + np.random.default_rng(0).geometric(0.5, self._shape()) - 1
        im.flat[::500] = 1000
        for method in ('triangle', 'otsu', 'none'):
            with self.subTest(method=method):
                got, want = (cu.af_weight_stats(im.astype(t), self.du, [0], background_method=method)
                             .backgrounds[0] for t in (np.float32, np.uint16))
                self.assertEqual(got, want)

    def _shape(self):
        return [SIZES[f'size_{a.lower()}'] for a in self.du.im_dim_order]


if __name__ == '__main__':
    unittest.main()
