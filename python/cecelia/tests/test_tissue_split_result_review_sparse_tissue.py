"""Tissue covering 1% of a slide or less must still be found as tissue, not the glass as one tissue.

RESULT-REVIEW: result-cc7e6780
RESULT-REVIEW: result-373c5ef6

A clip at the channel's 99th percentile brought tissue covering ≤ 1% of the scanned pixels down to the
glass, so the cut fell inside the glass noise and the scale became the glass: the whole slide came out
as one tissue of 100–375 mm². Small biopsies on a whole-slide scan are the normal case. Expected values
come from how the slides are built: 1 mm² sections (100 × 100 px at 10 µm/px) on glass."""
import unittest

import numpy as np
from scipy import ndimage as ndi

from cecelia.utils import tissue_split_utils as T

PX = 10.0   # µm per pixel


def _slide(shape, corners, dust=0.0, k=1):
    """Glass (50 ± 10) with a 1 mm² section (1000) at each corner; `dust` of the pixels at 20000 in
    k × k clumps."""
    rng = np.random.default_rng(0)
    m = np.zeros(shape, bool)
    for y, x in corners:
        m[y:y + 100, x:x + 100] = True
    img = np.where(m, 1000.0, 50.0) + rng.normal(0, 10, shape)
    if dust:
        img[ndi.binary_dilation(rng.random(shape) < dust / (k * k), np.ones((k, k), bool))] = 20000.0
    return img[None]


class TestSparseTissue(unittest.TestCase):

    def _check(self, img, n, msg):
        lab, areas = T.split_tissue_labels(T.tissue_signal(img), PX, T.SplitParams())
        self.assertEqual(len(areas), n, msg=msg)
        for a in areas.values():
            self.assertAlmostEqual(a, 1.0, delta=0.05, msg=msg)
        self.assertEqual(lab[5, 5], 0, msg=msg)                            # glass

    def test_one_section_on_a_large_scan(self):
        self._check(_slide((1000, 1000), [(450, 450)]), 1, "1% coverage")
        self._check(_slide((1400, 1400), [(650, 650)]), 1, "0.51% coverage")

    def test_one_biopsy_on_a_whole_slide_scan(self):
        # under ~0.3% coverage Otsu's cut fell inside the glass noise and the glass became the tissue
        self._check(_slide((2000, 2000), [(950, 950)]), 1, "0.25% coverage")
        self._check(_slide((3000, 3000), [(1450, 1450)]), 1, "0.11% coverage")

    def test_glass_without_spread_or_frame(self):
        # constant glass has no spread; an empty frame has no glass to set a floor: Otsu's cut stands
        self.assertEqual(T._glass_stats(np.full(10, 3.0), np.inf), (3.0, 0.0))
        self.assertEqual(T._glass_cut(np.array([]), 5.0)[0], 5.0)

    def test_glass_noise_sd_is_the_gaussian_sd(self):
        # 1.4826 × MAD is a consistent estimator of a normal's SD (1 / Φ⁻¹(3/4)): glass 50 ± 10 → 10,
        # and the cut lies GLASS_CUT_SD of those SDs above it
        rim = np.random.default_rng(3).normal(50.0, 10.0, 200_000)
        bg, sd = T._glass_stats(rim, np.inf)
        self.assertAlmostEqual(bg, 50.0, delta=0.2)
        self.assertAlmostEqual(sd, 10.0, delta=0.2)
        cut, bg, sd = T._glass_cut(rim, 52.0)                  # an Otsu cut inside the glass noise
        self.assertAlmostEqual(sd, 10.0, delta=0.3)
        self.assertAlmostEqual(cut, 50.0 + T.GLASS_CUT_SD * 10.0, delta=2.0)

    def test_glass_noise_sd_falls_back_only_when_the_mad_is_zero(self):
        # MAD 0 (over half the glass one value): the RMS distance from the median 2 of the glass off
        # it, {0×10, 1×30} → √((10·4 + 30·1) / 40) = √1.75
        bg, sd = T._glass_stats(np.array([0.0] * 10 + [1.0] * 30 + [2.0] * 60), np.inf)
        self.assertEqual(bg, 2.0)
        self.assertAlmostEqual(sd, np.sqrt(1.75), places=6)
        # a MAD-scaled SD under 1 stays the robust one: glass 0 ± 0.5 with 2% outliers at 100, whose
        # plain SD is ~14
        rim = np.random.default_rng(1).normal(0.0, 0.5, 100_000)
        rim[:2000] = 100.0
        bg, sd = T._glass_stats(rim, np.inf)
        self.assertAlmostEqual(sd, 0.5, delta=0.03)

    def test_frame_glass_share_at_the_limit_sets_the_floor(self):
        # GLASS_FRAME_MIN_SHARE: a frame with *under* that share below the cut sets no floor; exactly
        # that share (10 of 100) does. Glass 0.00 … 0.09: median 0.045, MAD 0.025 → cut 0.045 + 5·1.4826·0.025
        rim = np.concatenate([np.arange(10) * 0.01, np.full(90, 100.0)])
        cut, bg, sd = T._glass_cut(rim, 0.095)
        self.assertAlmostEqual(bg, 0.045, places=9)
        self.assertAlmostEqual(cut, 0.045 + T.GLASS_CUT_SD * 1.4826 * 0.025, places=9)
        # one glass pixel fewer (9 of 100): no floor, Otsu's cut
        self.assertEqual(T._glass_cut(rim[1:], 0.095)[0], 0.095)
        # "at or below": a cut exactly on the tenth glass value still counts it, so the floor applies
        cut, bg, sd = T._glass_cut(rim, float(rim[9]))
        self.assertAlmostEqual(cut, 0.045 + T.GLASS_CUT_SD * 1.4826 * 0.025, places=9)

    def test_three_biopsies(self):
        self._check(_slide((1500, 2500), [(300, 300), (700, 1200), (1100, 2000)]), 3, "0.8% coverage")

    def test_sparse_tissue_under_more_dust_than_tissue(self):
        # dust covers as much of the slide as the tissue, or twice as much: only its size tells it apart
        self._check(_slide((1000, 1000), [(450, 450)], dust=0.01, k=2), 1, "1% tissue, 1% 2x2 dust")
        self._check(_slide((1000, 1000), [(450, 450)], dust=0.02), 1, "1% tissue, 2% dust")


if __name__ == '__main__':
    unittest.main()
