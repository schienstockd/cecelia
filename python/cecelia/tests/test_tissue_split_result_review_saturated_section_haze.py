"""A haze round an overexposed section must not count as tissue, however it compares with a dim section.

RESULT-REVIEW: result-06c0495e
RESULT-REVIEW: result-407de229

A haze is as bright as a dim section somewhere, and close to even where only its top clears the glass.
Expected values come from how the planes are built: glass 50 ± 5; a 300 × 300 px section at 65535
(9 mm²) with a 0.2–0.4% glow blurred by 30 or 50 px, alone or beside one of 120 × 120 px 60 counts up
(1.44 mm²); or one of 60 or 100 px a side (0.36 or 1 mm²) with a haze of 35–50 counts at its peak."""
import unittest

import numpy as np
from scipy import ndimage as ndi

from cecelia.utils import tissue_split_utils as T


def _areas(c):
    _, areas = T.split_tissue_labels(T.tissue_signal(c[None]), 10.0, T.SplitParams())
    return sorted(areas.values(), reverse=True)


N = 1024


class TestSaturatedSectionHaze(unittest.TestCase):

    def test_a_haze_as_bright_as_the_dim_section(self):
        m = np.zeros((N, N))
        m[200:500, 200:500] = 1.0
        for blur in (30, 50):
            haze = ndi.gaussian_filter(m, blur)
            for glow, dim in ((0.004, 60), (0.002, 0), (0.0025, 60), (0.003, 0)):
                c = 50.0 + np.random.default_rng(0).normal(0, 5, (N, N)) + 65535 * glow * haze
                c[800:920, 800:920] += dim
                c[m > 0] = 65535.0
                got, want = _areas(c), [9.0, 1.44] if dim else [9.0]
                msg = f"glow {glow}, blur {blur}, dim {dim}: {got}"
                self.assertEqual(len(got), len(want), msg=msg)
                for a, w in zip(got, want):
                    self.assertAlmostEqual(a, w, delta=0.07 * w, msg=msg)

    def test_a_wide_haze_round_a_small_section(self):
        for side, blur, peak in ((100, 50, 50), (60, 80, 35)):
            m = np.zeros((N, N))
            m[400:400 + side, 400:400 + side] = 1.0
            haze = ndi.gaussian_filter(m, blur)
            c = 50.0 + np.random.default_rng(0).normal(0, 5, (N, N)) + peak * haze / haze.max()
            c[m > 0] = 65535.0
            got, want = _areas(c), side * side * 1e-4
            self.assertEqual(len(got), 1, msg=f"{side} px, blur {blur}: {got}")
            self.assertAlmostEqual(got[0], want, delta=0.07 * want, msg=f"{side} px, blur {blur}")


if __name__ == '__main__':
    unittest.main()
