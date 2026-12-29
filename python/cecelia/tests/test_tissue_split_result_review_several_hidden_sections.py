"""Every section a saturated region hides must be found, whatever else lies between their brightnesses.

RESULT-REVIEW: result-e9e18f28

The search for a hidden section ended at the first thing it found: a fleck of debris too small to be a
tissue, or a brighter section, and the dim section below stayed on the saturated scale. Expected values
come from how the planes are built: glass 50 ± 5; a saturated disc of radius 30 px (0.28 mm²) or section
of 300 × 300 px (9 mm²); a dim section 100 counts up (1.99 or 4 mm²); and a fleck of 8–20 px a side
(under 0.1 mm², left out) or a section of 200 × 200 px (4 mm²) at 10000."""
import unittest

import numpy as np

from cecelia.utils import tissue_split_utils as T

N = 1024


class TestSeveralHiddenSections(unittest.TestCase):

    def _check(self, dim, saturated, middle, want):
        c = np.random.default_rng(0).normal(50.0, 5.0, (N, N))
        c[650:650 + dim, 100:100 + dim] += 100.0
        side, value = middle
        c[650:650 + side, 600:600 + side] = value * (1 + 0.02 * np.random.default_rng(1).normal(size=(side, side)))
        yy, xx = np.ogrid[:N, :N]
        c[(yy - 250) ** 2 + (xx - 250) ** 2 <= 900 if saturated == 'speck'
          else (np.abs(yy - 250) < 150) & (np.abs(xx - 250) < 150)] = 65535.0
        _, areas = T.split_tissue_labels(T.tissue_signal(c[None]), 10.0, T.SplitParams())
        got, msg = sorted(areas.values(), reverse=True), f"{saturated}, {middle}"
        self.assertEqual(len(got), len(want), msg=f"{msg}: {got}")
        for a, w in zip(got, want):
            self.assertAlmostEqual(a, w, delta=0.07 * w, msg=msg)

    def test_a_fleck_does_not_end_the_search(self):
        for middle in ((8, 10000), (12, 1000), (20, 20000)):
            self._check(141, 'speck', middle, [1.99, 0.28])
            self._check(200, 'section', middle, [9.0, 4.0])

    def test_a_brighter_section_does_not_end_the_search(self):
        self._check(200, 'section', (200, 10000), [9.0, 4.0, 4.0])


if __name__ == '__main__':
    unittest.main()
