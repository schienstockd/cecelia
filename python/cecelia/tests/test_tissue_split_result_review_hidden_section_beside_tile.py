"""A section hidden by an overexposed one must be found beside a larger, brighter camera tile.

RESULT-REVIEW: result-51bebf90

Expected values come from how the planes are built: glass 200 ± 5, a 300 × 300 px section at 65535
(9 mm²), one of 100 × 100 px (1 mm²) at 1× or 1.5× the glass above it, a 128 px tile 20 or 30% brighter."""
import unittest

import numpy as np

from cecelia.utils import tissue_split_utils as T

N = 1024


def _areas(c):
    _, areas = T.split_tissue_labels(T.tissue_signal(c[None]), 10.0, T.SplitParams())
    return sorted(areas.values(), reverse=True)


class TestHiddenSectionBesideTile(unittest.TestCase):

    def test_beside_a_brighter_tile(self):
        for tile, step in ((0.2, 200), (0.3, 300)):
            c = np.full((N, N), 200.0)
            c[640:768, 640:768] *= 1 + tile
            c += np.random.default_rng(0).normal(0, 5, (N, N))
            c[200:500, 200:500] = 65535.0
            c[800:900, 200:300] += step
            got = _areas(c)
            self.assertEqual(len(got), 2, msg=f"tile +{tile:.0%}, section +{step}: {got}")
            self.assertAlmostEqual(got[0], 9.0, delta=0.3)
            self.assertAlmostEqual(got[1], 1.0, delta=0.07)


if __name__ == '__main__':
    unittest.main()
