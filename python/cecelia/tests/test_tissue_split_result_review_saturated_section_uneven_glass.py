"""Brighter glass beside an overexposed section must not be taken for a section it hid.

RESULT-REVIEW: result-8199f5c9
RESULT-REVIEW: result-ac7bd09a

The re-cut below a saturated section ran into the glass, and one brighter camera tile or corner came
out as a tissue. Expected values come from how the planes are built: a 300 × 300 px section at the
camera's ceiling (9 mm²), glass 200 ± 5 (or 20 ± 2 at 8 bit), one 128 px tile 10% (or 45–70%) brighter, or
a corner up to 30% brighter."""
import unittest

import numpy as np

from cecelia.utils import tissue_split_utils as T


def _areas(c):
    _, areas = T.split_tissue_labels(T.tissue_signal(c[None]), 10.0, T.SplitParams())
    return sorted(areas.values(), reverse=True)


class TestSaturatedSectionUnevenGlass(unittest.TestCase):

    def test_the_section_is_the_only_tissue(self):
        n = 1024
        tile = np.zeros((n, n))
        tile[640:768, 640:768] = 1.0
        g = np.linspace(0, 1, n)
        corner = np.clip((g[:, None] + g[None, :] - 1.2) / 0.8, 0, 1) ** 2
        for name, shade, glass, sd, top in (("tile", 0.1 * tile, 200, 5, 65535), ("corner", 0.3 * corner, 200, 5, 65535),
                                            ("corner", 0.2 * corner, 200, 5, 65535), ("8 bit tile", 0.6 * tile, 20, 2, 255),
                                            ("tile", 0.45 * tile, 200, 5, 65535), ("tile", 0.7 * tile, 200, 5, 65535)):
            c = glass * (1 + shade) + np.random.default_rng(0).normal(0, sd, (n, n))
            c[200:500, 200:500] = top
            got = _areas(c)
            self.assertEqual(len(got), 1, msg=f"{name}: {got}")
            self.assertAlmostEqual(got[0], 9.0, delta=0.3, msg=name)


if __name__ == '__main__':
    unittest.main()
