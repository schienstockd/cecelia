"""Tissue covering 1% of a slide or less must still be found as tissue, not the glass as one tissue.

RESULT-REVIEW: result-cc7e6780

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

    def test_three_biopsies(self):
        self._check(_slide((1500, 2500), [(300, 300), (700, 1200), (1100, 2000)]), 3, "0.8% coverage")

    def test_sparse_tissue_under_more_dust_than_tissue(self):
        # dust covers as much of the slide as the tissue, or twice as much: only its size tells it apart
        self._check(_slide((1000, 1000), [(450, 450)], dust=0.01, k=2), 1, "1% tissue, 1% 2x2 dust")
        self._check(_slide((1000, 1000), [(450, 450)], dust=0.02), 1, "1% tissue, 2% dust")


if __name__ == '__main__':
    unittest.main()
