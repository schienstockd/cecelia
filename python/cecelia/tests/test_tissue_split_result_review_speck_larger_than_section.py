"""A dim section smaller than a saturated speck beside it must still be found by Split into tissues.

RESULT-REVIEW: result-7b4ec064

With the speck and the section both above the cut, the channel's level was the median over both, so
whichever had more pixels set it: a section smaller than the speck scaled to the speck's 65535, came
out ~0, and the split returned only the speck. Expected values come from how the plane is built: glass
50 ± 5, a square section at 100 (side × side px at 10 µm/px: 0.20–0.36 mm²), a disc at 65535 of radius
30 px (π·30² px ≈ 0.28 mm²) or 90 px (≈ 2.54 mm², larger than a 1.99 mm² section), away from it."""
import unittest

import numpy as np

from cecelia.utils import tissue_split_utils as T

PX = 10.0   # µm per pixel
Y0, X0 = 400, 300   # section's top-left corner


def _plane(side, radius, seed=0):
    rng = np.random.default_rng(seed)
    c = rng.normal(50.0, 5.0, (1024, 1024))
    c[Y0:Y0 + side, X0:X0 + side] = 100.0 + rng.normal(0.0, 5.0, (side, side))
    yy, xx = np.ogrid[:1024, :1024]
    c[(yy - 850) ** 2 + (xx - 850) ** 2 <= radius ** 2] = 65535.0
    return c[None]


class TestSpeckLargerThanSection(unittest.TestCase):

    def test_section_smaller_than_the_speck_is_found(self):
        for side, radius in ((45, 30), (50, 30), (53, 30), (60, 30), (141, 90)):
            msg = f"section {side} px, speck radius {radius} px"
            lab, areas = T.split_tissue_labels(T.tissue_signal(_plane(side, radius)), PX, T.SplitParams())
            sec = int(lab[Y0 + side // 2, X0 + side // 2])
            self.assertNotEqual(sec, 0, msg=f"{msg}: section lost, got {areas}")
            want = side * side * (PX / 1000.0) ** 2
            self.assertAlmostEqual(areas[sec], want, delta=0.1 * want, msg=msg)
            speck = int(lab[850, 850])
            self.assertNotEqual(speck, sec, msg=msg)
            self.assertAlmostEqual(areas[speck], np.pi * radius ** 2 * (PX / 1000.0) ** 2,
                                   delta=0.05 * areas[speck], msg=msg)
            self.assertEqual(len(areas), 2, msg=msg)
            self.assertEqual(lab[5, 5], 0, msg=msg)                        # glass


if __name__ == '__main__':
    unittest.main()
