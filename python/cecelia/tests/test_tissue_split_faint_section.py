"""A tiny, faint section on noisy glass must be the only tissue, not the whole slide.

Otsu on the smoothed signal of a section covering a hundredth of a percent of the slide split the glass
noise, and `thresholdAdjust` × that cut lay on the glass itself: the slide came out as one tissue of
1444 mm². Expected values come from how the plane is built: glass 50 ± 10, one square section at 150."""
import unittest

import numpy as np

from cecelia.utils import tissue_split_utils as T


class TestFaintSection(unittest.TestCase):

    def test_tiny_faint_section_is_the_only_tissue(self):
        n, side, px = 2000, 20, 19.0                    # 0.144 mm² on 1444 mm²
        rng = np.random.default_rng(0)
        c = rng.normal(50.0, 10.0, (n, n))
        c[1000:1000 + side, 1000:1000 + side] += 100.0
        want = (side * px / 1000.0) ** 2
        signal = T.tissue_signal(c[None])
        for adjust in (0.1, 0.3, 1.0):                  # the floor holds whatever the user's threshold
            lab, areas = T.split_tissue_labels(signal, px, T.SplitParams(thresholdAdjust=adjust))
            self.assertEqual(len(areas), 1, msg=f"threshold {adjust}: {areas}")
            self.assertAlmostEqual(areas[1], want, delta=0.15 * want, msg=f"threshold {adjust}")
            self.assertEqual(lab[1010, 1010], 1)
            self.assertEqual(lab[5, 5], 0)


if __name__ == '__main__':
    unittest.main()
