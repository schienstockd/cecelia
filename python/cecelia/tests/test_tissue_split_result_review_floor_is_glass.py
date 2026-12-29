"""The noise floor of the foreground cut must be read from glass, never from a dim section.

RESULT-REVIEW: result-1b566995

Read from every non-zero pixel below Otsu's cut, the floor was the dim section itself plus 5 SD on a
background-subtracted scan (its glass is exactly 0), and the dim section was dropped. Expected values
come from how the planes are built: two 250 × 250 px sections (6.25 mm² each) at 1000 and 200–400 on
glass 0; and a tight scan, 100 ± 5, mostly covered by a textured dim section (53 mm²)."""
import unittest

import numpy as np

from cecelia.utils import tissue_split_utils as T

PX = 10.0   # µm per pixel


def _areas(c, **kw):
    _, areas = T.split_tissue_labels(T.tissue_signal(c[None]), PX, T.SplitParams(**kw))
    return sorted(areas.values(), reverse=True)


class TestFloorIsGlass(unittest.TestCase):

    def test_both_sections_on_background_subtracted_glass(self):
        for level in (200.0, 400.0):
            rng = np.random.default_rng(0)
            c = np.zeros((1024, 1024))
            c[150:400, 150:400] = 1000.0 * (1 + 0.1 * rng.normal(size=(250, 250)))
            c[600:850, 600:850] = level * (1 + 0.1 * rng.normal(size=(250, 250)))
            for adjust in (0.1, 0.3):
                got = _areas(np.maximum(c, 0), thresholdAdjust=adjust)
                self.assertEqual(len(got), 2, msg=f"dim {level}, threshold {adjust}: {got}")
                for a in got:
                    self.assertAlmostEqual(a, 6.25, delta=0.3)

    def test_a_textured_dim_section_larger_than_the_glass(self):
        rng = np.random.default_rng(0)
        c = rng.normal(100.0, 5.0, (1000, 1000))
        c[40:960, 40:620] = 300.0 * (1 + 0.3 * rng.normal(size=(920, 580)))        # 53.4 mm²
        c[240:760, 680:960] = 1000.0 * (1 + 0.3 * rng.normal(size=(520, 280)))     # 14.6 mm²
        got = _areas(c)
        self.assertEqual(len(got), 2, msg=str(got))
        self.assertAlmostEqual(got[0], 53.36, delta=2.7)
        self.assertAlmostEqual(got[1], 14.56, delta=0.75)


if __name__ == '__main__':
    unittest.main()
