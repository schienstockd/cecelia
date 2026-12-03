"""A background-subtracted channel (glass clipped to exact 0) must not move the glass/tissue cut into
the glass.

RESULT-REVIEW: result-12cdc146

On a log scale the glass's exact zeros sit far from its positive noise, so Otsu split the glass there:
the scale became the glass and the glass scaled towards 1 — the sections read 1.3–2.9 mm², or the
whole slide one tissue of 25–100 mm². Expected values come from how the slide is built: two 1 mm²
sections, in an ordinary channel (glass 50, tissue 1000) and a background-subtracted one (glass
clip(N(0, 30), 0), tissue 500 ± 30)."""
import unittest

import numpy as np

from cecelia.utils import tissue_split_utils as T

PX = 10.0   # µm per pixel


def _slide(seed, size, corners, both=True):
    rng = np.random.default_rng(seed)
    m = np.zeros((size, size), bool)
    for y, x in corners:
        m[y:y + 100, x:x + 100] = True
    plain = np.where(m, 1000.0, 50.0) + rng.normal(0, 10, m.shape)
    bgsub = np.clip(np.where(m, 500.0 + rng.normal(0, 30, m.shape), rng.normal(0, 30, m.shape)), 0, None)
    return np.stack([plain, bgsub]) if both else bgsub[None]


class TestBackgroundSubtractedChannel(unittest.TestCase):

    def test_two_sections_of_1_mm2(self):
        cases = [(400, [(50, 50), (250, 250)], True), (600, [(50, 50), (400, 400)], True),
                 (400, [(50, 50), (250, 250)], False)]
        for seed in (0, 1):
            for size, corners, both in cases:
                msg = f"seed {seed}, {size} px, {'with a plain channel' if both else 'alone'}"
                lab, areas = T.split_tissue_labels(T.tissue_signal(_slide(seed, size, corners, both)),
                                                   PX, T.SplitParams())
                self.assertEqual(len(areas), 2, msg=msg)
                for a in areas.values():
                    self.assertAlmostEqual(a, 1.0, delta=0.05, msg=msg)
                self.assertEqual(lab[200, 20], 0, msg=msg)                      # glass


if __name__ == '__main__':
    unittest.main()
