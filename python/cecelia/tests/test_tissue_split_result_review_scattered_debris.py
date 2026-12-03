"""Bright debris scattered over the glass must not set a channel's scale.

RESULT-REVIEW: result-835afe96

With specks far brighter than tissue covering more than 0.5% of the pixels, the channel's 99.5th
percentile was the debris, so the tissue scaled to ~0.05 and the glass, littered with smoothed specks,
cleared the threshold: the glass came out as 2–3 "tissues" of 2–4 mm² each, each under the QC's
whole-slide share. Expected values come from how the slide is built: 1 mm² sections on glass."""
import unittest

import numpy as np

from cecelia.utils import tissue_split_utils as T

PX = 10.0   # µm per pixel


def _slide(seed, frac, two=True):
    """300 × 400 px (3 × 4 mm): one or two 1 mm² sections (1000) on glass (50), `frac` of the pixels
    set to 20000 (single-pixel debris)."""
    rng = np.random.default_rng(seed)
    m = np.zeros((300, 400), bool)
    m[50:150, 50:150] = True
    if two:
        m[150:250, 250:350] = True
    img = np.where(m, 1000.0, 50.0) + rng.normal(0, 10, m.shape)
    img[rng.random(m.shape) < frac] = 20000.0
    return img[None]


class TestScatteredDebris(unittest.TestCase):

    def test_two_sections_under_debris(self):
        for seed in (0, 2, 3):
            for frac in (0.006, 0.01):
                lab, areas = T.split_tissue_labels(T.tissue_signal(_slide(seed, frac)), PX,
                                                   T.SplitParams())
                msg = f"seed {seed} debris {frac}"
                self.assertEqual(len(areas), 2, msg=msg)
                for a in areas.values():
                    self.assertAlmostEqual(a, 1.0, delta=0.05, msg=msg)
                self.assertEqual(lab[20, 380], 0, msg=msg)                 # glass
                self.assertEqual(lab[200, 100], 0, msg=msg)

    def test_one_section_under_debris(self):
        lab, areas = T.split_tissue_labels(T.tissue_signal(_slide(3, 0.006, two=False)), PX,
                                           T.SplitParams())
        self.assertEqual(len(areas), 1)
        self.assertAlmostEqual(next(iter(areas.values())), 1.0, delta=0.05)
        self.assertEqual(lab[200, 300], 0)                                  # glass


if __name__ == '__main__':
    unittest.main()
