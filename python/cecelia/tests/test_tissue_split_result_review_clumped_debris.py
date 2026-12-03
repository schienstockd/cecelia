"""Dust in clumps of a few pixels must not set a channel's scale or its glass/tissue cut.

RESULT-REVIEW: result-0d732ed8

Debris 20× brighter than the tissue in 2×2 or 3×3 clumps (20–30 µm, still dust) survived a cap at each
pixel's brightest neighbour: it set the channel's scale, and past ~1% of the slide also the Otsu cut,
so the glass around the sections was read as tissue — 1.3–3.4 mm² for a 1 mm² section. Expected values
come from how the slide is built: two 1 mm² sections on glass."""
import unittest

import numpy as np
from scipy import ndimage as ndi

from cecelia.utils import tissue_split_utils as T

PX = 10.0   # µm per pixel


def _slide(seed, frac, k):
    """300 × 400 px (3 × 4 mm): two 1 mm² sections (1000) on glass (50); about `frac` of the pixels
    set to 20000 in k × k clumps."""
    rng = np.random.default_rng(seed)
    m = np.zeros((300, 400), bool)
    m[50:150, 50:150] = True
    m[150:250, 250:350] = True
    img = np.where(m, 1000.0, 50.0) + rng.normal(0, 10, m.shape)
    clumps = ndi.binary_dilation(rng.random(m.shape) < frac / (k * k), np.ones((k, k), bool))
    img[clumps] = 20000.0
    return img[None]


class TestClumpedDebris(unittest.TestCase):

    def test_two_sections_of_1_mm2_under_clumped_dust(self):
        for k in (2, 3):
            for frac in (0.006, 0.01, 0.02):
                for seed in (0, 3):
                    msg = f"{k}x{k} clumps, {frac}, seed {seed}"
                    lab, areas = T.split_tissue_labels(T.tissue_signal(_slide(seed, frac, k)), PX,
                                                       T.SplitParams())
                    self.assertEqual(len(areas), 2, msg=msg)
                    for a in areas.values():
                        self.assertAlmostEqual(a, 1.0, delta=0.05, msg=msg)
                    self.assertEqual(lab[20, 380], 0, msg=msg)                 # glass
                    self.assertEqual(lab[200, 100], 0, msg=msg)


if __name__ == '__main__':
    unittest.main()
