"""Low-count integer glass must not hide its noise from the glass/tissue cut's floor.

RESULT-REVIEW: result-541893ae

On Poisson glass of mean 3, the glass below an Otsu cut inside its noise (values 0, 1, 2) is more than
half the value 2, so its MAD is 0: the floor `bg + GLASS_CUT_SD · sd` sat at the glass median and never
lifted the cut out of the noise, and the whole slide came out as one tissue of 100 mm². Expected values
come from how the slide is built: one 1 mm² section (100 × 100 px at 10 µm/px, Poisson 25) on Poisson
glass, a 1000 × 1000 px scan."""
import unittest

import numpy as np

from cecelia.utils import tissue_split_utils as T

PX = 10.0   # µm per pixel


def _slide(glass):
    rng = np.random.default_rng(0)
    m = np.zeros((1000, 1000), bool)
    m[450:550, 450:550] = True
    return np.where(m, rng.poisson(25, m.shape), rng.poisson(glass, m.shape)).astype(np.float32)[None]


class TestQuantizedGlass(unittest.TestCase):

    def test_one_section_on_low_count_glass(self):
        for glass in (2, 3, 4):
            lab, areas = T.split_tissue_labels(T.tissue_signal(_slide(glass)), PX, T.SplitParams())
            self.assertEqual(len(areas), 1, msg=f"glass {glass}")
            self.assertAlmostEqual(next(iter(areas.values())), 1.0, delta=0.05, msg=f"glass {glass}")
            self.assertEqual(lab[5, 5], 0, msg=f"glass {glass}")

    def test_mad_zero_glass_still_has_noise(self):
        # half the glass below the cut at one value: MAD 0, but the glass is not noiseless
        rim = np.array([0.0] * 10 + [1.0] * 30 + [2.0] * 60)
        bg, sd = T._glass_stats(rim, 2.99)
        self.assertEqual(bg, 2.0)
        self.assertGreater(sd, 0.5)


if __name__ == "__main__":
    unittest.main()
