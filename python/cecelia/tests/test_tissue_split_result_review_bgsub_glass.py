"""A background-subtracted slide's glass — mostly exact zeros — must not hide its noise from the cut's floor.

RESULT-REVIEW: result-cc7e6780

On glass that is 0 on 70% of the pixels and half-normal (σ 5) on the rest, the MAD is 0, and the plain
SD of all the glass (≈ 2.5, diluted by the zeros) put the floor 2.5 σ inside the non-zero glass: its
tail came out as tissue — 2 to 7 tissues of 5–15 mm² for one 1 mm² section. Expected values come from
how the slide is built: one 1 mm² section (100 × 100 px at 10 µm/px, 30 ± 7.5) on a 1000 × 1000 scan."""
import unittest

import numpy as np

from cecelia.utils import tissue_split_utils as T

PX = 10.0   # µm per pixel


def _slide(seed, level=30.0):
    rng = np.random.default_rng(seed)
    shape = (1000, 1000)
    glass = np.where(rng.random(shape) < 0.7, 0.0, np.abs(rng.normal(0, 5, shape)))
    m = np.zeros(shape, bool)
    m[450:550, 450:550] = True
    return np.where(m, rng.normal(level, 7.5, shape), glass).astype(np.float32)[None], m


class TestBackgroundSubtractedGlass(unittest.TestCase):

    def test_one_section_on_zero_floored_glass(self):
        for seed in (0, 1, 2):
            img, m = _slide(seed)
            lab, areas = T.split_tissue_labels(T.tissue_signal(img), PX, T.SplitParams())
            self.assertEqual(len(areas), 1, msg=f"seed {seed}: {areas}")
            self.assertAlmostEqual(next(iter(areas.values())), 1.0, delta=0.1, msg=f"seed {seed}")
            self.assertLess(((lab > 0) & ~m).sum(), 0.5 * m.sum(), msg=f"seed {seed}")   # not the glass


if __name__ == "__main__":
    unittest.main()
