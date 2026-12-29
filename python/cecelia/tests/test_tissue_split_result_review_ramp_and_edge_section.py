"""A ramp in the light must be taken off when a dim section runs off the slide edge.

RESULT-REVIEW: result-b75acd27

One stretch of the edge under a section was enough to refuse the glass surface, and the bright side of
the glass came out as a tissue or joined the section. Expected values come from how the planes are
built: glass 100 plus a ramp of 50 or 100 counts, a 300 × 300 px section on the edge (9 mm²) at the
dark or the bright end and one of 100 × 100 px (1 mm²)."""
import unittest

import numpy as np

from cecelia.utils import tissue_split_utils as T

N = 1000


class TestRampAndEdgeSection(unittest.TestCase):

    def test_the_two_sections_are_the_tissues(self):
        for rise, sd, step, x in ((50, 5, 100, 100), (50, 5, 100, 650), (50, 3, 60, 100), (100, 8, 200, 650)):
            c = 100.0 + rise * np.linspace(0, 1, N)[None, :] + np.random.default_rng(0).normal(0, sd, (N, N))
            c[:300, x:x + 300] += step
            c[600:700, 450:550] += step
            _, areas = T.split_tissue_labels(T.tissue_signal(c[None]), 10.0, T.SplitParams())
            msg = f"ramp {rise}, noise {sd}, +{step} at {x}: {areas}"
            self.assertEqual(len(areas), 2, msg=msg)
            big, small = sorted(areas.values(), reverse=True)
            self.assertAlmostEqual(big, 9.0, delta=0.3, msg=msg)
            self.assertAlmostEqual(small, 1.0, delta=0.05, msg=msg)


if __name__ == '__main__':
    unittest.main()
