"""A dim section along the slide edge must not be taken off as uneven light, nor quiet integer glass refused.

RESULT-REVIEW: result-8bd56cee

The glass surface fitted to the slide's edge followed a dim section there, so level glass was tilted and
part of it came out as tissue. And on quiet integer glass most pixel differences are 0, the noise read 0
and a plain ramp was not taken off. Expected values come from how the planes are built: a section over
the left 35% of the scan (35 mm²) and one of 150 × 150 px (2.25 mm²) on glass 100 ± 5; a 1 mm² section on
a 50-count ramp rounded to whole counts."""
import unittest

import numpy as np

from cecelia.utils import tissue_split_utils as T

PX = 10.0   # µm per pixel


def _areas(c, **kw):
    _, areas = T.split_tissue_labels(T.tissue_signal(c[None]), PX, T.SplitParams(**kw))
    return sorted(areas.values(), reverse=True)


class TestEdgeSectionSurface(unittest.TestCase):

    def test_a_dim_edge_section_is_not_light(self):
        for step, rise in ((40, 0), (80, 30)):
            n = 1000
            c = 100.0 + rise * np.linspace(0, 1, n)[None, :] + np.random.default_rng(0).normal(0, 5, (n, n))
            c[:, :350] += step
            c[400:550, 700:850] += step
            got = _areas(c)
            self.assertEqual(len(got), 2, msg=f"+{step}, ramp {rise}: {got}")
            self.assertAlmostEqual(got[0], 35.0, delta=1.0, msg=f"+{step}, ramp {rise}")
            self.assertAlmostEqual(got[1], 2.25, delta=0.12, msg=f"+{step}, ramp {rise}")

    def test_a_ramp_on_quiet_integer_glass(self):
        n = 1400
        c = 100.0 + 50 * np.linspace(0, 1, n)[None, :] + np.random.default_rng(0).normal(0, 0.3, (n, n))
        c[400:500, 900:1000] += 100.0
        got = _areas(np.round(c))
        self.assertEqual(len(got), 1, msg=str(got))
        self.assertAlmostEqual(got[0], 1.0, delta=0.05)


if __name__ == '__main__':
    unittest.main()
