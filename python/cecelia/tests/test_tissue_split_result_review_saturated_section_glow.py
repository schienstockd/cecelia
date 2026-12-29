"""The glow round an overexposed section must not count as tissue when a dim section is found beside it.

RESULT-REVIEW: result-3382bf01

The re-cut below a saturated class put the whole channel on the dim section's scale, so the saturated
section's glow came out as tissue: 14.6–18.8 mm² where it is 9.0. Expected values come from how the
plane is built: a 300 × 300 px section clipped at 65535 (9 mm²) with a blurred glow of 1–10% round it,
a 120 × 120 px one 60 counts up (1.44 mm²), glass 50 ± 5."""
import unittest

import numpy as np
from scipy import ndimage as ndi

from cecelia.utils import tissue_split_utils as T

PX = 10.0   # µm per pixel


def _areas(c, **kw):
    _, areas = T.split_tissue_labels(T.tissue_signal(c[None]), PX, T.SplitParams(**kw))
    return sorted(areas.values(), reverse=True)


class TestSaturatedSectionGlow(unittest.TestCase):

    def test_the_glow_is_not_tissue_and_the_dim_section_is(self):
        m = np.zeros((1024, 1024))
        m[200:500, 200:500] = 1.0
        for glow in (0.01, 0.03, 0.1):
            c = 50.0 + np.random.default_rng(0).normal(0, 5, m.shape)
            c += 65535.0 * np.maximum(m * 1.2, glow * ndi.gaussian_filter(m, 15))
            c[800:920, 800:920] += 60.0
            got = _areas(np.minimum(c, 65535.0))
            self.assertEqual(len(got), 2, msg=f"glow {glow}: {got}")
            self.assertAlmostEqual(got[0], 9.0, delta=0.45, msg=f"glow {glow}")
            self.assertAlmostEqual(got[1], 1.44, delta=0.1, msg=f"glow {glow}")


if __name__ == '__main__':
    unittest.main()
