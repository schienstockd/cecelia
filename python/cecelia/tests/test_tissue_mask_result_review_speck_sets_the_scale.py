"""A saturated speck must not become a channel's scale in `tissue_mask` and leave the section unmasked.

RESULT-REVIEW: result-62db45e0

A scale read from what lies clearly above the channel's median is the speck when the section is the
majority of the plane (its median is the section, and only the speck is above it), or when a sparse
biopsy is smaller than the speck; clipped at the speck, Otsu split the speck from everything else.
Expected values come from how the plane is built: glass 50 ± 5, a section at 100 (2× the glass), a
saturated (65535) disc of radius 30 px (0.27%) or 36 px (0.38%) on a 1024 × 1024 plane."""
import unittest

import numpy as np

from cecelia.utils import tissue_utils


def _plane(y0, y1, x0, x1, speck_r):
    rng = np.random.default_rng(0)
    n = 1024
    m = np.zeros((n, n), bool)
    m[y0:y1, x0:x1] = True
    yy, xx = np.mgrid[:n, :n]
    speck = (yy - 950) ** 2 + (xx - 950) ** 2 < speck_r ** 2
    img = np.where(m, 100.0, 50.0) + rng.normal(0, 5, (n, n))
    img[speck] = 65535.0
    return img.astype(np.float32), m


class TestSpeckSetsTheScale(unittest.TestCase):

    def test_section_found_beside_a_saturated_speck(self):
        cases = {
            "section 56%": ((0, 768, 0, 768), 30),       # 768² of 1024²: the median is the section
            "biopsy 0.30%": ((300, 356, 300, 356), 36),   # 56² px, smaller than the 0.38% speck
        }
        for name, (box, r) in cases.items():
            plane, m = _plane(*box, r)
            mask = tissue_utils.tissue_mask(plane)
            self.assertGreater((mask & m).sum() / m.sum(), 0.95, msg=name)


if __name__ == "__main__":
    unittest.main()
