"""One saturated speck must not take Otsu's cut from a dim section in `tissue_mask`.

RESULT-REVIEW: result-0e52c176

Unclipped, a speck at the detector's ceiling sits ~7 log units above everything else, so Otsu split the
speck from the plane and the section came out with no mask at all. Expected values come from how the
plane is built: glass 50 ± 5, a square section at 100 (2× the glass) covering 1.9% or 18.7% of a
1024 × 1024 plane, and a saturated (65535) disc of radius 30 px — 0.27% of the plane — away from it."""
import unittest

import numpy as np

from cecelia.utils import tissue_utils


def _plane(side):
    rng = np.random.default_rng(0)
    n = 1024
    m = np.zeros((n, n), bool)
    m[100:100 + side, 100:100 + side] = True
    yy, xx = np.mgrid[:n, :n]
    speck = (yy - 900) ** 2 + (xx - 900) ** 2 < 30 ** 2
    img = np.where(m, 100.0, 50.0) + rng.normal(0, 5, (n, n))
    img[speck] = 65535.0
    return img.astype(np.float32), m


class TestSaturatedSpeck(unittest.TestCase):

    def test_section_found_beside_a_saturated_speck(self):
        for side in (141, 443):                          # 1.9% and 18.7% of the plane
            plane, m = _plane(side)
            mask = tissue_utils.tissue_mask(plane)
            self.assertGreater((mask & m).sum() / m.sum(), 0.95, msg=f"side {side}")


if __name__ == "__main__":
    unittest.main()
