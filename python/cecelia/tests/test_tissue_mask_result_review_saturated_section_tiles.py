"""A section saturated at the camera ceiling must not pull brighter camera tiles into `tissue_mask`.

RESULT-REVIEW: result-e6a92ec4

An ordinary section clipped at an 8-bit ceiling ties at the 99.5th percentile like a debris clump;
a flat-field residual's brighter tiles must stay glass beside it. Expected values come from how the plane is built: glass 50
± 5, one 300 × 300 px section at 400 clipped to 255, every other 128 px tile 8% or 15% brighter, on
1024². The mask is the section, grown by at most the closing."""
import unittest

import numpy as np

from cecelia.utils import tissue_utils

N = 1024
TILE = 128


def _plane(residual):
    rng = np.random.default_rng(0)
    m = np.zeros((N, N), bool)
    m[300:600, 300:600] = True
    img = np.where(m, 400.0, 50.0) + rng.normal(0, 5, (N, N))
    ty, tx = np.mgrid[:N, :N] // TILE
    img *= np.where((ty + tx) % 2 == 1, 1.0 + residual, 1.0)
    return np.minimum(img, 255.0).astype(np.float32), m


class TestSaturatedSectionTiles(unittest.TestCase):

    def test_saturated_section_on_bright_tiles_stays_alone(self):
        for residual in (0.08, 0.15):
            plane, m = _plane(residual)
            mask = tissue_utils.tissue_mask(plane)
            msg = f"tiles +{residual:.0%}"
            self.assertGreater((mask & m).sum() / m.sum(), 0.98, msg=msg)
            self.assertLess((mask & ~m).sum(), 0.05 * m.sum(), msg=f"{msg}: glass in the mask")


if __name__ == "__main__":
    unittest.main()
