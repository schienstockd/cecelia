"""Brighter camera tiles beside a bright section must not become tissue in `tissue_mask`.

RESULT-REVIEW: result-d2b20996

A tile's step edge passes `_edged`, so only the cut above the glass keeps the brighter flat-field
tiles out. Expected values come
from how the plane is built: glass 50 ± 5, one 300 × 300 px section at 400 (8× the glass) on 1024²,
every other 128 px tile 8% or 15% brighter (a flat-field residual, inside the module's domain). The
mask is the section: 90,000 px, grown by at most the closing."""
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
    return img.astype(np.float32), m


class TestRecutTiles(unittest.TestCase):

    def test_bright_tiles_stay_glass(self):
        for residual in (0.08, 0.15):
            plane, m = _plane(residual)
            mask = tissue_utils.tissue_mask(plane)
            msg = f"tiles +{residual:.0%}"
            self.assertGreater((mask & m).sum() / m.sum(), 0.98, msg=msg)
            self.assertLess((mask & ~m).sum(), 0.05 * m.sum(), msg=f"{msg}: glass in the mask")


if __name__ == "__main__":
    unittest.main()
