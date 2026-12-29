"""A small section on tiled glass must stay the only tissue in `tissue_mask`.

RESULT-REVIEW: result-2fe9fcbf

Each channel clips its top 0.5% at the 99.5th percentile, so a section covering under ~1% of the plane
is mostly clipped pixels and looks like a saturated clump; the flat-field residual's brighter tiles
must stay glass all the same. Expected values come from how the plane is built: glass 50 ± 5, one section at
400 of 80, 90 or 100 px a side (0.6–1.0% of 1024²), every other 128 px tile 8% or 15% brighter; one or
four identical channels. The mask is the section, grown by at most the closing."""
import unittest

import numpy as np

from cecelia.utils import tissue_utils

N = 1024
TILE = 128


def _plane(side, residual, seed=0):
    rng = np.random.default_rng(seed)
    m = np.zeros((N, N), bool)
    m[400:400 + side, 400:400 + side] = True
    img = np.where(m, 400.0, 50.0) + rng.normal(0, 5, (N, N))
    ty, tx = np.mgrid[:N, :N] // TILE
    img *= np.where((ty + tx) % 2 == 1, 1.0 + residual, 1.0)
    return img.astype(np.float32), m


class TestRecutSmallSection(unittest.TestCase):

    def test_small_section_on_bright_tiles_stays_alone(self):
        for side in (80, 90, 100):
            for residual in (0.08, 0.15):
                for n_ch in (1, 4):
                    msg = f"side {side}, tiles +{residual:.0%}, {n_ch} channel(s)"
                    planes = [_plane(side, residual, seed=k)[0] for k in range(n_ch)]
                    m = _plane(side, residual)[1]
                    mask = tissue_utils.tissue_mask(planes if n_ch > 1 else planes[0])
                    self.assertGreater((mask & m).sum() / m.sum(), 0.95, msg=msg)
                    self.assertLess((mask & ~m).sum(), 0.5 * m.sum(), msg=f"{msg}: glass in the mask")


if __name__ == "__main__":
    unittest.main()
