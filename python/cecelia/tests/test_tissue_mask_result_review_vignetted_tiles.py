"""A stitched scan with dim tile corners (no flat-field correction) must still give its section a mask.

RESULT-REVIEW: result-c3cb7548

A glass floor read from the slide edge takes the tiles' brightness ramp for glass noise; put on
`tissue_mask`'s Otsu cut it rose above the tissue, and an ordinary section (a quarter of the plane, at
2–3× the glass) came out with little or no mask. Expected values come from how the plane is built:
64 px camera tiles whose corners fall to 50% (or 70%), glass 50 ± 5, a 512 × 512 section at 100 or
150 in a 1024 × 1024 plane."""
import unittest

import numpy as np

from cecelia.utils import tissue_utils


def _plane(tile, fall, tissue_level):
    rng = np.random.default_rng(0)
    n = 1024
    m = np.zeros((n, n), bool)
    m[256:768, 256:768] = True
    base = np.where(m, float(tissue_level), 50.0) + rng.normal(0, 5, (n, n))
    u = (np.arange(n) % tile) / (tile - 1) * 2 - 1                  # -1 … 1 across each tile
    r2 = (u[:, None] ** 2 + u[None, :] ** 2) / 2                      # 0 at a tile's centre, 1 at its corners
    return np.clip(base * (1 - (1 - fall) * r2), 1, None).astype(np.float32), m


class TestVignettedTiles(unittest.TestCase):

    def test_section_found_under_tile_vignetting(self):
        for tile, fall, level in ((64, 0.5, 100), (64, 0.5, 150), (128, 0.5, 150), (64, 0.7, 100)):
            plane, m = _plane(tile, fall, level)
            mask = tissue_utils.tissue_mask(plane)
            self.assertGreater((mask & m).sum() / m.sum(), 0.95, msg=f"{tile} {fall} {level}")


if __name__ == "__main__":
    unittest.main()
