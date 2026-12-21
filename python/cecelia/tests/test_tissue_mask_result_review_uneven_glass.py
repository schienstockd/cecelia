"""A small biopsy on glass that is not flat must be the mask, not the brighter part of the glass.

RESULT-REVIEW: result-4f8eb427

A floor on Otsu's cut read from the glass's pixel-scale noise is cleared by a brightness ramp across
the field or by each tile's flat-field residual, and the brighter glass came out as tissue (17-54% of
the slide for a 0.18% section). Expected values come from how the plane is built: glass 50 with noise
SD 3, brightening by 5 or 20 counts from left to right, or each 64 px tile's centre ±2.5 or ±5 counts
off its edges; one 60 × 60 px section at 1000 in a 1400 × 1400 plane."""
import unittest

import numpy as np

from cecelia.utils import tissue_utils

N, SIDE = 1400, 60


def _plane(ramp=0.0, tile_amp=0.0, tile=64):
    rng = np.random.default_rng(0)
    m = np.zeros((N, N), bool)
    m[400:400 + SIDE, 900:900 + SIDE] = True
    xs = np.arange(N)
    glass = 50.0 + ramp * xs[None, :] / (N - 1) + np.zeros((N, 1))
    u = (xs % tile) / (tile - 1) * 2 - 1                              # -1 … 1 across each tile
    hump = 1 - (u[:, None] ** 2 + u[None, :] ** 2)                    # 1 at a tile's centre, -1 at corners
    img = glass + tile_amp * hump + rng.normal(0, 3, (N, N))
    img[m] = 1000.0
    return img.astype(np.float32), m


class TestUnevenGlass(unittest.TestCase):

    def test_the_mask_is_the_section(self):
        cases = {"ramp +5": dict(ramp=5), "ramp +20": dict(ramp=20),
                 "tiles ±2.5": dict(tile_amp=2.5), "tiles ±5": dict(tile_amp=5)}
        for name, kw in cases.items():
            plane, m = _plane(**kw)
            mask = tissue_utils.tissue_mask(plane)
            self.assertGreater((mask & m).sum() / m.sum(), 0.95, msg=name)
            self.assertLess(mask.sum(), 1.5 * m.sum(), msg=f"{name}: {mask.mean():.3%} of the plane")


if __name__ == "__main__":
    unittest.main()
