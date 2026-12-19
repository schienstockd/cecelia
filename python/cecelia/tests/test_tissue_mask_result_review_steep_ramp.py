"""A small biopsy under a steep illumination ramp must be the mask, not the brighter half of the glass.

RESULT-REVIEW: result-f020b717

A region of glass brighter than the cut that touches the plane's border was given an inner rim along
that border — on a ramp, the brightest glass — so it passed for tissue with an edge and the mask
was over half the slide. Expected values come from how the plane is built: glass 50 with noise SD 3,
rising by 50, 100 or 300 counts from left to right; one 60 × 60 px section at 1000 in a 1400 × 1400
plane (0.18%)."""
import unittest

import numpy as np

from cecelia.utils import tissue_utils

N, SIDE = 1400, 60


def _plane(ramp):
    rng = np.random.default_rng(0)
    m = np.zeros((N, N), bool)
    m[400:400 + SIDE, 900:900 + SIDE] = True
    img = 50.0 + ramp * np.arange(N)[None, :] / (N - 1) + rng.normal(0, 3, (N, N))
    img[m] = 1000.0
    return img.astype(np.float32), m


class TestSteepRamp(unittest.TestCase):

    def test_the_mask_is_the_section(self):
        for ramp in (50, 100, 300):
            plane, m = _plane(ramp)
            mask = tissue_utils.tissue_mask(plane)
            self.assertGreater((mask & m).sum() / m.sum(), 0.95, msg=f"ramp +{ramp}")
            self.assertLess(mask.sum(), 1.5 * m.sum(), msg=f"ramp +{ramp}: {mask.mean():.3%} of the plane")


if __name__ == "__main__":
    unittest.main()
