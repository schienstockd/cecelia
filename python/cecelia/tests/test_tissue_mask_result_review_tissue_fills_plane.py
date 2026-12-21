"""A plane that is all tissue, no glass, must come out as (nearly) all tissue, not an empty mask.

RESULT-REVIEW: result-639c67e5

With no glass, Otsu splits the tissue's own texture; the noise floor read the dimmer tissue as glass,
took the nuclei texture for its noise and raised the cut over every pixel, so `tissue_mask` returned
nothing — the import probe read 0% tissue and registration lost its metric mask. Expected values
come from how the plane is built: a 1400 × 1400 plane of tissue everywhere, 200 counts plus nuclei
(5% of pixels, blurred 1.5 px, × 3000) and noise SD 20."""
import unittest

import numpy as np
from scipy import ndimage as ndi

from cecelia.utils import tissue_utils


def _plane():
    rng = np.random.default_rng(0)
    n = 1400
    spots = ndi.gaussian_filter((rng.random((n, n)) < 0.05).astype(float), 1.5)
    return (200 + 3000 * spots + rng.normal(0, 20, (n, n))).astype(np.float32)


class TestTissueFillsPlane(unittest.TestCase):

    def test_all_tissue_is_found(self):
        mask = tissue_utils.tissue_mask(_plane())
        self.assertGreater(mask.mean(), 0.9, msg=f"{mask.mean():.3%} of an all-tissue plane")


if __name__ == "__main__":
    unittest.main()
