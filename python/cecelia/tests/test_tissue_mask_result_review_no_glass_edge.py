"""A plane whose tissue touches every side has no glass in its edge frame: the glass floor must not apply.

RESULT-REVIEW: result-c3cb7548

The glass/tissue cut's floor (`tissue_split_utils._glass_cut`) reads the glass from the plane's edge
frame. On a section cropped or stitched to fill the field the frame is tissue, so the floor became the
tissue's own level plus its noise and `tissue_mask` returned nothing — the import probe read 0% tissue
and slide registration lost its metric mask. Expected values come from how the plane is built: textured
tissue (400 ± 150) everywhere but a glass disc (Poisson 30) of radius 300 px in the middle of a
1500 × 1500 plane."""
import unittest

import numpy as np

from cecelia.utils import tissue_utils


def _plane():
    rng = np.random.default_rng(0)
    yy, xx = np.mgrid[:1500, :1500]
    glass = (yy - 750) ** 2 + (xx - 750) ** 2 < 300 ** 2
    tissue = np.clip(rng.normal(400, 150, glass.shape), 1, None)
    return np.where(glass, rng.poisson(30, glass.shape), tissue).astype(np.float32), ~glass


class TestNoGlassAtTheEdge(unittest.TestCase):

    def test_tissue_on_every_side_is_found(self):
        plane, tissue = _plane()
        mask = tissue_utils.tissue_mask(plane)
        # the glass disc is a hole in the section, which the mask fills by design: only the tissue
        self.assertGreater((mask & tissue).sum() / tissue.sum(), 0.95)


if __name__ == "__main__":
    unittest.main()
