"""A patch of cells that ends short of the image border, and tissue that runs off it on every side.

RESULT-REVIEW: result-2d8ce22f
RESULT-REVIEW: result-b109d4b7

Expected values come from the planted layout: other cells between a patch and the border are outside it, and
tissue that fills the image has no edge in view, so no cell has a distance.
"""
import unittest

import numpy as np

from cecelia.utils import region_edge_utils as reu


def _cells(rng, spacing, size=1000):
    return rng.uniform(0, size, (round((size / spacing) ** 2), 2))


class TestPatchNearTheBorder(unittest.TestCase):
    def test_other_cells_between_a_mixed_patch_and_the_border_are_outside(self):
        for radius, gap in ((100, 35), (100, 50), (200, 35), (200, 50)):
            for spacing in (20, 25):
                with self.subTest(radius=radius, gap=gap, spacing=spacing):
                    share, at_edge = [], []
                    for seed in range(10):
                        rng = np.random.default_rng(seed)
                        near, other = _cells(rng, spacing), _cells(rng, 12)
                        off = np.hypot(near[:, 0] - 500, near[:, 1] - gap - radius)
                        patch = near[off < radius]
                        mask, step = reu.region_mask(patch, (1000, 1000), 75.0, False, others_um=other)
                        facing = other[(other[:, 1] < gap - 10) & (np.abs(other[:, 0] - 500) < radius / 2)]
                        share.append(reu.edge_distances(mask, step, facing)[0].mean())
                        rim = near[(off < radius) & (off > radius - 15) & (near[:, 1] < gap + radius / 2)]
                        at_edge.extend(reu.edge_distances(mask, step, rim)[1])
                    self.assertLess(max(share), 0.02)
                    self.assertLess(np.median(at_edge), 15)


class TestTissueFillsManyImages(unittest.TestCase):
    def test_hardly_any_image_keeps_a_gap_at_its_border(self):
        # chance can leave one gap too large to be told from a real bay, in about 1 image of 100
        for spacing in (20, 25, 28):
            with self.subTest(spacing=spacing):
                edges = 0
                for seed in range(60):
                    mask, _ = reu.region_mask(_cells(np.random.default_rng(seed), spacing), (1000, 1000), 75.0)
                    edges += not mask.all()
                self.assertLessEqual(edges, 1)


if __name__ == "__main__":
    unittest.main()
