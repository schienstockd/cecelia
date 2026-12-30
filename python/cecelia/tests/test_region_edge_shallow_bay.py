"""RESULT-REVIEW: result-c9d9c536

A small structure of other cells at the image border stays outside a sparse region in a stack about as deep as
the cells' spacing, where every cell is near the first or last plane.

The structure is planted: a half-disc at the border, filled with other cells, and the region everywhere else. So
its cells are outside, and its rim is the region's one edge.
"""
import unittest

import numpy as np

from cecelia.utils import region_edge_utils as reu


class TestShallowBay(unittest.TestCase):
    def test_a_structure_at_the_border_of_a_shallow_stack_is_outside(self):
        size, radius = 500, 56
        for depth in (10, 12):
            for spacing in (25, 30):
                inside, no_edge = [], 0
                for seed in range(10):
                    rng = np.random.default_rng(seed)

                    def cells(apart):
                        um = rng.uniform((0, 0, 0), (depth, size, size), (round((size / apart) ** 2), 3))
                        return um, np.hypot(um[:, 1], um[:, 2] - size / 2) < radius
                    region, in_bay = cells(spacing)
                    region = region[~in_bay]
                    other, in_bay = cells(10)
                    other = other[in_bay]
                    mask, step = reu.region_mask(region, (depth, size, size), 75.0, others_um=other)
                    inside.append(reu.edge_distances(mask, step, other)[0].mean())
                    no_edge += mask.all()
                with self.subTest(depth=depth, spacing=spacing):
                    self.assertLess(np.mean(inside), 0.2)       # the outline reaches 5 to 10 µm past the region
                    self.assertEqual(no_edge, 0)


if __name__ == "__main__":
    unittest.main()
