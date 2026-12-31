"""Where sparse cells may and may not carry a region's outline to the image border.

RESULT-REVIEW: result-4e765852
RESULT-REVIEW: result-bc4136a3
RESULT-REVIEW: result-1d6c1550

Expected values come from the planted layout, cells at random in given boxes: which box a cell is in says
whether it is inside, and where the box ends is the only edge.
"""
import unittest

import numpy as np

from cecelia.utils import region_edge_utils as reu


def _cells(rng, spacing, *spans):
    """Cells at random in a box (µm per axis); in 3D one per ``spacing`` cube, or square if it is thinner."""
    size = np.array([hi - lo for lo, hi in spans], float)
    n = np.prod(size[-2:]) / spacing ** 2 * (max(1.0, size[0] / spacing) if len(spans) == 3 else 1.0)
    return rng.uniform(size=(round(n), len(spans))) * size + [lo for lo, _ in spans]


def _measure(region, extent, probe, others=None):
    mask, step = reu.region_mask(region, extent, 75.0, True, others_um=others)
    return reu.edge_distances(mask, step, probe)


class TestOtherCellsAtTheBorder(unittest.TestCase):
    def test_another_tissue_between_the_region_and_the_border_is_outside(self):
        for spacing in (20, 25, 30):
            for width in (45, 60):
                with self.subTest(spacing=spacing, width=width):
                    rng = np.random.default_rng(spacing + width)
                    region = _cells(rng, spacing, (0, 1000), (width, 1000))
                    other = _cells(rng, 12, (0, 1000), (0, width))
                    inside, _ = _measure(region, (1000, 1000), other, other)
                    self.assertLess(inside.mean(), 0.06)        # the outline reaches 5 to 10 µm past the region

    def test_another_tissue_above_the_region_in_a_stack_is_outside(self):
        for spacing in (20, 25, 30):
            with self.subTest(spacing=spacing):
                rng = np.random.default_rng(spacing)
                region = _cells(rng, spacing, (32, 45), (0, 400), (0, 400))
                other = _cells(rng, 12, (0, 28), (0, 400), (0, 400))
                inside, _ = _measure(region, (45, 400, 400), other[other[:, 0] < 8], other)
                self.assertLess(inside.mean(), 0.05)

    def test_a_sparse_population_among_other_cells_everywhere_has_no_edge(self):
        for seed in range(5):
            with self.subTest(seed=seed):
                rng = np.random.default_rng(seed)
                region = _cells(rng, 25, (0, 1000), (0, 1000))
                _, d = _measure(region, (1000, 1000), region, _cells(rng, 12, (0, 1000), (0, 1000)))
                self.assertTrue(np.isnan(d).all())


class TestUnevenDensity(unittest.TestCase):
    def test_a_dense_rim_joined_to_sparse_tissue_keeps_its_edge_at_the_glass(self):
        for rim in (150, 200):
            with self.subTest(rim=rim):
                rng = np.random.default_rng(rim)
                dense = _cells(rng, 10, (0, 1000), (40, rim))
                _, d = _measure(np.r_[dense, _cells(rng, 30, (0, 1000), (rim, 1000))], (1000, 1000), dense)
                at_edge = dense[:, 1] < 60
                self.assertTrue(np.isfinite(d).all())
                self.assertLess(np.median(d[at_edge]), 20)      # within 20 µm of where the tissue ends

    def test_sparse_tissue_joined_to_dense_has_no_edge_at_the_border(self):
        for a, b in ((8, 28), (10, 30), (10, 20)):
            with self.subTest(dense=a, sparse=b):
                rng = np.random.default_rng(a + b)
                cells = np.r_[_cells(rng, a, (0, 1000), (0, 500)), _cells(rng, b, (0, 1000), (500, 1000))]
                self.assertTrue(np.isnan(_measure(cells, (1000, 1000), cells)[1]).all())


class TestGlassBesideSparseCells(unittest.TestCase):
    def test_a_long_strip_of_glass_keeps_its_edge(self):
        for spacing in (20, 25, 30):
            with self.subTest(spacing=spacing):
                cells = _cells(np.random.default_rng(spacing), spacing, (0, 1000), (40, 1000))
                _, d = _measure(cells, (1000, 1000), cells)
                self.assertLess(np.median(d[cells[:, 1] < 60]), 20)


if __name__ == "__main__":
    unittest.main()
