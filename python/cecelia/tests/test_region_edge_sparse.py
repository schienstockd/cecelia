"""The image border is no edge for sparse cells either: the gaps they leave there by chance are
closed (`region_edge_utils._chance_gaps`).

Expected values come from the planted layout: cells placed at random over a whole image have no edge in
view, whatever their spacing, so no cell has a distance; with cells up to a line, that line is the only
edge. Dense tissue beside a strip of glass keeps its edge there.
"""
import unittest

import numpy as np

from cecelia.utils import region_edge_utils as reu


def _random_cells(seed, spacing, *spans):
    """Cells at random in a box (µm, one ``(lo, hi)`` per axis), one per ``spacing``² of the last two axes
    — and per ``spacing`` of depth, where the box is deeper than that."""
    size = np.array([hi - lo for lo, hi in spans], float)
    n = round(np.prod(size[-2:]) / spacing ** 2 * max(1.0, size[0] / spacing if len(spans) == 3 else 1.0))
    return np.random.default_rng(seed).uniform(size=(n, len(spans))) * size + [lo for lo, _ in spans]


def _distances(cells, extent, probe=None, close_um=75.0):
    mask, step = reu.region_mask(cells, extent, close_um)
    return reu.edge_distances(mask, step, cells if probe is None else np.atleast_2d(np.asarray(probe, float)))[1]


class TestSparseTissueFillsTheImage(unittest.TestCase):
    def test_no_cell_has_a_distance(self):
        for spacing in (10, 16, 20, 25, 30):
            for seed in range(20):
                with self.subTest(spacing=spacing, seed=seed):
                    d = _distances(_random_cells(seed, spacing, (0, 500), (0, 500)), (500, 500))
                    self.assertTrue(np.isnan(d).all())

    def test_no_cell_has_a_distance_in_a_stack(self):
        # shallow (one layer of cells, a few layers) and deeper than the closing radius
        for depth in (10, 40, 100):
            for spacing in (20, 25):
                with self.subTest(depth=depth, spacing=spacing):
                    cells = _random_cells(1, spacing, (0, depth), (0, 400), (0, 400))
                    self.assertTrue(np.isnan(_distances(cells, (depth, 400, 400))).all())


class TestDriftPadding(unittest.TestCase):
    """The frame of a drift-corrected movie is its image, wherever that lies on the padded canvas."""

    def _mask(self, cells, others, size, at):
        step, canvas = reu.grid_step(75.0), (size + 160, size + 160)
        box = [(a, a + size) for a in at]
        window = reu.frame_window(box, canvas, step)
        shift = np.array(at) - reu.window_origin(window, step)
        return reu.region_mask(cells + shift, canvas, 75.0, True, window, others_um=others + shift, box_um=box)[0]

    def test_tissue_filling_a_padded_image_has_no_edge(self):
        for at in ((80, 60), (83.7, 61.2)):                         # on the 5 µm grid, and off it
            for seed in range(5):
                with self.subTest(at=at, seed=seed):
                    cells = _random_cells(seed, 25, (0, 500), (0, 500))
                    self.assertTrue(self._mask(cells, np.zeros((0, 2)), 500, at).all())

    def test_cells_the_image_border_cuts_are_no_layer(self):
        # one row of other cells, centred 3 µm from each side, all round a dense region that runs off the image
        inner = np.stack(np.meshgrid(*[np.arange(12, 490, 10)] * 2, indexing="ij"), -1).reshape(-1, 2).astype(float)
        row = np.arange(3, 500, 10.0)
        cut = np.concatenate([np.c_[row, np.full(len(row), v)][:, o] for v in (3.0, 497.0) for o in ([0, 1], [1, 0])])
        for at in ((80, 60), (84.5, 64.5), (80.5, 60.5)):
            with self.subTest(at=at):
                self.assertTrue(self._mask(inner, cut, 500, at).all())


class TestRealEdges(unittest.TestCase):
    def test_sparse_tissue_reads_the_distance_to_its_one_real_edge(self):
        # cells 25 µm apart from the left border to x = 600: runs off the image on three sides
        for seed in range(5):
            with self.subTest(seed=seed):
                cells = _random_cells(seed, 25, (0, 1000), (0, 600))
                d = _distances(cells, (1000, 1000), [[500, 20], [30, 300]])
                np.testing.assert_allclose(d, [580, 300], atol=60)   # random cells dent the edge by up to two spacings

    def test_dense_tissue_beside_sparse_cells_keeps_its_edge_at_the_glass(self):
        dense = np.stack(np.meshgrid(np.arange(0, 1000, 10), np.arange(40, 401, 10), indexing="ij"), -1).reshape(-1, 2)
        sparse = _random_cells(0, 30, (0, 1000), (700, 1000))
        d = _distances(np.r_[dense, sparse], (1000, 1000), [500, 40])
        self.assertLess(d[0], 10)


class TestChanceGaps(unittest.TestCase):
    """20 × 20 grid points, the region everywhere but in the pockets drawn; one region cell per 4 points."""

    def _closed(self, *pockets, others=None):
        base = np.ones((20, 20), bool)
        for rows, cols in pockets:
            base[rows, cols] = False
        cells = np.where(base, 1, 0)
        out = reu._chance_gaps(~base, base, cells, others, 5.0, 75.0, np.full(base.shape, 0.25))
        return [bool(out[rows, cols].all()) for rows, cols in pockets]

    def test_a_pocket_is_closed_up_to_twenty_expected_cells(self):
        self.assertEqual(self._closed((slice(0, 8), slice(2, 12))), [True])           # 80 points: 20 cells
        self.assertEqual(self._closed((slice(0, 9), slice(2, 11))), [False])          # 81 points

    def test_a_hole_inside_is_not_the_frames(self):
        self.assertEqual(self._closed((slice(5, 8), slice(5, 8))), [False])

    def test_a_whole_side_is_never_a_gap(self):
        self.assertEqual(self._closed((slice(0, 1), slice(0, 20))), [False])
        self.assertEqual(self._closed((slice(0, 1), slice(0, 19))), [True])

    def test_other_cells_in_the_pocket_keep_it_open(self):
        others = np.zeros((20, 20), int)
        others[0:3, 5:8] = 1                                                          # none beside the region
        self.assertEqual(self._closed((slice(0, 3), slice(5, 8)), (slice(17, 20), slice(5, 8)), others=others), [False, True])


class TestSpacing(unittest.TestCase):
    def test_spacing_is_the_side_of_the_square_or_cube_per_cell(self):
        self.assertTrue(np.allclose(reu._spacing(np.full((9, 9), 1 / 16), np.ones((9, 9), bool)), 4))
        self.assertTrue(np.allclose(reu._spacing(np.full((9, 9, 9), 1 / 64), np.ones((9, 9, 9), bool)), 4))
        # 2 planes with a cell per 4 × 4 × 2 points: one layer of cells
        self.assertTrue(np.allclose(reu._spacing(np.full((2, 9, 9), 1 / 32), np.ones((2, 9, 9), bool)), 4))
        self.assertTrue((reu._spacing(np.zeros((9, 9)), np.ones((9, 9), bool)) == 0).all())       # not known

    def test_local_density_tells_dense_from_sparse_beside_it(self):
        cells = np.zeros((200, 200), int)
        cells[::2, :100:2] = 1                                  # 1 in 4 grid points, and 1 in 36 beside it
        cells[::6, 100::6] = 1
        d = reu._local_density(cells, np.ones(cells.shape, bool), 5.0, 75.0)
        np.testing.assert_allclose(d[100, [20, 60]], 1 / 4, rtol=0.1)
        np.testing.assert_allclose(d[100, [150, 180]], 1 / 36, rtol=0.15)

    def test_the_distance_used_is_returned(self):
        self.assertEqual(reu.region_shape(_random_cells(0, 10, (0, 500), (0, 500)), (500, 500))[2], 20)
        used = reu.region_shape(_random_cells(0, 25, (0, 500), (0, 500)), (500, 500))[2]
        self.assertGreater(used, 20)


if __name__ == "__main__":
    unittest.main()
