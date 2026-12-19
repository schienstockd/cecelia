"""`_snap_to_frame` fills the strip between a region and the frame only when that strip is at most
`FRAME_SNAP_UM` wide, straight along the axis, and nothing else.

Expected values are hand-worked from the definition (`region_edge_utils.FRAME_SNAP_UM` = 20 µm, so
k = ceil(20 / step) grid steps: 4 at a 5 µm step, the 75 µm default radius; 1 at a 20 µm step,
close_um = 300): along a line, a region whose nearest grid point is j ≤ k steps from the frame's grid
point gets points 0 … j−1 set; j > k leaves the line alone. Never from the code's output.
"""
import unittest

import numpy as np

from cecelia.utils import region_edge_utils as reu


def _cols(n_rows, n_cols, first, last=None):
    """A mask with columns ``first … last`` (inclusive; default to the end) set in every row."""
    m = np.zeros((n_rows, n_cols), bool)
    m[:, first: (n_cols if last is None else last + 1)] = True
    return m


class TestSnapToFrame(unittest.TestCase):
    def test_k_steps_from_the_frame_snaps(self):
        # 5 µm step → k = 4: a region from column 4 (20 µm) is extended to column 0
        out = reu._snap_to_frame(_cols(3, 20, 4), 5.0)
        np.testing.assert_array_equal(out, _cols(3, 20, 0))

    def test_gap_just_over_the_snap_distance_is_left_alone(self):
        # 5 µm step: columns 5 (25 µm) and 6 (30 µm) are past k = 4 — the glass strip stays empty,
        # with no strip of region floating between it and the frame
        for first in (5, 6, 7, 8):
            with self.subTest(first=first):
                m = _cols(3, 20, first)
                np.testing.assert_array_equal(reu._snap_to_frame(m, 5.0), m)

    def test_coarse_grid_snaps_one_step_only(self):
        # 20 µm step (close_um = 300) → k = 1: column 1 (20 µm) snaps, column 2 (40 µm) does not
        np.testing.assert_array_equal(reu._snap_to_frame(_cols(3, 10, 1), 20.0), _cols(3, 10, 0))
        m = _cols(3, 10, 2)
        np.testing.assert_array_equal(reu._snap_to_frame(m, 20.0), m)

    def test_far_side_snaps_the_same_way(self):
        # 20 columns, 5 µm step: a region ending at column 15 (4 steps from column 19) reaches 19;
        # one ending at column 14 (5 steps) does not
        np.testing.assert_array_equal(reu._snap_to_frame(_cols(3, 20, 0, 15), 5.0), _cols(3, 20, 0))
        m = _cols(3, 20, 0, 14)
        np.testing.assert_array_equal(reu._snap_to_frame(m, 5.0), m)

    def test_strip_does_not_grow_away_from_the_frame(self):
        # a one-point-thick region at column 1 fills column 0 only — the strip is the gap, not k wide
        m = _cols(3, 20, 1, 1)
        np.testing.assert_array_equal(reu._snap_to_frame(m, 5.0), _cols(3, 20, 0, 1))

    def test_strip_does_not_widen_along_the_frame(self):
        # a region touching the top for columns 8 … 11 only, its top row 2 steps in: rows 0 … 1 are
        # set in exactly those columns, none either side
        m = np.zeros((30, 30), bool)
        m[2:20, 8:12] = True
        want = m.copy()
        want[0:2, 8:12] = True
        np.testing.assert_array_equal(reu._snap_to_frame(m, 5.0), want)

    def test_thin_stack_fills_every_plane_but_not_sideways(self):
        # 5 planes at a 5 µm step: the last plane is 4 steps (= k) from the first, so a region on it
        # runs off the stack at the bottom too — every plane is set over its footprint, nothing beside it
        m = np.zeros((5, 20, 20), bool)                     # footprint 8 steps from every x/y side
        m[4, 8:12, 8:12] = True
        want = np.zeros_like(m)
        want[:, 8:12, 8:12] = True
        np.testing.assert_array_equal(reu._snap_to_frame(m, 5.0), want)


def _grid_cells(y0, y1, x0, x1, spacing=10.0):
    ys, xs = np.meshgrid(np.arange(y0, y1, spacing), np.arange(x0, x1, spacing), indexing="ij")
    return np.c_[ys.ravel(), xs.ravel()]


class TestRegionMaskFrameSnap(unittest.TestCase):
    def test_glass_wider_than_the_snap_distance_stays_outside(self):
        # cells from x = 35 µm (1000 µm frame, 75 µm radius): the glass at x < 25 µm is more than
        # 20 µm from the tissue and is not tissue anywhere in it
        mask, step = reu.region_mask(_grid_cells(0, 1000, 35, 1000), (1000, 1000), close_um=75)
        probes = np.array([[500.0, x] for x in (1.0, 6.0, 11.0, 16.0, 21.0)])
        inside, _ = reu.edge_distances(mask, step, probes)
        self.assertFalse(inside.any())

    def test_tissue_within_the_snap_distance_reaches_the_frame(self):
        # cells from x = 15 µm: within 20 µm of the frame, so the tissue runs off the image there
        mask, step = reu.region_mask(_grid_cells(0, 1000, 15, 1000), (1000, 1000), close_um=75)
        inside, _ = reu.edge_distances(mask, step, np.array([[500.0, 0.0]]))
        self.assertTrue(inside[0])


if __name__ == "__main__":
    unittest.main()
