"""RESULT-REVIEW: result-8b2edcd6
RESULT-REVIEW: result-82a4fd83
RESULT-REVIEW: result-463ed257
RESULT-REVIEW: result-290efe7d
RESULT-REVIEW: result-342d7dc4
RESULT-REVIEW: result-8169e62f
Halos of crowded cells and of cells that fill the frame, and a nucleus in two pieces, after a drawn edit."""
import unittest

import numpy as np

from cecelia.utils.label_sibling_utils import follow_matched, follow_siblings, halo_settings
from cecelia.utils.segmentation_utils import halo_labels


def _followed(base, now, made_with, logged, t=0):
    """The halo grown with `made_with` after `base` became `now` at timepoint `t`."""
    levels, axes = [np.stack([halo_labels(b, *made_with) for b in base])], ['T', 'Y', 'X']
    follow_siblings(base, now, levels, axes, [t], halo_settings(base, levels[0], axes, [t], logged))
    return levels[0]


class TestCrowded(unittest.TestCase):
    def setUp(self):
        crowded = np.zeros((66, 66), np.uint32)                 # 12 px cells, 4 px gaps: no halo reaches 8 px
        for k, (y, x) in enumerate(np.ndindex(4, 4), 1):
            crowded[2 + 16 * y:14 + 16 * y, 2 + 16 * x:14 + 16 * x] = k
        sparse = np.zeros_like(crowded)
        sparse[27:39, 27:39] = 1
        self.crowded, self.sparse = crowded, sparse

    def check(self, base, logged):
        now = base.copy()
        now[0][base[0] == 6] = 0
        for whole in (False, True):
            with self.subTest(whole=whole):
                got = _followed(base, now, (8, whole), logged and (8, whole))
                np.testing.assert_array_equal(got, np.stack([halo_labels(b, 8, whole) for b in now]))

    def test_the_size_the_run_used(self):
        self.check(self.crowded[None], True)

    def test_no_run_on_record_a_sparse_timepoint_shows_it(self):
        self.check(np.stack([self.crowded, self.crowded, self.sparse]), None)

    def test_the_mask_wins_when_its_halo_reaches_further(self):
        base = self.sparse[None]
        self.assertEqual(halo_settings(base, halo_labels(base[0], 8)[None], ['T', 'Y', 'X'], [0], (4, False)), (8, False))

    def test_the_mask_wins_over_a_size_it_does_not_show(self):
        """Segmented at another pixel size than today's, or the run on record isn't the one that made the mask."""
        base = np.stack([self.crowded, self.sparse])            # edited where crowded, sparse elsewhere
        now = base.copy()
        now[0][base[0] == 6] = 0
        for made, logged in (((4, False), (8, False)), ((4, False), (8, True)), ((4, True), (4, False)), ((8, True), (4, True))):
            with self.subTest(made=made, logged=logged):
                got = _followed(base, now, made, logged)
                np.testing.assert_array_equal(got, np.stack([halo_labels(b, *made) for b in now]))

    def test_a_blank_border_or_an_old_hole_is_not_a_smaller_halo(self):
        for gap in (2, 3, 4, 6):
            cells = np.zeros((6 * (12 + gap),) * 2, np.uint32)
            for k, (y, x) in enumerate(np.ndindex(6, 6), 1):
                y, x = (gap // 2 + (12 + gap) * v for v in (y, x))
                cells[y:y + 12, x:x + 12] = k
            for whole in (False, True):
                grown = halo_labels(cells, 8, whole)
                border = [np.pad(a, 10) for a in (cells, grown)]       # segmented in the valid part only
                hole = [np.where(a == 15, 0, a) for a in (cells, grown)]   # removed, its neighbours not grown in
                for name, (base, halo) in (('border', border), ('hole', hole)):
                    with self.subTest(name, gap=gap, whole=whole):
                        self.assertEqual(halo_settings(base[None], halo[None], ['T', 'Y', 'X'], [0], (8, whole)), (8, whole))
                        self.assertNotEqual(halo_settings(self.sparse[None], halo_labels(self.sparse, 4, whole)[None],
                                                          ['T', 'Y', 'X'], [0], (8, whole)), (8, whole))

    def test_no_cell_where_it_looks(self):
        base = np.zeros((60, *self.sparse.shape), np.uint32)
        base[20:24] = self.sparse
        now = base.copy()
        now[40] = self.sparse * 2                                      # drawn where no cell was near in time
        for made in ((4, True), (4, False)):
            got = _followed(base, now, made, made, t=40)
            np.testing.assert_array_equal(got[40], halo_labels(now[40], *made))


class TestCellsFillTheFrame(unittest.TestCase):
    def test_the_halo_still_follows(self):
        base = np.ones((1, 20, 40), np.uint32)
        base[..., 20:] = 2
        moved, gone = base.copy(), np.where(base == 1, 0, base)
        moved[0, :, 15:20] = 2
        for now in (moved, gone):
            for whole in (False, True):
                with self.subTest(whole=whole):
                    np.testing.assert_array_equal(_followed(base, now, (5, whole), (5, whole)),
                                                  halo_labels(now[0], 5, whole)[None])
        # no run on record and no ring to read: the part inside the cells follows
        np.testing.assert_array_equal(_followed(base, moved, (5, True), None), moved)


class TestNucleusInTwoPieces(unittest.TestCase):
    def test_a_piece_beside_the_cell_goes_with_the_rest(self):
        base = np.zeros((30, 40), np.uint32)
        base[5:20, 2:17], base[5:20, 17:32] = 1, 2
        nuc = np.zeros_like(base)
        nuc[8:14, 4:10], nuc[22:25, 4:10] = 1, 1                # the second piece lies below the cell
        nuc[8:14, 20:26] = 2
        merged, gone = np.where(base == 1, 2, base), np.where(base == 1, 0, base)
        np.testing.assert_array_equal(follow_matched(base, merged, nuc), np.where(nuc == 1, 2, nuc))
        np.testing.assert_array_equal(follow_matched(base, gone, nuc), np.where(nuc == 1, 0, nuc))


if __name__ == '__main__':
    unittest.main()
