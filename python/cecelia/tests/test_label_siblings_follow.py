"""A drawn edit and the masks beside the one it was drawn on (`label_sibling_utils.follow_siblings`): the halo
is the one a segmentation of the edited cells would have grown, a nucleus is with the cell that holds it."""
import unittest

import numpy as np

from cecelia.utils.label_sibling_utils import follow_matched, follow_siblings, halo_growth, halo_settings
from cecelia.utils.segmentation_utils import halo_labels


def _discs(shape, centres, radius):
    out = np.zeros(shape, np.uint32)
    grid = np.ogrid[tuple(slice(n) for n in shape)]
    for i, c in enumerate(centres, 1):
        out[(sum((g - x) ** 2 for g, x in zip(grid, c)) <= radius ** 2) & (out == 0)] = i
    return out


def _levels(full):
    return [full[..., ::2 ** k, ::2 ** k].copy() for k in range(3)]


class TestHaloFollows(unittest.TestCase):
    CENTRES = ((20, 20), (20, 36), (44, 24), (50, 60), (8, 62))          # the first two share a gap

    def edits(self, base):
        """Each kind of edit, as the frame it leaves behind."""
        gone, merged, drawn, taken = (base.copy() for _ in range(4))
        gone[gone == 1] = 0
        merged[merged == 2] = 1
        drawn[..., 28:34, 14:50][drawn[..., 28:34, 14:50] == 0] = 3
        new = np.zeros_like(base, bool)
        new[..., 18:30, 30:44] = True
        taken[new] = 9
        return dict(gone=gone, merged=merged, drawn=drawn, taken=taken)

    def test_it_is_the_halo_grown_from_the_new_outlines(self):
        flat = _discs((64, 80), self.CENTRES, 6)
        deep = _discs((7, 64, 80), [(3, *c) for c in self.CENTRES], 6)
        for frame in (flat, deep):
            for radius in (1, 4, 9):
                for whole in (False, True):
                    halo = halo_labels(frame, radius, whole)
                    self.assertEqual(halo_growth(frame, halo), (radius, whole))
                    for name, now in self.edits(frame).items():
                        with self.subTest(name, dims=frame.ndim, radius=radius, whole=whole):
                            old, new = np.stack([frame, frame]), np.stack([frame, now])      # drawn at t = 1
                            levels = _levels(np.stack([halo, halo]))
                            axes = ['T', 'Z', 'Y', 'X'][-old.ndim:] if frame.ndim == 3 else ['T', 'Y', 'X']
                            ids = follow_siblings(old, new, levels, axes, [1], (radius, whole))
                            want = np.stack([halo, halo_labels(now, radius, whole)])
                            for got, level in zip(levels, _levels(want)):
                                np.testing.assert_array_equal(got, level)
                            moved = want[1] != halo
                            self.assertEqual(ids, set(np.union1d(want[1][moved], halo[moved]).tolist()) - {0})

    def test_a_still_and_an_emptied_timepoint(self):
        base = _discs((40, 40), [(20, 20)], 6)
        levels = _levels(halo_labels(base, 3))
        self.assertEqual(follow_siblings(base, np.zeros_like(base), levels, ['Y', 'X'], [0], (3, False)), {1})
        self.assertFalse(any(level.any() for level in levels))
        # nothing at the edited timepoint to read the size from: another one has it
        axes, old = ['T', 'Y', 'X'], np.stack([np.zeros_like(base), base])
        levels = _levels(np.stack([np.zeros_like(base), halo_labels(base, 3)]))
        follow_siblings(old, np.stack([base, base]), levels, axes, [0], halo_settings(old, levels[0], axes, [0]))
        np.testing.assert_array_equal(levels[0][0], halo_labels(base, 3))

    def test_a_ring_an_old_correction_left_behind_is_not_read_as_the_size(self):
        base = _discs((64, 80), self.CENTRES, 6)
        halo = halo_labels(base, 4)
        base[base == 4] = 0
        self.assertEqual(halo_growth(base, halo), (4, False))


class TestNucleusFollows(unittest.TestCase):
    def setUp(self):
        self.base = np.zeros((20, 40), np.uint32)
        self.base[4:16, 2:14] = 1
        self.base[4:16, 14:26] = 2
        self.nuc = np.zeros_like(self.base)
        self.nuc[8:12, 6:10] = 1
        self.nuc[8:12, 18:22] = 2

    def now(self, region, cell):
        new = self.base.copy()
        new[region] = cell
        return follow_matched(self.base, new, self.nuc)

    def test_deleted_with_its_cell(self):
        want = np.where(self.nuc == 1, 0, self.nuc)
        np.testing.assert_array_equal(self.now(self.base == 1, 0), want)

    def test_merged_with_its_cell_then_split_again(self):
        merged = np.where(self.base == 2, 1, self.base)
        nuc = follow_matched(self.base, merged, self.nuc)
        self.assertEqual(set(np.unique(nuc)), {0, 1})
        # cut the merged cell where it was: each of the two nuclei goes with its own part
        np.testing.assert_array_equal(follow_matched(merged, self.base, nuc), self.nuc)

    def test_a_redrawn_cell_keeps_it_unless_another_holds_half(self):
        s = np.s_
        np.testing.assert_array_equal(self.now(s[4:16, 2:9], 0), self.nuc)      # one column of four left in
        np.testing.assert_array_equal(self.now(s[8:12, 6:8], 2), self.nuc)      # half and half: stays
        np.testing.assert_array_equal(self.now(s[4:16, 2:9], 2), np.where(self.nuc == 1, 2, self.nuc))
        self.assertNotIn(1, self.now(s[4:16, 2:12], 0))                         # drawn beside it

    def test_an_unmatched_one_is_left_alone(self):
        self.nuc[self.nuc == 1] = 77
        np.testing.assert_array_equal(self.now(self.base == 1, 0), self.nuc)


if __name__ == '__main__':
    unittest.main()
