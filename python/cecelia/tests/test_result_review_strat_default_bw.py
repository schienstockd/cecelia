# RESULT-REVIEW: result-c3595d3e
"""A named count or share picked for "Keep position along" at the DEFAULT bin width (25) must not fall
into one stratum: floor(v / 25) is 0 for a count of 0–5, a few frames or a 0/1 share, so every cell
would share one stratum and the stratified null would quietly become the plain shuffle, recorded as
binWidth 25. Such a column is stratified per value."""
import unittest

import numpy as np

from cecelia.utils.spatial_utils import effective_bin_width, stratum_codes


class TestStratDefaultBinWidth(unittest.TestCase):
    def test_counts_and_shares_at_default_width_keep_their_values(self):
        cases = [("live.cell.contains_n#agg", np.array([0.0, 1.0, 2.0, 3.0, 4.0, 5.0]), 6),
                 ("live.cell.aggregate.frames#agg", np.array([1.0, 2.0, 3.0, 2.0]), 3),
                 ("live.cell.contained_by#m", np.array([0.0, 1.0, 1.0, 0.0]), 2)]
        for col, vals, n_strata in cases:
            self.assertEqual(effective_bin_width(vals, 25.0, col), 0.0, col)
            self.assertEqual(len(np.unique(stratum_codes(vals, 25.0, col)[0])), n_strata, col)

    def test_distances_keep_the_default_width(self):
        d = np.array([1.0, 3.0, 5.0])                     # all in one 25 µm bin: the user's choice
        self.assertEqual(effective_bin_width(d, 25.0, "live.cell.edge_dist#fol"), 25.0)


if __name__ == "__main__":
    unittest.main()
