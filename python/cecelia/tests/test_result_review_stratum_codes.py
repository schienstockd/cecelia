# RESULT-REVIEW: result-5ad3a1fe
"""Integer code columns under any name (an inside#<edge> 0/1 flag, HMM states 1/2/3) picked for "Keep
position along" with the default bin width must still give one stratum per value: binned at 25 every
code fell in bin 0, one stratum, the plain shuffle under a "stratified" label."""
import unittest

import numpy as np

from cecelia.utils.spatial_utils import effective_bin_width, stratum_codes


class TestStratumIntegerCodes(unittest.TestCase):
    def test_flag_and_states_are_values(self):
        inside = np.array([0.0, 1.0, 1.0, 0.0, np.nan])
        codes, n_missing = stratum_codes(inside, 25.0)
        self.assertEqual((len(np.unique(codes)), n_missing), (3, 1))     # outside, inside, no value
        states = np.array([1, 2, 3, 2, 1])
        self.assertEqual(len(np.unique(stratum_codes(states, 25.0)[0])), 3)
        self.assertEqual(effective_bin_width(states, 25.0), 0.0)

    def test_distances_keep_their_bins(self):
        d = np.array([-12.5, 3.2, 24.9, 26.1])
        self.assertEqual(effective_bin_width(d, 25.0), 25.0)
        self.assertEqual(list(stratum_codes(d, 25.0)[0]), [0, 1, 1, 2])

    def test_many_whole_numbers_are_a_measure(self):
        # 0–99 µm rounded to whole µm: a quantity with many levels, still binned
        d = np.arange(100, dtype=float)
        self.assertEqual(effective_bin_width(d, 25.0), 25.0)
        self.assertEqual(len(np.unique(stratum_codes(d, 25.0)[0])), 4)

    def test_a_named_distance_is_never_a_code_set(self):
        d = np.array([-15.0, -5.0, 5.0, 25.0])                        # few whole µm, still a distance
        self.assertEqual(effective_bin_width(d, 20.0, "live.cell.edge_dist#fol"), 20.0)
        self.assertEqual(effective_bin_width(d, 20.0), 0.0)            # unnamed: read as codes


if __name__ == "__main__":
    unittest.main()
