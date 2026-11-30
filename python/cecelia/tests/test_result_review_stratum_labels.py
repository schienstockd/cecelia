# RESULT-REVIEW: result-1d45c784
"""A label column picked for "Keep position along" (region names, a non-numeric code set) with the default
bin width must still give one stratum per value. Binning names coerced every one to "no value", so the
whole tissue was one stratum and the "stratified" test silently ran the plain shuffle under a label
saying the zone was controlled for."""
import unittest

import numpy as np

from cecelia.utils.spatial_utils import stratum_codes


class TestStratumLabels(unittest.TestCase):
    def test_names_ignore_bin_width(self):
        names = np.array(["follicle", "T zone", "follicle", None, "T zone"], dtype=object)
        codes, n_missing = stratum_codes(names, 25.0)
        self.assertEqual(n_missing, 1)                                   # only the real None
        self.assertEqual(len(np.unique(codes)), 3)                       # follicle, T zone, no value
        self.assertEqual(codes[0], codes[2])
        self.assertEqual(codes[1], codes[4])
        self.assertNotEqual(codes[0], codes[1])

    def test_numbers_still_binned(self):
        codes, n_missing = stratum_codes(np.array([-12.5, 3.0, 24.5, 26.0]), 25.0)
        self.assertEqual(n_missing, 0)
        self.assertEqual(list(codes), [0, 1, 1, 2])                      # floor(v/25): -1, 0, 0, 1


if __name__ == "__main__":
    unittest.main()
