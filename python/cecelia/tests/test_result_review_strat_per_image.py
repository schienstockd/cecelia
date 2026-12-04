# RESULT-REVIEW: result-02287305
"""One "Keep position along" setting must give one null on every image. A named count at bin width 2
on an image whose counts are {0, 1} and on one whose counts are {0, 1, 2, 3} must stratify the same way
and record the same bin width. Otherwise the two runs' recorded setups differ (`_pattern_signature`
reads `binWidth`), and the minority image is silently dropped from the cohort check and the plots."""
import unittest

import numpy as np

from cecelia.utils.spatial_utils import effective_bin_width, stratum_codes


class TestStratPerImage(unittest.TestCase):
    def test_same_setting_same_null_on_every_image(self):
        col = "live.cell.contains_n#agg"
        img_a = np.array([0.0, 0.0, 1.0, 1.0, 1.0, 0.0])
        img_b = np.array([0.0, 0.0, 1.0, 1.0, 2.0, 3.0])
        self.assertEqual(effective_bin_width(img_a, 2.0, col), effective_bin_width(img_b, 2.0, col))
        # a 0 and a 1 are kept apart (or together) alike on both images
        ca, cb = stratum_codes(img_a, 2.0, col)[0], stratum_codes(img_b, 2.0, col)[0]
        self.assertEqual(ca[0] == ca[2], cb[0] == cb[2])


if __name__ == "__main__":
    unittest.main()
