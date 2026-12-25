"""RESULT-REVIEW: result-85c48a8e

An image with no pixel size in its OME-XML: its store is stamped with scale 1.0 and a µm unit, so the
comparison read pixels as µm. The metadata is what says whether a size is known."""
import unittest

import numpy as np

from cecelia.tests.preview_compare import compare_reply


class UncalibratedTest(unittest.TestCase):
    def test_diameter_is_in_pixels(self):
        out = compare_reply('')
        self.assertEqual(out['unit'], 'px')
        self.assertAlmostEqual(out['medianDiameter'], 2 * np.sqrt(100 / np.pi))


if __name__ == '__main__':
    unittest.main()
