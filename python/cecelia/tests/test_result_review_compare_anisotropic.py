"""RESULT-REVIEW: result-ed345757

Pixels of 0.5 x 2.0 µm: a 100 px cell covers 100 µm², so its equivalent diameter is 2·√(100/π) µm. The X
size alone gave half of that."""
import unittest

import numpy as np

from cecelia.tests.preview_compare import compare_reply


class UnequalPixelsTest(unittest.TestCase):
    def test_diameter_uses_both_sizes(self):
        out = compare_reply('PhysicalSizeX="0.5" PhysicalSizeXUnit="µm" PhysicalSizeY="2.0" PhysicalSizeYUnit="µm"')
        self.assertEqual(out['unit'], 'µm')
        self.assertAlmostEqual(out['medianDiameter'], 2 * np.sqrt(100 * 0.5 * 2.0 / np.pi))


if __name__ == '__main__':
    unittest.main()
