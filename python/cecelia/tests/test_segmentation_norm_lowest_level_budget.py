"""The lowest pyramid level is always read for the whole-image window, whatever its size.

RESULT-REVIEW: result-3a789bdc

The deep-pyramid walk (#3137) caps how far up the pyramid it reads looking for enough voxels. Checked
before the coarsest level, that cap dropped the window a long movie's lowest level used to give
(201 x 20 x 68 x 69 is 18.9 M voxels per channel, past the 16.8 M cap): `{}` instead of the range, and
the tiles fell back to per-tile brightness. The budget is shrunk here instead of building that array.
"""
import tempfile
import unittest

import numpy as np

from cecelia.tests.test_segmentation_norm_cache import _Dims
from cecelia.utils.segmentation_utils import SegmentationUtils


class LowestLevelBudgetTest(unittest.TestCase):
    MODEL = {'cellChannels': [0, 1], 'normalise': 99.0}

    def setUp(self):
        self._tmp = tempfile.TemporaryDirectory()
        rng = np.random.default_rng(5)
        full = rng.integers(1, 250, size=(4, 2, 1, 64, 64)).astype(np.uint8)
        self.levels = [full, full[..., ::2, ::2]]       # lowest: 4 x 32 x 32 = 4096 per channel
        self.seg = SegmentationUtils({'taskDir': self._tmp.name},
                                     _Dims('TCZYX', (4, 2, 1, 64, 64)))

    def tearDown(self):
        self._tmp.cleanup()

    def test_a_lowest_level_past_the_budget_still_gives_its_window(self):
        want = {}
        for ch in (0, 1):
            want[ch] = SegmentationUtils._percentile_range(self.levels[-1][:, ch], 99.0)
        self.seg.MAX_WINDOW_LEVEL_VOXELS = 1000
        self.assertEqual(self.seg._compute_norm_params(self.levels, self.MODEL), want)


if __name__ == '__main__':
    unittest.main()
