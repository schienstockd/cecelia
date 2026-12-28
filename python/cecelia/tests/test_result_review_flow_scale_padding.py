"""RESULT-REVIEW: result-9a90e9e4

Drift padding next to data on a camera offset set the low end of the flow guide's contrast, so the offset counted
as signal and dim cells were not scaled up. It came in as the rim the Gaussian mixes the padding into, as the
corners a rotation leaves inside the box, and as whole padding when the version has no box.

Part of the Python (analysis-env) suite — run with `pixi run test-py`.
"""
import unittest

import numpy as np

import cecelia.utils.smooth_utils as su
from cecelia.tests.test_smooth_runner import HAVE_COASTAL


@unittest.skipUnless(HAVE_COASTAL, 'coastal not installed')
class FlowScalePaddingTest(unittest.TestCase):
    N, OFFSET = 256, 100.0

    def setUp(self):
        y, x = np.mgrid[:self.N, :self.N]
        self.plane = np.full((self.N, self.N), self.OFFSET, np.float32)
        for cy in range(32, self.N, 48):
            for cx in range(32, self.N, 48):
                self.plane += 5.0 * np.exp(-((y - cy) ** 2 + (x - cx) ** 2) / 32).astype(np.float32)

    def _scale(self, plane, box=None):
        fn = su.build_spatial_fn('gaussian', 2.0, 10.0, 3.0, 0.6)
        return su.estimate_flow_scale(lambda t, c, z: plane, fn, [0], 3, 1, lambda t: box)

    def test_the_factor_is_that_of_the_movie_without_padding(self):
        bare = self._scale(self.plane)
        self.assertGreater(bare, 5.0)
        n = self.N
        canvas = np.zeros((n + 80, n + 80), np.float32)
        canvas[40:40 + n, 40:40 + n] = self.plane
        y, x = np.mgrid[:n, :n]
        corners = np.where((x + y < 60) | (x + y > 2 * n - 60), 0, self.plane)
        for what, plane, box in (('rim', canvas, {'Y': (40, 40 + n), 'X': (40, 40 + n)}),
                                 ('corners', corners, {'Y': (0, n), 'X': (0, n)}),
                                 ('no box', canvas, None)):
            self.assertAlmostEqual(self._scale(plane, box) / bare, 1.0, delta=0.1, msg=what)


if __name__ == '__main__':
    unittest.main()
