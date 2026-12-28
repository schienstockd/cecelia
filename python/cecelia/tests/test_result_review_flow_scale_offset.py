"""RESULT-REVIEW: result-1811b817

Dim cells on a camera offset were not followed: the offset counted as brightness, so the flow guide was not
scaled up and *Farneback* smoothing averaged moving cells unwarped.

Part of the Python (analysis-env) suite — run with `pixi run test-py`.
"""
import unittest

import numpy as np

import cecelia.utils.smooth_utils as su
from cecelia.tests.test_smooth_runner import HAVE_GATED, SmoothMethodClaimsTest


@unittest.skipUnless(HAVE_GATED, 'installed coastal predates gated_frames')
class FlowScaleOffsetTest(unittest.TestCase):
    def test_dim_cells_on_a_camera_offset_are_followed(self):
        for offset in (0.0, 100.0):
            f = [offset + SmoothMethodClaimsTest._spots(d, 5.0) for d in (-3, 0, 3)]
            scale = su.estimate_flow_scale(lambda t, c, z: f[t], lambda p: p, [0], 3, 1)
            out = su.smooth_timepoint(lambda t, c: f[t], [0], 1, 1, 3, 'farneback', flow_scale=scale)[0]
            error = np.abs(out - f[1]).mean() / np.abs(np.mean(f, 0) - f[1]).mean()     # 1 = the plain mean's
            self.assertLess(error, 0.2, f'offset {offset}')


if __name__ == '__main__':
    unittest.main()
