"""Drift correction on a sample that moves back and forth: motion the trajectory smoothing takes out of the
shifts is reported.

Expected values are the motion put into the movie. Part of the Python (analysis-env) suite — run with
`pixi run test-py`.
"""
import unittest

import numpy as np

import cecelia.utils.correction_utils as cu
from cecelia.tests import test_drift_estimate as tde


def _oscillation(period, n_t=18, amp=4):
    """±amp px in Y with a whole number of frames per cycle, starting at 0."""
    y = np.rint(amp * np.cos(2 * np.pi * np.arange(n_t) / period)).astype(int)
    return np.stack([0 * y, y - y[0], 0 * y], axis=1)


class SmoothedAwayMotionTest(unittest.TestCase):
    def test_fast_motion_left_in_the_movie_is_reported(self):
        """±4 px at a period of 5 frames is about 2.8 px RMS, nearly all of it smoothed away at the
        task's σ; the consistency number, taken before the smoothing, stays low."""
        rolls = _oscillation(5, n_t=60)
        arr, du, _ = tde._movie(rolls, shape_zyx=(1, 48, 48))
        est = cu.estimate_drift(arr, 0, du, trajectory_smooth_sigma=cu.DRIFT_TASK_SMOOTH_SIGMA)
        self.assertLess(est.residual_rms, 0.5)
        self.assertAlmostEqual(est.smoothed_away_rms, rolls[:, 1].std(), delta=0.4)

    def test_slow_drift_is_not(self):
        arr, du, _ = tde._movie([[0, t // 2, 0] for t in range(40)], shape_zyx=(1, 48, 48))
        est = cu.estimate_drift(arr, 0, du, trajectory_smooth_sigma=cu.DRIFT_TASK_SMOOTH_SIGMA)
        self.assertLess(est.smoothed_away_rms, 0.5)

    def test_per_plane_counts_every_plane(self):
        arr, du, amp_by_z = tde._shear_movie(n_t=30, n_z=4)
        # chain follows a reversal at every frame; multi-lag sets it aside (#3250)
        est = cu.estimate_drift(arr, 0, du, per_plane=True, estimator='chain',
                                trajectory_smooth_sigma=cu.DRIFT_TASK_SMOOTH_SIGMA)
        # each plane alternates ±amp (whole pixels), so its RMS is amp; pooled over the planes
        want = np.sqrt(np.mean(np.rint(amp_by_z) ** 2))
        self.assertAlmostEqual(est.smoothed_away_rms, want, delta=0.4)

    def test_nothing_is_reported_with_smoothing_off(self):
        arr, du, _ = tde._movie(_oscillation(5), shape_zyx=(1, 48, 48))
        self.assertIsNone(cu.estimate_drift(arr, 0, du).smoothed_away_rms)


if __name__ == '__main__':
    unittest.main()
