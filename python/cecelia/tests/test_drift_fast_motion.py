"""Drift correction on a sample that moves back and forth: multi-lag follows it (#3250), and motion the
trajectory smoothing takes out of the shifts is reported.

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


class MultiLagFollowsReversalTest(unittest.TestCase):
    def test_a_sample_reversing_every_few_frames_is_followed(self):
        for period, amp in ((2, 4), (2.5, 3), (3, 3), (3, 4), (5, 4)):
            with self.subTest(period=period, amp=amp):
                arr, du, expected = tde._movie(_oscillation(period, n_t=30, amp=amp), shape_zyx=(1, 48, 48))
                est = cu.estimate_drift(arr, 0, du)
                np.testing.assert_allclose(est.positions, expected[:, -2:], atol=0.5)
                self.assertEqual(est.n_rejected, 0)

    def test_per_plane_follows_a_shear_reversing_every_frame(self):
        """16 frames: enough for the prior to outvote the pairs, which 8 are not."""
        arr, du, amp_by_z = tde._shear_movie(n_t=16, n_z=4)
        est = cu.estimate_drift(arr, 0, du, per_plane=True)
        for z in (0, 3):
            expected = np.where(np.arange(16) % 2, 2 * amp_by_z[z], 0.0)
            np.testing.assert_allclose(est.positions[:, z, 0], expected, atol=0.6)

    def test_one_contradictory_frame_does_not_move_the_frames_after_it(self):
        """Frame 10 moved while it was scanned: it reads +8 px from the frames before it and +2 from those
        after, on a sample that did not move. A fit without the prior offsets every later frame, and the
        movie bleaches, so correlation does not tell which pairs are the bad ones."""
        for seed in range(6):
            rng = np.random.default_rng(seed)
            pairs, quality = [], []
            for j in range(60):
                for i in range(max(0, j - 3), j):
                    shift = 8.0 if j == 10 else -2.0 if i == 10 else 0.0
                    pairs.append((i, j, rng.normal(0, 0.1, 2) + (0, shift)))
                    quality.append((0.8 if 10 in (i, j) else 1.0) * np.exp(-j / 85))
            pos, _w = cu._solve_drift_trajectory(pairs, 60, 2, quality=quality)
            with self.subTest(seed=seed):
                np.testing.assert_allclose(pos[np.arange(60) != 10], 0.0, atol=1.0)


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
        est = cu.estimate_drift(arr, 0, du, per_plane=True,
                                trajectory_smooth_sigma=cu.DRIFT_TASK_SMOOTH_SIGMA)
        # each plane alternates ±amp (whole pixels), so its RMS is amp; pooled over the planes
        want = np.sqrt(np.mean(np.rint(amp_by_z) ** 2))
        self.assertAlmostEqual(est.smoothed_away_rms, want, delta=0.4)

    def test_nothing_is_reported_with_smoothing_off(self):
        arr, du, _ = tde._movie(_oscillation(5), shape_zyx=(1, 48, 48))
        self.assertIsNone(cu.estimate_drift(arr, 0, du).smoothed_away_rms)


if __name__ == '__main__':
    unittest.main()
