"""What the tracking Methods sentence and form tips say btrack does, on planted cells whose links are known.

Runs `BayesianTrackingUtils._track` at the form's defaults. How long an unseen cell is kept is in
`test_tracking_max_lost.py`; units and Z spacing are in `test_tracking_units.py`. If one of these fails
after a btrack update, the text in `bayesian_tracking.json` has to change with it.
"""
import json
import os
import unittest

import numpy as np
import pandas as pd

from cecelia.utils.tracking_utils import BayesianTrackingUtils

_TASKS = os.path.join(os.path.dirname(__file__), "..", "..", "..", "app", "src", "tasks", "tracking")
_DEFAULTS = {'taskDir': '/tmp', 'btrackConfig': os.path.join(_TASKS, "cell_config.json"),
             'maxSearchRadius': 20, 'maxLost': 3, 'trackBranching': False, 'minTimepoints': 5,
             'accuracy': 0.8, 'probToAssign': 0.8, 'noiseInital': 300, 'noiseProcessing': 1,
             'noiseMeasurements': 100, 'distThresh': 10, 'timeThresh': 5,
             'segmentationMissRate': 0.1, 'lambdaLink': 5, 'lambdaBranch': 50, 'lambdaTime': 5,
             'lambdaDist': 5, 'thetaTime': 5, 'thetaDist': 5}
_FAR = 900.0


class _Log:
    def log(self, *_a, **_k):
        pass


def _tracks(rows, n_frames, two_d=False, half_depth=400.0, z=0.0, **over):
    """The tracks of the planted cells `rows` = (t, x, y): one frame list per track, first frame first.

    Two still cells at the corners set btrack's imaging volume, so `rows` sit where they are put in it.
    """
    half = 0.0 if two_d else half_depth
    corners = [(t, s * _FAR, s * _FAR, s * half) for t in range(n_frames) for s in (-1, 1)]
    df = pd.DataFrame([(*r, z) for r in rows] + corners, columns=["t", "x", "y", "z"])
    df["label_id"] = np.arange(1, len(df) + 1)
    out = BayesianTrackingUtils({**_DEFAULTS, **over}, _Log())._track(df).dropna()
    out = out[out.label_id <= len(rows)]
    return sorted(sorted(int(t) for t in g.t) for _, g in out.groupby("track_id")), out


def _spec_param(key):
    with open(os.path.join(_TASKS, "bayesian_tracking.json"), encoding="utf-8") as f:
        params = json.load(f)["params"]
    return next(p for p in params + params[-1]["params"] if p["key"] == key)


class LinkingTest(unittest.TestCase):
    def test_a_fast_cell_is_lost_below_the_maximum_speed(self):
        """Both speeds are far under the 80 µm search radius; only the slower one is one track."""
        def steady(speed):
            return _tracks([(t, speed * (t - 10), 0.0) for t in range(21)], 21, maxSearchRadius=80)[0]
        self.assertEqual(steady(12), [list(range(21))])
        self.assertEqual(max(len(t) for t in steady(30)), 1)

    def test_accuracy_and_prob_to_assign_link_longer_steps(self):
        """One 20 µm jump: lost at the defaults, kept with either setting raised."""
        jump = [(t, 20.0 if t >= 10 else 0.0, 0.0) for t in range(20)]
        joined = [len(_tracks(jump, 20, maxSearchRadius=50, **over)[0]) == 1
                  for over in ({}, {'accuracy': 1.0}, {'probToAssign': 0.99})]
        self.assertEqual(joined, [False, True, True])

    def test_linking_bridges_a_missed_frame_in_2d_too(self):
        """5 µm a frame, one frame missed: the joining step is out of reach at 2 µm (#3403)."""
        cell = [(t, 5.0 * (t - 10), 0.0) for t in range(21) if t != 10]
        frames = [t for t in range(21) if t != 10]
        self.assertEqual(_tracks(cell, 21, distThresh=2)[0], [frames])
        self.assertEqual(_tracks(cell, 21, two_d=True, distThresh=2)[0], [frames])

    def test_every_frame_is_linked(self):
        """btrack stops one frame early when a step ends just before the last frame: 3, 103, 203, … frames."""
        for n in (3, 4, 103, 104, 203):
            for two_d in (False, True):
                with self.subTest(frames=n, two_d=two_d):
                    cell = [(t, float(t % 5), 0.0) for t in range(n)]
                    self.assertEqual(_tracks(cell, n, two_d=two_d, minTimepoints=3)[0], [list(range(n))])

    def test_a_cell_missed_just_before_the_last_frame_keeps_its_track(self):
        """A step that ends early drops the predicted positions, so a steady cell came out as two tracks."""
        for n in (12, 103):
            with self.subTest(frames=n):
                seen = [t for t in range(n) if t not in (n - 3, n - 2)]
                cell = [(t, 12.0 * (t - n / 2), 0.0) for t in seen]
                self.assertEqual(_tracks(cell, n, distThresh=1)[0], [seen])

    def test_no_cells_give_no_tracks(self):
        none = pd.DataFrame({k: np.array([]) for k in ("t", "x", "y", "z", "label_id")})
        self.assertEqual(len(BayesianTrackingUtils(_DEFAULTS, _Log())._track(none)), 0)

    def test_prob_to_assign_of_1_tracks(self):
        """btrack rejects a probability of 0 and then aborts the process, so 1 stays above it (#3437)."""
        def not_assign(p):
            cfg = BayesianTrackingUtils({**_DEFAULTS, 'probToAssign': p}, _Log())._btrack_config()
            return cfg.motion_model.prob_not_assign
        highest = _spec_param("probToAssign")["max"]
        self.assertEqual(highest, 1)
        # checked before tracking: at 0 btrack would take the whole test process down
        self.assertGreater(not_assign(highest), 0)
        self.assertAlmostEqual(not_assign(highest), 0.0001, places=12)      # the floor TRACKING.md states
        self.assertLess(not_assign(highest), not_assign(0.99))
        self.assertAlmostEqual(not_assign(0.99), 0.0999 * 0.01)             # the floor leaves 0.99 alone
        jump = [(t, 20.0 if t >= 10 else 0.0, 0.0) for t in range(20)]     # lost at the default
        self.assertEqual(_tracks(jump, 20, maxSearchRadius=50, probToAssign=highest)[0], [list(range(20))])


class AllowedGapTest(unittest.TestCase):
    """No track misses more frames than `maxLost`, which btrack alone does not hold to
    (`test_tracking_max_lost.py`): a longer gap is cut, and joining does not put it back."""

    def _pieces(self, lost, missed, **over):
        cell = [(t, float(t), 0.0) for t in range(40) if not 15 <= t < 15 + missed]
        return len(_tracks(cell, 40, maxLost=lost, **over)[0])

    def test_a_gap_over_the_setting_splits_the_track(self):
        for lost in (1, 2, 3, 4):
            for missed in range(1, 7):
                with self.subTest(allowed=lost, missed=missed):
                    self.assertEqual(self._pieces(lost, missed), 1 if missed <= lost else 2)

    def test_time_threshold_does_not_reach_past_it(self):
        self.assertEqual(self._pieces(1, 2, timeThresh=10), 2)
        self.assertEqual(self._pieces(7, 7, timeThresh=10), 1)      # past btrack's own 5, by joining

    def test_a_shorter_time_threshold_still_holds(self):
        u = BayesianTrackingUtils({**_DEFAULTS, 'maxLost': 5, 'timeThresh': 2}, _Log())
        self.assertEqual(u.time_thresh, 2)


class JoiningTest(unittest.TestCase):
    """A join wins when exp(-d / lambda_link) beats ending one track and starting the other, each
    exp(-min(distance to the edge, theta_dist) / lambda_dist): with equal lambdas, when d is under the
    sum of the two edge distances, 5 + 5 µm at the defaults."""

    def _joined(self, d, edge=_FAR, **over):
        # linking can't cross 8 frames, so only the joining step can
        x = -_FAR + edge
        rows = [(t, x, 0.0) for t in range(10, 20)] + [(t, x, float(d)) for t in range(27, 40)]
        return len(_tracks(rows, 50, **{'distThresh': 40, 'timeThresh': 8, 'maxLost': 7, **over})[0]) == 1

    def test_far_from_the_edge(self):
        self.assertEqual([self._joined(d) for d in (9, 11)], [True, False])

    def test_near_the_edge_joins_are_rarer(self):
        self.assertEqual([self._joined(d, edge=2.0) for d in (3, 5)], [True, False])

    def test_a_larger_theta_dist_joins_more(self):
        self.assertEqual([self._joined(d, thetaDist=10) for d in (19, 21)], [True, False])

    def test_limits_hold(self):
        self.assertFalse(self._joined(9, distThresh=8))
        self.assertFalse(self._joined(3, timeThresh=7))


class BranchingTest(unittest.TestCase):
    """One track ends; two later ones start 1 and 9 µm away in the SAME direction."""
    ROWS = ([(t, 0.0, 0.0) for t in range(10, 20)] + [(t, 0.0, 1.0) for t in range(26, 40)]
            + [(t, 0.0, 9.0) for t in range(27, 40)])

    def test_two_starts_near_an_end_are_a_division(self):
        tracks, out = _tracks(self.ROWS, 50, maxLost=7, timeThresh=8, trackBranching=True)
        self.assertEqual(len(tracks), 3)
        self.assertEqual(sorted(out.groupby("track_id").generation.first()), [0, 1, 1])

    def test_without_branching_the_nearer_one_is_joined(self):
        tracks, out = _tracks(self.ROWS, 50, maxLost=7, timeThresh=8)
        self.assertEqual([len(t) for t in tracks], [24, 13])
        self.assertEqual(set(out.generation), {0})


if __name__ == "__main__":
    unittest.main()
