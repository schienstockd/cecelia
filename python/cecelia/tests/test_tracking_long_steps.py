"""No track steps further than the search radius over missed frames — `cut_long_steps`.

btrack moves a track with no detection along at its last speed and searches around the predicted
position, so it can take a cell several radii from where the track was last seen (docs/TRACKING.md,
"Steps over missed frames").
"""
import inspect
import os
import tempfile
import unittest
from unittest import mock

import numpy as np
import pandas as pd

from cecelia.utils.tracking_utils import BayesianTrackingUtils, cut_long_steps

_CFG = os.path.join(os.path.dirname(__file__), "..", "..", "..", "app", "src", "tasks", "tracking", "cell_config.json")


class _Log:
    def __init__(self):
        self.lines = []

    def log(self, line, *_a, **_k):
        self.lines.append(line)

    def progress(self, *_a, **_k):
        pass


def _table(rows):
    """(track, parent, root, generation, t, x) per row; y = z = 0, labels 1..n."""
    df = pd.DataFrame(rows, columns=["track_id", "parent", "root", "generation", "t", "x"])
    return df.assign(y=0.0, z=0.0, state=5, label_id=np.arange(1, len(df) + 1))


def _run(dist_thresh=10):
    """One cell moving 12 µm a frame until frame 14, then a still one from frame 18, beside its path.
    Returns the rows handed to the writer and the log."""
    params = {'taskDir': tempfile.gettempdir(), 'btrackConfig': _CFG, 'maxSearchRadius': 20, 'maxLost': 3,
              'trackBranching': False, 'minTimepoints': 5, 'accuracy': 0.8, 'probToAssign': 0.8,
              'noiseInital': 300, 'noiseProcessing': 1, 'noiseMeasurements': 100, 'distThresh': dist_thresh,
              'timeThresh': 5, 'segmentationMissRate': 0.1, 'lambdaLink': 5, 'lambdaBranch': 50,
              'lambdaTime': 5, 'lambdaDist': 5, 'thetaTime': 5, 'thetaDist': 5}
    # two still cells at the corners keep the others off the edge of btrack's volume
    rows = [(f, x, x, z) for f in range(40) for x, z in ((0.0, 0.0), (900.0, 40.0))]
    rows += [(f, 100.0 + 12 * f, 300.0, 20.0) for f in range(15)]
    rows += [(f, 316.0, 309.0, 20.0) for f in range(18, 40)]
    t, x, y, z = np.array(sorted(rows)).T
    cells = pd.DataFrame({"t": t, "x": x, "y": y, "z": z, "label_id": np.arange(1, len(t) + 1)})
    log, out = _Log(), []
    u = BayesianTrackingUtils(params, log)
    u._centroids_from_view = lambda _view: cells
    u._write_back = out.append
    import cecelia.utils.tracking_utils as tu
    real, tu.label_props_utils.LabelPropsView = tu.label_props_utils.LabelPropsView, lambda _p: None
    try:
        u.track_objects()
    finally:
        tu.label_props_utils.LabelPropsView = real
    return out[0].merge(cells.drop(columns="t"), on="label_id"), log.lines


class LongStepsTest(unittest.TestCase):
    def test_a_track_does_not_jump_while_its_cell_is_missed(self):
        got, log = _run()
        moving = got[got.y.between(300, 310)]
        self.assertEqual(moving.track_id.nunique(), 2)
        self.assertEqual(moving[moving.t < 15].track_id.nunique(), 1)
        self.assertTrue(any("Cut 1 steps over 20 µm" in line for line in log), log)

    def test_btrack_still_makes_that_jump(self):
        """Without the cut it is one track. If this fails after a btrack update, the cut may not be needed."""
        got, _ = _run(dist_thresh=100)      # the limit is the larger of the two: nothing is cut
        self.assertEqual(got[got.y.between(300, 310)].track_id.nunique(), 1)

    def test_tracking_cuts_with_its_own_minimum_length(self):
        """`cut_long_steps` needs the run's `minTimepoints` to know which last pieces are dropped."""
        import cecelia.utils.tracking_utils as tu
        with mock.patch.object(tu, "cut_long_steps", wraps=tu.cut_long_steps) as cut:
            _run()
        args = inspect.signature(cut_long_steps).bind(*cut.call_args.args, **cut.call_args.kwargs).arguments
        self.assertEqual((args["min_timepoints"], args["max_gap"]), (5, 4))     # 3 missed = 4 frames on

    def test_steps_at_the_limit_stay_and_a_table_with_none_over_it_is_unchanged(self):
        df = _table([(1, 1, 1, 0, 0, 0.0), (1, 1, 1, 0, 3, 20.0), (2, 2, 2, 0, 0, 500.0)])
        got, n = cut_long_steps(df, 20)
        self.assertEqual(n, 0)
        pd.testing.assert_frame_equal(got, df)

    def test_each_later_piece_is_a_new_root(self):
        df = _table([(1, 1, 1, 0, 0, 0.0), (1, 1, 1, 0, 1, 5.0), (1, 1, 1, 0, 4, 50.0), (1, 1, 1, 0, 7, 99.0),
                     (4, 4, 4, 0, 0, 300.0), (4, 4, 4, 0, 1, 301.0)])
        got, n = cut_long_steps(df, 20)
        self.assertEqual(n, 2)
        self.assertEqual(got.track_id.tolist(), [1, 1, 5, 6, 4, 4])
        self.assertEqual(got.parent.tolist(), got.track_id.tolist())
        self.assertEqual(got.root.tolist(), got.track_id.tolist())

    def test_daughters_follow_the_piece_that_divided(self):
        # 1 divides into 2 and 3; 3 divides into 4. Track 1 is cut before it divides.
        df = _table([(1, 1, 1, 0, 0, 0.0), (1, 1, 1, 0, 4, 60.0), (1, 1, 1, 0, 5, 61.0),
                     (2, 1, 1, 1, 6, 62.0), (3, 1, 1, 1, 6, 64.0), (4, 3, 1, 2, 7, 65.0)])
        got = cut_long_steps(df, 20)[0].drop_duplicates("track_id").set_index("track_id")
        self.assertEqual(got.parent.to_dict(), {1: 1, 5: 5, 2: 5, 3: 5, 4: 3})
        self.assertEqual(got.root.to_dict(), {1: 1, 5: 5, 2: 5, 3: 5, 4: 5})
        self.assertEqual(got.generation.to_dict(), {1: 0, 5: 0, 2: 1, 3: 1, 4: 2})

    def test_a_steady_cell_keeps_its_long_step_and_a_turning_one_does_not(self):
        # 10 µm a frame, then missed for 3 frames: 40 µm on is where it was heading, 40 µm back is not
        steady = [(1, 1, 1, 0, f, 10.0 * f) for f in range(5)]
        for x, cuts in ((80.0, 0), (84.9, 0), (85.1, 1), (0.0, 1)):      # within 20 / 4 µm of 80
            self.assertEqual(cut_long_steps(_table([*steady, (1, 1, 1, 0, 8, x)]), 20)[1], cuts, x)

    def test_a_step_just_over_the_limit_is_cut(self):
        self.assertEqual(cut_long_steps(_table([(1, 1, 1, 0, 0, 0.0), (1, 1, 1, 0, 3, 20.5)]), 20)[1], 1)

    def test_the_mean_velocity_is_over_the_last_five_detections(self):
        # 20 µm over the last five (5 a frame), none over the last four: 6 frames on it is expected at 50
        xs = (0.0, 20.0, 20.0, 20.0, 20.0)
        df = _table([*((1, 1, 1, 0, f, x) for f, x in enumerate(xs)), (1, 1, 1, 0, 10, 50.0)])
        self.assertEqual(cut_long_steps(df, 20)[1], 0)
        # one more detection before them does not count: with it the mean would be 0
        df = _table([*((1, 1, 1, 0, f, x) for f, x in enumerate((20.0, *xs))), (1, 1, 1, 0, 11, 50.0)])
        self.assertEqual(cut_long_steps(df, 20)[1], 0)

    def test_motion_before_a_cut_does_not_vouch_for_the_next_step(self):
        # the first step is cut; the second repeats its velocity, but the new piece has one detection
        df = _table([(1, 1, 1, 0, 0, 0.0), (1, 1, 1, 0, 2, 60.0), (1, 1, 1, 0, 4, 120.0)])
        self.assertEqual(cut_long_steps(df, 20)[1], 2)

    def test_rows_in_any_order_give_the_same_cuts(self):
        df = _table([(2, 2, 2, 0, 5, 90.0), (1, 1, 1, 0, 4, 50.0), (2, 2, 2, 0, 0, 0.0), (1, 1, 1, 0, 0, 0.0)])
        got, n = cut_long_steps(df, 20)
        self.assertEqual(n, 2)
        self.assertEqual(dict(zip(got.label_id, got.track_id)), {4: 1, 2: 3, 3: 2, 1: 4})

    def test_a_cut_daughter_keeps_its_mother_on_the_first_piece(self):
        df = _table([(1, 1, 1, 0, 0, 0.0), (2, 1, 1, 1, 1, 1.0), (2, 1, 1, 1, 5, 60.0)])
        got = cut_long_steps(df, 20)[0].drop_duplicates("track_id").set_index("track_id")
        self.assertEqual(got.parent.to_dict(), {1: 1, 2: 1, 3: 3})
        self.assertEqual(got.generation.to_dict(), {1: 0, 2: 1, 3: 0})


if __name__ == "__main__":
    unittest.main()
