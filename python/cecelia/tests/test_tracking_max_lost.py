"""How long btrack keeps an unseen cell, whatever `maxLost` says — `BayesianTrackingUtils._btrack_config`.

btrack 0.7.0's `Tracklet` constructor takes `max_lost` and never stores it (btrack/src/tracklet.cc), so a
track lives for `MAX_LOST` = 5 missed frames (btrack/include/defs.h). The tracking Methods sentence and
the Gap tolerance tip say so. If these fail after a btrack update, the setting works again: change both
back (docs/TRACKING.md, "btrack runs TWO phases").
"""
import os
import unittest

import btrack
import numpy as np

from cecelia.utils.tracking_utils import BayesianTrackingUtils

_CFG = os.path.join(os.path.dirname(__file__), "..", "..", "..", "app", "src", "tasks", "tracking", "cell_config.json")


class _Log:
    def log(self, *_a, **_k):
        pass


def _bridged(max_lost, missing):
    """Is one cell, moving 1 µm a frame and unseen for `missing` frames, linked into one track?"""
    params = {'taskDir': '/tmp', 'btrackConfig': _CFG, 'maxSearchRadius': 20,
              'maxLost': max_lost, 'trackBranching': False, 'minTimepoints': 5, 'accuracy': 0.8,
              'probToAssign': 0.8, 'noiseInital': 300, 'noiseProcessing': 1,
              'noiseMeasurements': 100, 'distThresh': 10, 'timeThresh': 5,
              'segmentationMissRate': 0.1, 'lambdaLink': 5, 'lambdaBranch': 50, 'lambdaTime': 5,
              'lambdaDist': 5, 'thetaTime': 5, 'thetaDist': 5}
    # two still cells at the corners keep the moving one off the edge of btrack's volume
    rows = [(f, x, x, z) for f in range(40) for x, z in ((0.0, 0.0), (500.0, 40.0))]
    rows += [(f, 100.0 + f, 100.0, 20.0) for f in range(40) if not 15 <= f < 15 + missing]
    t, x, y, z = np.array(sorted(rows)).T
    with btrack.BayesianTracker() as tracker:
        tracker.configure(BayesianTrackingUtils(params, _Log())._btrack_config())
        tracker.max_search_radius = 20
        tracker.append(btrack.utils.objects_from_dict(
            {"t": t, "x": x, "y": y, "z": z, "label_id": np.arange(1, len(t) + 1)}))
        tracker.track(step_size=100)
        return sum(50 < trk.y[0] < 200 for trk in tracker.tracks) == 1


class MaxLostTest(unittest.TestCase):
    def test_a_track_outlives_max_lost(self):
        self.assertTrue(_bridged(max_lost=1, missing=2))

    def test_a_small_setting_still_shortens_the_reach(self):
        self.assertFalse(_bridged(max_lost=1, missing=3))
        self.assertTrue(_bridged(max_lost=10, missing=3))

    def test_no_setting_reaches_past_five_missed_frames(self):
        self.assertTrue(_bridged(max_lost=10, missing=5))
        self.assertFalse(_bridged(max_lost=10, missing=6))


if __name__ == "__main__":
    unittest.main()
