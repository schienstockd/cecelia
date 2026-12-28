"""RESULT-REVIEW: result-00e28e62

A cell that moves steadily and is missed for a frame or two stays one track, though the step over the
gap is longer than the search radius — `cecelia.utils.tracking_utils.cut_long_steps`.
"""
import os
import tempfile
import unittest

import numpy as np
import pandas as pd

from cecelia.utils.tracking_utils import BayesianTrackingUtils

_CFG = os.path.join(os.path.dirname(__file__), "..", "..", "..", "app", "src", "tasks", "tracking", "cell_config.json")
_PARAMS = {'taskDir': tempfile.gettempdir(), 'btrackConfig': _CFG, 'maxSearchRadius': 20, 'maxLost': 3,
           'trackBranching': False, 'minTimepoints': 5, 'accuracy': 0.8, 'probToAssign': 0.8,
           'noiseInital': 300, 'noiseProcessing': 1, 'noiseMeasurements': 100, 'distThresh': 10,
           'timeThresh': 5, 'segmentationMissRate': 0.1, 'lambdaLink': 5, 'lambdaBranch': 50,
           'lambdaTime': 5, 'lambdaDist': 5, 'thetaTime': 5, 'thetaDist': 5}


class _Log:
    def log(self, *_a, **_k):
        pass


def _tracks(um_per_frame, missed):
    """(tracks, detections without one) of a single cell in a 40-frame movie."""
    rows = [(f, x, x, z) for f in range(40) for x, z in ((0.0, 0.0), (900.0, 40.0))]   # still cells at the corners
    rows += [(f, 50.0 + um_per_frame * f, 300.0, 20.0) for f in range(40) if f not in missed]
    t, x, y, z = np.array(sorted(rows)).T
    cells = pd.DataFrame({"t": t, "x": x, "y": y, "z": z, "label_id": np.arange(1, len(t) + 1)})
    got = cells[cells.y == 300.0].merge(BayesianTrackingUtils(_PARAMS, _Log())._track(cells).drop(columns="t"),
                                        on="label_id", how="left")
    return got.track_id.nunique(), int(got.track_id.isna().sum())


class SteadyMissedCellTest(unittest.TestCase):
    def test_one_missed_frame(self):
        self.assertEqual(_tracks(11, (20,)), (1, 0))        # a 22 µm step

    def test_two_missed_frames(self):
        self.assertEqual(_tracks(8, (20, 21)), (1, 0))      # 24 µm

    def test_missed_every_fourth_frame(self):
        self.assertEqual(_tracks(11, (10, 14, 18, 22, 26, 30)), (1, 0))


if __name__ == "__main__":
    unittest.main()
