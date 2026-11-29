"""btrack on SIM-scale data with the µm defaults scaled to the image keeps whole tracks.

RESULT-REVIEW: result-75b11829

The task form and `resolve_run_params` scale a `unit` param's default with the pixel size (×0.1 on SIM,
app/src/tasks/task/um_scale.jl). btrack's `accuracy` is a length too, but it is weighed against the
motion-model noise covariances (µm², unscaled), so scaling it alone to 0.08 drops every assignment
probability under `prob_not_assign` and splits slow, well-separated cells into short tracklets. The
spec therefore leaves `accuracy` unscaled. The values below are the SIM-scaled defaults the Julia
suite pins (`app/test/suite/um_scale.jl`): 20 → 2, 10 → 1, 5 → 0.5; accuracy stays 0.8.
"""
import unittest

import numpy as np
import pandas as pd

from cecelia.tests.test_tracking_join_load import _Log, _params
from cecelia.utils import tracking_utils as tu

_SIM_DEFAULTS = dict(maxSearchRadius=2.0, distThresh=1.0, lambdaLink=0.5, lambdaDist=0.5,
                     thetaDist=0.5, accuracy=0.8, maxLost=3, minTimepoints=5)


def _sim_cells(n_side=5, frames=20, spacing=3.0, step=0.05, seed=3):
    """25 cells 3 µm apart (a 2P field shrunk ten-fold), drifting 0.05 µm a frame."""
    rng = np.random.default_rng(seed)
    start = np.array([(i * spacing + 5, j * spacing + 5) for i in range(n_side) for j in range(n_side)])
    heading = rng.uniform(0, 2 * np.pi, len(start))
    rows, lab = [], 1
    for t in range(frames):
        pos = start + t * step * np.c_[np.cos(heading), np.sin(heading)]
        for x, y in pos:
            rows.append((float(t), x, y, 0.0, lab))
            lab += 1
    return pd.DataFrame(rows, columns=["t", "x", "y", "z", "label_id"])


class TestSimScaledDefaults(unittest.TestCase):
    def test_every_cell_is_one_whole_track(self):
        df = _sim_cells()
        tracks = tu.BayesianTrackingUtils(_params(**_SIM_DEFAULTS), _Log())._track(df)
        lengths = tracks.groupby("track_id").size()
        self.assertEqual(len(lengths), 25, lengths.to_dict())
        self.assertTrue((lengths == 20).all(), lengths.to_dict())


if __name__ == "__main__":
    unittest.main()
