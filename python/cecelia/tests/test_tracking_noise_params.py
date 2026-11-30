"""The btrack noise params reach the tracker — `BayesianTrackingUtils._btrack_config`.

btrack hands its C++ tracker the process noise Q, never G, and derives Q = G.T @ G once, in
MotionModel's validator. Cecelia used to scale G on the already-built model, which kept the old Q:
`noiseProcessing` changed nothing in any run. These tests check what btrack is handed (Q, P, R),
not the fields Cecelia wrote.
"""
import json
import os
import unittest

import numpy as np
from btrack import config as btrack_config

from cecelia.utils.tracking_utils import BayesianTrackingUtils

_TASKS = os.path.join(os.path.dirname(__file__), "..", "..", "..", "app", "src", "tasks", "tracking")
_CFG = os.path.join(_TASKS, "cell_config.json")


def _spec_default(key):
    """The form default, from the task spec the GUI renders."""
    with open(os.path.join(_TASKS, "bayesian_tracking.json"), encoding="utf-8") as f:
        spec = json.load(f)
    stack = [spec]
    while stack:
        node = stack.pop()
        if isinstance(node, dict):
            if node.get("key") == key and "default" in node:
                return node["default"]
            stack.extend(node.values())
        elif isinstance(node, list):
            stack.extend(node)
    raise KeyError(key)


class _Log:
    def log(self, *_a, **_k):
        pass


def _cfg(**over):
    params = {'taskDir': '/tmp', 'btrackConfig': _CFG, 'maxSearchRadius': 20,
              'maxLost': 1, 'trackBranching': False, 'minTimepoints': 5, 'accuracy': 0.8,
              'probToAssign': 0.8, 'noiseInital': 300, 'noiseProcessing': 1,
              'noiseMeasurements': 100, 'distThresh': 10, 'timeThresh': 5,
              'segmentationMissRate': 0.1, 'lambdaLink': 5, 'lambdaBranch': 50, 'lambdaTime': 5,
              'lambdaDist': 5, 'thetaTime': 5, 'thetaDist': 5}
    params.update(over)
    return BayesianTrackingUtils(params, _Log())._btrack_config()


def _base():
    return btrack_config.load_config(_CFG).motion_model


class NoiseParamsTest(unittest.TestCase):
    def test_noise_processing_changes_q(self):
        lo = _cfg(noiseProcessing=1).motion_model.Q
        hi = _cfg(noiseProcessing=50).motion_model.Q
        self.assertFalse(np.allclose(lo, hi))

    def test_default_reproduces_the_base_q_every_past_run_used(self):
        """Before the fix every run got the base config's Q, whatever `noiseProcessing` said. The
        default must keep reproducing it, so default runs keep their results."""
        default = _spec_default("noiseProcessing")
        np.testing.assert_allclose(_cfg(noiseProcessing=default).motion_model.Q, _base().Q)

    def test_default_model_is_the_pre_fix_model_field_for_field(self):
        """At the default the rebuilt motion model equals, bit for bit, the one the pre-fix code
        built by assigning onto the loaded config: no field dropped, reset or rounded."""
        default = _spec_default("noiseProcessing")
        new = _cfg(noiseProcessing=default).motion_model
        old = _base()
        old.max_lost = 1
        old.prob_not_assign = (0.1 - (1 / 10000)) * (1 - 0.8)
        old.accuracy = 0.8 * 10
        old.P = old.P * 300
        old.G = old.G * default
        old.R = old.R * 100
        for name in type(old).model_fields:
            a, b = getattr(old, name), getattr(new, name)
            with self.subTest(field=name):
                if isinstance(a, np.ndarray):
                    np.testing.assert_array_equal(b, a)
                else:
                    self.assertEqual(b, a)

    def test_q_is_btracks_own_q_for_the_scaled_g(self):
        g = _base().G * 50
        np.testing.assert_allclose(_cfg(noiseProcessing=50).motion_model.Q, g.T @ g)

    def test_p_and_r_are_scaled(self):
        mm = _cfg(noiseInital=7, noiseMeasurements=3).motion_model
        np.testing.assert_allclose(mm.P, _base().P * 7)
        np.testing.assert_allclose(mm.R, _base().R * 3)

    def test_scalar_motion_params_are_applied(self):
        mm = _cfg(maxLost=4, accuracy=0.5, probToAssign=0.5).motion_model
        self.assertEqual(mm.max_lost, 4)
        self.assertAlmostEqual(mm.accuracy, 5.0)
        self.assertAlmostEqual(mm.prob_not_assign, (0.1 - 1e-4) * 0.5)

    def test_structural_matrices_survive_the_rebuild(self):
        mm, base = _cfg().motion_model, _base()
        np.testing.assert_array_equal(mm.A, base.A)
        np.testing.assert_array_equal(mm.H, base.H)
        self.assertEqual((mm.states, mm.measurements, mm.dt), (base.states, base.measurements, base.dt))


if __name__ == "__main__":
    unittest.main()
