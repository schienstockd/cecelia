"""RESULT-REVIEW: result-f41acfed

A cell that turns breaks well below the 17 µm per frame at which a steady one does, so the Max speed tip
states both.
"""
import unittest

import numpy as np

from cecelia.tests.test_tracking_methods_claims import _spec_param, _tracks

_CELLS, _FRAMES = 15, 40


def _whole(step, **over):
    """How many of 15 random walks, 350 µm apart, come out as one track over all frames."""
    rng = np.random.default_rng(0)
    rows = []
    for c in range(_CELLS):
        a = rng.uniform(0, 2 * np.pi, _FRAMES - 1)
        x = np.r_[0, np.cumsum(step * np.cos(a))] + 350.0 * (c % 5 - 2)
        y = np.r_[0, np.cumsum(step * np.sin(a))] + 500.0 * (c // 5 - 1)
        rows += [(t, x[t], y[t]) for t in range(_FRAMES)]
    return sum(len(t) == _FRAMES for t in _tracks(rows, _FRAMES, maxSearchRadius=80, **over)[0])


class TurningCellsTipTest(unittest.TestCase):
    def test_random_walks_break_between_8_and_12_um_per_frame(self):
        self.assertEqual([_whole(8), _whole(12)], [_CELLS, 0])

    def test_the_tip_gives_the_limit_for_turning_cells(self):
        self.assertIn("10 if turning", _spec_param("maxSpeed")["tip"])

    def test_the_limits_hold_at_default_accuracy_only(self):
        self.assertEqual(_whole(9), _CELLS)
        self.assertLess(_whole(9, accuracy=0.5), _CELLS)
        self.assertIn("at default Accuracy", _spec_param("maxSpeed")["tip"])


if __name__ == "__main__":
    unittest.main()
