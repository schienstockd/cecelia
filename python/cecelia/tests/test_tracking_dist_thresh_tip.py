"""RESULT-REVIEW: result-ed9cb4e8

Raising *Distance threshold* past 2 × Theta dist still changes tracks with branching on or a larger Lambda
link, so its tip must not call that harmless.
"""
import unittest

from cecelia.tests.test_tracking_methods_claims import _spec_param, _tracks

# Rows start at 27, 7 missed frames after _END: linking bridges at most 5, so only a join can connect them.
_END = [(t, 0.0, 0.0) for t in range(10, 20)]


class DistThreshTipTest(unittest.TestCase):
    def test_branching_records_divisions_past_twice_theta_dist(self):
        rows = _END + [(t, 0.0, y) for y in (-20.0, 20.0) for t in range(27, 40)]
        gens = [sorted(_tracks(rows, 50, trackBranching=True, distThresh=d, maxLost=7, timeThresh=8)[1].groupby("track_id").generation.first())
                for d in (10, 30)]
        self.assertEqual(gens, [[0, 0, 0], [0, 1, 1]])

    def test_a_larger_lambda_link_joins_past_twice_theta_dist(self):
        rows = _END + [(t, 0.0, 15.0) for t in range(27, 40)]
        self.assertEqual([len(_tracks(rows, 50, lambdaLink=10, distThresh=d, maxLost=7, timeThresh=8)[0]) for d in (10, 20)], [2, 1])

    def test_a_thin_stack_joins_no_more_at_any_theta_dist(self):
        rows = _END + [(t, 0.0, 12.0) for t in range(27, 40)]
        def pieces(half_depth):
            return [len(_tracks(rows, 50, half_depth=half_depth, distThresh=d, thetaDist=e, maxLost=7, timeThresh=8)[0])
                    for d, e in ((10, 5), (40, 20), (40, 50))]
        self.assertEqual(pieces(5.0), [2, 2, 2])
        self.assertEqual(pieces(20.0), [2, 1, 1])
        self.assertIn("except in thin stacks", _spec_param("thetaDist")["tip"])

    def test_the_tip_does_not_say_a_larger_value_adds_nothing(self):
        self.assertNotIn("adds nothing", _spec_param("distThresh")["tip"])


if __name__ == "__main__":
    unittest.main()
