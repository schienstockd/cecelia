"""RESULT-REVIEW: result-42eebe82

Track ends are joined within the shorter of Allowed gap and Time threshold, and the Methods sentence says so.
"""
import json
import os
import unittest

from cecelia.tests.test_tracking_methods_claims import _TASKS, _tracks


class JoinLimitTextTest(unittest.TestCase):
    def test_ends_past_the_allowed_gap_are_not_joined(self):
        # still, 2 µm apart, 5 frames from end to start: within timeThresh 5, past maxLost 3
        rows = [(t, 0.0, 0.0) for t in range(10, 20)] + [(t, 2.0, 0.0) for t in range(24, 40)]
        self.assertEqual(len(_tracks(rows, 50)[0]), 2)
        self.assertEqual(len(_tracks(rows, 50, maxLost=4)[0]), 1)

    def test_the_sentence_says_the_shorter_limit(self):
        for task in ("bayesian_tracking", "bayesian_track_measures"):
            with open(os.path.join(_TASKS, task + ".json"), encoding="utf-8") as f:
                parts = json.load(f)["methodsText"]
            now = "".join(p if isinstance(p, str) else p["text"] for p in parts
                          if isinstance(p, str) or "until" not in p)
            self.assertIn("the shorter of that gap and {timeThreshMin}", now)


if __name__ == "__main__":
    unittest.main()
