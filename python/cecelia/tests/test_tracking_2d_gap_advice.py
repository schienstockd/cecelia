"""RESULT-REVIEW: result-002a6aab

In 2D a larger Allowed gap (`maxLost`) doesn't reconnect a moving cell, so the poster's fix for
"One cell, many tracks" must not offer it.
"""
import os
import re
import unittest

from cecelia.tests.test_tracking_methods_claims import _tracks

_POSTER = os.path.join(os.path.dirname(__file__), "..", "..", "..", "user-docs", "posters", "find-follow.ts")


class GapAdviceTest(unittest.TestCase):
    def _pieces(self, two_d):
        return {len(_tracks([(t, 5.0 * (t - 10), 0.0) for t in range(25) if not 10 <= t < 10 + gap], 25,
                            two_d=two_d, maxLost=lost)[0]) for gap in (2, 3, 4) for lost in (3, 5, 10)}

    def test_allowed_gap_reconnects_in_3d_only(self):
        self.assertEqual(self._pieces(two_d=True), {2})
        self.assertEqual(self._pieces(two_d=False), {1})

    def test_the_poster_does_not_offer_it(self):
        with open(_POSTER, encoding="utf-8") as f:
            fix = re.search(r"'One cell, many tracks'.*", f.read()).group(0)
        self.assertNotIn("Allowed gap", fix)
        self.assertNotIn("Gap tolerance", fix)      # its name on the form now


if __name__ == "__main__":
    unittest.main()
