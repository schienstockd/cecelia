"""RESULT-REVIEW: result-03004fdd

On a planted null (`group_speed` absent) any stated difference is a false positive, whatever order its
groups are named in, or none. The check that a higher / lower names two of the set's groups ran before
the null was looked at, so such a false positive scored `not_stated` in the null split instead of `wrong`.
"""
from __future__ import annotations

import importlib.util
import pathlib
import sys
import unittest

_AGENT_EVAL = pathlib.Path(__file__).resolve().parents[3] / "scripts" / "agent_eval"


def _score():
    key = "agent_eval_score"
    if key in sys.modules:
        return sys.modules[key]
    spec = importlib.util.spec_from_file_location(key, _AGENT_EVAL / "score.py")
    mod = importlib.util.module_from_spec(spec)
    sys.modules[key] = mod
    spec.loader.exec_module(mod)
    return mod


score = _score()

NULL_KEY = {"treated_group": "G2", "images": [{"name": "img01", "group": "G1"}, {"name": "img02", "group": "G2"}],
            "pattern": {"flags": {"group_speed": False}, "effects": {"group_speed": {"ratio": 0.6}}}}


class GroupNullDifferenceIsWrong(unittest.TestCase):
    def test_a_difference_on_a_null_is_wrong_however_the_groups_are_named(self):
        for groups in (None, ["g1", "g2"], ["G1", "G1"], ["G1", "G2"]):
            for direction in ("higher", "lower"):
                c = [{"effect": "group_speed", "direction": direction, **({"groups": groups} if groups else {})}]
                r = score.score_conclusions(NULL_KEY, c, [])
                self.assertEqual(r["effects"]["group_speed"]["outcome"], "wrong", (groups, direction))
                self.assertEqual(r["by_truth"]["null"]["wrong"], 1)


if __name__ == "__main__":
    unittest.main()
