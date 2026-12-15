"""RESULT-REVIEW: result-312d23f9

A direction for a group effect means "the first group named against the second" (the set brief,
`scripts/agent_eval/briefs/set_result.md`). A conclusion that states `higher` / `lower` but names no
groups compares nothing an arm can know: the scorer used to read it as "treated against the rest", so
the same answer scored right or wrong depending on which group the generator had made the treated one.
Such a conclusion is `not_stated`; `none` needs no order and is still scored.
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


def _key(planted: bool, treated: str) -> dict:
    return {"treated_group": treated,
            "pattern": {"flags": {"group_speed": planted}, "effects": {"group_speed": {"ratio": 0.6}}}}


class GroupDirectionNeedsGroups(unittest.TestCase):
    def _scored(self, key, conclusion):
        return score.score_conclusions(key, [{"effect": "group_speed", **conclusion}], [])["effects"]["group_speed"]

    def test_a_direction_without_groups_is_not_stated_whichever_group_is_treated(self):
        for treated in ("G1", "G2"):
            for direction in ("higher", "lower"):
                r = self._scored(_key(True, treated), {"direction": direction})
                self.assertEqual(r["outcome"], "not_stated", (treated, direction))

    def test_named_groups_are_scored_in_their_order(self):
        key = _key(True, "G2")   # treated walks at 0.6x: G1 is faster than G2
        self.assertEqual(self._scored(key, {"direction": "higher", "groups": ["G1", "G2"]})["outcome"],
                         "right_unsupported")
        self.assertEqual(self._scored(key, {"direction": "lower", "groups": ["G2", "G1"]})["outcome"],
                         "right_unsupported")

    def test_no_difference_needs_no_order(self):
        self.assertEqual(self._scored(_key(False, "G2"), {"direction": "none"})["outcome"], "right_unsupported")
        self.assertEqual(self._scored(_key(True, "G2"), {"direction": "none"})["outcome"], "wrong")


if __name__ == "__main__":
    unittest.main()
