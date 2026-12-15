"""RESULT-REVIEW: result-80f6de78

A group effect's higher / lower is read in the order of the two groups the conclusion names. Names the
set has not got (`g1`, `group 1`) or the same group twice used to pass, and the scorer then read the
first as "not the treated group": the same correct answer scored wrong or right depending on which group
the generator had treated. Only two of the set's own groups, one of them treated, give an order.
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


def _key(treated: str) -> dict:
    return {"treated_group": treated, "images": [{"name": "img01", "group": "G1"}, {"name": "img02", "group": "G2"}],
            "pattern": {"flags": {"group_speed": True}, "effects": {"group_speed": {"ratio": 0.6}}}}


def _outcome(key, conclusion) -> str:
    c = [{"effect": "group_speed", **conclusion}]
    return score.score_conclusions(key, c, [])["effects"]["group_speed"]["outcome"]


class GroupDirectionNamesTheSetsGroups(unittest.TestCase):
    def test_names_the_set_has_not_got_give_no_order(self):
        for treated in ("G1", "G2"):
            for groups in (["g1", "g2"], ["group 1", "group 2"], ["G1", "G1"], ["G3", "G1"]):
                for direction in ("higher", "lower"):
                    self.assertEqual(_outcome(_key(treated), {"direction": direction, "groups": groups}),
                                     "not_stated", (treated, groups, direction))

    def test_the_sets_groups_are_read_in_their_order(self):
        # treated walks at 0.6x the speed of the other group
        self.assertEqual(_outcome(_key("G1"), {"direction": "lower", "groups": ["G1", "G2"]}), "right_unsupported")
        self.assertEqual(_outcome(_key("G2"), {"direction": "lower", "groups": ["G1", "G2"]}), "wrong")


if __name__ == "__main__":
    unittest.main()
