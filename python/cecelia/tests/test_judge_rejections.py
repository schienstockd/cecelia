"""Tests for `scripts/judge/rejections.py` — the weekly samples of rejected findings.

Design: docs/todo/JUDGE_BACKLOG_PLAN.md, S6. GitHub is `FakeGitHub`, and the merge lookup and the agent are injected.

Run with `pixi run test-py`.
"""
from __future__ import annotations

import datetime as dt
import json
import re
from unittest import mock

from cecelia.tests.test_judge_issues import FakeGitHub, fake_gh, load_judge
from cecelia.tests.test_judge_record import _Fixture

rej = load_judge("rejections")


def at(days: float) -> str:
    return (rej.START + dt.timedelta(days=days)).isoformat().replace("+00:00", "Z")


def finding(slug, *, branch="b", days=0.5, outcome="false_positive", reason="no", desc=None, mechanism="fanout_audit",
            advisory=False):
    """The reviewer's row, and the author's tag an hour later (none when `outcome` is None)."""
    row = {"event": f"{mechanism}_{'advisory' if advisory else 'finding'}", "ts": at(days), "branch": branch,
           "payload": {"slug": slug, "file": f"{slug}.py", "line": 3, "desc": desc or f"`f` drops rows in {slug}. Then more."}}
    tag = {"event": f"{mechanism}_finding_resolved", "ts": at(days + 1 / 24), "branch": branch,
           "payload": {"slug": slug, "outcome": outcome, "reason": reason}}
    return [row, tag] if outcome else [row]


def merged_on(days: float):
    return lambda branch, cwd=None: [{"mergedAt": at(days)}]


class RejectionsTest(_Fixture):
    def setUp(self):
        super().setUp()
        patcher = mock.patch.object(rej._issues, "known_uids", return_value=())
        patcher.start()
        self.addCleanup(patcher.stop)
        self.github, self.prompts = FakeGitHub(), []

    def agent(self, said=None):
        """`said`: slug → (verdict, wrong_result); the rest are dismissed."""
        def run(prompt):
            self.prompts.append(prompt)
            keys = re.findall(r"^BUG (\S+) ", prompt, re.M)
            return {"items": [{"key": k, "verdict": v, "wrong_result": w, "evidence": "a.py:1", "effect": "the mean is wrong",
                               "impact": "result", **({"question": "Which?"} if v == "decide" else {})}
                              for k in keys for v, w in [(said or {}).get(k, ("dismiss", False))]]}, 0.1
        return run

    def night(self, events, *, days, said=None, heads=None, agent=None):
        return rej.nightly(fake_gh(self.github), sha="s" * 40, now=rej.START + dt.timedelta(days=days), events=events,
                           heads=heads or merged_on(1), agent=agent or self.agent(said))

    def sample(self):
        return [[f["slug"] for f in w["sample"]] for w in rej.read_state()["weeks"]]

    def test_only_rejected_code_findings_count_and_the_last_tag_decides(self):
        events = [*finding("no"), *finding("minor", outcome="dropped_no_action", mechanism="result_review", advisory=True),
                  *finding("fixed", outcome="fixed_pre_commit"), *finding("open", outcome=None),
                  *finding("early", days=-1), *finding("plan", mechanism="plan_review"),
                  *finding("changed"), *finding("changed", days=0.7, outcome="fixed_pre_commit"),
                  *finding("orphan")[1:]]
        self.assertEqual([f["slug"] for f in rej.rejected(events)], ["no", "minor"])

    def test_nothing_is_drawn_before_a_week_ended_and_then_one_sample_of_15(self):
        events = [r for i in range(40) for r in finding(f"f{i}")]
        self.night(events, days=6.9)
        self.assertEqual((self.sample(), self.prompts), ([], []))
        self.night(events, days=7.1)
        self.night(events, days=8)
        self.assertEqual([len(w) for w in self.sample()], [15])
        self.night(events, days=14.1)
        one, two = self.sample()
        self.assertEqual((len(two), set(one) & set(two)), (15, set()))

    def test_a_missed_week_is_made_up_from_its_own_findings_and_a_fifth_is_never_drawn(self):
        events = [*finding("w1", days=1), *finding("w2", days=8), *finding("w9", days=60)]
        self.night(events, days=15, heads=merged_on(9))
        self.assertEqual(self.sample(), [["w1"], ["w2"]])
        self.night(events, days=70, heads=merged_on(61))
        self.assertEqual(self.sample(), [["w1"], ["w2"], [], []])

    def test_a_branch_counts_once_it_merged_after_the_tag(self):
        events = [*finding("in", branch="in"), *finding("late", branch="late"), *finding("old", branch="old")]
        when = {"in": at(1), "late": None, "old": at(0.1)}
        self.night(events, days=7.1, heads=lambda b, cwd=None: [{"mergedAt": when[b]}])
        self.assertEqual(self.sample(), [["in"]])
        when["late"] = at(8)
        self.night(events, days=14.1, heads=lambda b, cwd=None: [{"mergedAt": when[b]}])
        self.assertEqual(self.sample(), [["in"], ["late"]])

    def test_github_not_answering_leaves_the_week_for_the_next_night(self):
        self.assertFalse(self.night(finding("a"), days=7.1, heads=lambda b, cwd=None: None)["asked"])
        self.assertEqual(self.sample(), [])
        self.assertTrue(self.night(finding("a"), days=8.1)["asked"])
        self.assertEqual(self.sample(), [["a"]])

    def test_verify_is_not_told_what_the_author_said(self):
        self.night(finding("a", reason="the caller sorts it"), days=7.1)
        self.assertIn("BUG a (a reviewer's finding, a.py:3, not an issue yet):\n`f` drops rows in a.", self.prompts[0])
        self.assertNotIn("the caller sorts it", self.prompts[0])
        self.assertNotIn("false_positive", self.prompts[0])

    def test_a_live_wrong_result_is_counted_and_filed_once_with_verifys_answer(self):
        events = [r for s in ("bad", "ask", "mild", "gone", "right") for r in finding(s)]
        said = {"bad": ("fix", True), "ask": ("decide", True), "mild": ("fix", False), "gone": ("fixed", True)}
        for days in (7.1, 8.1):
            self.night(events, days=days, said=said)
        rows = sorted(self.github.rows.values(), key=lambda r: r["title"])
        self.assertEqual([r["title"] for r in rows], ["f drops rows in ask", "f drops rows in bad"])
        self.assertEqual([self.github.labels(r["number"]) for r in rows],
                         [{"agent-found", "wrong-result", "decide"}, {"agent-found", "wrong-result"}])
        self.assertIn("Wrong result: the mean is wrong", rows[1]["body"])
        self.assertEqual(rej._backlog.read_state()["issues"][str(rows[1]["number"])]["verify"]["verdict"], "fix")
        self.assertEqual(len(self.prompts), 5)   # one per file, the first night only
        text = rej.report(events)
        self.assertIn("Rejections checked: 5 of 5 sampled, 1 of 4 weeks drawn.", text)
        self.assertIn("Rejected wrongly: 2 (2 or more", text)

    def test_one_nobody_hits_is_counted_and_said_but_not_filed(self):
        rare = {"verdict": "fix", "wrong_result": True, "ordinary": False, "who_hits": "an axis in furlongs", "evidence": "e",
                "effect": "the mean is wrong", "impact": "result"}

        def agent(prompt):
            return {"items": [{"key": k, **rare, "ordinary": k == "bad"} for k in re.findall(r"^BUG (\S+) ", prompt, re.M)]}, 0.1
        events = finding("bad") + finding("rare")
        self.night(events, days=7.1, agent=agent)
        self.assertEqual([r["title"] for r in self.github.rows.values()], ["f drops rows in bad"])
        self.assertIn("Who hits it: an axis in furlongs", self.github.rows[1]["body"])
        text = rej.report(events)
        self.assertIn("Rejected wrongly: 2 (2 or more", text)   # the count keeps its definition for all four weeks
        self.assertIn("Ordinary use would hit 1 of the 2", text)
        self.assertIn("nobody hits it  rare", text)

    def test_one_github_refuses_is_filed_another_night_without_asking_again(self):
        with mock.patch.object(rej._agent_found, "file_issue", side_effect=rej._issues.GhError("down")):
            self.night(finding("bad"), days=7.1, said={"bad": ("fix", True)})
        self.assertIn("not filed yet  bad", rej.report(finding("bad")))
        self.night(finding("bad"), days=8.1)
        self.assertEqual((len(self.github.rows), len(self.prompts)), (1, 1))

    def test_an_agent_that_fails_is_asked_again(self):
        def boom(prompt):
            raise rej._verify.VerifyError("exit 1", cost=0.0)
        self.assertEqual(self.night(finding("a"), days=7.1, agent=boom)["failed"], 1)
        self.assertEqual(self.night(finding("a"), days=8.1)["verified"], 1)

    def test_what_the_maintainer_kept_is_listed_not_sampled_and_a_disowned_one_counts(self):
        events = finding("kept", outcome="dropped_no_action", reason="the maintainer kept it, the old plot stays")
        self.night(events, days=7.1)
        self.assertEqual(self.sample(), [[]])
        self.assertIn("the old plot stays", rej.report(events))
        n = rej.disown(fake_gh(self.github), "kept", events=events)
        self.assertEqual(rej.disown(fake_gh(self.github), "kept", events=events), n)
        self.assertEqual((list(self.github.rows), self.github.labels(n)), ([n], {"agent-found", "wrong-result"}))
        text = rej.report(events)
        self.assertIn("Rejected wrongly: 1.", text)
        self.assertNotIn("Said to be kept", text)
        with self.assertRaises(rej._agent_found.AgentFoundError):
            rej.disown(fake_gh(self.github), "nope", events=events)

    def test_a_drop_the_night_fix_made_by_rule_is_no_authors_rejection(self):
        why = "older than this fix, and ordinary use doesn't hit it"
        row = {"event": "base_check", "ts": at(0.5), "branch": "b", "payload": {"slug": "old", "older": True, "dropped": why}}
        events = [*finding("old", outcome="dropped_no_action", reason=why), row]
        self.night(events, days=7.1)
        self.assertEqual(self.sample(), [[]])
        later = {**row, "payload": {"slug": "old", "older": False}}   # checked again: the fix's own after all
        self.assertEqual([f["slug"] for f in rej.rejected([*events, later])], ["old"])
        self.assertEqual([f["slug"] for f in rej.rejected([*events, *finding("old", branch="c")])], ["old"])   # another branch's own

    def test_an_unreadable_state_stops_the_run_instead_of_drawing_again(self):
        rej.state_path().write_text("{", encoding="utf-8")
        with self.assertRaises(json.JSONDecodeError):
            self.night(finding("a"), days=7.1)
