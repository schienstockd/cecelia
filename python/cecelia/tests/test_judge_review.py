"""Tests for `scripts/judge/review.py` — the owner's queue of open issues, and the log of rule answers.

Design: docs/ai-assist/WEEKLY_JUDGE.md. Keypresses are scripted; GitHub is `FakeGitHub`, the logs are temp files.

Run with `pixi run test-py`.
"""
from __future__ import annotations

import io
import json
import os
import sys
import threading
import time
import unittest
from unittest import mock

from cecelia.effectiveness import console, request_block
from cecelia.tests.test_judge_backlog import listed, the_list
from cecelia.tests.test_judge_issues import FakeGitHub, fake_gh, load_judge
from cecelia.tests.test_judge_record import _Fixture



FIX = {"verdict": "fix", "date": "2026-10-05", "effect": "drops the tail", "evidence": "b.py:9"}
DECIDE = {"verdict": "decide", "date": "2026-10-05", "question": "Is this intended?", "recommendation": "guard it",
          "evidence": "a.py:3"}


def _load_review():
    return load_judge("review")


class _ReviewFixture(_Fixture):
    def setUp(self):
        super().setUp()
        self.rv = _load_review()
        self.log, self.state = self.tmp / "review.jsonl", self.tmp / "backlog.json"
        slug = mock.patch.object(self.rv._issues, "repo_slug", lambda *a: "owner/repo")
        never = mock.patch.object(self.rv._issues, "_default_run", side_effect=AssertionError("the real gh was called"))
        # never the real projects dir: an answer strips the uids found there from what it posts
        env = mock.patch.dict(os.environ, {"CECELIA_AGENT_APP_PROJECTS": str(self.tmp / "no-projects")})
        for p in (slug, never, env):
            p.start()
            self.addCleanup(p.stop)
        self.list(listed(1, verify=DECIDE), listed(2, verify=DECIDE), listed(3))

    def list(self, *bugs, **kw):
        """The queue's list, and a GitHub holding its issues."""
        self.record, self.github = the_list(*bugs, **kw), FakeGitHub()
        for b in sorted(bugs, key=lambda b: b["number"]):
            assert self.github.add(b["title"], labels=b["labels"]) == b["number"]
        self.gh = fake_gh(self.github)

    def left(self, reviews=()):
        """What the queue still holds, before bundling."""
        return [(i["kind"], i["ref"]) for i in self.rv.pending(self.record, reviews)]

    def closed(self):
        return {n: r["state_reason"] for n, r in self.github.rows.items() if r["state"] == "closed"}

    def kept(self, n):
        return self.rv._backlog.read_state(self.state)["issues"].get(str(n), {})

    def keys(self, *presses):
        """Scripted keypresses; running out is end of input, which the queue treats as quit."""
        it = iter(presses)

        def read(prompt):
            try:
                return next(it)
            except StopIteration:
                raise EOFError from None
        return read

    def queue(self, *presses, **kw):
        out = io.StringIO()
        self.launched = []
        launch = kw.pop("launch", lambda prompt, cwd: self.launched.append(prompt))
        kw.setdefault("show_all", True)   # the cards' mechanics; `AutoHeldTest` covers what the nights hold back
        n = self.rv.run_queue(self.record, read=self.keys(*presses), out=out, path=self.log, use_colour=False,
                              width=80, launch=launch, gh=self.gh, state_file=self.state, **kw)
        return n, out.getvalue()


class EventLogTest(_ReviewFixture):
    def test_round_trip_and_a_torn_line_is_skipped(self):
        self.rv.append_review("rule_status", "2026-10-05", "P1", "rejected", path=self.log)
        with self.log.open("a", encoding="utf-8") as fh:
            fh.write('{"half a line\n')
            fh.write(json.dumps({"schema_version": 9, "event": "rule_status"}) + "\n")
            # an answer to the weekly judge's bugs, from before the issues took over
            fh.write(json.dumps({"schema_version": 1, "event": "bug_status", "record": "2026-10-05", "ref": "B1",
                                 "value": "wont_fix"}) + "\n")
        self.assertEqual([(r["ref"], r["value"]) for r in self.rv.read_reviews(self.log)], [("P1", "rejected")])

    def test_an_unknown_event_is_refused(self):
        with self.assertRaises(ValueError):
            self.rv.append_review("proposal_decision", "2026-10-05", "P1", "accept", path=self.log)


class BriefTest(_ReviewFixture):
    def test_the_card_links_the_issue(self):
        card = "\n".join(self.rv.describe(self.record, {"kind": "work", "ref": "#3"}, use_colour=False))
        self.assertIn("https://github.com/owner/repo/issues/3 · desc 3", card)

    def test_the_brief_carries_the_issue_and_a_pr_that_closes_it(self):
        brief = self.rv.fix_brief(self.record, self.record["bugs"][2])
        self.assertIn("Finding: desc 3", brief)
        self.assertIn("don't read the issue", brief)
        self.assertIn("Say `Fixes #3` in the PR's description", brief)

    def test_a_reproduced_findings_brief_says_who_closes_it(self):
        self.assertIn("only I close it", self.rv.fix_brief(self.record, {**self.record["bugs"][2], "owner_only": True}))


class QueueTest(_ReviewFixture):
    def test_the_queue_is_the_questions_then_the_rest(self):
        self.assertEqual(self.left(), [("decide", "#1"), ("decide", "#2"), ("work", "#3")])

    def test_one_key_per_answer_and_a_bad_key_asks_again(self):
        n, out = self.queue("x", "w", "o", "q")
        self.assertEqual(n, 2)
        self.assertIn("press one of", out)
        self.assertIn("  Question\n    Is this intended?", out)
        self.assertIn("  decide  a.py:3  filed 2026-10-05", out)
        self.assertIn("✓ #1 → won't fix", out)
        self.assertEqual(self.closed(), {1: "not_planned"})
        self.assertIn("declined", self.github.labels(1))
        self.assertIn("go with the recommendation", self.github.comments[2][-1])
        self.assertTrue(self.kept(2)["answered"])

    def test_keys_come_from_press_and_only_the_typed_answer_from_read(self):
        lines = self.keys("my answer")
        n = self.rv.run_queue(self.record, press=self.keys("w", "a", "q"), read=lines, out=io.StringIO(), path=self.log,
                              use_colour=False, width=80, launch=lambda prompt, cwd: None, gh=self.gh, show_all=True,
                              state_file=self.state)
        self.assertEqual((n, self.closed(), self.kept(2)["owner_answer"]), (2, {1: "not_planned"}, "my answer"))

    def test_undo_reopens_it_and_asks_that_bug_again(self):
        n, _ = self.queue("w", "z", "o", "q")
        self.assertEqual((n, self.closed()), (1, {}))
        self.assertNotIn("declined", self.github.labels(1))
        self.assertTrue(self.kept(1)["answered"])

    def test_an_answer_goes_on_the_issue_and_takes_the_question_off(self):
        self.list(listed(1, verify=DECIDE, labels=("agent-found", "hit", "decide")))
        n, out = self.queue("a", "Only stop* is supported; document it.", "q")
        self.assertEqual(n, 1)
        self.assertIn("✓ #1 → answer", out)
        self.assertNotIn("decide", self.github.labels(1))
        self.assertIn("Only stop* is supported; document it.", self.github.comments[1][-1])
        self.assertEqual(self.kept(1)["owner_answer"], "Only stop* is supported; document it.")
        self.assertEqual(self.left(), [("work", "#1")])

    def test_an_answer_that_would_leak_a_path_stays_local(self):
        self.queue("a", "it is in /home/someone/lab/x.py", "q")
        self.assertNotIn("/home/someone", self.github.comments[1][-1])
        self.assertIn("/home/someone", self.kept(1)["owner_answer"])

    def test_an_empty_answer_records_nothing_and_asks_again(self):
        _, out = self.queue("a", "", "q")
        self.assertIn("empty answer", out)
        self.assertEqual((self.github.writes(), self.state.exists()), ([], False))

    def test_undoing_an_answer_drops_it(self):
        self.queue("a", "my answer", "z", "q")
        self.assertEqual(self.kept(1), {})
        self.assertIn("decide", self.github.labels(1))
        self.assertEqual(self.left()[0], ("decide", "#1"))

    def test_an_answer_github_refuses_is_still_to_give(self):
        def down(args, input):
            raise self.rv._issues.GhError("gh issue exited 1: HTTP 422")
        self.gh = fake_gh(down)
        n, out = self.queue("w", "q")
        self.assertEqual(n, 0)
        self.assertIn("GitHub failed, still to answer", out)
        self.assertEqual(self.left()[0], ("decide", "#1"))

    def test_skip_and_quit_leave_bugs_pending_and_an_empty_list_says_so(self):
        _, out = self.queue("n", "q")
        self.assertIn("0 answered this session · 3 left", out)
        self.queue("w", "w", "w")
        _, out = self.queue()
        self.assertIn("nothing to review: every question, rule proposal and fixture cut is answered", out)


class WorkTest(_ReviewFixture):
    def setUp(self):
        super().setUp()
        self.list(listed(1, verify=FIX), listed(2, file="b.py"), listed(3, file="c.py", in_hand=True))

    def test_a_bug_somebody_has_in_hand_is_not_offered(self):
        self.assertEqual(self.left(), [("work", "#1"), ("work", "#2")])

    def test_fix_now_briefs_a_session_and_is_not_offered_again(self):
        n, out = self.queue("f")
        self.assertEqual(n, 1)
        self.assertIn("  Bug\n    desc 1", out)
        self.assertIn("  Verified\n    drops the tail", out)
        self.assertIn("✓ #1 → fix session ended", out)
        brief = self.launched[0]
        self.assertIn("Work bug #1 from the judge's list of open issues", brief)
        self.assertTrue(request_block.is_generated(brief))   # never quoted in the request ledger as typed
        self.assertIn("Verified (fix): drops the tail", brief)
        self.assertIn(f"from `{self.rv.main_checkout()}`, run `pixi run bootstrap-worktree fix-issue-1`", brief)
        self.assertTrue(self.kept(1)["fix_session"])
        self.assertEqual(self.left(), [("work", "#2")])

    def test_a_session_that_cannot_start_records_nothing(self):
        _, out = self.queue("f", launch=lambda prompt, cwd: "claude CLI not on PATH")
        self.assertIn("claude CLI not on PATH", out)
        self.assertFalse(self.state.exists())

    def test_the_session_gets_the_real_screen(self):
        seen = []
        _, text = self.queue("f", "q", fullscreen=True, launch=lambda prompt, cwd: seen.append(cwd))
        self.assertEqual(seen, [self.rv.workspace()])   # where sessions start, not this checkout
        self.assertEqual(text.count(self.rv._LEAVE), 2)    # around the session, and on quitting
        self.assertEqual(text.count(self.rv._ENTER), 2)

    def test_the_maintainers_own_issue_is_closed_without_the_judges_label(self):
        self.list(listed(1, labels=("bug",), verify=FIX))
        self.queue("w")
        self.assertEqual((self.closed(), self.github.labels(1)), ({1: "not_planned"}, {"bug"}))


class RuleTest(_ReviewFixture):
    RULE = "CLAUDE.md → *Testing*"

    def setUp(self):
        super().setUp()
        self.list(proposals=[
            {"id": "P1", "kind": "tighten", "rule": self.RULE, "sources": ["fanout-x", "fanout-gone"],
             "summary": f"{self.RULE}: agents broke it in 3 sessions (4 findings)"}])
        events = [{"event": "fanout_audit_finding", "payload": {"slug": "fanout-x", "file": "a.py", "desc": "no test"}},
                  {"event": "fanout_audit_run", "payload": {"slug": "fanout-x"}}]
        real = self.rv.read_events   # the review log still reads; only the effectiveness log is scripted
        patch = mock.patch.object(self.rv, "read_events", lambda path=None: real(path) if path else iter(events))
        patch.start()
        self.addCleanup(patch.stop)
        self.rv._FINDINGS.clear()

    def test_a_proposal_comes_after_the_bugs_with_its_findings(self):
        self.assertEqual(self.left(), [("rule", "P1")])
        _, out = self.queue("q")
        self.assertIn("1 rule proposal(s)", out)
        self.assertIn("tighten  CLAUDE.md → *Testing*", out)
        self.assertIn("• a.py: no test", out)

    def test_a_card_shows_the_first_findings_and_the_brief_all_of_them(self):
        p = self.record["proposals"][0]
        many = [{"slug": f"s{i}", "file": f"f{i}.py", "desc": "d"} for i in range(self.rv._CARD_FINDINGS + 2)]
        card = "\n".join(self.rv.describe_rule(self.record, p, many, use_colour=False))
        self.assertIn("Agents broke it in 3 sessions (4 findings).", card)
        self.assertNotIn("f9.py", card)
        self.assertIn("… 2 more; the session gets them all", card)
        self.assertIn("f9.py", self.rv.rule_brief(self.record, p, many))

    def test_edit_the_rule_briefs_a_session_and_reject_drops_it(self):
        n, out = self.queue("e")
        self.assertEqual(n, 1)
        self.assertIn("✓ P1 → rule session ended", out)
        brief = self.launched[0]
        self.assertIn("Rule: `CLAUDE.md` → section *Testing*. Proposal (tighten)", brief)
        self.assertTrue(request_block.is_generated(brief))
        self.assertIn("- `fanout-x` a.py: no test", brief)
        self.assertIn("- `fanout-gone` (not in the log any more)", brief)
        self.assertIn("pixi run bootstrap-worktree rule-p1-2026-10-05", brief)
        self.assertEqual(self.rv.pending(self.record, self.rv.read_reviews(self.log)), [])
        self.log.unlink()
        self.queue("r")
        self.assertEqual([(r["event"], r["value"]) for r in self.rv.read_reviews(self.log)],
                         [("rule_status", "rejected")])
        self.assertEqual(self.launched, [])

    def test_answers_are_compared_as_instants_not_strings(self):
        # 09:00 Sydney on the 13th is 22:00 UTC on the 12th: before 23:00Z, though it sorts after as a string
        old, later = ({"date": d, "proposals": self.record["proposals"]} for d in ("2026-10-05", "2026-10-12"))
        rows = [{"schema_version": 1, "event": "rule_status", "record": d, "ref": "P1", "value": "rejected", "ts": ts}
                for d, ts in (("2026-10-05", "2026-10-13T09:00:00+11:00"), ("2026-10-12", "2026-10-12T23:00:00Z"))]
        self.assertEqual(self.rv.rule_answers([old, later], rows), {self.RULE: "2026-10-12T23:00:00Z"})

    def test_the_latest_answer_per_rule_reaches_the_next_pass_and_an_undo_does_not(self):
        old, later = ({"date": d, "proposals": self.record["proposals"]} for d in ("2026-10-05", "2026-10-12"))
        self.rv.append_review("rule_status", "2026-10-05", "P1", "rejected", path=self.log)
        row = self.rv.append_review("rule_status", "2026-10-12", "P1", "accepted", path=self.log)
        answers = self.rv.rule_answers([old, later], self.rv.read_reviews(self.log))
        self.assertEqual(answers, {self.RULE: row["ts"]})
        self.rv.append_review("rule_status", "2026-10-12", "P1", None, corrects=row["id"], path=self.log)
        self.rv.append_review("rule_status", "2026-10-05", "P1", None, corrects="x", path=self.log)
        self.assertEqual(self.rv.rule_answers([old, later], self.rv.read_reviews(self.log)), {})


class CutTest(_ReviewFixture):
    """The staged fixture cuts lead the queue; accept and discard act on a temp test-data and staging root."""

    NEEDS = ('[needs.still]\nproperties = ["cells", "still"]\nwhy = "the still case"\n'
             'waiting = ["a.jl → still"]\nstatus = "open"\nsynthetic = false\n\n'
             '[needs.structure]\nproperties = ["cells", "structure"]\nwhy = "w"\nstatus = "open"\n'
             'synthetic = false\n')

    def setUp(self):
        super().setUp()
        self.test_data, self.cuts = self.tmp / "test-data", self.tmp / "cuts"
        (self.test_data / "projects").mkdir(parents=True)
        (self.test_data / "NEEDS.toml").write_text(self.NEEDS, encoding="utf-8")
        (self.test_data / "fixtures.toml").write_text("[vocabulary]\n", encoding="utf-8")
        self.stage("still", "Ab12Cd")
        self.stage("structure", "Ef34Gh", confirm=["structure"])

    def stage(self, rid, uid, confirm=()):
        """A staged cut as `fixture_requests.stage_cuts` leaves it: the project copy and its `cut.json`."""
        img = self.cuts / rid / "projects" / f"FX{uid}" / "1" / uid
        img.mkdir(parents=True)
        (img / "ccid.json").write_text("{}", encoding="utf-8")
        (self.cuts / rid / "cut.json").write_text(json.dumps(
            {"uid": uid, "project": f"FX{uid}", "dir": str(img), "value_name": "cells", "cells": 42,
             "properties": ["cells", "still"], "technology": None, "need": rid, "box": None,
             "source_project": "srcProj", "confirm": list(confirm)}), encoding="utf-8")

    def cut_queue(self, *presses):
        return self.queue(*presses, test_data=self.test_data, cuts=self.cuts)

    def test_cuts_lead_the_queue_and_the_title_counts_them(self):
        _, out = self.cut_queue("q")
        self.assertIn("2 fixture cut(s)", out)
        self.assertIn("still · cut", out)                        # the first card, ahead of the decide bugs
        self.assertNotIn("#1 · decide", out)
        self.assertIn("the still case", out)                     # what the request is for
        self.assertIn("srcProj", out)                            # where to look at it
        self.assertIn("a.jl → still", out)

    def test_accept_moves_the_cut_into_test_data_and_marks_the_request_met(self):
        n, out = self.cut_queue("y", "q")
        self.assertEqual(n, 1)
        self.assertIn("still → accept", out)
        self.assertTrue((self.test_data / "projects" / "FXAb12Cd" / "1" / "Ab12Cd" / "ccid.json").is_file())
        self.assertIn('status = "met: Ab12Cd"', (self.test_data / "NEEDS.toml").read_text(encoding="utf-8"))
        self.assertFalse((self.cuts / "still").exists())
        self.assertEqual(self.log.read_text(encoding="utf-8") if self.log.exists() else "", "")   # files, not the log

    def test_accepting_a_cut_to_check_by_eye_confirms_it(self):
        _, out = self.cut_queue("n", "q")
        self.assertIn("accept confirms it", out)
        self.cut_queue("n", "y", "q")
        self.assertIn('"structure"', (self.test_data / "fixtures.toml").read_text(encoding="utf-8"))

    def test_discard_drops_the_cut_and_leaves_test_data_alone(self):
        self.cut_queue("d", "q")
        self.assertFalse((self.cuts / "still").exists())
        self.assertFalse((self.test_data / "projects" / "FXAb12Cd").exists())
        self.assertIn('status = "open"', (self.test_data / "NEEDS.toml").read_text(encoding="utf-8"))

    def test_a_refused_accept_says_why_and_moves_on(self):
        (self.test_data / "projects" / "FXAb12Cd").mkdir()       # a copy of that image is there already
        n, out = self.cut_queue("y", "q")
        self.assertEqual(n, 0)
        self.assertIn("exists", out)
        self.assertIn("structure", out.split("exists")[1])        # the next card came up
        self.assertTrue((self.cuts / "still").exists())

    def test_no_staged_cut_means_no_cut_items(self):
        self.assertEqual(self.rv.cut_items(self.test_data, self.tmp / "none"), [])
        self.assertEqual(self.rv.cut_items(self.tmp / "no-test-data", self.cuts), [])


class WorkspaceTest(unittest.TestCase):
    def test_the_workspace_holds_the_main_checkout_whichever_worktree_runs_this(self):
        rv = _load_review()
        main = rv.main_checkout()
        self.assertTrue((main / ".git").is_dir())        # the main checkout, not a worktree's `.git` file
        self.assertEqual(rv.workspace(), main.parent)


class DecideThenWorkTest(_ReviewFixture):
    def test_an_answered_question_joins_the_work_list_in_the_same_session(self):
        _, out = self.queue("a", "Document it in SHIPPING.md.", "n", "f")
        self.assertIn("── #1 + #3 · bundle", out)   # #1 joins #3 on its file
        self.assertIn("  Your answer\n    Document it in SHIPPING.md.", out)
        self.assertIn("My answer, which decides the fix over the agent's recommendation: Document it in SHIPPING.md.",
                      self.launched[0])
        self.assertNotIn("Recommendation: guard it", self.launched[0])


class BundleTest(_ReviewFixture):
    """Work bugs in one file come as one card and one fix session (`bundles`)."""

    def setUp(self):
        super().setUp()
        self.list(listed(1, verify=FIX), listed(2), listed(3, file="c.py", verify=FIX), listed(4, file="d.py"))

    def items(self, apart=()):
        return [(i["kind"], i["ref"], i.get("refs")) for i in
                self.rv.bundles(self.record, self.rv.pending(self.record, []), apart)]

    def test_a_shared_file_bundles_and_the_rest_stay_single(self):
        self.assertEqual(self.items(), [("bundle", "#1", ["#1", "#2"]), ("work", "#3", None), ("work", "#4", None)])
        self.record["bugs"][3]["file"] = "c.py"   # #4 now shares #3's file
        self.assertEqual(self.items()[1:], [("bundle", "#3", ["#3", "#4"])])

    def test_a_split_bundle_comes_back_one_by_one(self):
        self.assertTrue(all(kind == "work" for kind, _, _ in self.items(apart={"#1", "#2"})))
        _, out = self.queue("s", "f")
        self.assertIn("#1 + #2 → one by one", out)
        self.assertIn("── #1 · work", out)
        self.assertEqual([n for n in (1, 2) if self.kept(n)], [1])

    def test_no_bundle_is_bigger_than_a_verify_group(self):
        most = self.rv._verify.GROUP_MAX
        self.list(*(listed(n) for n in range(1, most + 3)))
        self.assertEqual([len(refs) for _, _, refs in self.items()], [most, 2])

    def test_fix_now_briefs_one_session_on_every_bug_and_records_each(self):
        n, out = self.queue("f", "q")
        self.assertIn("── #1 + #2 · bundle · 3 left", out)
        self.assertIn("  Bug\n    desc 2", out)
        self.assertNotIn("Evidence", out.split("── #1 + #2")[1].split("── #3")[0])   # the brief carries it
        self.assertIn("4 to work in 3 session(s)", out)
        self.assertEqual((n, len(self.launched)), (2, 1))
        brief = self.launched[0]
        self.assertIn("Work these 2 bugs", brief)
        self.assertTrue(request_block.is_generated(brief))
        self.assertIn("## #1\n", brief)
        self.assertIn("## #2\n", brief)
        self.assertIn("Evidence: b.py:9", brief)
        self.assertIn("pixi run bootstrap-worktree fix-bundle-issue-1", brief)
        self.assertIn("one `Fixes #N` line in the PR's description for each bug it fixes, and none for the others", brief)
        self.assertTrue(self.kept(1)["fix_session"] and self.kept(2)["fix_session"])

    def test_one_undo_takes_the_whole_bundle_back(self):
        self.queue("f", "z", "q")
        self.assertEqual((self.kept(1), self.kept(2)), ({}, {}))
        self.assertEqual(self.items()[0], ("bundle", "#1", ["#1", "#2"]))

    def test_skipping_a_bundle_skips_its_bugs(self):
        _, out = self.queue("n", "q")
        self.assertIn("── #3 · work · 2 left", out)


class SettleTest(_ReviewFixture):
    """What a session called `not_real` comes as one `agreed` card (`settle`)."""

    def setUp(self):
        super().setUp()
        self.list(*(listed(n, file=f"{n}.py", verify=FIX) for n in (1, 2, 3)), tried={
            f"issue-{n}": {"outcome": o, "reason": f"#{n} said {o}."} for n, o in ((1, "not_real"), (2, "left"), (3, "not_real"))})

    def test_the_not_real_ones_share_a_card(self):
        items = self.rv.settle(self.record, self.rv.pending(self.record, []))
        self.assertEqual([(i["kind"], i["ref"], i.get("refs")) for i in items],
                         [("agreed", "#1", ["#1", "#3"]), ("work", "#2", None)])

    def test_won_t_fix_closes_the_whole_card(self):
        n, out = self.queue("w", "q")
        self.assertIn("── #1 + #3 · agreed · 2 left", out)
        self.assertIn("2 bug(s) the auto-fix agent found nothing to fix in", out)
        self.assertIn("not real: #3 said not_real.", out)
        self.assertIn("✓ #1 + #3 → won't fix", out)
        self.assertEqual((n, self.closed()), (2, {1: "not_planned", 3: "not_planned"}))
        self.assertIn("1 left", out.splitlines()[-1])

    def test_one_undo_takes_the_card_back_and_a_split_shows_each(self):
        _, out = self.queue("w", "z", "s", "f", "q")
        self.assertEqual(self.closed(), {})
        self.assertIn("#1 + #3 → one by one", out)
        self.assertIn("── #1 · work", out)
        self.assertEqual([n for n in (1, 2, 3) if self.kept(n)], [1])


class FullscreenTest(_ReviewFixture):
    def test_one_card_per_screen_and_the_shell_gets_the_outcome(self):
        _, text = self.queue("o", "q", fullscreen=True)
        self.assertTrue(text.startswith(self.rv._ENTER))
        self.assertEqual(text.count(self.rv._CLEAR), 2)              # #1, then #2 with #1's answer on top
        self.assertIn("✓ #1 → follow recommendation", text.split(self.rv._CLEAR)[2])
        after = text.split(self.rv._LEAVE)[1]                        # back on the normal screen
        self.assertIn("1 answered this session · 3 left", after)   # #2, and #1 + #3 to work

    def card_rows(self, text: str, paint: int) -> list[str]:
        # a paint runs from `_CLEAR` to the `\033[J` that erases below it; each row starts with `\033[K`
        frame = text.split(self.rv._CLEAR)[paint].split("\033[J")[0]
        return frame.replace("\033[K", "").splitlines()

    def test_page_down_scrolls_a_card_taller_than_the_terminal(self):
        with mock.patch.object(self.rv, "_terminal_size", return_value=(80, 12)):   # a 7-row card window
            _, text = self.queue(console.PGDN, console.PGDN, console.PGUP, "q", fullscreen=True)
        first, down, end, up = (self.card_rows(text, i) for i in (1, 2, 3, 4))
        self.assertIn("── #1 · decide", first[2])
        self.assertIn("more line(s) · PgDn", first[-2])
        self.assertIn("more line(s) · PgUp", down[2])
        self.assertNotIn("── #1 · decide", "\n".join(down))
        self.assertIn("a.py:3", end[-2])               # the evidence, last line of the card
        self.assertNotIn("PgDn", "\n".join(end))
        self.assertNotEqual(up, end)                   # PgUp from the clamped end moves at once
        self.assertEqual(self.github.writes(), [])   # scrolling answers nothing

    def test_the_wheel_scrolls_a_few_rows(self):
        with mock.patch.object(self.rv, "_terminal_size", return_value=(80, 12)):
            _, text = self.queue(console.DOWN, console.UP, "q", fullscreen=True)
        first, down, up = (self.card_rows(text, i) for i in (1, 2, 3))
        self.assertIn(f"↑ {console.WHEEL_ROWS} more line(s) · PgUp", down[2])
        self.assertEqual(up[:len(first)], first)       # back at the top; the session summary follows
        self.assertEqual(self.github.writes(), [])   # scrolling answers nothing

    def test_a_resize_repaints_the_card_at_the_new_size(self):
        size = [(80, 40)]
        presses = iter([console.RESIZE, "q"])

        def press(prompt):
            key = next(presses)
            if key == console.RESIZE:
                size[0] = (80, 12)   # the terminal shrinks while the card waits for a key
            return key
        with mock.patch.object(self.rv, "_terminal_size", side_effect=lambda *_: size[0]):
            _, text = self.queue(press=press, fullscreen=True)
        self.assertNotIn("PgDn", text.split(self.rv._CLEAR)[1])
        self.assertIn("more line(s) · PgDn", text.split(self.rv._CLEAR)[2])


class EvidenceTest(unittest.TestCase):
    def setUp(self):
        self.rv = _load_review()

    def test_one_bullet_per_sentence_and_reference_lists_stay_whole(self):
        text = ("pixi.toml:220 `prod` runs bare julia. app.py:26-44 is the only resolver, e.g. for app. "
                "The docs say so (a.md:1; b.md:2).")
        lines = self.rv._paragraph(text, width=100, use_colour=False, bullets=True)
        self.assertEqual(lines, ["    • pixi.toml:220 `prod` runs bare julia.",
                                 "    • app.py:26-44 is the only resolver, e.g. for app.",
                                 "    • The docs say so (a.md:1; b.md:2)."])

    def test_a_coloured_bullet_does_not_leak_its_escape_code(self):
        lines = self.rv._paragraph("python/x.py:4 replaces it. pixi.toml:1 says so.", width=100,
                                   use_colour=True, bullets=True)
        self.assertNotIn("0mpython", "".join(lines))
        self.assertIn(self.rv._col(self.rv.SKY_BLUE, "python/x.py:4", use_colour=True), lines[0])

    def test_code_and_file_line_references_are_coloured(self):
        line = self.rv._highlight("see `run_py` at app.py:12-14, :40", use_colour=True)
        self.assertIn(self.rv._col(self.rv.YELLOW, "`run_py`", use_colour=True), line)
        # one file's line list is one reference
        self.assertIn(self.rv._col(self.rv.SKY_BLUE, "app.py:12-14, :40", use_colour=True), line)
        self.assertIn(self.rv._col(self.rv.SKY_BLUE, ":7", use_colour=True),
                      self.rv._highlight("then :7 again", use_colour=True))


@unittest.skipIf(sys.platform == "win32", "pty and termios are POSIX-only")
class ReadKeyTest(unittest.TestCase):
    """`read_key` on a real (pseudo-)terminal: one byte answers, no Enter."""

    def press(self, typed: bytes | None) -> str:
        """`typed` once the key is awaited; None resizes the terminal instead (a real SIGWINCH)."""
        import pty
        import signal
        import termios
        master, slave = pty.openpty()
        self.addCleanup(os.close, master)
        self.addCleanup(os.close, slave)
        before = termios.tcgetattr(slave)

        def type_once_in_cbreak():   # setcbreak drops typeahead, so type once the key is awaited
            for _ in range(500):
                if not termios.tcgetattr(slave)[3] & termios.ICANON:
                    if typed is None:
                        os.kill(os.getpid(), signal.SIGWINCH)
                    else:
                        os.write(master, typed)
                    return
                time.sleep(0.01)
        threading.Thread(target=type_once_in_cbreak, daemon=True).start()
        stdin = mock.Mock(fileno=lambda: slave)
        try:
            with mock.patch.object(sys, "stdin", stdin), mock.patch.object(sys, "stdout", io.StringIO()):
                return _load_review().read_key("› ")
        finally:
            after = termios.tcgetattr(slave)
            # macOS's kernel sets PENDIN (reprint pending input) on leaving cbreak; not ours to restore
            pendin = getattr(termios, "PENDIN", 0)
            before[3], after[3] = before[3] & ~pendin, after[3] & ~pendin
            self.assertEqual(after, before)   # the line discipline is put back

    def test_one_key_without_enter(self):
        self.assertEqual(self.press(b"f"), "f")

    def test_page_down_is_named(self):
        self.assertEqual(self.press(b"\x1b[6~"), console.PGDN)

    def test_a_resize_while_waiting_returns_to_repaint(self):
        self.assertEqual(self.press(None), console.RESIZE)

    def test_an_arrow_key_is_not_its_trailing_letter(self):
        self.assertEqual(self.press(b"\x1b[A"), console.UP)   # the wheel, on the alternate screen
        self.assertEqual(self.press(b"\x1b[D"), "")   # ← expands in the recital console, not here
        self.assertEqual(self.press(b"\x1b[3~"), "")  # Delete: an unnamed sequence

    def test_ctrl_d_is_end_of_input(self):
        with self.assertRaises(EOFError):
            self.press(b"\x04")



class AutoHeldTest(_ReviewFixture):
    """Work the nights still have in hand isn't a card: the owner would only start what they start anyway. What
    `--auto` gave up on, and the owner's own issues before they're verified, still are."""

    def setUp(self):
        super().setUp()
        at = lambda n, **kw: listed(n, file=f"{n}.py", **kw)   # noqa: E731
        self.list(at(1, verify=FIX), at(2, verify=FIX), at(3), at(4, labels=("bug",)), at(5, verify=FIX, pr=9), tried={
            "issue-2": {"outcome": "left", "reason": "Stopped at its PR: CI fails.", "stage": "pr"},
            "issue-5": {"outcome": "left", "reason": "CI couldn't run.", "stage": "ci-infra"}})

    def test_to_verify_to_fix_and_waiting_on_ci_are_held_the_rest_are_the_owners(self):
        self.assertEqual(self.rv.queued_for_auto(self.record), {"#1", "#3", "#5"})

    def test_a_limit_stop_at_its_pr_is_held_until_its_one_resume(self):
        self.record["tried"]["issue-2"] = row = {"outcome": "left", "reason": "usage limit", "stage": "limit"}
        self.assertIn("#2", self.rv.queued_for_auto(self.record))
        row["resumed"] = True
        self.assertNotIn("#2", self.rv.queued_for_auto(self.record))

    def test_queue_size_counts_the_sessions_auto_would_find(self):
        self.assertEqual(self.rv.queue_size(self.record), 1)
        with mock.patch.object(self.rv._backlog, "load", return_value=the_list()):
            self.assertEqual(self.rv.queue_size(), 0)

    def test_the_queue_hides_them_and_says_so_and_all_shows_them(self):
        _, out = self.queue("n", "q", show_all=False)
        self.assertIn("3 not shown: waiting for the nights to verify or fix", out)
        self.assertEqual([f"── #{n} · work" in out for n in range(1, 6)], [False, True, False, True, False])
        _, out = self.queue(*"nnnnq", show_all=True)
        self.assertNotIn("not shown", out)
        self.assertTrue(all(f"── #{n} · work" in out for n in range(1, 6)))


if __name__ == "__main__":
    unittest.main()
