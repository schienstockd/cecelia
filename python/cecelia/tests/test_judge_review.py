"""Tests for `scripts/judge/review.py` — the owner's bug queue and its event log.

Design: docs/ai-assist/WEEKLY_JUDGE.md. Keypresses are scripted; the log is a temp file.

Run with `pixi run test-py`.
"""
from __future__ import annotations

import importlib.util
import io
import json
import os
import pathlib
import sys
import threading
import time
import unittest
from unittest import mock

from cecelia.effectiveness import console, request_block
from cecelia.tests.test_judge_record import _bug, _Fixture

_REPO = pathlib.Path(__file__).resolve().parents[3]
_REVIEW_PATH = _REPO / "scripts" / "judge" / "review.py"


def _load_review():
    spec = importlib.util.spec_from_file_location("review", _REVIEW_PATH)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


class _ReviewFixture(_Fixture):
    def setUp(self):
        super().setUp()
        self.rv = _load_review()
        self.log = self.tmp / "review.jsonl"
        decide = {"verdict": "decide", "date": "2026-10-05", "question": "Is this intended?",
                  "recommendation": "guard it", "evidence": "a.py:3"}
        self.record = self.build(bugs=[_bug("B1", verify=decide), _bug("B2", verify=decide), _bug("B3")])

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
        kw.setdefault("show_all", True)   # the cards' mechanics; `AutoHeldTest` covers what --auto holds back
        n = self.rv.run_queue(self.record, read=self.keys(*presses), out=out, path=self.log, use_colour=False,
                              width=80, launch=launch, **kw)
        return n, out.getvalue()


class EventLogTest(_ReviewFixture):
    def test_round_trip_and_a_torn_line_is_skipped(self):
        self.rv.append_review("bug_status", "2026-10-05", "B1", "wont_fix", path=self.log)
        with self.log.open("a", encoding="utf-8") as fh:
            fh.write('{"half a line\n')
            fh.write(json.dumps({"schema_version": 9, "event": "bug_status"}) + "\n")
        self.assertEqual([(r["ref"], r["value"]) for r in self.rv.read_reviews(self.log)], [("B1", "wont_fix")])

    def test_an_unknown_event_is_refused(self):
        with self.assertRaises(ValueError):
            self.rv.append_review("proposal_decision", "2026-10-05", "P1", "accept", path=self.log)

    def test_apply_folds_bug_answers_into_a_copy(self):
        self.rv.append_review("bug_status", "2026-10-05", "B2", "wont_fix", path=self.log)
        applied = self.rv.apply_reviews(self.record, self.rv.read_reviews(self.log))
        self.assertEqual([b["status"] for b in applied["bugs"]], ["open", "wont_fix", "open"])
        self.assertEqual(self.record["bugs"][1]["status"], "open")


class IssueTest(_ReviewFixture):
    """`judge-review` on the issue mirror (plan P3): a bug's issue comes from the record alone."""

    def setUp(self):
        super().setUp()
        self.rv._REPO_SLUG[:] = ["owner/repo"]
        never = mock.patch.object(self.rv._issues, "_default_run", side_effect=AssertionError("gh was called"))
        never.start()
        self.addCleanup(never.stop)

    def card(self, **issue_fields):
        self.record["bugs"][2].update(issue_fields)
        return "\n".join(self.rv.describe(self.record, {"kind": "work", "ref": "B3"}, use_colour=False))

    def test_a_filed_bug_shows_its_link_from_the_mapping(self):
        self.assertIn("https://github.com/owner/repo/issues/7", self.card(issue={"number": 7, "state": "open"}))

    def test_an_issue_the_mirror_couldnt_find_is_flagged_missing_never_read(self):
        self.record["run"]["issues"] = {"missing": ["fanout-b3"]}
        self.assertIn("issue missing: #7 isn't a judge issue you opened", self.card(issue={"number": 7}))

    def test_a_pending_issue_says_so_and_none_says_nothing(self):
        self.assertIn("issue pending", self.card(issue={"status": "pending"}))
        self.assertFalse(any(ln.strip().startswith(("issue", "http")) for ln in self.card(issue={}).splitlines()))

    def test_the_fix_brief_refs_the_issue_and_never_closes_it(self):
        bug = {**self.record["bugs"][2], "issue": {"number": 7}}
        brief = self.rv.fix_brief(self.record, bug)
        self.assertIn("Say `Refs #7` in the commit message, never `fixes` or `closes`", brief)
        self.assertIn("Don't read it", brief)
        self.assertIn("name `fanout-b3` in the commit message", brief)   # landed-fix detection still needs it

    def test_a_shipped_reproduced_brief_carries_the_authors_tag_and_reason(self):
        # verify's `fix` on it no longer becomes a `decide` whose question held the reason
        bug = {**self.record["bugs"][2], "key": "result-1", "marker": "reproduced", "outcome": "false_positive",
               "reason": "the repro expects the wrong unit"}
        self.assertIn("Its author reproduced the wrong result and shipped it as `false_positive`: the repro "
                      "expects the wrong unit. A shipped reason is a claim", self.rv.fix_brief(self.record, bug))
        # merged: the shipped repro was another member, and the lead's own fields say nothing about it
        merged = {**self.record["bugs"][2], "owner_only": True}
        self.assertIn("A finding behind it reproduced a wrong result its author shipped",
                      self.rv.fix_brief(self.record, merged))
        self.assertNotIn("`None`", self.rv.fix_brief(self.record, merged))

    def test_a_duplicate_brief_asks_for_the_helper_not_a_failing_test(self):
        bug = {**self.record["bugs"][2], "kind": "duplicate", "marker": "should reuse"}
        brief = self.rv.fix_brief(self.record, bug)
        self.assertIn("call the existing helper the finding names and delete the copy", brief)
        self.assertIn("make sure the helper's tests cover what the copy did", brief)
        self.assertNotIn("add a test that fails without the fix", brief)

    def test_a_fix_session_is_folded_in_for_the_mirror(self):
        row = self.rv.append_review("bug_work", "2026-10-05", "B3", "fix_session", path=self.log)
        applied = self.rv.apply_reviews(self.record, self.rv.read_reviews(self.log))
        self.assertEqual(applied["bugs"][2]["fix_session"], row["ts"])


class QueueTest(_ReviewFixture):
    def test_the_queue_is_the_decide_bugs_then_the_work_list(self):
        self.assertEqual([(i["kind"], i["ref"]) for i in self.rv.pending(self.record, [])],
                         [("decide", "B1"), ("decide", "B2"), ("work", "B3")])

    def test_one_key_per_answer_and_a_bad_key_asks_again(self):
        n, out = self.queue("x", "w", "o")
        self.assertEqual(n, 2)
        self.assertIn("press one of", out)
        self.assertIn("  Question\n    Is this intended?", out)
        self.assertIn("  decide  a.py:3  feat/x · fanout-b1", out)
        self.assertIn("✓ B1 → won't fix", out)
        self.assertEqual([r["value"] for r in self.rv.read_reviews(self.log)], ["wont_fix", "open"])

    def test_keys_come_from_press_and_only_the_typed_answer_from_read(self):
        lines = self.keys("my answer")
        out = io.StringIO()
        n = self.rv.run_queue(self.record, press=self.keys("w", "a", "q"), read=lines, out=out, path=self.log,
                              use_colour=False, width=80, launch=lambda prompt, cwd: None)
        self.assertEqual(n, 2)
        self.assertEqual([(r["ref"], r["value"], r.get("note")) for r in self.rv.read_reviews(self.log)],
                         [("B1", "wont_fix", None), ("B2", "open", "my answer")])

    def test_undo_writes_a_correction_and_asks_that_bug_again(self):
        n, _ = self.queue("w", "z", "o", "q")
        rows = self.rv.read_reviews(self.log)
        self.assertEqual([(r["ref"], r["value"]) for r in rows], [("B1", "wont_fix"), ("B1", None), ("B1", "open")])
        self.assertEqual(n, 1)

    def test_an_answer_is_recorded_and_folded_into_the_record(self):
        n, out = self.queue("a", "Only stop* is supported; document it.", "q")
        self.assertEqual(n, 1)
        self.assertIn("✓ B1 → answer", out)
        rows = self.rv.read_reviews(self.log)
        self.assertEqual([(r["ref"], r["value"], r.get("note")) for r in rows],
                         [("B1", "open", "Only stop* is supported; document it.")])
        applied = self.rv.apply_reviews(self.record, rows)
        self.assertEqual(applied["bugs"][0]["owner_answer"], "Only stop* is supported; document it.")
        self.assertIn("**Owner's answer** (follow this, not the recommendation): Only stop*",
                      self.rv._record.render_markdown(applied))

    def test_an_empty_answer_records_nothing_and_asks_again(self):
        _, out = self.queue("a", "", "q")
        self.assertIn("empty answer", out)
        self.assertEqual(self.rv.read_reviews(self.log), [])

    def test_undoing_an_answer_drops_it(self):
        self.queue("a", "my answer", "z", "o", "q")
        applied = self.rv.apply_reviews(self.record, self.rv.read_reviews(self.log))
        self.assertEqual((applied["bugs"][0]["status"], applied["bugs"][0].get("owner_answer")), ("open", None))

    def test_skip_and_quit_leave_bugs_pending_and_an_answered_record_says_so(self):
        _, out = self.queue("n", "q")
        self.assertIn("0 answered this session · 3 left", out)
        self.queue("w", "w", "w")
        _, out = self.queue()
        self.assertIn("nothing to review: every open bug, rule proposal and fixture cut is answered", out)


class SupersededTest(_ReviewFixture):
    """An older record stays reviewable (`--date`), but every screen says a newer one supersedes it."""

    def test_an_older_record_is_flagged_on_the_title(self):
        _, out = self.queue("q", newest="2026-10-12")
        self.assertIn("superseded by 2026-10-12: answers given there don't show here", out)
        _, out = self.queue("q", newest="2026-10-05")    # the newest record itself: no warning
        self.assertNotIn("superseded", out)

    def test_a_step_that_failed_this_pass_is_on_the_title(self):
        # no rule items in the queue otherwise reads like a quiet week
        self.record["run"] = {**self.record.get("run", {}), "failed": {"rules": "judge call timed out after 240s"}}
        _, out = self.queue("q")
        self.assertIn("rules failed this pass (judge call timed out after 240s): no rule proposals", out)

    def test_the_warning_stays_on_every_full_screen_card(self):
        _, text = self.queue("o", "q", fullscreen=True, newest="2026-10-12")
        frames = text.split(self.rv._CLEAR)[1:]
        self.assertEqual(len(frames), 2)
        self.assertTrue(all("superseded by 2026-10-12" in f for f in frames))

    def test_main_on_an_older_date_names_the_newest_record(self):
        self.rec.write(self.record)
        self.rec.write(self.build(date="2026-10-12", bugs=[_bug("B1")]))
        seen = {}
        with mock.patch.object(self.rv, "run_queue", lambda record, **kw: seen.update(date=record["date"], **kw)):
            self.assertEqual(self.rv.main(["--date", "2026-10-05"]), 0)
            self.assertEqual((seen["date"], seen["newest"]), ("2026-10-05", "2026-10-12"))
            self.assertEqual(self.rv.main([]), 0)
            self.assertEqual((seen["date"], seen["newest"]), ("2026-10-12", "2026-10-12"))


class WorkTest(_ReviewFixture):
    def setUp(self):
        super().setUp()
        fix = {"verdict": "fix", "date": "2026-10-05", "effect": "drops the tail", "evidence": "b.py:9"}
        # B2 shares neither file nor branch with B1, so each is its own card (BundleTest bundles)
        self.record = self.build(bugs=[_bug("B1", verify=fix), _bug("B2", file="b.py", branch="feat/y"),
                                       _bug("B3", status="gone")])

    def test_live_bugs_lead_the_work_list_and_closed_ones_are_not_on_it(self):
        self.assertEqual([(i["kind"], i["ref"]) for i in self.rv.pending(self.record, [])],
                         [("work", "B1"), ("work", "B2")])

    def test_fix_now_briefs_a_session_and_is_not_offered_again(self):
        n, out = self.queue("f")
        self.assertEqual(n, 1)
        self.assertIn("  Bug\n    desc B1", out)
        self.assertIn("  Verified\n    drops the tail", out)
        self.assertIn("✓ B1 → fix session ended", out)
        brief = self.launched[0]
        self.assertIn("Work bug B1 (`fanout-b1`)", brief)
        self.assertTrue(request_block.is_generated(brief))   # never quoted in the request ledger as typed
        self.assertIn(str(self.tmp / "judge-runs" / "2026-10-05.json"), brief)
        self.assertIn("Verified (fix): drops the tail", brief)
        self.assertIn("name `fanout-b1` in the commit message", brief)
        self.assertIn(f"from `{self.rv.main_checkout()}`, run `pixi run bootstrap-worktree fix-fanout-b1`", brief)
        self.assertEqual([(r["event"], r["value"]) for r in self.rv.read_reviews(self.log)], [("bug_work", "fix_session")])
        self.assertEqual([i["ref"] for i in self.rv.pending(self.record, self.rv.read_reviews(self.log))], ["B2"])

    def test_a_session_that_cannot_start_records_nothing(self):
        _, out = self.queue("f", launch=lambda prompt, cwd: "claude CLI not on PATH")
        self.assertIn("claude CLI not on PATH", out)
        self.assertEqual(self.rv.read_reviews(self.log), [])

    def test_the_session_gets_the_real_screen(self):
        seen = []
        _, text = self.queue("f", "q", fullscreen=True, launch=lambda prompt, cwd: seen.append(cwd))
        self.assertEqual(seen, [self.rv.workspace()])   # where sessions start, not this checkout
        self.assertEqual(text.count(self.rv._LEAVE), 2)    # around the session, and on quitting
        self.assertEqual(text.count(self.rv._ENTER), 2)

    def test_won_t_fix_on_a_work_item_closes_it(self):
        self.queue("w")
        self.assertEqual(self.rv.apply_reviews(self.record, self.rv.read_reviews(self.log))["bugs"][0]["status"],
                         "wont_fix")


class RuleTest(_ReviewFixture):
    RULE = "CLAUDE.md → *Testing*"

    def setUp(self):
        super().setUp()
        self.record = self.build(bugs=[_bug("B1", status="gone")], proposals=[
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
        self.assertEqual([(i["kind"], i["ref"]) for i in self.rv.pending(self.record, [])], [("rule", "P1")])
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

    def test_an_answer_on_an_older_record_after_this_pass_clears_the_same_rule_here(self):
        later = self.build(date="2026-10-12", proposals=[dict(self.record["proposals"][0], id="P2")])
        self.assertEqual([i["ref"] for i in self.rv.pending(later, [], older=[self.record])], ["P2"])
        row = {"schema_version": 1, "event": "rule_status", "record": "2026-10-05", "ref": "P1", "value": "rejected"}
        before, after = dict(row, ts="2026-10-12T13:00:00Z"), dict(row, ts="2026-10-12T15:00:00Z")   # pass at 13:59
        self.assertEqual([i["ref"] for i in self.rv.pending(later, [before], older=[self.record])], ["P2"])
        self.assertEqual(self.rv.pending(later, [after], older=[self.record]), [])
        self.assertEqual([i["ref"] for i in self.rv.pending(later, [after])], ["P2"])

    def test_answers_are_compared_as_instants_not_strings(self):
        # 09:00 Sydney on the 13th is 22:00 UTC on the 12th: before 23:00Z, though it sorts after as a string
        later = self.build(date="2026-10-12", proposals=[dict(self.record["proposals"][0])])
        rows = [{"schema_version": 1, "event": "rule_status", "record": d, "ref": "P1", "value": "rejected", "ts": ts}
                for d, ts in (("2026-10-05", "2026-10-13T09:00:00+11:00"), ("2026-10-12", "2026-10-12T23:00:00Z"))]
        self.assertEqual(self.rv.rule_answers([self.record, later], rows), {self.RULE: "2026-10-12T23:00:00Z"})

    def test_the_latest_answer_per_rule_reaches_the_next_pass_and_an_undo_does_not(self):
        later = self.build(date="2026-10-12", proposals=[dict(self.record["proposals"][0])])
        self.rv.append_review("rule_status", "2026-10-05", "P1", "rejected", path=self.log)
        row = self.rv.append_review("rule_status", "2026-10-12", "P1", "accepted", path=self.log)
        answers = self.rv.rule_answers([self.record, later], self.rv.read_reviews(self.log))
        self.assertEqual(answers, {self.RULE: row["ts"]})
        self.rv.append_review("rule_status", "2026-10-12", "P1", None, corrects=row["id"], path=self.log)
        self.rv.append_review("rule_status", "2026-10-05", "P1", None, corrects="x", path=self.log)
        self.assertEqual(self.rv.rule_answers([self.record, later], self.rv.read_reviews(self.log)), {})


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
        self.assertNotIn("B1 · decide", out)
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
    def test_a_decide_bug_kept_open_joins_the_work_list_in_the_same_session(self):
        _, out = self.queue("a", "Document it in SHIPPING.md.", "n", "f")
        self.assertIn("── B1 + B3 · bundle", out)   # B1 joins B3 on its file and branch
        self.assertIn("  Your answer\n    Document it in SHIPPING.md.", out)
        self.assertIn("My answer, which decides the fix over the agent's recommendation: Document it in SHIPPING.md.",
                      self.launched[0])
        self.assertNotIn("Recommendation: guard it", self.launched[0])


class BundleTest(_ReviewFixture):
    """Work bugs on one branch or file come as one card and one fix session (`bundles`)."""

    def setUp(self):
        super().setUp()
        fix = {"verdict": "fix", "date": "2026-10-05", "effect": "drops the tail", "evidence": "b.py:9"}
        self.record = self.build(bugs=[
            _bug("B1", verify=fix), _bug("B2", file="b.py", issue={"number": 7}),   # B2: same branch as B1
            _bug("B3", file="c.py", branch="feat/y", verify=fix), _bug("B4", file="d.py", branch="feat/z")])

    def items(self, apart=()):
        return [(i["kind"], i["ref"], i.get("refs")) for i in
                self.rv.bundles(self.record, self.rv.pending(self.record, []), apart)]

    def test_a_shared_branch_or_file_bundles_and_the_rest_stay_single(self):
        self.assertEqual(self.items(), [("bundle", "B1", ["B1", "B2"]), ("work", "B3", None), ("work", "B4", None)])
        self.record["bugs"][3]["file"] = "c.py"   # B4 now shares B3's file
        self.assertEqual(self.items()[1:], [("bundle", "B3", ["B3", "B4"])])

    def test_a_split_bundle_comes_back_one_by_one(self):
        self.assertTrue(all(kind == "work" for kind, _, _ in self.items(apart={"B1", "B2"})))
        _, out = self.queue("s", "f")
        self.assertIn("B1 + B2 → one by one", out)
        self.assertIn("── B1 · work", out)
        self.assertEqual([r["ref"] for r in self.rv.read_reviews(self.log)], ["B1"])

    def test_no_bundle_is_bigger_than_a_verify_group(self):
        self.record = self.build(bugs=[_bug(f"B{i}") for i in range(self.rv._verify.GROUP_MAX + 2)])
        self.assertEqual([len(i["refs"]) for i in self.rv.bundles(self.record, self.rv.pending(self.record, []))],
                         [self.rv._verify.GROUP_MAX, 2])

    def test_fix_now_briefs_one_session_on_every_bug_and_records_each(self):
        n, out = self.queue("f", "q")
        self.assertIn("── B1 + B2 · bundle · 3 left", out)
        self.assertIn("2 bugs on one branch or file", out)
        self.assertIn("  Bug\n    desc B2", out)
        self.assertNotIn("Evidence", out.split("── B1 + B2")[1].split("── B3")[0])   # the brief carries it
        self.assertIn("4 to work in 3 session(s)", out)
        self.assertEqual(n, 2)
        self.assertEqual(len(self.launched), 1)
        brief = self.launched[0]
        self.assertIn("Work these 2 bugs", brief)
        self.assertTrue(request_block.is_generated(brief))
        self.assertIn("## B1 (`fanout-b1`)", brief)
        self.assertIn("## B2 (`fanout-b2`)", brief)
        self.assertIn("Evidence: b.py:9", brief)
        self.assertIn("pixi run bootstrap-worktree fix-bundle-fanout-b1", brief)
        self.assertIn("name each fixed bug's key (`fanout-b1`, `fanout-b2`) in the commit that fixes it", brief)
        self.assertIn("Say `Refs #N` for each one you fix, never `fixes` or `closes`", brief)
        self.assertIn("The issues (#7)", brief)
        self.assertEqual([(r["ref"], r["value"]) for r in self.rv.read_reviews(self.log)],
                         [("B1", "fix_session"), ("B2", "fix_session")])

    def test_one_undo_takes_the_whole_bundle_back(self):
        self.queue("f", "z", "q")
        rows = self.rv.read_reviews(self.log)
        self.assertEqual([(r["ref"], r["value"]) for r in rows][2:], [("B1", None), ("B2", None)])
        self.assertEqual(self.items()[0], ("bundle", "B1", ["B1", "B2"]))

    def test_skipping_a_bundle_skips_its_bugs(self):
        _, out = self.queue("n", "q")
        self.assertIn("── B3 · work · 2 left", out)


class SettleTest(_ReviewFixture):
    """Work that needs no session isn't offered (`settle`): a bug a commit on main names is dropped, and
    the ones an --auto session called `not_real` come as one `agreed` card."""

    def setUp(self):
        super().setUp()
        fix = {"verdict": "fix", "date": "2026-10-05", "effect": "drops the tail", "evidence": "b.py:9"}
        # own file and branch each, so nothing bundles
        self.record = self.build(bugs=[
            _bug(f"B{i}", file=f"{i}.py", branch=f"feat/{i}", verify=fix) for i in range(1, 6)])
        self.record["bugs"][0]["fix_landed"] = [{"commit": "c" * 40, "subject": "fix it", "pr": 9}]
        self.record["bugs"][0]["reverify"] = True   # as the sweep marks a verified bug whose fix landed
        for ref, outcome in (("B3", "not_real"), ("B4", "left"), ("B5", "not_real")):
            self.rv.append_auto({"record": "2026-10-05", "ref": ref, "key": f"fanout-{ref.lower()}",
                                 "outcome": outcome, "reason": f"{ref} said {outcome}.", "pr_url": ""})

    def queue(self, *presses, landed=frozenset(), **kw):
        return super().queue(*presses, landed=lambda record, keys: set(landed) & set(keys), **kw)

    def test_landed_bugs_are_dropped_and_not_real_ones_share_a_card(self):
        items, gone = self.rv.settle(self.record, self.rv.pending(self.record, []), self.rv.read_auto(),
                                     landed={"fanout-b2"})
        self.assertEqual(gone, ["B1", "B2"])
        self.assertEqual([(i["kind"], i["ref"], i.get("refs")) for i in items],
                         [("agreed", "B3", ["B3", "B5"]), ("work", "B4", None)])

    def test_a_commit_verify_already_answered_for_hides_nothing(self):
        c = {"commit": "d" * 40, "subject": "fix it"}
        b2 = self.record["bugs"][1]
        self.record["bugs"][1] = {**b2, "verify": {**b2["verify"], "landed": [c["commit"]]}}
        _, gone = self.rv.settle(self.record, self.rv.pending(self.record, []), self.rv.read_auto(),
                                 landed={"fanout-b2": [c], "fanout-b4": [c]})
        self.assertEqual(gone, ["B1", "B4"])

    def test_the_queue_says_what_it_hid_and_won_t_fix_closes_the_whole_card(self):
        n, out = self.queue("w", "q", landed={"fanout-b2"})
        self.assertIn("2 not shown: a commit on main names them (B1, B2)", out)
        self.assertIn("3 to work", out)
        self.assertIn("── B3 + B5 · agreed · 2 left", out)
        self.assertIn("2 bug(s) the auto-fix agent found nothing to fix in", out)
        self.assertIn("not real: B5 said not_real.", out)
        self.assertIn("✓ B3 + B5 → won't fix", out)
        self.assertEqual(n, 2)
        self.assertEqual([(r["ref"], r["value"]) for r in self.rv.read_reviews(self.log)],
                         [("B3", "wont_fix"), ("B5", "wont_fix")])
        self.assertIn("1 left", out.splitlines()[-2])   # B4; the hidden B1/B2 aren't counted

    def test_one_undo_takes_the_card_back_and_a_split_shows_each(self):
        _, out = self.queue("w", "z", "s", "f", "q", landed={"fanout-b2"})
        self.assertEqual([(r["ref"], r["value"]) for r in self.rv.read_reviews(self.log)],
                         [("B3", "wont_fix"), ("B5", "wont_fix"), ("B3", None), ("B5", None), ("B3", "fix_session")])
        self.assertIn("B3 + B5 → one by one", out)
        self.assertIn("── B3 · work", out)


class MergedAutoRowTest(_ReviewFixture):
    """An `--auto` row logged under a bug's own key still counts once a later pass folds that bug into a
    merged bug with a different lead (`bugs._merge` keeps the member's key only in `sources`)."""

    def setUp(self):
        super().setUp()
        fix = {"verdict": "fix", "date": "2026-10-05", "effect": "drops the tail", "evidence": "b.py:9",
               "impact": "result"}
        # B1 leads; fanout-b9 is a member an earlier record's --auto session already worked
        self.record = self.build(bugs=[_bug("B1", file="1.py", branch="feat/1", verify=fix,
                                            sources=["fanout-b1", "fanout-b9"])])
        self.bug = self.record["bugs"][0]
        self.tree = self.tmp / "cecelia-fix-fanout-b9"
        self.tree.mkdir()

    def member_row(self, outcome, **row):
        self.rv.append_auto({"record": "2026-09-28", "ref": "B9", "key": "fanout-b9", "outcome": outcome,
                             "reason": f"B9 said {outcome}.", "pr_url": "", **row})

    def test_auto_row_takes_the_latest_row_over_every_key(self):
        self.assertEqual(self.rv.auto_row(self.bug), {})
        self.member_row("failed", attempt=1)
        self.assertEqual(self.rv.auto_row(self.bug)["key"], "fanout-b9")
        self.rv.append_auto({"record": "2026-10-05", "ref": "B1", "key": "fanout-b1", "outcome": "left",
                             "reason": "later", "pr_url": ""})
        self.assertEqual(self.rv.auto_row(self.bug)["reason"], "later")
        tried = {"fanout-b1": {"ts": "1", "outcome": "a"}, "fanout-b9": {"ts": "2", "outcome": "b"}}
        self.assertEqual(self.rv.auto_row(self.bug, tried)["outcome"], "b")

    def test_a_member_auto_left_or_found_not_real_is_not_queued_again(self):
        self.assertEqual(len(self.rv.auto_items(self.record, [], tried=self.rv.read_auto())), 1)
        for outcome in ("left", "not_real"):   # `landed` isn't final: verify re-checks it first
            with self.subTest(outcome=outcome):
                self.member_row(outcome)
                self.assertEqual(self.rv.auto_items(self.record, [], tried=self.rv.read_auto()), [])

    def test_a_member_whose_pr_waits_on_ci_is_held_and_a_not_real_one_is_agreed(self):
        self.member_row("left", stage="ci-infra", pr_url="u9")
        self.assertEqual(self.rv.queued_for_auto(self.record, [], tried=self.rv.read_auto()), {"B1"})
        self.member_row("not_real")
        items, _ = self.rv.settle(self.record, self.rv.pending(self.record, []), self.rv.read_auto())
        self.assertEqual([(i["kind"], i["ref"]) for i in items], [("agreed", "B1")])

    def test_a_member_s_staged_worktree_reaches_the_card_and_the_brief(self):
        self.member_row("left", tree=str(self.tree), stage="staged")
        self.assertEqual(self.rv.auto_tree(self.bug), self.tree)
        brief = self.rv.fix_brief(self.record, self.bug)
        self.assertIn(f"already worked this in `{self.tree}`", brief)
        self.assertIn("What it said: B9 said left.", brief)
        self.assertNotIn("bootstrap-worktree", brief)
        card = " ".join("\n".join(self.rv.describe(self.record, {"kind": "work", "ref": "B1"},
                                                   use_colour=False)).split())
        self.assertIn("left: B9 said left. Its work is in `cecelia-fix-fanout-b9`", card)


class FullscreenTest(_ReviewFixture):
    def test_one_card_per_screen_and_the_shell_gets_the_outcome(self):
        _, text = self.queue("o", "q", fullscreen=True)
        self.assertTrue(text.startswith(self.rv._ENTER))
        self.assertEqual(text.count(self.rv._CLEAR), 2)              # B1, then B2 with B1's answer on top
        self.assertIn("✓ B1 → follow recommendation", text.split(self.rv._CLEAR)[2])
        after = text.split(self.rv._LEAVE)[1]                        # back on the normal screen
        self.assertIn("1 answered this session · 3 left", after)   # B2, and B1 + B3 to work

    def card_rows(self, text: str, paint: int) -> list[str]:
        # a paint runs from `_CLEAR` to the `\033[J` that erases below it; each row starts with `\033[K`
        frame = text.split(self.rv._CLEAR)[paint].split("\033[J")[0]
        return frame.replace("\033[K", "").splitlines()

    def test_page_down_scrolls_a_card_taller_than_the_terminal(self):
        with mock.patch.object(self.rv, "_terminal_size", return_value=(80, 12)):   # a 7-row card window
            _, text = self.queue(console.PGDN, console.PGDN, console.PGUP, "q", fullscreen=True)
        first, down, end, up = (self.card_rows(text, i) for i in (1, 2, 3, 4))
        self.assertIn("── B1 · decide", first[2])
        self.assertIn("more line(s) · PgDn", first[-2])
        self.assertIn("more line(s) · PgUp", down[2])
        self.assertNotIn("── B1 · decide", "\n".join(down))
        self.assertIn("a.py:3", end[-2])               # the evidence, last line of the card
        self.assertNotIn("PgDn", "\n".join(end))
        self.assertNotEqual(up, end)                   # PgUp from the clamped end moves at once
        self.assertEqual(self.rv.read_reviews(self.log), [])   # scrolling answers nothing

    def test_the_wheel_scrolls_a_few_rows(self):
        with mock.patch.object(self.rv, "_terminal_size", return_value=(80, 12)):
            _, text = self.queue(console.DOWN, console.UP, "q", fullscreen=True)
        first, down, up = (self.card_rows(text, i) for i in (1, 2, 3))
        self.assertIn(f"↑ {console.WHEEL_ROWS} more line(s) · PgUp", down[2])
        self.assertEqual(up[:len(first)], first)       # back at the top; the session summary follows
        self.assertEqual(self.rv.read_reviews(self.log), [])   # scrolling answers nothing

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
    """Work `--auto` still has in hand isn't a card: the owner would only start what the nightly window
    starts anyway. What it gave up on, and what it may never take, still is."""

    def setUp(self):
        super().setUp()
        fix = {"verdict": "fix", "date": "2026-10-05", "effect": "drops the tail", "evidence": "b.py:9",
               "impact": "result"}
        self.record = self.build(bugs=[
            _bug("B1", file="1.py", branch="feat/1", verify=fix),                                 # --auto takes it
            _bug("B2", file="2.py", branch="feat/2", verify=fix),                                 # --auto left it
            _bug("B3", file="3.py", branch="feat/3"),                                             # never verified
            _bug("B4", file="4.py", branch="feat/4", verify={**fix, "impact": "hygiene"}),        # digest only
            _bug("B5", file="5.py", branch="feat/5", verify=fix)])                                # PR waits on CI
        self.rv.append_auto({"record": "2026-10-05", "ref": "B2", "key": "fanout-b2", "outcome": "left",
                             "reason": "Stopped at its PR: CI fails.", "pr_url": "u2", "stage": "pr"})
        self.rv.append_auto({"record": "2026-10-05", "ref": "B5", "key": "fanout-b5", "outcome": "left",
                             "reason": "CI couldn't run.", "pr_url": "u5", "stage": "ci-infra"})

    def test_queue_size_counts_the_sessions_auto_would_find_on_the_newest_record(self):
        with mock.patch.object(self.rv, "applied_pass_records", return_value=[{"bugs": []}, self.record]):
            self.assertEqual(self.rv.queue_size(), len(self.rv.auto_items(self.record, [], [], self.rv.read_auto())))
            self.assertGreater(self.rv.queue_size(), 0)
        with mock.patch.object(self.rv, "applied_pass_records", return_value=[]):
            self.assertEqual(self.rv.queue_size(), 0)

    def test_queued_and_ci_waiting_bugs_are_held_the_rest_are_the_owners(self):
        self.assertEqual(self.rv.queued_for_auto(self.record, [], tried=self.rv.read_auto()), {"B1", "B5"})

    def test_a_limit_stop_at_its_pr_is_held_until_its_one_resume(self):
        row = {"record": "2026-10-05", "ref": "B2", "key": "fanout-b2", "outcome": "left",
               "reason": "Stopped at its PR: usage limit.", "pr_url": "u2", "stage": "limit"}
        self.rv.append_auto(row)
        self.assertIn("B2", self.rv.queued_for_auto(self.record, [], tried=self.rv.read_auto()))
        self.rv.append_auto({**row, "resumed": True})
        self.assertNotIn("B2", self.rv.queued_for_auto(self.record, [], tried=self.rv.read_auto()))
        # `--auto` runs on the newest record only, so it never resumes an older one's: the owner's card
        self.rv.append_auto({**row, "record": "2026-09-28"})
        self.assertNotIn("B2", self.rv.queued_for_auto(self.record, [], tried=self.rv.read_auto()))
        self.rv.append_auto(row)   # this record's, but a newer record has landed since
        tried = self.rv.read_auto()
        self.assertIn("B2", self.rv.queued_for_auto(self.record, [], tried=tried, newest="2026-10-05"))
        self.assertNotIn("B2", self.rv.queued_for_auto(self.record, [], tried=tried, newest="2026-10-12"))

    def test_the_queue_hides_them_and_says_so(self):
        _, out = self.queue("q", show_all=False)
        self.assertIn("2 not shown: queued for the nightly --auto fix, or its PR waits on a CI re-check", out)
        self.assertIn("B2 · work", out)
        self.assertNotIn("B1 · work", out)
        self.assertNotIn("B5 · work", out)

    def test_all_shows_them(self):
        _, out = self.queue("n", "n", "n", "n", "q", show_all=True)
        self.assertNotIn("not shown: queued", out)
        self.assertIn("B1 · work", out)
        self.assertIn("B5 · work", out)


if __name__ == "__main__":
    unittest.main()
