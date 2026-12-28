"""Tests for `scripts/judge/backlog.py` — the judge's one list of open issues.

Design: docs/todo/JUDGE_BACKLOG_PLAN.md (D4, D5, D7). GitHub is `FakeGitHub`; the state file and the logs sit in a
temp dir beside the redirected effectiveness log.

Run with `pixi run test-py`.
"""
from __future__ import annotations

import contextlib
import datetime as dt
import io
import json
import pathlib
import unittest
from unittest import mock

from cecelia.tests.test_judge_issues import FakeGitHub, fake_gh, load_judge
from cecelia.tests.test_judge_record import _bug, _Fixture

bl = load_judge("backlog")
NOW = dt.datetime(2026, 12, 28, 21, tzinfo=dt.timezone.utc)
SHA = "c" * 40


def verdict(v="fix", **over):
    return {"verdict": v, "effect": "it breaks", "evidence": "a.py:3", "impact": "user", "wrong_result": False,
            "date": "2026-12-28", "sha": SHA, **over}


def listed(n, *, desc=None, file="a.py", line=3, labels=("agent-found", "hit"), verify=None, **over):
    """Bug `#n` as `backlog.load` lists it, from an issue of GitHub's shape: for the tests of what works the list."""
    issue = {"number": n, "title": desc or f"desc {n}", "body": f"**Where:** `{file}:{line}`\n\nHit: a run\n\n---\nfooter",
             "labels": [{"name": x} for x in labels], "created_at": "2026-10-05T10:00:00Z", "user": {"login": "owner"}}
    return {**bl.bug_of(issue, {"verify": verify} if verify else {}), "pr": None, "in_hand": False, **over}


def legacy(n, *, desc=None, file="a.py", line=3, labels=("judge-bug", "fix"), verify=None, **over):
    """`listed`, from an issue the weekly judge filed: its key is the finding's, `fanout-b<n>`."""
    issue = {"number": n, "title": f"[fanout-b{n}] fix: {file}:{line}", "user": {"login": "owner"},
             "body": f"**Where:** `{file}:{line}`\n\n**Finding** (reviewer output, quoted):\n\n> {desc or f'desc {n}'}\n\n---\n",
             "labels": [{"name": x} for x in labels], "created_at": "2026-10-05T10:00:00Z"}
    return {**bl.bug_of(issue, {"verify": verify} if verify else {}), "pr": None, "in_hand": False, **over}


def the_list(*bugs, tried=None):
    """What `backlog.load` returns for `bugs`."""
    return {"date": "2026-10-06", "bugs": sorted(bugs, key=bl.rank), "tried": dict(tried or {})}


class _Backlog(_Fixture):
    def setUp(self):
        super().setUp()
        self.github = FakeGitHub()
        self.gh = fake_gh(self.github)
        self.path, self.auto = self.tmp / "backlog.json", self.tmp / "auto_fix.jsonl"

    def issue(self, title="Export drops a row", *, text="Wrong result: x", labels=("agent-found", "wrong-result"), **kw):
        return self.github.add(title, f"**Where:** `a/b.py:3`\n\n{text}\n\n---\nfooter", labels=labels, **kw)

    def load(self, events=()):
        return bl.load(self.gh, events=events, now=NOW)

    def ids(self):
        return [b["number"] for b in self.load()["bugs"]]

    def tried(self, key, outcome, **over):
        with self.auto.open("a", encoding="utf-8") as f:
            f.write(json.dumps({"ts": "2026-12-27T00:00:00Z", "key": key, "outcome": outcome, **over}) + "\n")

    def settle(self, n, v):
        b = next(b for b in self.load()["bugs"] if b["number"] == n)
        return bl.settle_verdict(self.gh, {**b, "verify": v})

    def state(self, n):
        r = self.github.rows[n]
        return r["state"], r["state_reason"]


class ListTest(_Backlog):
    def test_the_list_is_the_owners_open_issues_with_a_judge_label_or_bug(self):
        a, b = self.issue(), self.issue(labels=("judge-bug", "fix"))
        own = self.issue(labels=("bug",))
        gap = self.issue(labels=("judge-bug", "test-gap"))
        self.issue("[tv-0a0a0a0a] fix: untested at a/b.py:3", labels=("judge-bug", "fix"))   # a missing test, label or not
        self.issue(labels=("enhancement",))
        self.issue(state="closed")
        self.issue(user="mallory")
        self.issue(pr=True)
        self.assertEqual(sorted(self.ids()), [a, b, own])
        self.assertEqual(self.github.labels(gap), {"judge-bug", "test-gap"})

    def test_an_issue_becomes_a_bug_with_its_place_and_text(self):
        n = self.issue(text="Wrong result: 3, not 4")
        (b,) = self.load()["bugs"]
        self.assertEqual((b["id"], b["key"], b["file"], b["line"], b["wrong_result"], b["own"]),
                         (f"#{n}", f"issue-{n}", "a/b.py", 3, True, False))
        self.assertEqual(b["desc"], "Export drops a row\n\nWrong result: 3, not 4")

    def test_the_weekly_judges_issue_keeps_its_key_and_gives_verify_the_finding_only(self):
        body = ("**Judge bug** `fanout-1a2b3c4d` · verdict **fix** · first seen 2026-12-01\n\n"
                "**Where:** [`a/b.jl:7`](https://github.com/o/r/blob/x/a/b.jl#L7) at `b99a89a2`\n\n**Effect:** it breaks\n\n"
                "**Finding** (reviewer output, quoted):\n\n> the first line\n> the second\n\n---\nfiled")
        self.github.add("[fanout-1a2b3c4d] fix: a/b.jl:7", body, labels=("judge-bug", "fix"))
        (b,) = self.load()["bugs"]
        self.assertEqual((b["key"], b["file"], b["line"], b["desc"]),
                         ("fanout-1a2b3c4d", "a/b.jl", 7, "the first line\nthe second"))

    def test_a_judge_issue_given_a_plain_title_keeps_its_key(self):
        n = self.github.add("Export drops a row", "**Where:** `a/b.jl:7`\n\nWrong result: 3, not 4\n\n---\nfiled\n"
                            "Judge key: `fanout-1a2b3c4d`\nShortened.\n", labels=("judge-bug", "fix"))
        self.tried("fanout-1a2b3c4d", "left")
        got = self.load()
        self.assertEqual([(b["number"], b["key"], b["desc"]) for b in got["bugs"]],
                         [(n, "fanout-1a2b3c4d", "Export drops a row\n\nWrong result: 3, not 4")])
        self.assertIn("fanout-1a2b3c4d", got["tried"])

    def test_wrong_results_come_first_then_by_impact_then_the_oldest(self):
        old = self.issue(labels=("agent-found", "hit"), created="2026-12-01T00:00:00Z")
        new = self.issue(labels=("agent-found", "hit"), created="2026-12-02T00:00:00Z")
        costly = self.issue(labels=("agent-found", "hit"), created="2026-12-03T00:00:00Z")
        wrong = self.issue(created="2026-12-04T00:00:00Z")
        bl.remember(costly, verify=verdict(impact="user"))
        self.assertEqual(self.ids(), [wrong, costly, old, new])

    def test_the_owners_question_waits_until_the_label_goes_or_the_answer_is_given(self):
        n = self.issue(labels=("agent-found", "wrong-result", "decide"))
        bl.remember(n, verify=verdict("decide", question="which?"), labelled=True)
        self.assertEqual((self.load()["bugs"][0]["asked"], self.load()["bugs"][0]["answered"]), (True, False))
        self.github.rows[n]["labels"] = [{"name": "agent-found"}]   # answered on GitHub: go with the recommendation
        self.assertEqual((self.load()["bugs"][0]["asked"], self.load()["bugs"][0]["answered"]), (False, True))

    def test_a_reproduced_findings_issue_is_the_owners_to_dismiss(self):
        n = self.issue()
        rows = [{"event": e, "ts": "2026-12-27T00:00:00Z", "branch": "b", "payload": p} for e, p in (
            ("result_review_finding", {"slug": "result-00000001", "marker": "reproduced", "file": "a.jl", "line": 1, "desc": "w"}),
            ("result_review_finding_resolved", {"slug": "result-00000001", "outcome": "filed", "reason": f"#{n}"}))]
        self.assertTrue(self.load(rows)["bugs"][0]["owner_only"])
        self.assertNotIn("owner_only", self.load()["bugs"][0])


class FixPrTest(_Backlog):
    def test_an_open_pr_that_closes_it_keeps_it_out_of_hand(self):
        n = self.issue()
        for body in (f"Fixes #{n}", f"- Fixes #{n}: **fixed**", f"closes: #{n}"):
            self.github.rows = {n: self.github.rows[n]}
            pr = self.github.add("fix", body, pr=True)
            b = self.load()["bugs"][0]
            self.assertEqual((b["pr"], b["in_hand"]), (pr, True), body)
        # a pasted review names numbers and keys: neither closes an issue nor says someone fixes it
        for quoted in (f"See #{n}", f"- [plan-0aecb0df] #{n} (`issue-{n}`) is open", f"It says `fixes #{n}`", f"> Fixes #{n}"):
            self.github.rows[pr]["body"] = f"_Plan review (evidence):_\n\n{quoted}"
            self.assertFalse(self.load()["bugs"][0]["in_hand"], quoted)
        self.assertEqual(self.state(n)[0], "open")

    def test_a_pr_from_the_unattended_run_is_known_from_its_own_log(self):
        n = self.issue()
        pr = self.github.add("fix", "no keyword", pr=True)
        self.tried(f"issue-{n}", "fixed", pr_url=f"https://github.com/o/r/pull/{pr}")
        self.assertEqual(self.load()["bugs"][0]["pr"], pr)

    def test_a_pr_the_unattended_run_stopped_at_waits_for_the_owner(self):
        n = self.issue()
        self.github.add("fix", f"Fixes #{n}", pr=True)
        self.tried(f"issue-{n}", "left")
        self.assertFalse(self.load()["bugs"][0]["in_hand"])

    def test_a_session_started_by_hand_keeps_it_out_for_a_week(self):
        n = self.issue()
        for started, held in (("2026-12-26T00:00:00Z", True), ("2026-12-20T00:00:00Z", False)):
            bl.remember(n, fix_session=started)
            self.assertEqual(self.load()["bugs"][0]["in_hand"], held, started)

    def test_a_bug_open_again_after_its_fix_merged_starts_afresh(self):   # D7
        n = self.issue()
        bl.remember(n, verify=verdict(date="2026-12-20"))
        self.tried(f"issue-{n}", "fixed", pr_url="https://github.com/owner/repo/pull/77")
        self.github.merged[77] = "2026-12-27T00:00:00Z"
        got = self.load()
        self.assertEqual((got["tried"], "verify" in got["bugs"][0]), ({}, False))
        bl.remember(n, verify=verdict(date="2026-12-28"))   # verified since: that answer stands
        self.assertIn("verify", self.load()["bugs"][0])

    def test_a_bug_reopened_after_it_was_off_the_list_starts_afresh_whoever_fixed_it(self):   # D7
        n = self.issue()
        bl.remember(n, verify=verdict(), owner_answer="do A")
        self.tried(f"issue-{n}", "left")
        bl.forget_closed(self.load()["bugs"], now=NOW)   # open: nothing is forgotten
        self.assertIn("verify", self.load()["bugs"][0])
        self.github.rows[n]["state"] = "closed"
        bl.forget_closed(self.load()["bugs"], now=NOW)
        self.github.rows[n]["state"] = "open"
        got = self.load()
        self.assertEqual((got["tried"], {"verify", "owner_answer"} & set(got["bugs"][0])), ({}, set()))
        self.tried(f"issue-{n}", "failed", ts="2026-12-29T00:00:00Z")   # an attempt since counts
        self.assertIn(f"issue-{n}", self.load()["tried"])

    def test_a_fix_pr_closed_unmerged_leaves_the_attempt_counted(self):
        n = self.issue()
        self.tried(f"issue-{n}", "fixed", pr_url="https://github.com/owner/repo/pull/77")
        self.assertEqual(self.load()["tried"][f"issue-{n}"]["outcome"], "fixed")


class VerdictTest(_Backlog):
    def test_what_is_not_worth_a_fix_closes_with_the_reason(self):   # D4
        for v, labels, reason, label in (
                (verdict("dismiss"), ("wrong-result",), "not_planned", None),
                (verdict("fixed"), ("wrong-result",), "completed", None),
                (verdict("guard", trigger="a caller passes None"), ("wrong-result",), "not_planned", "guard"),
                (verdict("fix"), ("wrong-result",), "not_planned", "declined")):   # real, but no wrong result and never hit
            n = self.issue(labels=("agent-found", *labels))
            self.assertEqual(self.settle(n, v), "closed", v["verdict"])
            self.assertEqual(self.state(n), ("closed", reason))
            self.assertIn(SHA[:8], self.github.comments[n][-1])
            self.assertEqual({"guard", "declined"} & self.github.labels(n), {label} - {None})
        self.assertIn("a caller passes None", self.github.comments[3][-1])

    def test_a_real_one_nobody_would_hit_closes_unless_a_run_hit_it(self):   # ISSUE_FILING_PLAN D7
        rare = verdict(wrong_result=True, ordinary=False, who_hits="undo twice, then redo twice")
        n, met, mine = self.issue(), self.issue(labels=("agent-found", "hit")), self.issue(labels=("bug",))
        self.assertEqual([self.settle(i, rare) for i in (n, met, mine)], ["closed", "kept", "asked"])
        self.assertEqual((self.state(n), "declined" in self.github.labels(n)), (("closed", "not_planned"), True))
        self.assertIn("undo twice, then redo twice", self.github.comments[n][-1])
        last = self.issue()
        reproduced = {**next(b for b in self.load()["bugs"] if b["number"] == last), "owner_only": True}
        self.assertEqual(bl.settle_verdict(self.gh, {**reproduced, "verify": rare}), "asked")

    def test_verifys_comment_is_short_and_leaves_the_evidence_in_the_state(self):
        n = self.issue()
        self.settle(n, verdict(wrong_result=True, effect="word " * 50, who_hits="step " * 50, evidence="a.py:1 the slice"))
        said = self.github.comments[n][-1]
        self.assertLessEqual(len(said.split()), 75)   # 60, the first line, the labels
        self.assertNotIn("the slice", said)
        self.assertIn("the slice", bl.read_state()["issues"][str(n)]["verify"]["evidence"])

    def test_a_repeat_joins_the_older_issue_with_its_places(self):   # ISSUE_FILING_PLAN D3
        older, n = self.issue("Older"), self.issue("Newer")
        self.github.rows[n]["body"] = "**Where:** `a/b.py:9`\n\nWrong result: y\n\n- Also: `c.py:1`: too\n\n---\nfooter"
        self.settle(older, verdict(wrong_result=True))
        self.assertEqual(self.settle(n, verdict(wrong_result=True, same_as=older)), "merged")
        self.assertEqual(self.state(n), ("closed", "not_planned"))
        self.assertIn(f"issue {older}", self.github.comments[n][-1])
        for line in ("- Also: `a/b.py:9` (line may differ on main): Newer", "- Also: `c.py:1` (line may differ on main): too"):
            self.assertIn(line, self.github.rows[older]["body"])
        self.assertNotIn("verify", next(b for b in self.load()["bugs"] if b["number"] == older))   # verified again

    def test_a_merged_repeat_keeps_the_commit_each_place_links_to(self):
        older, n = self.issue("Older"), self.issue("Newer")
        where, also = (bl._agent_found.place(w, "o/r", sha * 40) for w, sha in (("a/b.py:9", "a"), ("c.py:1", "b")))
        self.github.rows[n]["body"] = f"**Where:** {where}\n\nWrong result: y\n\n- Also: {also}: too\n\n---\nfooter"
        self.settle(older, verdict(wrong_result=True))
        self.assertEqual(self.settle(n, verdict(wrong_result=True, same_as=older)), "merged")
        for w, sha in (("a/b.py", "a"), ("c.py", "b")):
            self.assertIn(f"/blob/{sha * 40}/{w}#L", self.github.rows[older]["body"])

    def test_a_merged_repeat_links_an_unlinked_place_verify_names(self):
        older, n = self.issue("Older"), self.issue("Newer")
        self.github.rows[n]["body"] = "**Where:** `a/b.py:9`\n\nWrong result: y\n\n- Also: `c.py:1`: too\n\n---\nfooter"
        b = next(b for b in self.load()["bugs"] if b["number"] == n)
        v = {**verdict(wrong_result=True, same_as=older, evidence="a/b.py:9 the mean"), "sha": "a" * 40}
        self.assertEqual(bl.settle_verdict(self.gh, {**b, "verify": v}), "merged")
        self.assertIn("/blob/" + "a" * 40 + "/a/b.py#L9", self.github.rows[older]["body"])
        self.assertIn("- Also: `c.py:1` (line may differ on main): too", self.github.rows[older]["body"])

    def test_a_filed_finding_links_to_verifys_commit_only_when_its_evidence_names_the_line(self):
        for evidence, linked in (("a/b.py:3 the mean", True), ("b.py:3", True), ("a/b.py:1,3 x", True), ("a/b.py:1-4", False), ("a/b.py:30", False),
                                 ("c/b.py:3", False), ("a/b.py:1,30-40", False), ("", False)):
            with self.subTest(evidence):
                v = {**verdict(wrong_result=True, evidence=evidence), "sha": "a" * 40}
                n = bl.file_finding(self.gh, {"file": "a/b.py", "line": 3, "desc": f"Off by one {evidence}", "verify": v}, (), why="w")
                self.assertEqual("/blob/" + "a" * 40 + "/a/b.py#L3" in self.github.rows[n]["body"], linked)

    def test_a_merged_repeat_leaves_its_evidence_label_and_its_log_key_with_the_older_issue(self):
        older, n = self.issue("Older"), self.issue("Newer", labels=("agent-found", "hit"))
        b = next(b for b in self.load()["bugs"] if b["number"] == n)
        v = {**verdict(same_as=older), "date": "2026-12-28"}
        self.assertEqual(bl.settle_verdict(self.gh, {**b, "verify": v, "log_key": "rep-1", "runs": 3}), "merged")
        self.assertEqual(self.github.labels(older), {"agent-found", "wrong-result", "hit"})
        self.assertIn("duplicate", self.github.labels(n))
        filed = [r["payload"] for r in bl.read_events() if r["event"] == bl._agent_found.FILED_EVENT]
        self.assertEqual([(p["key"], p["number"], p["runs"]) for p in filed], [("rep-1", older, 3)])

    def test_evidence_of_a_place_added_later_is_not_cut_off_by_a_long_first_one(self):
        n = self.issue()
        rows = [{"event": "issue_evidence", "payload": {"number": n, "text": t}} for t in ("x" * 8000, "second place")]
        self.assertIn("second place", self.load(rows)["bugs"][0]["desc"])

    def test_one_declined_as_not_ordinary_comes_back_only_when_a_run_hits_it(self):
        for wrong in (True, False):
            with self.subTest(wrong_result=wrong):
                self.setUp()
                n = self.issue()
                self.settle(n, verdict(wrong_result=wrong, ordinary=False))
                for text, done in (("Wrong result: x\nWho hits it: every 2D export", "noted"), ("Hit: run 4", "reopened")):
                    self.assertEqual(bl._agent_found.file_issue(self.gh, title=self.github.rows[n]["title"], text=text,
                                                                where="a/b.py:3"), (n, done))

    def test_a_repeat_stays_when_the_older_issue_cannot_take_it(self):
        for why in ("closed", "being fixed"):
            with self.subTest(why), contextlib.redirect_stderr(io.StringIO()):
                self.setUp()
                older = self.issue("Older", created="2026-12-20T00:00:00Z")
                n = self.issue("Newer")
                if why == "closed":
                    self.github.rows[older]["state"] = "closed"
                else:
                    self.github.add("Fix", f"Fixes #{older}", labels=(), pr=True)
                before = self.github.rows[older]["body"]
                self.assertEqual(self.settle(n, verdict(wrong_result=True, same_as=older)), "kept")
                self.assertEqual((self.state(n)[0], self.github.rows[older]["body"]), ("open", before))
                self.assertIn(f"Same cause as issue {older}.", self.github.comments[n][-1])

    def test_a_real_wrong_result_or_a_hit_stays_open_and_is_not_verified_again(self):
        for labels, v in ((("wrong-result",), verdict(wrong_result=True)), (("hit",), verdict())):
            n = self.issue(labels=("agent-found", *labels))
            self.assertEqual(self.settle(n, v), "kept")
            self.assertEqual(self.state(n)[0], "open")
            self.assertIn("real", self.github.comments[n][-1])
            self.assertIn("verify", next(b for b in self.load()["bugs"] if b["number"] == n))

    def test_the_wrong_result_label_follows_what_verify_found(self):
        n = self.issue(labels=("agent-found", "hit"))
        self.settle(n, verdict(wrong_result=True))
        self.assertEqual(self.github.labels(n), {"agent-found", "hit", "wrong-result"})
        self.settle(n, verdict(wrong_result=False))
        self.assertEqual(self.github.labels(n), {"agent-found", "hit"})

    def test_a_question_is_labelled_for_the_owner(self):
        n = self.issue()
        self.assertEqual(self.settle(n, verdict("decide", wrong_result=True, question="Which one?", recommendation="The first")), "asked")
        self.assertIn("decide", self.github.labels(n))
        self.assertIn("Which one?", self.github.comments[n][-1])
        self.assertTrue(self.load()["bugs"][0]["asked"])

    def test_the_owners_own_issue_is_never_closed_but_asked_about(self):
        n = self.issue(labels=("bug",))
        self.assertEqual(self.settle(n, verdict("dismiss")), "asked")
        self.assertEqual(self.state(n)[0], "open")
        self.assertIn("Close it?", self.github.comments[n][-1])

    def test_one_from_before_the_evidence_labels_is_not_declined_for_lacking_them(self):
        n = self.issue(labels=("judge-bug", "fix"))
        self.assertEqual(self.settle(n, verdict()), "kept")

    def test_an_answer_that_leaks_says_only_the_lead(self):
        n = self.issue()
        self.settle(n, verdict("dismiss", effect="see /home/someone/project/x"))
        self.assertNotIn("/home/someone", self.github.comments[n][-1])
        self.assertIn("not a defect", self.github.comments[n][-1])

    def test_a_failed_attempt_is_said_on_the_issue_and_who_has_it_next(self):   # D7
        n = self.issue()
        b = self.load()["bugs"][0]
        bl.note_attempt(self.gh, b, outcome="failed", reason="timed out", theirs=False)
        self.assertNotIn("maintainer", self.github.comments[n][-1])
        bl.note_attempt(self.gh, b, outcome="not_real", reason="x", theirs=True)
        self.assertIn("not real", self.github.comments[n][-1])
        self.assertIn("the maintainer's now", self.github.comments[n][-1])


class CapTest(_Backlog):
    def test_the_least_important_over_the_cap_close_and_never_a_protected_one(self):   # D5
        wrong = [self.issue(created="2026-12-09T00:00:00Z") for _ in range(4)]
        own = self.issue(labels=("bug",), created="2026-12-09T00:00:00Z")
        user = self.issue(labels=("agent-found", "hit", "user-report"), created="2026-12-09T00:00:00Z")
        worked = self.issue(labels=("agent-found", "hit"), created="2026-12-09T00:00:00Z")
        self.github.add("fix", f"Fixes #{worked}", pr=True)
        others = [self.issue(labels=("agent-found", "hit"), created=f"2026-12-0{d}T00:00:00Z") for d in range(1, 6)]
        # 6 count (the one being worked too); two go, the newest first
        closed = bl.enforce_cap(self.gh, self.load()["bugs"], cap=4)
        self.assertEqual(closed, [others[4], others[3]])
        self.assertEqual(self.state(others[4]), ("closed", "not_planned"))
        self.assertIn("declined", self.github.labels(others[4]))
        for n in (*wrong, own, user, worked, *others[:3]):
            self.assertEqual(self.state(n)[0], "open")

    def test_at_or_under_the_cap_or_with_none_nothing_closes(self):
        self.issue(labels=("agent-found", "hit"))
        bugs = self.load()["bugs"]
        self.assertEqual((bl.enforce_cap(self.gh, bugs, cap=1), bl.enforce_cap(self.gh, bugs * 40)), ([], []))


class FirstStateTest(_Backlog):
    """The weekly judge's last record: its answers are kept, so nothing is verified twice."""

    def record(self, *bugs):
        self.store("2026-12-23", bugs)
        self.store("2026-12-30")   # a pass since, with no bugs in it

    def test_verifys_and_the_owners_answers_come_over(self):
        n = [self.issue(labels=("judge-bug",)) for _ in range(5)]
        self.record(_bug("B1", issue={"number": n[0]}, verify=verdict(impact="user")),
                    _bug("B2", issue={"number": n[1]}, verify=verdict(), reverify=True),
                    _bug("B3", issue={"number": n[2]}, verify=verdict("decide")),
                    _bug("B4", issue={"number": n[3]}, verify=verdict("decide")),
                    _bug("B5", issue={"number": n[4]}, status="dismissed", verify=verdict("dismiss")))
        rows = [{"ts": "2026-12-23T12:00:00Z", "event": "bug_status", "record": "2026-12-23", "ref": "B3", "value": "open", "note": "do A"},
                {"ts": "2026-12-23T12:00:00Z", "event": "bug_status", "record": "2026-12-16", "ref": "B4", "value": "open", "note": "an older B4"}]
        (self.tmp / "review.jsonl").write_text("".join(json.dumps(r) + "\n" for r in rows), encoding="utf-8")
        got = {b["number"]: b for b in self.load()["bugs"]}
        self.assertEqual([("verify" in got[i]) for i in n], [True, False, True, True, False])
        self.assertEqual((got[n[2]]["asked"], got[n[2]]["owner_answer"]), (False, "do A"))
        self.assertEqual((got[n[3]]["asked"], got[n[3]].get("owner_answer")), (True, None))
        self.assertFalse(self.path.exists())   # reading writes nothing

    def test_a_state_file_wins_over_the_record_and_a_broken_one_does_not(self):
        n = self.issue(labels=("judge-bug",))
        self.record(_bug("B1", issue={"number": n}, verify=verdict()))
        self.path.write_text('{"schema": 1, "issues": {}, "stranded": {}}', encoding="utf-8")
        self.assertNotIn("verify", self.load()["bugs"][0])
        self.path.write_text('{"sch', encoding="utf-8")
        self.assertIn("verify", self.load()["bugs"][0])


class IntakeTest(_Backlog):
    def intake(self, **kw):
        kw = {"events": [], "merged_prs": lambda since: [], "projects": self.tmp / "none", **kw}
        return bl.intake(self.gh, sha=SHA, **kw)

    def test_the_weekly_judges_unapplied_wont_fix_closes_its_issue_once(self):
        n = self.issue(labels=("judge-bug",))
        self.store("2026-12-23", [_bug("B1", issue={"number": n}, verify=verdict("decide"))])
        (self.tmp / "review.jsonl").write_text(json.dumps(
            {"ts": "2026-12-23T12:00:00Z", "event": "bug_status", "record": "2026-12-23", "ref": "B1", "value": "wont_fix"}) + "\n",
            encoding="utf-8")
        self.intake()
        self.assertEqual(self.state(n), ("closed", "not_planned"))
        self.github.rows[n].update(state="open", state_reason="reopened")   # by the maintainer: it stays open
        self.intake()
        self.assertEqual(self.state(n)[0], "open")
        self.path.unlink()   # the state lost, so the old answer comes back from the record
        self.intake()
        self.assertEqual(self.state(n)[0], "open")

    def test_commits_made_after_a_merge_are_filed_once_for_the_owner_and_closed_when_landed(self):
        pr = {"number": 7, "headRefName": "feat/x", "headRefOid": "d" * 40, "mergeCommit": {"oid": "e" * 40}}
        left = ["f" * 40]
        with mock.patch.object(bl._bugs, "stranded_commits", lambda head, oid, sha, repo, local=False: [] if local else list(left)), \
                mock.patch.object(bl._bugs, "_is_ancestor", return_value=True):
            for _ in range(2):
                self.intake(merged_prs=lambda since: [pr])
            self.assertEqual(len(self.github.rows), 1)
            self.assertEqual(self.github.labels(1), {"agent-found", "hit", "decide"})
            self.assertIn("feat/x", self.github.rows[1]["title"])
            self.assertTrue(self.load()["bugs"][0]["asked"])
            bl.remember(1, answered=True)   # the maintainer will land them: no agent verifies that
            rec = bl.load(self.gh, events=[], now=NOW)
            rec["bugs"][0]["asked"] = False
            self.assertEqual(load_judge("verify").eligible(rec["bugs"]), [])
            self.assertEqual(load_judge("review").queued_for_auto(rec), set())
            left.clear()
            self.intake(merged_prs=lambda since: [pr])
        self.assertEqual(self.state(1), ("closed", "completed"))


if __name__ == "__main__":
    unittest.main()
