"""Tests for agent-found issues: `scripts/judge/agent_found.py`, its intake into the sweep, the
mirror following them (`issues.py`), the fix run filing its own (`auto_fix.py`) and the PR-description
guard (`.claude/hooks/pr_leftovers.py`).

Design: docs/todo/JUDGE_WORKFLOW_PLAN.md → D7 *Agent-found issues*. No test runs `gh`: every `Gh`
gets the in-memory `FakeGitHub`.

Run with `pixi run test-py`.
"""
from __future__ import annotations

import importlib.util
import json
import pathlib
import tempfile
import unittest

from cecelia.tests.test_judge_bugs import _Repo
from cecelia.tests.test_judge_issues import REPO, FakeGitHub, _IssuesFixture, _fix

_ROOT = pathlib.Path(__file__).resolve().parents[3]


def _load(path: pathlib.Path, name: str):
    spec = importlib.util.spec_from_file_location(name, path)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


from cecelia.effectiveness import append_event  # noqa: E402

af = _load(_ROOT / "scripts" / "judge" / "agent_found.py", "agent_found_t")
leftovers = _load(_ROOT / ".claude" / "hooks" / "pr_leftovers.py", "pr_leftovers_t")


class BodyGitHub(FakeGitHub):
    """`FakeGitHub` whose issue list also returns each issue's body and close reason, as REST does."""

    def __call__(self, args, input):
        out = super().__call__(args, input)
        if args[0] == "api" and args[1] != "user":
            rows = json.loads(out)
            for r in rows:
                i = self.issues[r["number"]]
                r["body"] = i["body"]
                r["state_reason"] = {"completed": "completed", "not planned": "not_planned"}.get(i["reason"])
            return json.dumps(rows)
        return out


def _gh(github, dry=False):
    return af._issues.Gh(REPO, github, dry=dry, sleep=lambda s: None)


class FileIssueTest(unittest.TestCase):
    def test_files_a_locked_labelled_signed_issue_with_its_place(self):
        github = BodyGitHub()
        n, new = af.file_issue(_gh(github), title="Box plot  ignores Y max", text="Wrong result: bars run past the frame.",
                               where="frontend/src/plots/box.ts:42")
        i = github.issues[n]
        self.assertTrue(new)
        self.assertEqual(i["title"], "Box plot ignores Y max")
        self.assertEqual(i["labels"], {"agent-found", "wrong-result"})
        self.assertTrue(i["locked"])
        self.assertTrue(i["body"].startswith("**Where:** `frontend/src/plots/box.ts:42`"))
        self.assertIn(af.FOOTER, i["body"])

    def test_the_same_open_title_is_not_filed_twice(self):
        github = BodyGitHub()
        n, _ = af.file_issue(_gh(github), title="Same bug", text="Hit: x")
        again, new = af.file_issue(_gh(github), title="Same bug", text="Hit: y")
        self.assertEqual((again, new), (n, False))
        self.assertEqual(len(github.issues), 1)

    def test_refuses_a_bad_place_or_a_body_the_backstop_flags(self):
        with self.assertRaises(af.AgentFoundError):
            af.file_issue(_gh(BodyGitHub()), title="t", text="Hit: x", where="no line here")
        with self.assertRaises(af.AgentFoundError):   # a uid survives `defuse` only when it isn't known; here it is
            af.file_issue(_gh(BodyGitHub()), title="t @someone", text="Hit: x")
        self.assertEqual(BodyGitHub().issues, {})


    def test_a_text_that_is_neither_a_wrong_result_nor_hit_is_refused(self):
        github = BodyGitHub()
        for text in ("The helper is duplicated.", "This is a wrong result: no line says so.", "Hit:", "Hit:\n\nnothing after it"):
            with self.assertRaisesRegex(af.AgentFoundError, "Wrong result"):
                af.file_issue(_gh(github), title="t", text=text)
        self.assertEqual(github.issues, {})

    def test_each_evidence_line_gives_its_label(self):
        for text, labels in (("x\n\n**Hit:** run 3 stopped", {"hit"}), ("- wrong result: 3, not 4", {"wrong-result"}),
                             ("Hit: the export\nWrong result: 3, not 4", {"hit", "wrong-result"})):
            github = BodyGitHub()
            n, _ = af.file_issue(_gh(github), title="t", text=text)
            self.assertEqual(github.issues[n]["labels"], {"agent-found", *labels})


class TitleTest(unittest.TestCase):
    def test_the_body_files_first_line_is_the_title(self):
        self.assertEqual(af.split_title("\n# Box plot's Y max is ignored, a.ts:3\n\nBars run past.\n"),
                         ("Box plot's Y max is ignored, a.ts:3", "Bars run past."))
        self.assertEqual(af.split_title(""), ("", ""))


class IntakeTest(unittest.TestCase):
    def setUp(self):
        self.github = BodyGitHub()
        self.n, _ = af.file_issue(_gh(self.github), title="Gate drop loses pop", text="Hit: It drops.",
                                  where="app/src/gating/gates.jl:10")

    def test_an_open_issue_is_logged_once_with_its_place_and_text(self):
        rows, closed = af.intake(_gh(self.github), [], pass_ts="2026-12-15T13:45:00Z", write=False)
        self.assertEqual(closed, {})
        (row,) = rows
        p = row["payload"]
        self.assertEqual(row["event"], af.EVENT)
        self.assertEqual(row["ts"], "2026-12-15T13:44:59Z")   # before the pass: the next pass won't re-read it
        self.assertEqual((p["key"], p["file"], p["line"]), (f"issue-{self.n}", "app/src/gating/gates.jl", 10))
        self.assertIn("Gate drop loses pop", p["desc"])
        self.assertIn("It drops.", p["desc"])
        self.assertNotIn(af.FOOTER, p["desc"])
        again, _ = af.intake(_gh(self.github), rows, pass_ts="2026-12-22T13:45:00Z", write=False)
        self.assertEqual(again, [])

    def test_closed_issues_report_how_they_closed(self):
        self.github.issues[self.n].update(state="closed", reason="not planned")
        rows, closed = af.intake(_gh(self.github), [], pass_ts="2026-12-15T13:45:00Z", write=False)
        self.assertEqual((rows, closed), ([], {self.n: "not_planned"}))

    def test_an_issue_someone_else_opened_is_never_read(self):
        other = self.github.add("Forged", user="mallory", labels=("agent-found",))
        rows, _ = af.intake(_gh(self.github), [], pass_ts="2026-12-15T13:45:00Z", write=False)
        self.assertNotIn(other, [r["payload"]["number"] for r in rows])

    def test_settle_ends_a_live_bug_whose_issue_someone_else_closed(self):
        bugs = [{"key": "issue-1", "kind": "agent_found", "status": "open", "issue": {"number": 1, "state": "open"}},
                {"key": "issue-2", "kind": "agent_found", "status": "open", "issue": {"number": 2, "state": "open"}},
                {"key": "issue-3", "kind": "agent_found", "status": "open", "issue": {"number": 3, "state": "open"}},
                # the judge closed it (parked): it stays, so a later verify can reopen it
                {"key": "issue-4", "kind": "agent_found", "status": "parked", "issue": {"number": 4, "state": "closed"}}]
        out = af.settle(bugs, {1: "completed", 2: "not_planned", 4: "not_planned"})
        self.assertEqual([b["status"] for b in out], ["open", "wont_fix", "open", "parked"])
        self.assertEqual([bool(b.get("reverify")) for b in out], [True, False, False, False])
        self.assertEqual(out[0]["issue"]["state"], "closed")   # so the mirror reopens it if verify finds it live


    def test_the_nightly_take_in_adds_new_bugs_after_the_last_id_and_settles_closed_ones(self):
        rows, _ = af.intake(_gh(self.github), [], pass_ts="2026-12-17T13:45:00Z", write=False)
        record = {"date": "2026-12-15", "bugs": [
            {"id": "B7", "key": "issue-99", "kind": "agent_found", "status": "open", "issue": {"number": 99, "state": "open"}},
            {"id": "B3", "key": "fanout-x", "status": "open"}]}
        out, ids = af.take_in(record, rows, {99: "not_planned"}, "2026-12-18")
        self.assertEqual(ids, ["B8"])
        new = out["bugs"][-1]
        self.assertEqual((new["key"], new["status"], new["opened"], new["first_seen"]),
                         (f"issue-{self.n}", "open", "2026-12-18", "2026-12-18"))
        self.assertNotIn("verify", new)   # unverified: the top-up that follows verifies it
        self.assertEqual(out["bugs"][0]["status"], "wont_fix")
        again, more = af.take_in(out, rows, {}, "2026-12-19")   # a key the record has is never added twice
        self.assertEqual((more, len(again["bugs"])), ([], 3))

    def test_the_nightly_intake_marks_a_reproduced_findings_issue_even_one_taken_in_earlier(self):
        with tempfile.TemporaryDirectory() as tmp:
            log = pathlib.Path(tmp) / "events.jsonl"
            log.write_text("", encoding="utf-8")
            record, _ = af.nightly_intake({"bugs": []}, "2026-12-18", gh=_gh(self.github), log_path=log)
            self.assertNotIn("owner_only", record["bugs"][0])
            for event, p in (("result_review_finding", {"slug": "result-00000001", "marker": "reproduced", "file": "a.jl",
                                                        "line": 1, "desc": "wrong"}),
                             ("result_review_finding_resolved", {"slug": "result-00000001", "outcome": "filed",
                                                                 "reason": f"#{self.n}"})):
                append_event(event, p, session="s", branch="b", commit="c", log_path=log)
            record, _ = af.nightly_intake(record, "2026-12-19", gh=_gh(self.github), log_path=log)
            self.assertTrue(record["bugs"][0]["owner_only"])

class SweepTest(_Repo):
    def test_an_agent_found_issue_goes_straight_to_verify_with_its_issue_mapped(self):
        row = {"event": "agent_found_issue", "ts": "2026-10-05T00:00:00Z", "branch": None, "commit": None,
               "payload": {"key": "issue-7", "number": 7, "file": "a.py", "line": 3, "desc": "t\n\nwhat"}}

        def no_judge(prompt):
            raise AssertionError("an agent-found issue never goes to the excerpt judge")
        bugs, _ = self.sweep([row], judge=no_judge)
        (b,) = bugs
        self.assertEqual((b["key"], b["kind"], b["status"]), ("issue-7", "agent_found", "open"))
        self.assertEqual(b["issue"]["number"], 7)
        self.assertEqual(self.b.AGENT_FOUND_EVENT, af.EVENT)


class MirrorTest(_IssuesFixture):
    def setUp(self):
        super().setUp()
        self.github = BodyGitHub()
        self.n, _ = af.file_issue(self.gh(), title="Found it", text="Hit: the text")
        self.body = self.github.issues[self.n]["body"]

    def _bug(self, **over):
        return _fix("B1", key=f"issue-{self.n}", kind="agent_found", branch=None,
                    issue={"number": self.n, "state": "open", "labels": ["agent-found"]}, **over)

    def test_a_fix_verdict_adds_labels_and_keeps_the_agents_text(self):
        report = self.mirror(self.build(bugs=[self._bug()]))
        i = self.github.issues[self.n]
        self.assertEqual(report["filed"], [])
        self.assertEqual(report["missing"], [])
        self.assertEqual(i["labels"], {"agent-found", "hit", "judge-bug", "fix"})
        self.assertEqual((i["title"], i["body"]), ("Found it", self.body))

    def test_a_dismissed_bug_closes_its_issue(self):
        self.mirror(self.build(bugs=[self._bug(status="dismissed")]))
        self.assertEqual(self.github.issues[self.n]["state"], "closed")

    def test_an_issue_closed_by_hand_is_not_reopened(self):
        self.github.issues[self.n]["state"] = "closed"
        self.mirror(self.build(bugs=[self._bug()]))
        self.assertEqual(self.github.issues[self.n]["state"], "closed")

    def test_one_the_judge_closed_is_reopened_when_verify_finds_it_live(self):
        self.github.issues[self.n]["state"] = "closed"
        bug = self._bug()
        bug["issue"]["state"] = "closed"
        self.mirror(self.build(bugs=[bug]))
        self.assertEqual(self.github.issues[self.n]["state"], "open")

    def test_a_hand_close_waits_for_verify_before_any_reopen(self):
        self.github.issues[self.n].update(state="closed", reason="completed")
        (bug,) = af.settle([self._bug()], {self.n: "completed"})
        self.mirror(self.build(bugs=[bug]))   # verify didn't reach it: still `reverify`
        self.assertEqual(self.github.issues[self.n]["state"], "closed")
        (again,) = af.settle([{**bug, "reverify": False}], {self.n: "completed"})   # next pass
        self.assertTrue(again["reverify"])   # verify hasn't answered since the close
        self.assertEqual(again["issue"]["before"], bug["issue"]["before"])
        tagged = {**bug, "reverify": False, "verify": {**bug["verify"], "impact": "result"}}   # tag_impacts, not an answer
        self.assertTrue(af.settle([tagged], {self.n: "completed"})[0]["reverify"])
        parked = {**again, "reverify": False, "status": "parked", "verify": {"verdict": "guard", "date": "2026-10-05"}}   # same day: still a new answer
        (stays,) = af.settle([parked], {self.n: "completed"})   # verify answered: no loop
        self.assertEqual((stays["status"], stays.get("reverify")), ("parked", False))
        self.mirror(self.build(bugs=[{k: v for k, v in again.items() if k != "reverify"}]))   # verify: still live
        self.assertEqual(self.github.issues[self.n]["state"], "open")

    def test_an_open_issue_whose_bug_a_pass_dropped_is_closed(self):
        previous = self.build(bugs=[self._bug(status="gone", why="fixed")])
        self.mirror(self.build(bugs=[]), previous=previous)
        self.assertEqual(self.github.issues[self.n]["state"], "closed")

    def test_an_issue_not_taken_in_yet_is_left_alone(self):
        self.mirror(self.build(bugs=[]))
        self.assertEqual(self.github.issues[self.n]["state"], "open")


class FixRunTest(unittest.TestCase):
    def setUp(self):
        self.auto = _load(_ROOT / "scripts" / "judge" / "auto_fix.py", "auto_fix_t")

    def test_found_defects_are_filed_and_listed_and_a_fix_only_refers_to_its_issue(self):
        github = BodyGitHub()
        answer = {"bugs": [{"key": "issue-9", "outcome": "fixed", "reason": "r"}], "title": "t", "summary": "s",
                  "visual": False, "found": [{"title": "Other bug", "where": "a.py:1", "what": "w", "kind": "Wrong result",
                                               "evidence": "the mean skips frame 0"},
                                              {"title": "No evidence", "what": "w"}]}
        filed = self.auto.file_found(answer, gh=_gh(github))
        self.assertEqual(filed, [(1, "Other bug")])
        bugs = [{"id": "B1", "key": "issue-9", "kind": "agent_found", "issue": {"number": 9}}]
        body = self.auto.pr_body({"date": "2026-12-08"}, bugs, {**answer, self.auto.FOUND_KEY: filed})
        self.assertNotIn("Fixes #9", body)   # verify confirms the fix; the mirror closes the issue
        self.assertIn("- Found, not fixed: #1 Other bug", body)

    def test_no_found_list_never_calls_github(self):
        self.assertEqual(self.auto.file_found({"bugs": []}, gh=object()), [])


class PrLeftoversTest(unittest.TestCase):
    def test_an_unpointed_leftover_is_flagged(self):
        body = ("Fixes the clip.\n\n- Figures from a turned view come out straight — left as is.\n"
                "- `noiseProcessing` has never had any effect; out of scope here.\n")
        self.assertEqual(len(leftovers.unpointed(body)), 2)
        self.assertIn("agent-found", leftovers.problem(body))

    def test_an_issue_slug_or_reason_points_it(self):
        body = ("- Left as is: filed as #2990.\n- Out of scope (fanout-1a2b3c4d, the judge sweeps it).\n"
                "- The label is left as is by design.\n- Not in this PR: docs/todo/RULE_GATING_PLAN.md P5.\n")
        self.assertEqual(leftovers.unpointed(body), [])

    def test_a_minor_one_is_answered_by_saying_so(self):   # agent-found refuses it, so there is no number to give
        self.assertEqual(leftovers.unpointed("- The sibling label is left as is: minor, a tooltip only.\n"), [])

    def test_a_not_in_this_pr_heading_covers_its_list_only(self):
        body = "## Not in this PR\n- slice two\n- slice three (#12)\n\nTests pass.\n\n🤖 Generated\n"
        self.assertEqual(leftovers.unpointed(body), ["- slice two"])

    def test_the_bash_guard_blocks_a_pr_create_whose_body_file_leaves_one(self):
        import tempfile
        guard = _load(_ROOT / ".claude" / "hooks" / "check_commit_recital.py", "ccr_t")
        with tempfile.NamedTemporaryFile("w", suffix=".md", delete=False, encoding="utf-8") as fh:
            fh.write("Fix.\n\n- The other panel is left as is.\n")
        self.addCleanup(pathlib.Path(fh.name).unlink)
        path = pathlib.Path(fh.name).as_posix()   # as a bash command carries it; shlex drops `\` on Windows
        reason = guard.leftover_guard(f"gh pr create --title t --body-file {path}", str(_ROOT))
        self.assertIn("left as is", reason)
        pathlib.Path(fh.name).write_text("Fix.\n\n- The other panel is left as is (#3001).\n", encoding="utf-8")
        self.assertIsNone(guard.leftover_guard(f"gh pr create --title t --body-file {path}", str(_ROOT)))

    def test_test_counts_code_and_quotes_are_skipped(self):
        body = ("`pixi run test-pkg`: 29656 pass, 6 broken (pre-existing), 0 fail.\n"
                "```\nleft as is\n```\n> out of scope, quoted\n")
        self.assertEqual(leftovers.unpointed(body), [])


if __name__ == "__main__":
    unittest.main()
