"""Tests for agent-found issues: `scripts/judge/agent_found.py`, what the local log knows filed as one, the fix
run filing its own (`auto_fix.py`) and the PR-description guard (`.claude/hooks/pr_leftovers.py`).

Design: docs/todo/JUDGE_BACKLOG_PLAN.md, D3, D5, D7. No test runs `gh`: every `Gh` gets `FakeGitHub`.

Run with `pixi run test-py`.
"""
from __future__ import annotations

import contextlib
import importlib.util
import io
import os
import pathlib
import re
import subprocess
import unittest
from unittest import mock

from cecelia.effectiveness import append_event, read_events
from cecelia.tests.test_judge_issues import FakeGitHub, fake_gh, load_judge
from cecelia.tests.test_judge_record import _bug, _Fixture

_ROOT = pathlib.Path(__file__).resolve().parents[3]


def _load(path: pathlib.Path, name: str):
    spec = importlib.util.spec_from_file_location(name, path)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


af = load_judge("agent_found")
leftovers = _load(_ROOT / ".claude" / "hooks" / "pr_leftovers.py", "pr_leftovers_t")


class FileIssueTest(_Fixture):
    def setUp(self):
        super().setUp()
        self.github = FakeGitHub()

    def file(self, title="Same bug", text="Hit: x", **kw):
        return af.file_issue(fake_gh(self.github), title=title, text=text, **kw)

    def test_files_a_locked_labelled_signed_issue_with_its_place(self):
        n, done = self.file("Box plot  ignores Y max", "Wrong result: bars run past the frame.", where="frontend/src/plots/box.ts:42")
        r = self.github.rows[n]
        self.assertEqual((done, r["title"], r["locked"]), ("filed", "Box plot ignores Y max", True))
        self.assertEqual(self.github.labels(n), {"agent-found", "wrong-result"})
        self.assertIn({"name": "area: Plots & board"}, r["labels"])
        self.assertTrue(r["body"].startswith("**Where:** `frontend/src/plots/box.ts:42`"))
        self.assertIn(af.FOOTER, r["body"])

    def test_the_same_open_title_is_not_filed_twice(self):
        n, _ = self.file()
        self.assertEqual(self.file(text="Hit: y"), (n, "open"))
        self.assertEqual(len(self.github.rows), 1)

    def test_a_fixed_one_seen_again_reopens_with_the_new_report(self):   # D7
        n, _ = self.file()
        self.github.rows[n].update(state="closed", state_reason="completed")
        self.assertEqual(self.file(text="Hit: run 9 stopped again"), (n, "reopened"))
        self.assertEqual(self.github.rows[n]["state"], "open")
        self.assertIn("run 9 stopped again", self.github.rows[n]["body"])   # the judge reads the body, not comments

    def test_a_declined_one_is_noted_and_stays_closed_unless_it_shows_a_wrong_result(self):   # D5
        n, _ = self.file("Export drops the unit row", where="a/b.py:3")
        self.github.rows[n].update(state="closed", state_reason="not_planned")
        self.github.rows[n]["labels"].append({"name": "declined"})
        # another wording, the same file: the same defect
        self.assertEqual(self.file("The unit row is dropped by export", "Hit: run 4", where="a/b.py:9"), (n, "noted"))
        self.assertEqual(self.github.rows[n]["state"], "closed")
        self.assertIn("run 4", self.github.comments[n][-1])
        self.assertEqual(self.file("Export drops the unit row", "Wrong result: um read as px", where="a/b.py:3"), (n, "reopened"))
        self.assertEqual(self.github.labels(n), {"agent-found", "hit", "wrong-result"})

    def test_one_merged_into_another_is_found_there(self):
        n, _ = self.file("Export drops the unit row", where="a/b.py:3")
        self.github.rows[n].update(state="closed", state_reason="not_planned")
        self.github.rows[n]["labels"].append({"name": "duplicate"})
        older, _ = self.file("CSV header", "Hit: x\n\n- Also: `a/b.py:3`: Export drops the unit row", where="a/c.py:1")
        self.assertEqual(self.file("Export drops the unit row", "Wrong result: x", where="a/b.py:3"), (older, "open"))
        self.github.rows[older].update(state="closed", state_reason="completed")
        self.assertEqual(self.file("Export drops the unit row", "Wrong result: x", where="a/b.py:3")[1], "filed")

    def test_a_wrong_result_like_a_declined_one_is_an_issue_of_its_own(self):   # it might be another defect
        n, _ = self.file("Export drops the unit row", where="a/b.py:3")
        self.github.rows[n].update(state="closed", state_reason="not_planned")
        m, done = self.file("The unit row is dropped by export", "Wrong result: um read as px", where="a/b.py:9")
        self.assertEqual((done, self.github.rows[n]["state"]), ("filed", "closed"))
        self.assertNotEqual(m, n)

    def test_a_different_file_a_different_title_or_new_is_no_match(self):
        n, _ = self.file("Export drops the unit row", where="a/b.py:3")
        self.github.rows[n].update(state="closed", state_reason="not_planned")
        self.assertEqual(self.file("The unit row is dropped by export", where="a/c.py:3")[1], "filed")
        self.assertEqual(self.file("Export writes two header lines", where="a/b.py:3")[1], "filed")
        self.assertEqual(self.file("Export drops the unit row", where="a/b.py:3", new=True)[1], "filed")

    def test_refuses_a_bad_place_or_a_body_the_backstop_flags(self):
        for kw in ({"where": "no line here"}, {"title": "t @someone"}, {"title": "  "}):
            with self.subTest(kw), self.assertRaises(af.AgentFoundError):
                self.file(**kw)
        self.assertEqual(self.github.rows, {})

    def test_a_text_that_is_neither_a_wrong_result_nor_hit_is_refused(self):
        for text in ("The helper is duplicated.", "This is a wrong result: no line says so.", "Hit:", "Hit:\n\nnothing after it"):
            with self.assertRaisesRegex(af.AgentFoundError, "Wrong result"):
                self.file(text=text)
        self.assertEqual(self.github.rows, {})

    def test_each_evidence_line_gives_its_label(self):
        for text, labels in (("x\n\n**Hit:** run 3 stopped", {"hit"}), ("- wrong result: 3, not 4", {"wrong-result"}),
                             ("Hit: the export\nWrong result: 3, not 4", {"hit", "wrong-result"})):
            n, _ = self.file(text, text)
            self.assertEqual(self.github.labels(n), {"agent-found", *labels})


class CommandTest(_Fixture):
    """`pixi run agent-found`: what it takes, and one issue per cause (docs/todo/ISSUE_FILING_PLAN.md D1-D4, D6)."""

    WRONG = "Wrong result: a leak in the part that isn't read stays in the image.\nWho hits it: a 10-frame 512x512 movie."

    def setUp(self):
        super().setUp()
        self.github = FakeGitHub()

    def run_it(self, body, *args, where="a/b.py:3"):
        """The exit code, stdout and stderr."""
        file = self.tmp / "body.md"
        file.write_text(body, encoding="utf-8")
        out, err = io.StringIO(), io.StringIO()
        with mock.patch.object(af._issues, "unattended", lambda dry=False: fake_gh(self.github, dry=dry)), \
                mock.patch.object(af._issues, "known_uids", lambda: ()), \
                contextlib.redirect_stdout(out), contextlib.redirect_stderr(err):
            code = af.main(["--where", where, "--body-file", str(file), *args])
        return code, out.getvalue(), err.getvalue()

    def listed(self):
        return {b["number"]: b for b in load_judge("backlog").load(fake_gh(self.github))["bugs"]}

    def test_the_plans_example_is_filed_and_its_evidence_goes_to_the_log_only(self):
        code, *_ = self.run_it(f"AF correction can miss bleedthrough in the later part of a frame\n\n{self.WRONG}\n"
                               "Fix: spread the samples over the whole frame.\n\n---\nThe slice stops at 2 million voxels.\n")
        self.assertEqual(code, 0)
        self.assertNotIn("2 million", self.github.rows[1]["body"])
        self.assertIn("2 million voxels", self.listed()[1]["desc"])   # verify and the fix session read it

    def test_what_is_not_an_issue_is_refused_with_why(self):
        for body, where, why in (
                ("T\n\nWrong result: 3, not 4.", "a/b.py:3", "Who hits it"),
                ("T\n\nWrong result: 3, not 4.\nWho hits it: every night.", "scripts/judge/x.py:3", "our own tooling"),
                ("T\n\nHit: " + "word " * 60, "a/b.py:3", "at most 60"),
                ("T\n\nThe helper is duplicated.", "a/b.py:3", "Hit: ")):
            code, _, err = self.run_it(body, where=where)
            self.assertEqual(code, 1)
            self.assertIn(why, err)
        self.assertEqual(self.github.rows, {})
        self.assertEqual(self.run_it("T\n\nHit: the night of 23 December stopped.", where="scripts/judge/x.py:3")[0], 0)

    def test_an_open_issue_on_the_file_or_with_a_like_title_is_shown_first(self):
        self.run_it(f"Export drops the unit row\n\n{self.WRONG}")
        for title, where in (("The mean is off", "a/b.py:90"), ("The unit row is dropped by an export", "c.py:1")):
            code, _, err = self.run_it(f"{title}\n\n{self.WRONG}", where=where)
            self.assertEqual((code, len(self.github.rows)), (1, 1))
            self.assertIn("#1  Export drops the unit row", err)
        self.assertEqual(self.run_it(f"The mean is off\n\n{self.WRONG}", "--new-cause", where="a/b.py:90")[0], 0)
        self.assertEqual(self.run_it(f"Colours swap\n\n{self.WRONG}", where="c.py:1")[0], 0)
        self.assertEqual(len(self.github.rows), 3)

    def test_a_place_added_goes_in_the_text_and_the_issue_is_verified_again(self):
        backlog = load_judge("backlog")
        self.run_it(f"Export drops the unit row\n\n{self.WRONG}")
        backlog.remember(1, verify={"verdict": "decide", "date": "2026-12-28"}, labelled=True)
        self.github.rows[1]["labels"].append({"name": "decide"})
        self.assertTrue(self.listed()[1]["asked"])
        for _ in range(2):   # said twice, listed once
            self.assertEqual(self.run_it("The CSV loses it too\n\nseen in review\n", "--add-to", "1", where="c/d.py:9")[0], 0)
        body = self.github.rows[1]["body"]
        self.assertEqual(body.count("- Also: `c/d.py:9` (line may differ on main): The CSV loses it too"), 1)
        self.assertLess(body.index("- Also:"), body.index(af.FOOTER))
        b = self.listed()[1]
        self.assertIn("- Also: `c/d.py:9`", b["desc"])
        self.assertIn("seen in review", b["desc"])
        self.assertEqual((b["asked"], b.get("verify"), b["file"]), (False, None, "a/b.py"))
        self.assertEqual(self.run_it(f"Another\n\n{self.WRONG}", where="c/d.py:50")[0], 1)   # that file is known now
        self.assertEqual((len(self.github.rows), self.run_it("word " * 21, "--add-to", "1", where="e.py:1")[0]), (1, 1))

    def test_no_place_is_added_to_an_issue_being_fixed_or_one_of_the_maintainers(self):
        self.run_it(f"Export drops the unit row\n\n{self.WRONG}")
        self.github.add("Fix", "Fixes #1", labels=(), pr=True)
        mine = self.github.add("Mine", "x", labels=("bug",))
        for n in (1, mine, 99):
            code, _, err = self.run_it("Here too", "--add-to", str(n), where="c/d.py:9")
            self.assertEqual(code, 1)
            self.assertIn("--new-cause", err)
        auto = {"started": "x", "finished": None, "current": "#1 + #7"}
        self.github.rows.pop(2)
        with mock.patch.object(af.auto_run, "read", lambda: auto), mock.patch.object(af.auto_run, "alive", lambda s: True):
            self.assertIn("being fixed", self.run_it("Here too", "--add-to", "1", where="c/d.py:9")[2])

    def test_a_test_without_its_own_log_never_reaches_the_real_one(self):
        with mock.patch.dict(os.environ):
            os.environ.pop("CECELIA_EFFECTIVENESS_LOG")
            with self.assertRaisesRegex(RuntimeError, "its own log"):
                af.keep_evidence(1, "x")


class PermalinkTest(_Fixture):
    """A place is a link only to a commit on main that has the line as it was read."""

    def setUp(self):
        super().setUp()
        self.github, self.root = FakeGitHub(), self.tmp / "checkout"
        self.root.mkdir()
        self.git("init", "-q", "-b", "work")
        self.write("one\ntwo\nthree\n")
        self.main = self.commit()
        self.git("update-ref", "refs/remotes/origin/main", self.main)
        self.repo = fake_gh(self.github).repo

    def git(self, *args):
        return subprocess.run(["git", "-c", "user.name=t", "-c", "user.email=t@example.com", "-c", "core.hooksPath=/dev/null", *args],
                              cwd=self.root, check=True, capture_output=True, text=True, encoding="utf-8").stdout.strip()

    def write(self, text, name="a.py"):
        (self.root / name).write_text(text, encoding="utf-8")

    def commit(self):
        self.git("add", ".")
        self.git("commit", "-q", "-m", "c")
        return self.git("rev-parse", "HEAD")

    def at(self, where):
        return af.pushed_commit(where, self.root)

    def link(self, where="a.py:2", commit=None):
        file, line = where.split(":")
        return f"[`{where}`](https://github.com/{self.repo}/blob/{commit or self.main}/{file}#L{line})"

    def file(self, text="Hit: x", where="a.py:2", **kw):
        return af.file_issue(fake_gh(self.github), title="Same bug", text=text, where=where, commit_of=self.at, **kw)[0]

    def body(self, n=1):
        return self.github.rows[n]["body"]

    def test_a_filed_place_links_to_the_commit_it_was_read_at(self):
        self.file("Hit: x\n\n- Also: `a.py:3`: here too")
        self.assertTrue(self.body().startswith(f"**Where:** {self.link()}\n"))
        self.assertIn(f"\n- Also: {self.link('a.py:3')}: here too\n", self.body())
        self.assertEqual(af.leaks(self.body()), [])

    def test_the_link_is_to_main_not_to_a_branch_commit(self):
        self.write("x\n", "other.py")
        self.assertNotEqual(self.commit(), self.main)
        self.assertEqual(self.at("a.py:2"), self.main)

    def test_a_file_that_is_not_as_on_main_gets_no_link(self):
        for name in ("uncommitted", "staged", "committed"):
            with self.subTest(name):
                self.git("reset", "-q", "--hard", self.main)
                self.write("zero\none\ntwo\nthree\n")
                if name == "staged":
                    self.git("add", ".")
                elif name == "committed":
                    self.commit()
                n = self.file(new=True)
                self.assertTrue(self.body(n).startswith("**Where:** `a.py:2` (line may differ on main)\n"))
                self.assertNotIn("/blob/", self.body(n))

    def test_a_new_file_a_line_past_the_end_or_no_main_gets_no_link(self):
        self.write("x\n", "new.py")
        self.assertEqual([self.at(w) for w in ("new.py:1", "a.py:4", "a.py:0", "gone.py:1")], [None] * 4)
        self.git("update-ref", "-d", "refs/remotes/origin/main")
        self.assertIsNone(self.at("a.py:2"))

    def test_both_forms_read_back_and_leave_nothing_behind(self):
        backlog = load_judge("backlog")
        for commit in (self.main, None):
            with self.subTest(commit):
                self.github.rows.clear()
                n = af.file_issue(fake_gh(self.github), title="Same bug", text="Hit: x\n\n- Also: `b.py:3`: here too", where="a.py:2",
                                  commit_of=lambda _: commit)[0]
                [b] = backlog.load(fake_gh(self.github))["bugs"]
                self.assertEqual((b["number"], b["file"], b["line"], b["where_at"]), (n, "a.py", 2, commit))
                self.assertTrue(b["desc"].startswith("Same bug\n\nHit: x"), b["desc"])   # no rest of the Where line
                self.assertEqual(af.ALSO.findall(b["desc"]), [("b.py", "3", "here too")])
                self.assertIsNone(af.refusal("t", "Hit: " + "w " * 50 + "\n" + re.search(r"- Also.*", self.body(n))[0], None))

    def test_adding_a_place_keeps_the_links_there(self):
        self.file()
        af.add_sites(fake_gh(self.github), 1, [("a.py:3", "here too"), ("b.py:1", "and here")], commit_of=self.at)
        for line in (f"**Where:** {self.link()}", f"- Also: {self.link('a.py:3')}: here too",
                     "- Also: `b.py:1` (line may differ on main): and here"):
            self.assertIn(line, self.body())


class FileLoggedTest(_Fixture):
    """The rows only the local log holds become issues, without the text that can name lab data."""

    def setUp(self):
        super().setUp()
        self.github = FakeGitHub()
        self.log = self.tmp / "events.jsonl"
        self.log.write_text("", encoding="utf-8")

    def error(self, key="run-0123456789", day=24, **over):
        self.log_row("agent_run_finding", day, key=key, tool="get_plot", error="HTTP 500: no image LabMouse7", run="r1",
                     desc="agent run r1: `get_plot` failed: HTTP 500: no image LabMouse7", file="api/src/x.jl", line=12, **over)

    def repeat(self, runs, day):
        self.log_row("agent_run_finding", day, key="rep-0123456789", kind="repeat", tool="set_gate", error="HTTP 400: bad gate",
                     template="bad gate", runs=runs, desc=f"{runs} runs", run=f"r{runs}", file=None, line=None)

    def log_row(self, event, day, **payload):
        append_event(event, payload, session="s", commit="abcdef0123", branch="b", ts=f"2026-12-{day}T00:00:00Z",
                     log_path=self.log)

    def close(self, n, reason, day):
        self.github.rows[n].update(state="closed", state_reason=reason, closed_at=f"2026-12-{day}T12:00:00Z")

    def night(self, bugs=()):
        """What the night files: `settle_swept` over the last sweep's `bugs`, then the log. The keys it wrote."""
        gh = fake_gh(self.github)
        rows = af.settle_swept(gh, list(read_events(self.log)), bugs, log_path=self.log)
        return [r["payload"]["key"] for r in rows + af.file_logged(gh, list(read_events(self.log)), log_path=self.log)]

    def state(self, n=1):
        return self.github.rows[n]["state"]

    def test_an_agent_runs_error_is_filed_once_and_its_message_stays_local(self):
        self.error()
        self.assertEqual(self.night(), ["run-0123456789"])
        r = self.github.rows[1]
        self.assertEqual(self.github.labels(1), {"agent-found", "hit"})
        self.assertIn("HTTP 500", r["title"])
        self.assertNotIn("LabMouse7", r["title"] + r["body"])
        self.assertIn("**Where:** `api/src/x.jl:12`", r["body"])
        self.error(day=25)   # a second run hits it: the same open issue
        self.night()
        self.assertEqual(len(self.github.rows), 1)
        self.assertEqual(self.night(), [])   # each row is answered once

    def test_what_the_last_sweep_read_is_not_filed_again(self):
        self.error(day=22)
        self.assertEqual((self.night(), self.github.rows), ([], {}))

    def test_what_the_last_sweep_knew_goes_on_from_what_became_of_it(self):
        for key in ("run-open", "run-done", "run-said-no"):
            self.error(key=key, day=22)
        n = self.github.add("[run-open] fix: x", labels=("judge-bug",))
        bugs = [_bug("B1", key="run-open", kind="agent_run", issue={"number": n}),
                _bug("B2", key="run-done", kind="agent_run", status="gone"),
                _bug("B3", key="run-said-no", kind="agent_run", status="dismissed")]
        self.night(bugs)
        self.assertEqual(len(self.github.rows), 1)
        for key in ("run-open", "run-done", "run-said-no"):
            self.error(key=key, day=25)
        self.night(bugs)
        self.assertEqual([r["title"].rsplit("[")[-1] for i, r in self.github.rows.items() if i != n], ["run-done]"])

    def test_one_the_last_sweep_left_open_without_an_issue_is_filed_once(self):
        self.error(day=22)
        bugs = [_bug("B1", key="run-0123456789", kind="agent_run")]
        self.night(bugs)
        self.night(bugs)
        self.assertEqual(len(self.github.rows), 1)

    def test_a_reviewers_note_stays_local(self):
        self.log_row("agent_run_finding", 24, key="rev-1", kind="review", tool=None, error=None, cause="guide",
                     note="LabMouse7 is wrong", guide="tracking", project="pRoj1x", section="d01",
                     desc="marked bad: LabMouse7 is wrong", file=None, line=None)
        self.night()
        text = self.github.rows[1]["title"] + self.github.rows[1]["body"]
        self.assertIn("the guide didn't say it", text)
        self.assertNotIn("LabMouse7", text)
        self.assertNotIn("pRoj1x", text)

    def test_an_edited_repro_test_is_no_issue_and_is_asked_once_its_branch_merged(self):
        self.log_row("result_review_finding", 23, slug="result-00000001", file="app/src/a.jl", line=7, desc="Counts are doubled.")
        for day in (24, 25):
            self.log_row("result_review_test_edited", day, slug="result-00000001", file="a/test_x.py", reason=f"reason {day}")
        self.assertEqual((self.night(), self.github.rows), ([], {}))
        ask = lambda heads: af.edited_repros(list(read_events(self.log)), heads=lambda branch, cwd: heads)   # noqa: E731
        self.assertEqual(ask(None) + ask([]) + ask([{"mergedAt": "2026-12-20T00:00:00Z"}]), [])
        merged = [{"mergedAt": "2026-12-26T00:00:00Z"}]
        (b,) = ask(merged)
        self.assertEqual((b["key"], b["file"], b["line"], len(b["rows"])), ("result-00000001", "app/src/a.jl", 7, 2))
        for said in ("reason 25", "Counts are doubled.", "a/test_x.py"):
            self.assertIn(said, b["desc"])
        af.settle_repro({**b, "verify": {"verdict": "fixed"}}, None, self.log)
        self.assertEqual(ask(merged), [])
        self.log_row("result_review_test_edited", 26, slug="result-00000001", file="a/test_x.py", reason="again")
        self.assertEqual(len(ask(merged)), 1)

    def test_a_repeated_error_is_one_issue_and_a_declined_one_reopens_once_its_count_doubles(self):
        self.repeat(3, 24)
        self.night()
        self.close(1, "not_planned", 24)
        self.repeat(5, 25)
        self.night()
        self.assertEqual(self.state(), "closed")
        self.repeat(6, 26)
        self.night()
        self.assertEqual((self.state(), len(self.github.rows)), ("open", 1))

    def test_a_repeat_the_sweep_dismissed_is_filed_once_its_count_doubles(self):
        self.repeat(2, 22)
        bugs = [_bug("B1", key="rep-0123456789", kind="agent_run", status="dismissed", runs=2, repeat=True)]
        self.repeat(3, 24)
        self.night(bugs)
        self.assertEqual(self.github.rows, {})
        self.repeat(4, 25)
        self.night(bugs)
        self.assertEqual(len(self.github.rows), 1)

    def test_a_declined_error_stays_closed_but_one_that_could_not_happen_reopens(self):
        for guard, state in ((False, "closed"), (True, "open")):
            with self.subTest(guard=guard):
                self.setUp()
                self.error()
                self.night()
                self.close(1, "not_planned", 24)
                if guard:
                    self.github.rows[1]["labels"].append({"name": "guard"})
                self.error(day=26)
                self.night()
                self.assertEqual(self.state(), state)
                self.assertNotIn("guard", self.github.labels(1))   # reopened: that answer was wrong

    def test_a_fixed_one_reopens_on_a_sighting_after_its_close_only(self):
        self.error(day=24)
        self.night()
        self.close(1, "completed", 26)
        self.error(day=25)   # met before the fix landed
        self.night()
        self.assertEqual(self.state(), "closed")
        self.error(day=27)
        self.night()
        self.assertEqual(self.state(), "open")

    def test_one_that_cannot_be_filed_is_tried_again_the_next_night(self):
        self.error()
        real, down = self.github, []

        def flaky(args, input):
            if args[:2] == ["issue", "create"] and not down:
                down.append(1)
                raise af._issues.GhError("gh issue create exited 1: HTTP 422")
            return real(args, input)
        self.github = flaky
        self.assertEqual(self.night(), [])
        self.assertEqual(self.night(), ["run-0123456789"])

    def test_one_github_filed_before_the_call_failed_is_not_filed_twice(self):
        self.error()
        real, down = self.github, []

        def landed(args, input):
            out = real(args, input)
            if args[:2] == ["issue", "create"] and not down:
                down.append(1)
                raise af._issues.GhError("gh issue create failed: timed out")
            return out
        self.github = landed
        self.assertEqual(self.night(), [])
        self.assertEqual(self.night(), ["run-0123456789"])
        self.assertEqual(list(real.rows), [1])


class TitleTest(unittest.TestCase):
    def test_the_body_files_first_line_is_the_title(self):
        self.assertEqual(af.split_title("\n# Box plot's Y max is ignored, a.ts:3\n\nBars run past.\n"),
                         ("Box plot's Y max is ignored, a.ts:3", "Bars run past."))
        self.assertEqual(af.split_title(""), ("", ""))


class FixRunTest(_Fixture):
    def test_found_defects_are_filed_and_listed_and_the_fix_closes_its_issue(self):
        auto, github = load_judge("auto_fix"), FakeGitHub()
        answer = {"bugs": [{"key": "issue-9", "outcome": "fixed", "reason": "r"}], "title": "t", "summary": "s",
                  "visual": False, "found": [{"title": "Other bug", "where": "a.py:1", "what": "w", "kind": "Wrong result",
                                               "evidence": "the mean skips frame 0"},
                                              {"title": "No evidence", "what": "w"}]}
        filed = auto.file_found(answer, gh=fake_gh(github))
        self.assertEqual(filed, [(1, "Other bug")])
        bugs = [{"id": "#9", "number": 9, "key": "issue-9", "kind": "agent_found"}]
        body = auto.pr_body({"date": "2026-12-08"}, bugs, {**answer, auto.FOUND_KEY: filed})
        self.assertIn("Fixes #9", body)
        self.assertIn("- Found and left open: #1 Other bug", body)
        left = {**answer, "bugs": [{**answer["bugs"][0], "outcome": "left"}]}
        self.assertNotIn("Fixes #9", auto.pr_body({"date": "2026-12-08"}, bugs, left))
        self.assertEqual(auto.file_found({"bugs": []}, gh=object()), [])   # nothing found: GitHub isn't asked


class PrLeftoversTest(unittest.TestCase):
    def test_an_unpointed_leftover_is_flagged(self):
        body = ("Fixes the clip.\n\n- Figures from a turned view come out straight — left as is.\n"
                "- `noiseProcessing` has never had any effect; out of scope here.\n")
        self.assertEqual(len(leftovers.unpointed(body)), 2)
        self.assertIn("agent-found", leftovers.problem(body))

    def test_an_issue_or_a_reason_points_it(self):
        body = ("- Left as is: filed as #2990.\n- Out of scope (minor: a label only).\n"
                "- The label is left as is by design.\n- Not in this PR: docs/todo/RULE_GATING_PLAN.md P5.\n")
        self.assertEqual(leftovers.unpointed(body), [])

    def test_a_bare_finding_slug_points_nowhere(self):   # nothing re-reads a finding once its commit is in
        self.assertEqual(len(leftovers.unpointed("- Out of scope (fanout-1a2b3c4d).\n")), 1)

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
