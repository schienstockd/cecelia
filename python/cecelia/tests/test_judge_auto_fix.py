"""`judge-review --auto` (`scripts/judge/auto_fix.py`): which bugs it takes, the agent's fence, and
what it records. The sessions and every git / gh / pixi call are faked: nothing reaches GitHub."""
from __future__ import annotations

import datetime
import importlib.util
import io
import json
import os
import pathlib
import shutil
import subprocess
import sys
import tempfile
import threading
import time
import unittest
from unittest import mock

from cecelia.effectiveness import public_text
from cecelia.effectiveness.console import _ANSI_RE
from cecelia.effectiveness.log import append_event
from cecelia.tests.test_judge_backlog import legacy, the_list
from cecelia.tests.test_judge_issues import FakeGitHub, fake_gh, load_judge
from cecelia.tests.test_judge_record import _Fixture
from cecelia.tests.test_park import SERVER_ERROR_ROW

_REPO = pathlib.Path(__file__).resolve().parents[3]


def _load(name):
    """A fresh copy (it keeps what each session cost); its siblings are the shared ones."""
    spec = importlib.util.spec_from_file_location(name, _REPO / "scripts" / "judge" / f"{name}.py")
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


FIX = {"verdict": "fix", "date": "2026-10-05", "effect": "breaks", "evidence": "a.py:3"}
def _check(name, conclusion="SUCCESS", status="COMPLETED", job=None):
    return {"name": name, "status": status, "conclusion": conclusion,
            **({"detailsUrl": f"https://github.com/o/r/actions/runs/5/job/{job}"} if job else {})}


GREEN = {"statusCheckRollup": [_check("py"), _check("julia")], "mergeable": "MERGEABLE"}
#: What `gh api …/actions/jobs/<id>/logs` gave for a macOS job GitHub's storage lost (job 149402041406,
#: 2026-12-11): the blob store's XML on stdout, `gh: HTTP 404` on stderr, exit 1.
BLOB_NOT_FOUND = ("\ufeff<?xml version=\"1.0\" encoding=\"utf-8\"?><Error><Code>BlobNotFound</Code><Message>The "
                  "specified blob does not exist.\nRequestId:8a3fc735-f01e-00e4-7214-891895000000\n"
                  "Time:2026-12-11T02:07:14.5369334Z</Message></Error>")
#: What `gh pr create` printed when GitHub's GraphQL failed (auto-20261210T134520Z.log).
GRAPHQL_DOWN = ("pull request create failed: GraphQL: Something went wrong while executing your query on "
                "2026-12-10T17:04:50Z. Please include `F311:17E16C:3D0738:5FBC93:6B1ADBAE` when reporting this issue.")
RECITAL = "_Fanout audit: run_\n[fanout-x1] **confirmed** …\n\n_Recital stamp: fix-fanout-b1@aaaaaaaaaaaa_\n"


class _AutoFixture(_Fixture):
    def setUp(self):
        super().setUp()
        self.af = _load("auto_fix")
        self.rv = self.af._rv
        self.auto = self.tmp / "auto_fix.jsonl"
        self.main = self.tmp / "ws" / "cecelia-feijoa"
        self.main.mkdir(parents=True)
        self.record = the_list(*[legacy(1, verify=FIX), legacy(2),
                                       legacy(3, verify={"verdict": "decide", "date": "2026-10-05"}, file="b.py")])
        self.github = FakeGitHub()
        for b in sorted(self.record["bugs"], key=lambda b: b["number"]):
            self.github.add(b["title"], labels=b["labels"])
        self.in_use = self.af._in_use   # the real one; without /proc it says yes to every tree
        # never the real `gh`, nor the real projects dir (a comment strips the uids found there)
        for guard in (mock.patch.object(self.af._issues, "_default_run", self.github),
                      mock.patch.object(self.af._issues, "repo_slug", lambda *a: "o/r"),
                      mock.patch.object(self.af, "open_fix_prs", lambda cwd: None),
                      mock.patch.object(self.af, "_in_use", return_value=False),
                      mock.patch.dict(os.environ, {"CECELIA_AGENT_APP_PROJECTS": str(self.tmp / "no-projects")})):
            guard.start()
            self.addCleanup(guard.stop)
        self.calls, self.messages, self.bodies = [], [], []
        self.notes = []   # the comments saying how a PR merges
        self.views, self.conflicted, self.unstaged, self.changed = [GREEN], "", "", ""
        self.porcelain, self.head = " M a.py\n", "b" * 40
        self.branches, self.ahead = "", "0\n"   # `git branch --list` (none left over) · its commits
        self.pr_files, self.protected, self.held_asked, self.reviewer_usd = "docs/UI.md\n", [""], 0, 0.0
        self.blob, self.create_down, self.made = False, 0, ""   # job logs lost · `gh pr create` 5xx count · its PR
        slept = mock.patch.object(self.af, "_sleep", lambda s: None)
        slept.start()
        self.addCleanup(slept.stop)
        removed = mock.patch.object(self.af.agent_sandbox, "remove_worktree",
                                    lambda repo, dest: self.calls.append(["remove_worktree", str(dest)]))
        removed.start()
        self.addCleanup(removed.stop)
        # never a real check on the base commit: what it answers per slug (`base_says`), and what it was asked
        self.base_says, self.base_asked, self.wide = {}, [], ""   # `wide`: the fix's diff with whole functions
        base = mock.patch.object(self.af._older, "base_agent", self.base_agent)
        base.start()
        self.addCleanup(base.stop)

    #: What the base check answers for a finding it shows to be older than the fix.
    OLDER = {"on_base": True, "part_of_bug": False, "how": "x.jl:12 is the same", "command": "julia t.jl", "output": "0.5",
             "who_hits": "any image with one frame"}

    def base_agent(self, text, *, base, main):
        self.base_asked.append((text, base))
        if isinstance(self.base_says, Exception):
            raise self.base_says
        return {"items": [{"slug": slug, **said} for slug, said in self.base_says.items()]}, 0.25, {}

    def last_tried(self):
        """Each bug's last outcome, as the list carries it."""
        return self.rv._backlog.read_auto(self.auto)

    def taken(self):
        """What a run would take of the list now."""
        return [it["ref"] for it in self.rv.auto_items({**self.record, "tried": self.last_tried()})]

    def held(self):
        return self.rv.queued_for_auto({**self.record, "tried": self.last_tried()})

    def sh(self, fail=(), diff="", names="a.py\n"):
        def run(argv, cwd, input=None, **_):
            argv = list(argv)
            if argv[0] == "git":   # drop the `-c` overrides; `self.git_c` keeps what they were
                while argv[1] == "-c":
                    self.git_c.add(argv[2].split("=")[0])
                    del argv[1:3]
            elif argv[1].endswith("check_commit_recital.py"):   # `held_tests`: the hook's answers in turn, the last one from then on
                self.held_asked += 1
                lines = self.protected[0] if len(self.protected) == 1 else self.protected.pop(0)
                return subprocess.CompletedProcess(argv, 1 if lines else 0, lines, "")
            elif argv[1].endswith("recital.py"):
                argv = ["pixi", "run", "recital"] + argv[2:]
                if self.reviewer_usd:
                    append_event("fanout_audit_run", {"cost_usd": self.reviewer_usd}, branch=cwd.name.removeprefix("cecelia-"), commit=None)
                self.recital_input = input
            self.calls.append(argv)
            if argv[:2] == ["git", "merge-base"]:
                return subprocess.CompletedProcess(argv, 0, "a" * 40 + "\n", "")
            if argv[:3] == ["git", "diff", "--cached"]:
                if "-W" in argv:
                    return subprocess.CompletedProcess(argv, 0, self.wide, "")
                if "--name-only" in argv:
                    return subprocess.CompletedProcess(argv, 0, names, "")
                # a list: the staged diff each time it is read, the last one from then on
                out = diff if isinstance(diff, str) else (diff.pop(0) if len(diff) > 1 else diff[0])
                return subprocess.CompletedProcess(argv, 0, out, "")
            if argv[:2] == ["git", "diff"] and "--diff-filter=U" in argv:
                return subprocess.CompletedProcess(argv, 0, self.conflicted, "")
            if argv[:2] == ["git", "diff"] and argv[-1] == "origin/main...HEAD":   # all the branch changes
                return subprocess.CompletedProcess(argv, 1 if self.pr_files is None else 0, (self.pr_files or "").replace("\n", "\0"), "")
            if argv[:2] == ["gh", "api"] and "/files" in argv[2]:   # the PR's, as GitHub lists them
                return subprocess.CompletedProcess(argv, 1 if self.pr_files is None else 0, self.pr_files or "", "")
            if argv == ["git", "diff", "--name-only"]:   # what the agent changed during a merge
                return subprocess.CompletedProcess(argv, 0, self.unstaged, "")
            if argv == ["git", "diff", "--name-only", "HEAD"]:   # what a left-behind worktree holds
                return subprocess.CompletedProcess(argv, 0, self.changed, "")
            if argv == ["git", "status", "--porcelain"]:   # the worktree after a follow-up
                return subprocess.CompletedProcess(argv, 0, self.porcelain, "")
            if argv[:3] == ["git", "branch", "--list"]:
                return subprocess.CompletedProcess(argv, 0, self.branches, "")
            if argv[:3] == ["git", "rev-list", "--count"] and "refs/heads/" in argv[3]:
                return subprocess.CompletedProcess(argv, 0, self.ahead, "")
            if argv == ["git", "rev-parse", "HEAD"]:
                return subprocess.CompletedProcess(argv, 0, self.head + "\n", "")
            if argv[:2] == ["gh", "api"] and self.blob:
                return subprocess.CompletedProcess(argv, 1, BLOB_NOT_FOUND, "gh: HTTP 404\n")
            if argv[:3] == ["gh", "pr", "create"] and self.create_down:
                self.create_down -= 1
                return subprocess.CompletedProcess(argv, 1, "", GRAPHQL_DOWN + "\n")
            if argv[:3] == ["gh", "pr", "view"] and "--jq" in argv:   # `open_pr` looking for the branch's PR
                return subprocess.CompletedProcess(argv, 0, self.made, "")
            if argv[:3] == ["gh", "pr", "view"]:   # `self.views`: the PR's states in turn, the last one from then on
                view = self.views[0] if len(self.views) == 1 else self.views.pop(0)
                return subprocess.CompletedProcess(argv, 0, json.dumps(view), "")
            if argv[:2] == ["git", "commit"] and argv[2] == "-F":
                self.messages.append(pathlib.Path(argv[3]).read_text(encoding="utf-8"))
            if argv[:3] == ["gh", "pr", "comment"]:
                self.notes.append(argv[-1])
            if argv[:3] == ["gh", "pr", "create"]:
                self.bodies.append(pathlib.Path(argv[argv.index("--body-file") + 1]).read_text(encoding="utf-8"))
            if argv[:2] == ["gh", "api"] and "PATCH" in argv:
                self.bodies.append(pathlib.Path(argv[-1].removeprefix("body=@")).read_text(encoding="utf-8"))
            out = {"recital": RECITAL, "create": "https://github.com/o/r/pull/9\n"}.get(argv[2] if len(argv) > 2 else "", "")
            return subprocess.CompletedProcess(argv, 1 if argv[1] in fail else 0, out, "boom" if argv[1] in fail else "")
        self.git_c = set()
        return run

    def session(self, *answers, touch=None):
        it = iter(answers)
        self.prompts = []

        def run(prompt, cwd, schema, *, resume=None, main, **_):
            self.prompts.append((prompt, resume))
            if touch:
                (cwd / touch).parent.mkdir(parents=True, exist_ok=True)
                (cwd / touch).write_text("x", encoding="utf-8")
            a = next(it)
            return (a, 1.5, "sid-1", None) if a is not None else (None, 0.5, None, "session failed (exit 1): x")
        return run

    def work(self, *answers, fail=(), diff="", names="a.py\n", touch=None):
        out = io.StringIO()
        bugs = [self.record["bugs"][0]]
        spent = self.af.work_one(self.record, bugs, main=self.main, out=out, session=self.session(*answers, touch=touch),
                                 sh=self.sh(fail, diff, names), auto_log=self.auto,
                                 gh=fake_gh(self.github))
        return spent, out.getvalue()


def _answer(outcome="fixed", visual=False):
    return {"bugs": [{"key": "fanout-b1", "outcome": outcome, "reason": "because"}], "title": "fix(a): b",
            "summary": "What broke; fanout-b1 fixed.", "visual": visual}


class SessionTokensTest(_AutoFixture):
    def test_a_session_logs_its_tokens_once_however_many_calls_and_bugs(self):
        calls = {"input": 1, "cache_write": 10, "cache_read": 100, "output": 2}
        inner = self.session(_answer(), {"tags": []})

        def metered(prompt, cwd, schema, *, meter=None, **kw):
            for k, n in calls.items():
                meter[k] = meter.get(k, 0) + n
            return inner(prompt, cwd, schema, **kw)
        bugs = self.record["bugs"][:1]
        self.af.work_one(self.record, bugs, main=self.main, out=io.StringIO(), session=metered, sh=self.sh(),
                         auto_log=self.auto)
        rows = [r for r in self.rv.read_events(self.auto) if "tokens" in r]
        self.assertEqual(len(rows), 1)
        n = len(self.prompts)
        self.assertGreater(n, 1)   # the fix and the recital's tags: two calls, one row
        self.assertEqual(rows[0]["tokens"], {k: v * n for k, v in calls.items()})
        self.assertEqual(rows[0]["refs"], ["#1"])
        self.assertNotIn("key", rows[0])   # never a bug's outcome
        self.assertIn("fanout-b1", self.last_tried())


def _tried(outcome, **over):
    return {"fanout-b1": {"key": "fanout-b1", "outcome": outcome, **over}}


class ItemsTest(_AutoFixture):
    def refs(self, *bugs, **kw):
        return [it["ref"] for it in self.rv.auto_items(the_list(*bugs, **kw) if bugs else {**self.record, **kw})]

    def test_only_the_bugs_verify_called_fix(self):
        self.assertEqual(self.refs(), ["#1"])

    def test_a_question_the_owner_answered_is_taken_too_with_the_answer(self):
        decide = {"verdict": "decide", "date": "2026-10-05"}
        b = legacy(3, verify=decide, asked=False, answered=True, owner_answer="keep the copy, add a test")
        self.assertEqual(self.refs(b), ["#3"])
        with mock.patch.object(self.af, "work_one", return_value=0.0) as work:
            self.af.run(the_list(b), out=io.StringIO(), auto_log=self.auto, main=self.main, sh=self.sh())
        self.assertEqual(work.call_args.args[1][0]["owner_answer"], "keep the copy, add a test")

    def test_a_bug_in_hand_with_a_pr_or_given_up_on_is_skipped(self):
        self.assertEqual(self.refs(legacy(1, verify=FIX, in_hand=True)), [])
        self.assertEqual(self.refs(legacy(1, verify=FIX, pr=9)), [])
        for row, taken in ((_tried("left"), []), (_tried("not_real"), []), (_tried("fixed"), []),
                           (_tried("failed", attempt=1), ["#1"]), (_tried("failed", attempt=2), []),
                           (_tried("expired"), ["#1"])):
            with self.subTest(row=row):
                self.assertEqual(self.refs(tried=row), taken)

    def test_wrong_results_first_then_by_impact(self):
        tag = lambda n, i, **kw: legacy(n, verify={**FIX, "impact": i}, file=f"{n}.py", **kw)   # noqa: E731
        bugs = [tag(1, "convention"), tag(2, "user"), tag(3, "result"),
                tag(4, "convention", labels=("agent-found", "wrong-result"))]
        self.assertEqual(self.refs(*bugs)[2:], ["#2", "#1"])
        self.assertEqual(set(self.refs(*bugs)[:2]), {"#3", "#4"})


class RunTest(_AutoFixture):
    def test_each_session_opens_with_its_bug_card(self):
        out = io.StringIO()
        with mock.patch.object(self.af, "work_one", return_value=0.0):
            self.af.run(self.record, out=out, auto_log=self.auto, main=self.main,
                        sh=lambda *a, **k: subprocess.CompletedProcess(a, 0, "", ""))
        text = out.getvalue()
        self.assertIn("── #1 fanout-b1 ", text)
        self.assertIn("desc 1", text)   # the card, as the `[f]` queue shows it
        self.assertLess(text.index("desc 1"), text.index("── 1 session(s)"))

    def test_open_fix_prs_past_the_cap_start_fewer_or_no_sessions(self):
        record = the_list(*[legacy(1, verify=FIX), legacy(4, verify=FIX, file="c.py")])
        cap = self.af.OPEN_PR_CAP
        for waiting, ran_n, said, end in ((cap - 1, 1, "running 1", f"{cap}-PR cap reached, {cap - 1} already waiting"),
                                          (cap, 0, "no new session until some merge",
                                           f"{cap}-PR cap reached, {cap} already waiting"),
                                          (cap - 2, 2, None, "done"),   # room for both: nothing was held back
                                          (None, 2, None, "done")):   # gh can't say: no cap
            with self.subTest(waiting=waiting):
                out = io.StringIO()
                with mock.patch.object(self.af, "open_fix_prs", return_value=waiting), \
                        mock.patch.object(self.af, "work_one", return_value=0.0) as work:
                    tracker = mock.Mock()
                    self.af.run(record, out=out, auto_log=self.auto, main=self.main, tracker=tracker,
                                sh=lambda *a, **k: subprocess.CompletedProcess(a, 0, "", ""))
                self.assertEqual(work.call_count, ran_n)
                tracker.finish.assert_called_once_with(end)   # what the night's summary gives as the reason
                if said:
                    self.assertIn(said, out.getvalue())

    def test_with_no_limit_it_works_every_bundle_and_a_handed_back_one_costs_none(self):
        record = the_list(*[legacy(1, verify=FIX), legacy(4, verify=FIX, file="c.py"),
                                  legacy(5, verify=FIX, file="d.py")])
        WorkTest.left_behind(self, "cecelia-fix-fanout-b1")
        self.changed = "a.py\n"
        out = io.StringIO()
        answers = [_answer("not_real") | {"bugs": [{"key": k, "outcome": "not_real", "reason": "no"}]}
                   for k in ("fanout-b4", "fanout-b5")]
        ran = self.af.run(record, out=out, auto_log=self.auto, main=self.main,
                          session=self.session(*answers), sh=self.sh())
        self.assertEqual(ran, 2)
        self.assertIn("running 3", out.getvalue())
        self.assertIn("── 2 session(s) · $3.00 · 1 handed back ─", out.getvalue())

    def test_past_the_deadline_it_starts_no_new_session_and_says_the_rest_wait(self):
        record = the_list(*[legacy(4, verify=FIX, file="c.py"),
                                  legacy(5, verify=FIX, file="d.py")])
        self.changed = "a.py\n"
        out = io.StringIO()
        ticks = iter([100.0, 200.0])   # before #4's session, then before #5's: past `until`
        answer = _answer("not_real") | {"bugs": [{"key": "fanout-b4", "outcome": "not_real", "reason": "no"}]}
        ran = self.af.run(record, out=out, auto_log=self.auto, main=self.main, until=150.0,
                          clock=lambda: next(ticks), session=self.session(answer), sh=self.sh())
        self.assertEqual(ran, 1)
        self.assertIn("1 left: past the deadline, next pass", out.getvalue())
        self.assertNotIn("── #5 ", out.getvalue())

    def test_a_broken_bootstrap_stops_the_run_and_says_why(self):
        # what `pixi run bootstrap-worktree` printed under the unit's PATH (no juliaup): the reason
        # first, then pixi's whole task list, so a bare last-400-characters tail showed only tasks
        tasks = "".join(f"\t{t}\n" for t in ["judge-verify", "judge-weekly"] + [f"task-{i:02d}" for i in range(40)])
        said = "julia: command not found\n\nAvailable tasks:\n" + tasks
        record = the_list(*[legacy(4, verify=FIX, file="c.py"),
                                  legacy(5, verify=FIX, file="d.py")])
        inner = self.sh()

        def sh(argv, cwd, **kw):
            if list(argv[:3]) == ["pixi", "run", "bootstrap-worktree"]:
                self.calls.append(list(argv))
                return subprocess.CompletedProcess(argv, 1, "", said)
            return inner(argv, cwd, **kw)
        out = io.StringIO()
        ran = self.af.run(record, out=out, auto_log=self.auto, main=self.main,
                          session=self.session(), sh=sh)
        text = out.getvalue()
        self.assertEqual(ran, 0)
        self.assertEqual(sum(c[:3] == ["pixi", "run", "bootstrap-worktree"] for c in self.calls), 1)
        self.assertNotIn("── #5 ", text)
        self.assertIn("bootstrap-worktree failed: julia: command not found", text)
        self.assertIn("stopping: worktree setup fails the same way for every session", text)


class OverlapTest(_AutoFixture):
    """`CI_OVERLAP`: the next bundle works while one waits on its PR's CI; agents never run two at once."""

    def setUp(self):
        super().setUp()
        self.record = the_list(*[legacy(4, verify=FIX, file="c.py"),
                                       legacy(5, verify=FIX, file="d.py"),
                                       legacy(6, verify=FIX, file="e.py")])
        self.events: list[str] = []
        self.busy, self.most = 0, 0
        self.b5_started = threading.Event()

    def fake_work(self, wait_s=2.0, raise_on=None):
        """`work_one` with a fix, then a CI wait that lends the slot, as `_work` does."""
        def work_one(record, bugs, **kw):
            key = bugs[0]["id"]
            self.busy += 1
            self.most = max(self.most, self.busy)
            self.events.append(f"{key} fix")
            if key == "#5":
                self.b5_started.set()
            if key == raise_on:
                self.busy -= 1
                raise self.af.RateLimited("You've hit your limit")
            self.busy -= 1
            with self.af._SLOT.lent():
                if key == "#4":
                    self.events.append("#4 ci: " + ("#5 worked" if self.b5_started.wait(wait_s) else "nothing else"))
            self.events.append(f"{key} done")
            return 1.0
        return work_one

    def go(self, out=None, **kw):
        out = out or io.StringIO()
        with mock.patch.object(self.af, "work_one", self.fake_work(**{k: kw.pop(k) for k in ("wait_s", "raise_on") if k in kw})):
            ran = self.af.run(self.record, out=out, auto_log=self.auto, main=self.main,
                              sh=lambda *a, **k: subprocess.CompletedProcess(a, 0, "", ""), **kw)
        return ran, out.getvalue()

    def test_the_next_bundle_works_while_one_waits_on_ci_and_no_two_agents_overlap(self):
        ran, text = self.go()
        self.assertEqual(ran, 3)
        self.assertIn("#4 ci: #5 worked", self.events)
        self.assertEqual(self.most, 1)   # the fixes (agent, recital, git) never ran side by side
        self.assertIn("── 3 session(s) · $3.00 ─", text)

    def test_a_run_on_a_terminal_works_one_at_a_time(self):
        out = io.StringIO()
        out.isatty = lambda: True
        self.go(out=out, wait_s=0.3)
        self.assertIn("#4 ci: nothing else", self.events)

    def test_a_usage_limit_starts_no_queued_bundle_and_goes_up(self):
        with self.assertRaises(self.af.RateLimited):
            self.go(raise_on="#5")
        self.assertNotIn("#6 fix", self.events)   # queued behind it: not started
        self.assertIn("#4 done", self.events)     # in hand: finished

    def test_a_bundle_queued_behind_a_ci_wait_starts_not_past_the_deadline(self):
        ticks = iter([100.0, 100.0, 200.0, 200.0, 200.0])   # #4 and #5 submitted; #5 gets the slot late
        ran, text = self.go(until=150.0, clock=lambda: next(ticks), wait_s=0.3)
        self.assertEqual(ran, 1)
        self.assertNotIn("#5 fix", self.events)
        self.assertIn("past the deadline, next pass", text)

    def test_a_session_waiting_on_ci_holds_no_slot(self):
        held = []
        real = self.af.watch

        def watch(*a, **k):
            held.append(self.af._SLOT._lock.locked())
            return real(*a, **k)
        with mock.patch.object(self.af, "watch", watch), self.af._SLOT:
            out = io.StringIO()
            self.af.work_one(self.record, self.record["bugs"][:1], main=self.main, out=out, auto_log=self.auto,
                             session=self.session(*[_answer() | {"bugs": [{"key": "fanout-b4", "outcome": "fixed", "reason": "x"}]},
                                                    {"tags": []}]), sh=self.sh())
            out = out.getvalue()
            after = self.af._SLOT._lock.locked()
        self.assertIn("green and mergeable", out)
        self.assertEqual(held, [False])
        self.assertTrue(after)   # taken back after the wait


class MainTest(_AutoFixture):
    def test_auto_works_the_open_issues(self):
        seen = {}
        fake = mock.Mock(run=lambda record, **kw: seen.update(record=record, **kw))
        with mock.patch.object(self.rv, "_load_sibling", return_value=fake), \
                mock.patch.object(self.rv._backlog, "load", return_value=self.record):
            self.assertEqual(self.rv.main(["--auto", "--dry-run"]), 0)
        self.assertEqual((seen["record"], seen["dry_run"]), (self.record, True))

    def test_no_github_no_run(self):
        err = io.StringIO()
        with mock.patch("sys.stderr", err), \
                mock.patch.object(self.rv._backlog, "load", side_effect=self.af._issues.GhError("HTTP 502")):
            self.assertEqual(self.rv.main(["--auto"]), 1)
        self.assertIn("HTTP 502", err.getvalue())


class FenceTest(_AutoFixture):
    def setUp(self):
        super().setUp()
        # these tests patch `Popen` on the shared `subprocess`: node resolution's own spawn would land in it
        patcher = mock.patch.object(self.af.agent_sandbox, "node_bin_dir", return_value=None)
        patcher.start()
        self.addCleanup(patcher.stop)

    def test_the_agent_is_sandboxed_without_credentials_and_cant_write_the_main_checkout(self):
        s = self.af.settings(self.main)
        self.assertEqual(s["sandbox"]["network"], {"deniedDomains": ["*"]})
        self.assertFalse(s["sandbox"]["allowUnsandboxedCommands"])
        deny = s["permissions"]["deny"]
        self.assertIn("Read(~/.config/gh/**)", deny)
        self.assertNotIn("Write(~/**)", deny)   # the worktree is under ~; acceptEdits keeps edits in it
        self.assertTrue(any(d.startswith("Edit(") and d.endswith("cecelia-feijoa/**)") for d in deny))
        self.assertIn("Write(~/.ssh/**)", deny)

    def session(self, *events, code=0, stderr="", meter=None):
        seen = {}

        class Popen:
            def __init__(self, argv, **kw):
                seen.update(argv=argv, env=kw["env"], cwd=kw["cwd"])
                kw["stderr"].write(stderr)
                self.stdin = io.StringIO()
                self.stdout = io.StringIO("".join(json.dumps(e) + "\n" for e in events) + "not json\n")

            def wait(self):
                seen["prompt"] = self.stdin.getvalue() if not self.stdin.closed else "closed"
                return code

            def kill(self):
                pass
        err = io.StringIO()
        with mock.patch.object(self.af, "resolve_claude_bin", return_value="claude"), \
                mock.patch.object(self.af.subprocess, "Popen", Popen), mock.patch("sys.stdout", err):
            got = self.af.default_session("p", self.tmp, {}, resume="s0", main=self.main, meter=meter)
        return got, seen, err.getvalue()

    def test_the_session_is_fenced_and_never_skips_permissions(self):
        tool = {"type": "assistant", "message": {"content": [
            {"type": "tool_use", "name": "Edit", "input": {"file_path": f"{self.tmp}/app/src/a.jl"}}]}}
        result = {"type": "result", "structured_output": {"tags": []}, "session_id": "s", "total_cost_usd": 0.4}
        (answer, cost, sid, failed), seen, progress = self.session(tool, result)
        self.assertEqual((answer, cost, sid, failed), ({"tags": []}, 0.4, "s", None))
        # not a terminal: no spinner, one line when it's done
        self.assertEqual(progress, "  ✓ agent working · 0.0s · 1 tool call · $0.40\n")
        argv = seen["argv"]
        self.assertNotIn("--dangerously-skip-permissions", argv)
        self.assertEqual(argv[argv.index("--permission-mode") + 1], "acceptEdits")
        self.assertEqual(json.loads(argv[argv.index("--settings") + 1]), self.af.settings(self.main))
        self.assertEqual(argv[argv.index("--resume") + 1], "s0")
        self.assertIn("--strict-mcp-config", argv)
        self.assertEqual(seen["env"]["CECELIA_OBSERVER_NO_PAIR"], "1")
        self.assertEqual(argv[argv.index("--output-format") + 1], "stream-json")

    def test_the_session_reports_the_model_it_ran_on_and_each_row_logs_it(self):
        # it runs on the user's default model: without this a default change rewrites the history unseen
        result = {"type": "result", "structured_output": {"bugs": []}, "session_id": "s", "total_cost_usd": 0.4,
                  "modelUsage": {"claude-opus-5-5": {}}}
        (answer, *_), _, _ = self.session(result)
        self.assertEqual(answer[self.af.MODELS_KEY], ["claude-opus-5-5"])
        self.af._log(self.record, [{"id": "#1", "key": "fanout-b1"}],
                     {"bugs": [{"key": "fanout-b1", "outcome": "fixed", "reason": "r"}], **answer}, "pr-url", self.auto)
        self.assertEqual(self.last_tried()["fanout-b1"]["models"], ["claude-opus-5-5"])

    def test_each_call_s_usage_is_added_to_the_meter(self):
        # a resumed call's `usage` is its own (total_cost_usd is the running total): summing counts each once
        result = {"type": "result", "structured_output": {"tags": []}, "session_id": "s", "total_cost_usd": 0.4,
                  "usage": {"input_tokens": 2, "cache_creation_input_tokens": 10, "cache_read_input_tokens": 100,
                            "output_tokens": 3}}
        meter = {"input": 1, "cache_write": 0, "cache_read": 0, "output": 0}
        self.session(result, meter=meter)
        self.session(result, meter=meter)
        self.session(code=1, meter=meter)   # a call that died without a result reported nothing
        self.assertEqual(meter, {"input": 5, "cache_write": 20, "cache_read": 200, "output": 6})
        # one call can report twice: a background command that finishes after the answer wakes it
        self.session(result, result, meter=meter)
        self.assertEqual(meter, {"input": 9, "cache_write": 40, "cache_read": 400, "output": 12})

    def test_a_session_cut_off_by_the_usage_limit_waits_and_resumes_itself(self):
        limit = "You've hit your session limit · resets 2:20pm (Australia/Sydney)"
        runs = iter([[{"type": "system", "session_id": "s1"},
                      {"type": "result", "is_error": True, "result": limit, "session_id": "s1", "total_cost_usd": 1.0}],
                     # resumed, the CLI reports the session's running total, not the call's
                     [{"type": "result", "structured_output": {"tags": []}, "session_id": "s1", "total_cost_usd": 1.5}]])
        seen = []

        class Popen:
            def __init__(self, argv, **kw):
                seen.append(argv)
                # the prompt, recorded as written: a recording `close` would run again when GC finalises it
                self.stdin = mock.Mock(write=seen.append)
                self.stdout = io.StringIO("".join(json.dumps(e) + "\n" for e in next(runs)))

            def wait(self):
                return 0

            def kill(self):
                pass
        waited = []
        with mock.patch.object(self.af, "resolve_claude_bin", return_value="claude"), \
                mock.patch.object(self.af.subprocess, "Popen", Popen), mock.patch("sys.stdout", io.StringIO()), \
                mock.patch.object(self.af, "wait_for_reset", lambda m, **kw: waited.append(m) or True):
            got = self.af.default_session("fix it", self.tmp, {}, main=self.main)
        self.assertEqual(got, ({"tags": []}, 1.5, "s1", None))
        self.assertEqual(waited, [limit])
        first, prompt1, second, prompt2 = seen
        self.assertNotIn("--resume", first)
        self.assertEqual(prompt1, "fix it")
        self.assertEqual(second[second.index("--resume") + 1], "s1")   # the same session, carried on
        self.assertEqual(prompt2, self.af.RESUME_PROMPT)

    def _limited_sessions(self, *runs):
        """`default_session` against a fake CLI that plays `runs` (each a list of stream events) in turn;
        a run past the last fails the test instead of hanging it. (result, argvs)."""
        runs, seen = iter(runs), []

        class Popen:
            def __init__(self, argv, **kw):
                seen.append(argv)
                self.stdin = mock.Mock()
                self.stdout = io.StringIO("".join(json.dumps(e) + "\n" for e in next(runs)))

            def wait(self):
                return 0

            def kill(self):
                pass
        with mock.patch.object(self.af, "resolve_claude_bin", return_value="claude"), \
                mock.patch.object(self.af.subprocess, "Popen", Popen), mock.patch("sys.stdout", io.StringIO()):
            return self.af.default_session("fix it", self.tmp, {}, main=self.main), seen

    #: A turn the API broke off, as the CLI wrote it to a session's transcript (`test_park.SERVER_ERROR_ROW`).
    BROKE = {**SERVER_ERROR_ROW, "session_id": "s1"}
    DONE = {"type": "result", "structured_output": {"tags": []}, "session_id": "s1", "total_cost_usd": 1.5}

    def test_a_session_an_api_error_stopped_resumes_itself_after_a_while(self):
        slept = []
        with mock.patch.object(self.af, "_sleep", slept.append):
            got, seen = self._limited_sessions([self.BROKE], [self.DONE])
        self.assertEqual(got, ({"tags": []}, 1.5, "s1", None))
        self.assertEqual(slept, [self.af.ERROR_BACKOFF])
        self.assertEqual(seen[1][seen[1].index("--resume") + 1], "s1")

    def test_an_api_error_that_keeps_coming_or_comes_near_the_deadline_fails_the_session(self):
        got, seen = self._limited_sessions(*[[self.BROKE]] * (self.af.MAX_ERROR_RESUMES + 1))
        self.assertIsNone(got[0])
        self.assertIn("session failed", got[3])
        self.assertEqual(len(seen), self.af.MAX_ERROR_RESUMES + 1)
        with mock.patch.object(self.af, "_deadline", time.time() + self.af.ERROR_BACKOFF / 2):
            _, seen = self._limited_sessions([self.BROKE])
        self.assertEqual(len(seen), 1)

    def test_a_failed_sessions_row_names_the_model_it_ran_on(self):
        failed = {"type": "result", "is_error": True, "subtype": "error_max_turns", "result": "", "session_id": "s1",
                  "modelUsage": {"claude-opus-5-5": {}}, "total_cost_usd": 0.1}
        self._limited_sessions([failed])
        self.assertEqual(self.af._failed_models["s1"], ["claude-opus-5-5"])

        def session(prompt, cwd, schema, **kw):
            return None, 0.1, "s1", "session failed (exit 0): x"
        self.af.work_one(self.record, self.record["bugs"][:1], main=self.main, out=io.StringIO(), session=session,
                         sh=self.sh(), auto_log=self.auto)
        self.assertEqual(self.last_tried()["fanout-b1"]["models"], ["claude-opus-5-5"])

    @unittest.skipUnless(os.name == "posix", "a shebang stand-in for `claude`; Windows: `taskkill /T` walks the tree")
    def test_a_timed_out_session_takes_its_children_with_it(self):
        # `Timer(proc.kill)` killed `claude` alone: the MCP servers and tools it started lived on
        pid_file = self.tmp / "child.pid"
        sleeper = f"import os, time; open({str(pid_file)!r}, 'w').write(str(os.getpid())); time.sleep(60)"
        fake = self.tmp / "claude"   # starts a child with pipes of its own (an MCP server), then hangs
        fake.write_text(f"#!{sys.executable}\nimport subprocess, sys, time\n"
                        f"subprocess.Popen([sys.executable, '-c', {sleeper!r}], stdin=subprocess.DEVNULL,"
                        " stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)\ntime.sleep(60)\n", encoding="utf-8")
        fake.chmod(0o755)
        t0 = time.monotonic()
        with mock.patch.object(self.af, "resolve_claude_bin", return_value=str(fake)), \
                mock.patch("sys.stdout", io.StringIO()):
            got = self.af.default_session("p", self.tmp, {}, main=self.main, timeout=2)
        self.assertEqual(got[3], "session failed: timed out after 2s")
        self.assertLess(time.monotonic() - t0, 20)
        for _ in range(50):   # the child may still be writing its pid when the kill lands
            if pid_file.is_file() and pid_file.read_text(encoding="utf-8"):
                break
            time.sleep(0.1)
        pid = int(pid_file.read_text(encoding="utf-8"))
        for _ in range(50):   # reparented to init, which reaps it a moment after the kill
            try:
                os.kill(pid, 0)
            except ProcessLookupError:
                break
            time.sleep(0.1)
        else:
            os.kill(pid, 9)
            self.fail(f"claude's child {pid} outlived the timeout")

    @unittest.skipUnless(os.name == "posix", "a shebang stand-in for the recital; Windows: `taskkill /T` walks the tree")
    def test_a_timed_out_command_takes_its_children_with_it(self):
        # `subprocess.run(timeout=)` killed the recital alone: its pytest, julia, mutmut and claude lived on
        pid_file = self.tmp / "child.pid"
        sleeper = f"import os, time; open({str(pid_file)!r}, 'w').write(str(os.getpid())); time.sleep(60)"
        fake = self.tmp / "recital"   # starts a child that keeps none of its pipes, then hangs
        fake.write_text(f"#!{sys.executable}\nimport subprocess, sys, time\n"
                        f"subprocess.Popen([sys.executable, '-c', {sleeper!r}], stdin=subprocess.DEVNULL,"
                        " stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)\ntime.sleep(60)\n", encoding="utf-8")
        fake.chmod(0o755)
        t0 = time.monotonic()
        with self.assertRaises(subprocess.TimeoutExpired):   # as before: the caller sees the timeout
            self.af.default_sh([str(fake)], self.tmp, input="diff", timeout=2)
        self.assertLess(time.monotonic() - t0, 20)
        for _ in range(50):   # the child may still be writing its pid when the kill lands
            if pid_file.is_file() and pid_file.read_text(encoding="utf-8"):
                break
            time.sleep(0.1)
        pid = int(pid_file.read_text(encoding="utf-8"))
        for _ in range(50):   # reparented to init, which reaps it a moment after the kill
            try:
                os.kill(pid, 0)
            except ProcessLookupError:
                break
            time.sleep(0.1)
        else:
            os.kill(pid, 9)
            self.fail(f"the command's child {pid} outlived the timeout")

    def test_an_unreadable_reset_stops_after_max_limit_waits_instead_of_waiting_for_days(self):
        # a weekly limit this code can't read: an hour's wait each time, so the old loop never stopped
        limit = "You've hit your weekly limit · resets in a while"
        run = [{"type": "system", "session_id": "s1"},
               {"type": "result", "is_error": True, "api_error_status": 429, "result": limit, "session_id": "s1"}]
        slept = []
        with mock.patch.object(self.af, "_sleep", slept.append), self.assertRaises(self.af.RateLimited) as e:
            self._limited_sessions(*[run] * (self.af.MAX_LIMIT_WAITS + 1))
        self.assertEqual(str(e.exception), limit)
        self.assertEqual(len(slept), self.af.MAX_LIMIT_WAITS)

    def test_the_streams_exact_reset_stops_a_weekly_limit_at_once(self):
        import datetime as dt
        # the CLI's text names no readable time; its refusal event says the limit lifts in 3 days
        lifts = int((dt.datetime.now(dt.timezone.utc) + dt.timedelta(days=3)).timestamp())
        run = [{"type": "system", "session_id": "s1"},
               {"type": "rate_limit_event", "rate_limit_info": {"status": "rejected", "resetsAt": lifts,
                                                                "rateLimitType": "seven_day"}},
               {"type": "result", "is_error": True, "api_error_status": 429, "result": "You've hit your weekly limit",
                "session_id": "s1"}]
        with mock.patch.object(self.af, "_sleep", side_effect=AssertionError("waited")), \
                self.assertRaises(self.af.RateLimited) as e:
            self._limited_sessions(run)
        self.assertEqual(str(e.exception), f"You've hit your weekly limit|{lifts}")
        # a refusal an hour off is waited out, to its epoch, and the session resumed
        soon = int((dt.datetime.now(dt.timezone.utc) + dt.timedelta(minutes=30)).timestamp())
        run[1] = {"type": "rate_limit_event", "rate_limit_info": {"status": "rejected", "resetsAt": soon}}
        ok = [{"type": "result", "structured_output": {"tags": []}, "session_id": "s1"}]
        slept = []
        with mock.patch.object(self.af, "_sleep", slept.append):
            got, seen = self._limited_sessions(run, ok)
        self.assertEqual(got[0], {"tags": []})
        self.assertEqual(len(slept), 1)
        self.assertAlmostEqual(slept[0], 31 * 60, delta=5)   # a minute past the stream's reset, not the 1h fallback
        self.assertIn("--resume", seen[1])

    def test_a_resumed_sessions_running_total_counts_each_dollar_once(self):
        self.af._session_totals.clear()
        self.assertEqual([round(self.af._new_cost("s", t), 2) for t in (6.72, 9.95, 11.02)], [6.72, 3.23, 1.07])
        self.assertAlmostEqual(sum(self.af._new_cost(sid, t) for sid, t in (("a", 2.0), ("b", 1.0), ("a", 2.5))), 3.5)
        self.assertEqual(self.af._new_cost(None, 0.4), 0.4)   # no id: nothing to subtract from

    def test_no_limit_wait_runs_past_the_runs_deadline(self):
        import datetime as dt
        zone = __import__("zoneinfo").ZoneInfo("Australia/Sydney")
        now = dt.datetime(2026, 12, 2, 4, 0, tzinfo=zone)
        slept = []
        with mock.patch.object(self.af, "_sleep", slept.append), mock.patch("sys.stdout", io.StringIO()):
            msg = "limit · resets 5:10am (Australia/Sydney)"
            self.assertFalse(self.af.wait_for_reset(msg, now=now, deadline=(now + dt.timedelta(minutes=45)).timestamp()))
            self.assertTrue(self.af.wait_for_reset(msg, now=now, deadline=(now + dt.timedelta(hours=2)).timestamp()))
            with mock.patch.object(self.af, "_deadline", (now + dt.timedelta(minutes=45)).timestamp()):
                self.assertFalse(self.af.wait_for_reset(msg, now=now))   # the run's `until` by default
        self.assertEqual(slept, [71 * 60])

    def test_waiting_out_the_limit(self):
        import datetime as dt
        zone = __import__("zoneinfo").ZoneInfo("Australia/Sydney")
        now = dt.datetime(2026, 10, 14, 13, 0, tzinfo=zone)
        slept = []
        with mock.patch.object(self.af, "_sleep", slept.append), mock.patch("sys.stdout", io.StringIO()) as out:
            self.assertTrue(self.af.wait_for_reset("limit · resets 2:20pm (Australia/Sydney)", now=now))
            self.assertFalse(self.af.wait_for_reset("limit · resets 11pm (Australia/Sydney)", now=now))   # 10h: stop
        self.assertEqual(slept, [81 * 60])   # one wait: to a minute past the reset
        self.assertIn("usage limit · resumes 14:21", out.getvalue())

    def test_a_session_without_a_result_fails(self):
        (answer, _, _, failed), _, _ = self.session({"type": "system"}, code=1)
        self.assertIsNone(answer)
        self.assertIn("exit 1", failed)
        # another error on stderr, or the agent's own prose about a rate limit: still an ordinary failure
        prose = {"type": "assistant", "message": {"model": "claude-opus-5-5", "content": [
            {"type": "text", "text": "You've hit your session limit, says the API."}]}}
        with mock.patch.object(self.af, "wait_for_reset", side_effect=AssertionError("waited")):
            (answer, _, _, failed), _, _ = self.session(prose, code=1, stderr="Prompt is too long\n")
        self.assertIsNone(answer)
        self.assertIn("exit 1", failed)

    def test_a_session_the_cli_aborts_on_the_limit_without_a_result_is_limited(self):
        limit = "You've hit your session limit · resets 12:10am (Australia/Sydney)"
        synthetic = {"type": "assistant", "session_id": "s1", "message": {
            "model": "<synthetic>", "content": [{"type": "text", "text": limit}]}}
        for events, stderr in ((({"type": "system", "session_id": "s1"},), f"{limit}\n"),
                               (({"type": "system", "session_id": "s1"}, synthetic), "")):
            waited = []
            with mock.patch.object(self.af, "wait_for_reset", lambda m, **kw: waited.append(m) or False):
                with self.assertRaises(self.af.RateLimited) as e:
                    self.session(*events, code=1, stderr=stderr)
            self.assertEqual(waited, [limit])   # waited on, not logged as a failure
            self.assertEqual(str(e.exception), limit)

    def test_the_progress_line(self):
        tty = mock.Mock(isatty=lambda: True)
        p = self.af.Progress("agent fixing", out=tty, cwd=pathlib.Path("/w"))
        plain = lambda line: _ANSI_RE.sub("", line)   # noqa: E731
        self.assertRegex(plain(p.line(0)), r"^  ⠋ agent fixing · 0\.\ds$")
        p.event({"message": {"content": [{"type": "tool_use", "name": "Bash", "input": {"command": "pixi run test-py\nx"}}]}})
        self.assertTrue(plain(p.line(1)).endswith("· 1 tool call · Bash pixi run test-py"))
        self.assertIn("\x1b[", p.line(1))   # a terminal gets colour
        self.assertEqual(tty.write.call_count, 0)   # nothing until entered

    def test_a_tool_call_drops_the_worktree_path(self):
        w = pathlib.Path("/h/cecelia-fix-x")
        self.assertEqual(self.af.describe_call("Bash", {"command": f"cd {w}; grep -n a {w}/b.py"}, w), "Bash grep -n a b.py")
        self.assertEqual(self.af.describe_call("Bash", {"command": f"cd {w}/frontend && npx vitest"}, w),
                         "Bash cd frontend && npx vitest")
        self.assertEqual(self.af.describe_call("Read", {"file_path": f"{w}/app/a.jl"}, w), "Read app/a.jl")

    def test_outcome_rows_wrap_under_the_reason_and_stop_at_two_lines(self):
        long = "Real: " + "word " * 60 + ". A second sentence that never shows."
        rows = self.af.outcome_rows([("fanout-1", "left", long), ("conv-22", "not_real", "Already fixed.")],
                                    use_colour=False)
        self.assertEqual(rows[0][:30], "    left      fanout-1  Real: ")
        self.assertTrue(rows[1].startswith(" " * 24) and rows[1].endswith(" …"))
        self.assertEqual(rows[2], "    not real  conv-22   Already fixed.")

    def test_the_agent_env_holds_no_token(self):
        with mock.patch.dict(self.af.os.environ, {"GH_TOKEN": "t", "GITHUB_TOKEN": "t", "DBUS_SESSION_BUS_ADDRESS": "b"}):
            env = self.af.agent_sandbox.agent_env()
        self.assertFalse({"GH_TOKEN", "GITHUB_TOKEN", "DBUS_SESSION_BUS_ADDRESS"} & env.keys())

    def test_the_sessions_commit_hook_leaves_the_exec_surface_as_it_was(self):
        """The session's PreToolUse hook (`check_commit_recital.py`) loads `claude_attribution.py`; run
        with the agent's env, it must not write a `__pycache__` the fence then reads as the agent's."""
        tree = pathlib.Path(self.enterContext(tempfile.TemporaryDirectory()))
        shutil.copytree(_REPO / ".claude" / "hooks", tree / ".claude" / "hooks",
                        ignore=shutil.ignore_patterns("__pycache__"))
        before = self.af.snapshot(tree)
        with mock.patch.dict(self.af.os.environ, {}, clear=False) as env:
            env.pop("PYTHONDONTWRITEBYTECODE", None)
            agent = self.af.agent_sandbox.agent_env()
        subprocess.run([sys.executable, str(tree / ".claude" / "hooks" / "check_commit_recital.py")],
                       input=json.dumps({"tool_name": "Bash", "tool_input": {"command": "git commit -m x"}}),
                       cwd=str(tree), env={**agent, "CLAUDE_PROJECT_DIR": str(tree)}, capture_output=True,
                       text=True, encoding="utf-8", timeout=60)
        self.assertEqual(self.af.snapshot(tree), before)

    def test_an_unattended_run_writes_no_bytecode_from_anything_it_starts(self):
        """Recital's reviewers run in the worktree with the run's own env, not `agent_env`."""
        with mock.patch.dict(self.af.os.environ, {}, clear=False) as env, \
                mock.patch.object(sys, "stdout", sys.stdout), mock.patch.object(sys, "stderr", sys.stderr), \
                mock.patch("signal.signal"):
            env.pop("PYTHONDONTWRITEBYTECODE", None)
            self.af.unattended(name="t")
            self.assertEqual(self.af.os.environ.get("PYTHONDONTWRITEBYTECODE"), "1")

    def test_protected_paths(self):
        for p in (".github/workflows/ci.yml", ".githooks/commit-msg", ".claude/settings.json", "pixi.toml",
                  "app/CLAUDE.md", "scripts/judge/auto_fix.py", "scripts/judge/deps_fix.py"):
            self.assertTrue(self.af.protected(p), p)
        for p in ("scripts/judge/review.py", "app/src/a.jl", "app/CLAUDE.md.bak"):
            self.assertFalse(self.af.protected(p), p)


class WorkTest(_AutoFixture):
    def test_a_fix_is_committed_with_its_tags_pushed_and_opened_as_a_pr(self):
        stamp = {"model": "claude-sonnet-5-5", "version": "2.1.312", "session": "sid-1"}
        with mock.patch.object(self.af, "session_stamp", lambda sid: stamp if sid == "sid-1" else {}):
            spent, out = self.work(_answer(visual=True), {"tags": ["[fanout-x1: fixed_pre_commit]"]})
        self.assertEqual(spent, 3.0)
        firsts = [c[:3] for c in self.calls]
        self.assertEqual(firsts[:2], [["git", "branch", "--list"], ["pixi", "run", "bootstrap-worktree"]])
        self.assertIn(["pixi", "run", "recital"], firsts)
        self.assertEqual(self.prompts[1][1], "sid-1")   # tagging resumes the fix session
        self.assertIn(RECITAL.strip(), self.prompts[1][0])
        msg = self.messages[0]
        for part in ("fix(a): b", "fanout-b1", "Fixes #1", "[fanout-x1: fixed_pre_commit]", "_Recital stamp:",
                     "Co-Authored-By: Claude Sonnet 5.5 <", "Claude-Model: claude-sonnet-5-5",
                     "Claude-Session: sid-1"):
            self.assertIn(part, msg)   # the fix session's own model, never a pinned name
        create = next(c for c in self.calls if c[:3] == ["gh", "pr", "create"])
        self.assertNotIn("--draft", create)   # a normal PR; its comment says to look first
        body = next(m for m in self.bodies)
        self.assertNotIn("before you merge", body)   # the squash merge would keep it on main
        self.assertEqual(len(self.notes), 1)
        self.assertIn("written by Claude Code (Claude Sonnet 5.5)", self.notes[0])
        self.assertIn("Changes what is drawn on screen", self.notes[0])
        self.assertIn("- Fixes #1: **fixed** — because", body)   # merging it closes the issue
        self.assertIn("· claude-sonnet-5-5 · Claude Code 2.1.312", body)
        self.assertFalse(any(c[:3] == ["gh", "pr", "merge"] for c in self.calls))
        # git never runs the worktree's hooks or fsmonitor; the recital reads the diff we staged
        self.assertEqual(self.git_c, {"core.fsmonitor", "core.hooksPath", "cecelia.nightFix"})
        self.assertEqual(self.recital_input, "")
        self.assertEqual(self.github.writes(), [])   # the PR says it
        self.assertEqual(self.last_tried()["fanout-b1"]["outcome"], "fixed")
        self.assertIn("→ PR https://github.com/o/r/pull/9 · changes what is drawn: look first", out)

    def test_not_real_commits_nothing_removes_the_worktree_and_shows_on_the_card(self):
        _, out = self.work(_answer("not_real"))
        self.assertIn("not real  fanout-b1  because", out)
        self.assertIn("nothing fixed: no PR", out)
        self.assertFalse(any(c[:2] in (["git", "commit"], ["git", "push"]) for c in self.calls))
        self.assertIn(["remove_worktree", str(self.main.parent / "cecelia-fix-fanout-b1")], self.calls)
        self.assertIn("not real. because", self.github.comments[1][-1])
        card = "\n".join(self.rv.describe({**self.record, "tried": self.last_tried()}, {"kind": "work", "ref": "#1"}, use_colour=False))
        self.assertIn("not real: because", card)

    def test_recital_runs_again_while_acting_on_it_changes_the_diff(self):
        tags = lambda t: {"tags": [t]}   # noqa: E731
        _, out = self.work(_answer(), tags("[fanout-x1: fixed_pre_commit]"), tags("[fanout-x2: fixed_pre_commit]"),
                           tags("[fanout-x1: fixed_pre_commit]"), diff=["d1", "d2", "d3", "d3"])
        recitals = [c for c in self.calls if c[:3] == ["pixi", "run", "recital"]]
        self.assertEqual(len(recitals), 3)   # d1, then d2 and d3 after the agent changed it; d3 again: done
        self.assertIn("✓ recital · round 3", out)
        self.assertIn("round 2, after your changes", self.prompts[2][0])
        msg = self.messages[0]
        self.assertEqual(msg.count("[fanout-x1: fixed_pre_commit]"), 1)   # every round's tags, once
        self.assertIn("[fanout-x2: fixed_pre_commit]", msg)

    def test_a_slug_tagged_again_in_a_later_round_keeps_only_that_rounds_outcome(self):
        # the commit hook refuses a slug twice ("the same finding cannot have two outcomes")
        tags = lambda t: {"tags": [t]}   # noqa: E731
        self.work(_answer(), tags("[tv-0000aaaa: false_positive: refactor]"), tags("[tv-0000aaaa: fixed_pre_commit]"),
                  diff=["d1", "d2", "d2"])
        msg = self.messages[0]
        self.assertEqual(msg.count("[tv-0000aaaa:"), 1)
        self.assertIn("[tv-0000aaaa: fixed_pre_commit]", msg)

    def test_a_fix_the_agent_undoes_after_the_recital_is_left_with_why_not_a_failed_recital(self):
        # the review showed the fix wrong and the agent reverted it: nothing to review again or commit
        _, out = self.work(_answer(), {"tags": ["[result-x: dropped_no_action: reverted, needs a decision]"]},
                           diff=["d1", ""])
        recitals = [c for c in self.calls if c[:3] == ["pixi", "run", "recital"]]
        self.assertEqual(len(recitals), 1)
        self.assertFalse(any(c[:2] == ["git", "commit"] for c in self.calls))
        row = self.last_tried()["fanout-b1"]
        self.assertEqual(row["outcome"], "left")
        self.assertEqual(row["reason"], "It undid its fix after recital round 1: "
                                        "[result-x: dropped_no_action: reverted, needs a decision]")
        self.assertNotIn("tree", row)   # nothing left to work in
        self.assertIn("undid its fix after recital round 1: no PR, worktree removed", out)

    def test_every_round_tells_recital_its_diff_is_the_staged_one(self):
        # so rounds 2+ review only the change since the last, not the whole fix again
        self.work(_answer(), {"tags": []}, {"tags": []}, diff=["d1", "d2"])
        recitals = [c for c in self.calls if c[:3] == ["pixi", "run", "recital"]]
        self.assertEqual(recitals, [["pixi", "run", "recital", "--stdin", "--staged"]] * 2)

    def test_a_repeat_round_asks_for_the_same_tag_on_a_finding_already_answered(self):
        # its body opens with the earlier findings, and the last tag of a slug is the one committed
        self.assertNotIn("same tag again", self.af.tags_brief("body", 1))
        self.assertIn("same tag again", self.af.tags_brief("body", 2))

    def test_a_diff_that_never_settles_is_left_for_a_later_run(self):
        rounds = self.af.RECITAL_ROUNDS
        _, out = self.work(_answer(), *[{"tags": []}] * rounds, diff=[f"d{i}" for i in range(rounds + 2)])
        self.assertFalse(any(c[:2] == ["git", "commit"] for c in self.calls))
        self.assertIn(f"its diff still changed after {rounds} recital rounds", out)
        self.assertEqual(self.last_tried()["fanout-b1"]["stage"], "recital")
        self.assertIn("a later --auto run goes on in cecelia-fix-fanout-b1", out)
        shutil.rmtree(self.main.parent / "cecelia-fix-fanout-b1", ignore_errors=True)

    def test_a_session_past_its_dollar_cap_starts_no_further_recital_round(self):
        # each call costs 1.5: the fix and round 1's tagging reach the 3.0 cap
        with mock.patch.object(self.af, "BUNDLE_USD", 3.0):
            _, out = self.work(_answer(), *[{"tags": []}] * 3, diff=[f"d{i}" for i in range(6)])
        self.assertFalse(any(c[:2] == ["git", "commit"] for c in self.calls))
        self.assertEqual(len([c for c in self.calls if c[:3] == ["pixi", "run", "recital"]]), 1)
        self.assertIn("its diff still changed after recital round 1, and the session has spent $3.00 (cap $3)", out)
        shutil.rmtree(self.main.parent / "cecelia-fix-fanout-b1", ignore_errors=True)

    def limited(self, *answers):
        """`session` that answers `answers`, then hits the usage limit."""
        inner = self.session(*answers)
        it = iter(answers)

        def run(prompt, cwd, schema, **kw):
            if next(it, None) is None:
                raise self.af.RateLimited("You've hit your limit · resets 1:40am")
            return inner(prompt, cwd, schema, **kw)
        return run

    def test_a_usage_limit_during_the_fix_starts_the_bundle_afresh_next_run(self):
        out = io.StringIO()
        with self.assertRaises(self.af.RateLimited):
            self.af.work_one(self.record, [self.record["bugs"][0]], main=self.main, out=out,
                             session=self.limited(), sh=self.sh(), auto_log=self.auto)
        self.assertIn(["remove_worktree", str(self.main.parent / "cecelia-fix-fanout-b1")], self.calls)
        self.assertEqual(self.last_tried(), {})   # no attempt counted
        self.assertEqual(len(self.taken()), 1)
        self.assertIn("usage limit during the fix", out.getvalue())

    def test_a_usage_limit_after_the_fix_keeps_it_for_a_later_run(self):
        tree = self.main.parent / "cecelia-fix-fanout-b1"
        out = io.StringIO()
        session = self.limited(_answer())

        def touched(prompt, cwd, schema, **kw):
            (cwd / "a.py").parent.mkdir(parents=True, exist_ok=True)
            (cwd / "a.py").write_text("x", encoding="utf-8")
            return session(prompt, cwd, schema, **kw)
        with self.assertRaises(self.af.RateLimited):
            self.af.work_one(self.record, [self.record["bugs"][0]], main=self.main, out=out,
                             session=touched, sh=self.sh(), auto_log=self.auto)
        row = self.last_tried()["fanout-b1"]
        self.assertEqual((row["outcome"], row["tree"], row["stage"]), ("left", str(tree), "recital"))
        self.assertIn("a later --auto run goes on in cecelia-fix-fanout-b1", out.getvalue())
        self.assertFalse(any(c[:2] == ["git", "commit"] for c in self.calls))
        shutil.rmtree(tree)

    def test_a_finding_quoting_the_error_marker_is_not_a_reviewer_error(self):
        # a clean recital whose finding names the marker (a diff touching this code): it commits as usual
        quoting = RECITAL.replace("_Recital stamp:", "- **auto_fix.py:756** — reads `> **RECITAL SCRIPT ERROR**` "
                                  "[**plausible**]\n\n_Recital stamp:", 1)
        with mock.patch(f"{__name__}.RECITAL", quoting):
            _, out = self.work(_answer(), {"tags": ["[fanout-x1: fixed_pre_commit]"]})
        self.assertNotIn("reviewers errored", out)
        self.assertTrue(any(c[:2] == ["git", "commit"] for c in self.calls))

    def test_a_recital_whose_reviewers_errored_commits_nothing(self):
        # the other reviewer's finding quotes a limit's wording: only the error itself says whether it was one
        errored = ("_Fanout audit (evidence):_\n\n> **RECITAL SCRIPT ERROR** — claude exited 1; stdout:\n"
                   "{}\n\n_Fanout audit: not run — the reviewer errored_\n\n_Convention check (evidence):_\n\n"
                   "- **claude_cli.py:44** — now matches \"You've hit your session limit · resets 1:40am\" "
                   "[**should reuse**]\n\n_Recital stamp: fix-fanout-b1@aaaaaaaaaaaa_\n")
        tree = self.main.parent / "cecelia-fix-fanout-b1"
        for text, raises in (("boom", False), ("You've hit your session limit · resets 2:20pm", True)):
            with self.subTest(raises=raises), mock.patch(f"{__name__}.RECITAL", errored.format(text)), \
                    mock.patch.object(self.af, "wait_for_reset", return_value=False):   # a weekly limit: no wait
                self.calls.clear()
                out = io.StringIO()
                run = lambda: self.af.work_one(self.record, [self.record["bugs"][0]], main=self.main, out=out,   # noqa: E731
                                               session=self.session(_answer()), sh=self.sh(),
                                               auto_log=self.auto)
                if raises:
                    self.assertRaises(self.af.RateLimited, run)
                else:
                    run()
                self.assertFalse(any(c[:2] == ["git", "commit"] for c in self.calls))
                self.assertEqual(len(self.prompts), 1)   # the agent never acted on it
                self.assertIn("recital's reviewers errored" + (" on the usage limit" if raises else ""), out.getvalue())
                self.assertEqual(self.last_tried()["fanout-b1"]["tree"], str(tree))
                shutil.rmtree(tree, ignore_errors=True)

    def test_a_recital_cut_off_by_the_limit_waits_and_runs_again(self):
        limited = ("_Fanout audit (evidence):_\n\n> **RECITAL SCRIPT ERROR** — claude exited 1; stdout:\n"
                   "You've hit your session limit · resets 2:20pm\n\n_Recital stamp: fix-fanout-b1@aaaaaaaaaaaa_\n")
        bodies = iter([limited, RECITAL])
        inner = self.sh()

        def sh(argv, cwd, **kw):
            done = inner(argv, cwd, **kw)
            if len(argv) > 1 and pathlib.Path(argv[1]).name == "recital.py":
                done = subprocess.CompletedProcess(argv, 0, next(bodies), "")
            return done
        out = io.StringIO()
        with mock.patch.object(self.af, "wait_for_reset", return_value=True) as wait:
            self.af.work_one(self.record, [self.record["bugs"][0]], main=self.main, out=out,
                             session=self.session(_answer(), {"tags": []}), sh=sh, auto_log=self.auto)
        self.assertEqual(wait.call_count, 1)
        self.assertEqual(len([c for c in self.calls if c[:3] == ["pixi", "run", "recital"]]), 2)
        self.assertTrue(any(c[:2] == ["git", "commit"] for c in self.calls))
        self.assertIn("→ PR https://github.com/o/r/pull/9", out.getvalue())

    def test_a_recital_a_passing_api_error_cut_off_runs_again(self):
        broken = ("_Fanout audit (evidence):_\n\n> **RECITAL SCRIPT ERROR** — claude exited 1; stdout:\n"
                  "API Error: 529 Overloaded\n\n_Recital stamp: fix-fanout-b1@aaaaaaaaaaaa_\n")
        bodies, inner, slept = iter([broken, RECITAL]), self.sh(), []

        def sh(argv, cwd, **kw):
            done = inner(argv, cwd, **kw)
            if len(argv) > 1 and pathlib.Path(argv[1]).name == "recital.py":
                done = subprocess.CompletedProcess(argv, 0, next(bodies), "")
            return done
        with mock.patch.object(self.af, "_sleep", slept.append):
            self.af.work_one(self.record, [self.record["bugs"][0]], main=self.main, out=io.StringIO(),
                             session=self.session(_answer(), {"tags": []}), sh=sh, auto_log=self.auto)
        self.assertEqual(slept.count(self.af.ERROR_BACKOFF), 1)
        self.assertTrue(any(c[:2] == ["git", "commit"] for c in self.calls))

    def test_a_recital_the_limit_keeps_cutting_off_stops_after_max_limit_waits(self):
        limited = ("_Fanout audit (evidence):_\n\n> **RECITAL SCRIPT ERROR** — claude exited 1; stdout:\n"
                   "You've hit your weekly limit\n\n_Recital stamp: fix-fanout-b1@aaaaaaaaaaaa_\n")
        inner, runs = self.sh(), []

        def sh(argv, cwd, **kw):
            done = inner(argv, cwd, **kw)
            if len(argv) > 1 and pathlib.Path(argv[1]).name == "recital.py":
                runs.append(argv)
                if len(runs) > self.af.MAX_LIMIT_WAITS + 1:
                    raise AssertionError("recital run again past MAX_LIMIT_WAITS")
                done = subprocess.CompletedProcess(argv, 0, limited, "")
            return done
        with mock.patch.object(self.af, "wait_for_reset", return_value=True) as wait, \
                self.assertRaises(self.af.RateLimited):
            self.af.work_one(self.record, [self.record["bugs"][0]], main=self.main, out=io.StringIO(),
                             session=self.session(_answer(), {"tags": []}), sh=sh, auto_log=self.auto)
        self.assertEqual(wait.call_count, self.af.MAX_LIMIT_WAITS)
        self.assertEqual(len(runs), self.af.MAX_LIMIT_WAITS + 1)

    RED = {"statusCheckRollup": [_check("py", "FAILURE", job=7), _check("julia")], "mergeable": "MERGEABLE"}

    def test_red_ci_goes_back_to_the_agent_with_its_log_and_the_fix_is_shipped(self):
        self.views = [self.RED, GREEN]
        _, out = self.work(_answer(), {"tags": []},
                           {"outcome": "fixed", "title": "fix(test): seed the fixture", "summary": "The fixture needed a seed."},
                           {"tags": ["[fanout-x9: fixed_pre_commit]"]})
        self.assertIn(["gh", "api", "repos/{owner}/{repo}/actions/jobs/7/logs"], self.calls)
        self.assertIn("CI failed: py", self.prompts[2][0])
        self.assertEqual(self.prompts[2][1], "sid-1")   # the same session
        self.assertEqual(len(self.messages), 2)   # the fix, then the CI fix, each through recital
        self.assertTrue(self.messages[1].startswith("fix(test): seed the fixture\n"))   # the agent's subject
        self.assertIn("[fanout-x9: fixed_pre_commit]", self.messages[1])
        self.assertIn("green and mergeable: https://github.com/o/r/pull/9", out)

    def test_the_pr_says_each_bug_once_in_one_sentence(self):
        long = {**_answer(), "bugs": [{"key": "fanout-b1", "outcome": "fixed", "reason": "Bars stop at the axis, e.g. at 10. " + "More detail. " * 60}]}
        self.work(long, {"tags": []})
        self.assertIn("- Fixes #1: **fixed** — Bars stop at the axis, e.g. at 10.\n", self.bodies[0])
        self.assertNotIn("More detail", self.bodies[0])
        self.assertNotIn("What broke", self.bodies[0])      # the summary is the commit's
        self.assertIn("What broke", self.messages[0])
        self.assertEqual(len(self.af.said_once("word " * 90).split()), self.af.SAID_WORDS + 1)   # and the ellipsis

    def test_a_review_round_that_changes_the_fix_changes_what_it_says(self):
        self.work(_answer(), {"tags": [], "new_title": "fix(a): c", "new_summary": "Now in Python.",
                              "new_visual": True,
                              "new_reasons": [{"key": "#1", "outcome": "fixed", "reason": "Fixed another way."}]}, {"tags": []}, diff=["d1", "d2", "d2"])
        self.assertTrue(self.messages[0].startswith("fix(a): c\n\nNow in Python."))
        self.assertIn("**fixed** — Fixed another way.", self.bodies[0])
        self.assertIn("Changes what is drawn on screen", self.notes[0])
        create = next(c for c in self.calls if c[:3] == ["gh", "pr", "create"])
        self.assertIn("fix(a): c", create)

    def test_a_ci_repair_rewrites_the_open_pr_only_when_it_says_something_new(self):
        for new, edits in (({}, 0), ({"new_reasons": [{"key": "fanout-b1", "outcome": "fixed", "reason": "Seeded too."}]}, 1)):
            with self.subTest(new=new):
                self.setUp()
                self.views = [self.RED, GREEN]
                self.work(_answer(), {"tags": []}, {"outcome": "fixed", "title": "fix(test): seed", "summary": "A seed.", **new},
                          {"tags": []})
                edit = [c for c in self.calls if c[:2] == ["gh", "api"] and "PATCH" in c]
                self.assertEqual(len(edit), edits)
                if edits:
                    self.assertEqual(edit[0][2], "repos/{owner}/{repo}/pulls/9")
                    self.assertIn("**fixed** — Seeded too.", self.bodies[-1])
                    self.assertNotIn("title=", " ".join(edit[0]))   # the repair's title is its commit's, not the PR's

    def test_a_fix_undone_later_goes_back_to_the_owner_instead_of_closing_its_issue(self):
        left = {"new_reasons": [{"key": "fanout-b1", "outcome": "left", "reason": "It was wrong."}]}
        _, out = self.work(_answer(), {"tags": [], **left}, diff="d1")   # by a review round, with other edits left
        self.assertIn("none of its bugs fixed", out)
        self.assertFalse(any(c[:2] == ["git", "commit"] for c in self.calls))
        self.setUp()
        self.views = [self.RED, GREEN]
        _, out = self.work(_answer(), {"tags": []}, {"outcome": "fixed", "title": "fix: ci", "summary": "s"}, {"tags": [], **left})
        self.assertIn("none of its bugs fixed", out)
        self.assertIn("undid the fix of fanout-b1", out)
        self.assertIn("A follow-up undid this fix", self.last_tried()["fanout-b1"]["reason"])
        self.assertIn("**left** — It was wrong.", self.bodies[-1])   # the squash merge takes the PR's text
        self.assertNotIn("Fixes #", self.bodies[-1])
        self.assertIn("A follow-up undid the fix of fanout-b1: read this before you merge it", self.notes[-1])
        self.assertEqual(sum(c[:2] == ["git", "commit"] for c in self.calls), 1)   # the repair isn't committed
        self.setUp()   # a conflict repair has no review round
        self.views, self.conflicted = [{**GREEN, "mergeable": "CONFLICTING"}, GREEN], "a.py\n"
        _, out = self.work(_answer(), {"tags": []}, {"outcome": "fixed", "title": "", "summary": "s", **left}, fail=("merge",))
        self.assertIn("undid the fix of fanout-b1", out)
        self.assertIn("A follow-up undid this fix", self.last_tried()["fanout-b1"]["reason"])   # what the owner's queue shows
        self.assertFalse(any(c[:3] == ["gh", "pr", "merge"] for c in self.calls))

    def test_a_fix_a_review_round_undid_no_longer_closes_its_issue(self):
        undone = self.af.updated(_answer(), {"new_reasons": [{"key": "fanout-b1", "outcome": "left", "reason": "It was wrong."}]},
                                 lambda a: a)
        bugs = [self.record["bugs"][0]]
        for text in (self.af.commit_message(self.record, bugs, undone, [], RECITAL), self.af.pr_body(self.record, bugs, undone)):
            self.assertNotIn("Fixes #1", text)
        self.assertEqual(self.af.updated(_answer(), None, lambda a: a), _answer())

    def test_the_log_excerpt_is_what_led_to_the_error(self):
        log = "\n".join([f"2026-10-13T22:44:{i:02d}.0Z line {i}" for i in range(300)]
                        + ["2026-10-13T22:46:58.8Z FAILED (failures=1)", "2026-10-13T22:47:00.6Z ##[error]Process completed",
                           "2026-10-13T22:47:02.5Z Cleaning up orphan processes"] + ["x"] * 50)
        got = self.af.log_excerpt(log, lines=5).splitlines()
        self.assertEqual(got[:5], ["line 296", "line 297", "line 298", "line 299", "FAILED (failures=1)"])
        self.assertIn("##[error]Process completed", got)
        self.assertEqual(self.af.log_excerpt("a\nb\nc", lines=2), "b\nc")   # no error line: the tail

    def test_the_checks_of_a_commit_not_yet_on_the_pr_are_not_read(self):
        # just after a push GitHub still shows the last head, and its failed checks
        stale = {**self.RED, "headRefOid": "a" * 40}
        self.views = [stale, stale, {**GREEN, "headRefOid": self.head}]
        _, out = self.work(_answer(), {"tags": []})
        self.assertEqual(len(self.prompts), 2)   # no CI round: the red belonged to another commit
        self.assertIn("green and mergeable", out)

    def test_a_ci_follow_up_that_changes_nothing_isnt_shipped(self):
        self.views, self.porcelain = [self.RED, GREEN], ""
        _, out = self.work(_answer(), {"tags": []}, {"outcome": "fixed", "title": "", "summary": "Already fixed."})
        self.assertEqual(len(self.messages), 1)
        self.assertEqual(len([c for c in self.calls if c[:3] == ["pixi", "run", "recital"]]), 1)
        self.assertIn("the agent changed nothing: Already fixed.", out)
        self.assertIn("green and mergeable", out)

    def test_a_job_github_lost_is_re_run_without_an_agent(self):
        self.views, self.blob = [self.RED, GREEN], True
        _, out = self.work(_answer(), {"tags": []})
        self.assertEqual(len(self.prompts), 2)   # the fix and its tags: no CI session
        self.assertIn(["gh", "run", "rerun", "5", "--failed"], self.calls)
        self.assertIn("GitHub couldn't run py (no test ran): re-running them, no agent", out)
        self.assertIn("green and mergeable", out)

    def test_a_job_github_keeps_losing_leaves_the_pr_for_a_later_re_check_not_the_owner(self):
        self.views, self.blob = [self.RED], True
        tree = self.main.parent / "cecelia-fix-fanout-b1"
        _, out = self.work(_answer(), {"tags": []}, touch="a.py")
        self.assertEqual(len(self.prompts), 2)
        self.assertEqual(sum(c[:3] == ["gh", "run", "rerun"] for c in self.calls), self.af.INFRA_RERUNS)
        self.assertIn(f"CI couldn't run on https://github.com/o/r/pull/9 after {self.af.INFRA_RERUNS} re-run(s)", out)
        row = self.last_tried()["fanout-b1"]
        self.assertEqual((row["outcome"], row["stage"], row["pr_url"]), ("left", "ci-infra", "https://github.com/o/r/pull/9"))
        shutil.rmtree(tree)

    def test_a_job_nothing_re_checks_goes_back_as_an_ordinary_pr_stop(self):
        # judge-deps shares the CI loop, but no later run looks at its PRs again
        self.views, self.blob = [self.RED], True
        real = self.af.bug_job
        with mock.patch.object(self.af, "bug_job", lambda *a, **kw: real(*a, **kw)._replace(rechecks=False)):
            _, out = self.work(_answer(), {"tags": []}, touch="a.py")
        self.assertNotIn("the next run checks the PR again", out)
        self.assertEqual(self.last_tried()["fanout-b1"]["stage"], "pr")
        shutil.rmtree(self.main.parent / "cecelia-fix-fanout-b1", ignore_errors=True)

    def test_a_real_failure_beside_a_lost_job_still_goes_to_the_agent(self):
        self.views = [{"statusCheckRollup": [_check("py", "FAILURE", job=7), _check("mac", "FAILURE")],
                       "mergeable": "MERGEABLE"}, GREEN]
        self.blob = True   # py's log is lost, but `mac` is no Actions job: nothing says it never ran
        _, out = self.work(_answer(), {"tags": []}, {"outcome": "unrelated", "title": "", "summary": "Flaky."})
        self.assertEqual(len(self.prompts), 3)
        self.assertIn("green and mergeable", out)

    def test_a_pr_create_github_fails_is_tried_again(self):
        self.create_down = 1
        _, out = self.work(_answer(), {"tags": []})
        self.assertEqual(sum(c[:3] == ["gh", "pr", "create"] for c in self.calls), 2)
        self.assertIn("green and mergeable: https://github.com/o/r/pull/9", out)

    def test_a_pr_github_opened_despite_the_error_is_taken_not_opened_twice(self):
        self.create_down, self.made = 1, "https://github.com/o/r/pull/12\n"
        _, out = self.work(_answer(), {"tags": []})
        self.assertEqual(sum(c[:3] == ["gh", "pr", "create"] for c in self.calls), 1)
        self.assertIn("green and mergeable: https://github.com/o/r/pull/12", out)

    def test_an_unrelated_failure_is_re_run_once_not_changed(self):
        self.views = [self.RED, GREEN]
        _, out = self.work(_answer(), {"tags": []}, {"outcome": "unrelated", "title": "", "summary": "A runner timeout."})
        self.assertIn(["gh", "run", "rerun", "5", "--failed"], self.calls)
        self.assertEqual(len(self.messages), 1)
        self.assertIn("green and mergeable", out)

    def test_a_conflict_with_main_is_merged_and_resolved_by_the_agent(self):
        self.views, self.conflicted = [{"statusCheckRollup": [], "mergeable": "CONFLICTING"}, GREEN], "a.py\n"
        _, out = self.work(_answer(), {"tags": []}, {"outcome": "fixed", "title": "", "summary": "Kept both imports."},
                           fail=("merge",), touch="a.py")
        self.assertIn(["git", "merge", "--no-edit", "origin/main"], self.calls)
        self.assertIn("`a.py`", self.prompts[2][0])   # the conflicted files
        self.assertIn(["git", "commit", "--no-edit"], self.calls)   # the merge commit
        self.assertIn("green and mergeable", out)
        shutil.rmtree(self.main.parent / "cecelia-fix-fanout-b1", ignore_errors=True)

    def test_a_resolution_that_strays_beyond_the_conflicted_files_is_not_committed(self):
        # a merge commit skips recital: the agent may touch only what conflicted
        self.views, self.conflicted = [{"statusCheckRollup": [], "mergeable": "CONFLICTING"}], "a.py\n"
        self.unstaged = "a.py\nb.py\n"
        _, out = self.work(_answer(), {"tags": []}, {"outcome": "fixed", "title": "", "summary": "Resolved."},
                           fail=("merge",), touch="a.py")
        self.assertNotIn(["git", "commit", "--no-edit"], self.calls)
        self.assertIn(["git", "merge", "--abort"], self.calls)
        self.assertIn("it touched b.py", out)
        row = self.last_tried()["fanout-b1"]
        self.assertEqual((row["stage"], row["pr_url"]), ("pr", "https://github.com/o/r/pull/9"))   # any stop after the PR
        brief = self.rv.fix_brief(self.record, self.record["bugs"][0])
        self.assertIn("Its PR: https://github.com/o/r/pull/9", brief)
        self.assertTrue(row["reason"].startswith("Stopped at its PR https://github.com/o/r/pull/9: resolving"))
        shutil.rmtree(self.main.parent / "cecelia-fix-fanout-b1", ignore_errors=True)

    def test_a_weekly_limit_while_fixing_ci_leaves_the_pr_for_the_next_run(self):
        self.views = [self.RED]
        tree = self.main.parent / "cecelia-fix-fanout-b1"
        session = self.limited(_answer(), {"tags": []})

        def touched(prompt, cwd, schema, **kw):
            (cwd / "a.py").parent.mkdir(parents=True, exist_ok=True)
            (cwd / "a.py").write_text("x", encoding="utf-8")
            return session(prompt, cwd, schema, **kw)
        out = io.StringIO()
        with self.assertRaises(self.af.RateLimited):
            self.af.work_one(self.record, [self.record["bugs"][0]], main=self.main, out=out, session=touched,
                             sh=self.sh(), auto_log=self.auto)
        row = self.last_tried()["fanout-b1"]
        # stage `limit`, not `pr`: its fix is done, so the next run goes on from the PR (`resume_at_pr`)
        self.assertEqual((row["outcome"], row["stage"], row["tree"]), ("left", "limit", str(tree)))
        self.assertIn("usage limit while fixing CI", out.getvalue())
        self.assertIn("the next --auto run goes on from https://github.com/o/r/pull/9", out.getvalue())
        self.assertNotIn("back in your judge-review queue", out.getvalue())
        self.assertEqual(self.af.resumable_at_pr(self.record, self.main, self.auto),
                         [([self.record["bugs"][0]], tree, "https://github.com/o/r/pull/9")])
        shutil.rmtree(tree)

    def test_a_failed_call_at_the_open_pr_leaves_it_for_the_next_run(self):
        conflicting = {"statusCheckRollup": [], "mergeable": "CONFLICTING"}
        for view, fail, said in ((self.RED, (), "CI fails on"), (conflicting, ("merge",), "resolving the conflict with main")):
            with self.subTest(said):
                self.auto.unlink(missing_ok=True)
                self.views, self.conflicted = [view], "a.py\n"
                self.work(_answer(), {"tags": []}, None, fail=fail, touch="a.py")
                row = self.last_tried()["fanout-b1"]
                self.assertEqual((row["outcome"], row["stage"]), ("left", "limit"))
                self.assertIn(said, row["reason"])
                self.assertIn("session failed", row["reason"])
                shutil.rmtree(self.main.parent / "cecelia-fix-fanout-b1", ignore_errors=True)

    def test_a_limit_after_a_repair_undid_the_fix_hands_it_back(self):
        self.views = [self.RED]
        undid = {"outcome": "fixed", "title": "fix: ci", "summary": "s",
                 "new_reasons": [{"key": "fanout-b1", "outcome": "left", "reason": "It was wrong."}]}
        tree = self.main.parent / "cecelia-fix-fanout-b1"
        with self.assertRaises(self.af.RateLimited):
            self.af.work_one(self.record, [self.record["bugs"][0]], main=self.main, out=io.StringIO(),
                             session=self.limited(_answer(), {"tags": []}, undid), sh=self.sh(), auto_log=self.auto)
        row = self.last_tried()["fanout-b1"]
        self.assertEqual(row["stage"], "pr")   # not `limit`: the next run would go on and merge it unread
        self.assertIn("A follow-up undid this fix", row["reason"])
        shutil.rmtree(tree, ignore_errors=True)

    def test_a_recital_cut_off_by_a_weekly_limit_after_the_pr_leaves_it_for_the_next_run(self):
        # CI red, the CI fix staged, its recital cut off by a limit the run can't wait out
        errored = ("_Fanout audit (evidence):_\n\n> **RECITAL SCRIPT ERROR** — claude exited 1; stdout:\n"
                   "You've hit your org's monthly spend limit · your 5-hour limit resets 7:10am\n\n"
                   "_Recital stamp: fix-fanout-b1@aaaaaaaaaaaa_\n")
        bodies = iter([RECITAL])
        inner = self.sh()

        def sh(argv, cwd, **kw):
            done = inner(argv, cwd, **kw)
            if len(argv) > 1 and pathlib.Path(argv[1]).name == "recital.py":
                done = subprocess.CompletedProcess(argv, 0, next(bodies, errored), "")
            return done
        self.views = [self.RED]
        tree = self.main.parent / "cecelia-fix-fanout-b1"
        fixed = {"outcome": "fixed", "title": "fix: codeql", "summary": "Read the template block."}
        out = io.StringIO()
        with mock.patch.object(self.af, "wait_for_reset", return_value=False), \
                self.assertRaises(self.af.RateLimited):
            self.af.work_one(self.record, [self.record["bugs"][0]], main=self.main, out=out,
                             session=self.session(_answer(), {"tags": []}, fixed), sh=sh,
                             auto_log=self.auto)
        row = self.last_tried()["fanout-b1"]
        self.assertEqual((row["stage"], row["pr_url"]), ("limit", "https://github.com/o/r/pull/9"))
        self.assertEqual(len(self.messages), 1)   # the CI fix is not committed: the next run's recital does it
        shutil.rmtree(tree, ignore_errors=True)

    def test_a_limit_before_the_pr_leaves_it_for_a_later_run(self):
        out = io.StringIO()
        errored = ("_Fanout audit (evidence):_\n\n> **RECITAL SCRIPT ERROR** — claude exited 1; stdout:\n"
                   "You've hit your weekly limit\n\n_Recital stamp: fix-fanout-b1@aaaaaaaaaaaa_\n")
        with mock.patch(f"{__name__}.RECITAL", errored), \
                mock.patch.object(self.af, "wait_for_reset", return_value=False), \
                self.assertRaises(self.af.RateLimited):
            self.af.work_one(self.record, [self.record["bugs"][0]], main=self.main, out=out,
                             session=self.session(_answer()), sh=self.sh(), auto_log=self.auto)
        self.assertEqual(self.last_tried()["fanout-b1"]["stage"], "recital")
        self.assertEqual(self.af.resumable_at_pr(self.record, self.main, self.auto), [])
        shutil.rmtree(self.main.parent / "cecelia-fix-fanout-b1", ignore_errors=True)

    def test_still_red_after_its_rounds_goes_back_to_the_owner_with_the_pr(self):
        self.views = [self.RED]
        fixed = {"outcome": "fixed", "title": "fix: again", "summary": "Tried again."}
        _, out = self.work(_answer(), {"tags": []}, *[fixed, {"tags": []}] * self.af.CI_ROUNDS, touch="a.py")
        self.assertIn(f"CI still fails after {self.af.CI_ROUNDS} rounds of fixes: https://github.com/o/r/pull/9", out)
        row = self.last_tried()["fanout-b1"]
        self.assertEqual((row["outcome"], row["stage"]), ("left", "pr"))
        shutil.rmtree(self.main.parent / "cecelia-fix-fanout-b1", ignore_errors=True)

    def test_a_failed_push_briefs_f_on_the_commit_not_a_staged_diff(self):
        tree = self.main.parent / "cecelia-fix-fanout-b1"
        self.work(_answer(), {"tags": []}, fail=("push",), touch="a.py")
        self.assertEqual(self.last_tried()["fanout-b1"]["stage"], "committed")
        brief = self.rv.fix_brief(self.record, self.record["bugs"][0])
        self.assertIn("committed its work there but the push failed", brief)
        self.assertEqual(set(self.rv._STAGED), set(self.af.STAGES))   # every stage has its brief
        shutil.rmtree(tree)

    def test_a_blocked_commit_leaves_the_bug_for_the_owner(self):
        _, out = self.work(_answer(), {"tags": []}, fail=("commit",))
        self.assertEqual(self.last_tried()["fanout-b1"]["outcome"], "left")
        self.assertFalse(any(c[:2] == ["git", "push"] for c in self.calls))
        self.assertIn("back in your judge-review queue: #1 fanout-b1", out)

    def test_a_credential_in_the_diff_is_never_committed(self):
        token = "+x = 'ghp_" + "a" * 36 + "'\n"
        _, out = self.work(_answer(), {"tags": []}, diff=token)
        self.assertFalse(any(c[:2] in (["git", "commit"], ["git", "push"]) for c in self.calls))
        self.assertEqual(self.last_tried()["fanout-b1"]["outcome"], "left")
        self.assertIn("looks like a credential", out)

    def test_a_failed_session_is_tried_again_up_to_the_cap(self):
        self.work(None)
        row = self.last_tried()["fanout-b1"]
        self.assertEqual((row["outcome"], row["attempt"]), ("failed", 1))
        self.assertIn(["remove_worktree", str(self.main.parent / "cecelia-fix-fanout-b1")], self.calls)
        self.assertEqual(len(self.taken()), 1)
        self.assertNotIn("maintainer's now", self.github.comments[1][-1])
        self.work(None)
        self.assertEqual(self.last_tried()["fanout-b1"]["attempt"], 2)
        self.assertEqual(len(self.github.comments[1]), 2)   # each failed attempt is on its issue (D7)
        self.assertIn("It is the maintainer's now", self.github.comments[1][-1])
        self.assertEqual(self.taken(), [])

    def test_an_agent_that_writes_what_runs_outside_its_sandbox_stops_before_it_runs(self):
        for touch in (".githooks/commit-msg", ".claude/settings.local.json", ".git"):
            with self.subTest(touch=touch):
                self.calls.clear()
                self.auto.unlink(missing_ok=True)
                tree = self.main.parent / "cecelia-fix-fanout-b1"
                _, out = self.work(_answer(), touch=touch)
                # not even `git add`: past the check for a branch left over, before the worktree
                self.assertEqual([c for c in self.calls if c[0] != "pixi" and c[1:3] != ["branch", "--list"]], [])
                self.assertIn("run outside its sandbox", out)
                self.assertIn("[f] there starts fresh", out)
                row = self.last_tried()["fanout-b1"]
                self.assertEqual((row["outcome"], row.get("tree")), ("left", None))   # never worked in again
                shutil.rmtree(tree)

    def test_a_diff_into_ci_or_the_fence_is_never_pushed(self):
        tree = self.main.parent / "cecelia-fix-fanout-b1"
        _, out = self.work(_answer(), names="a.py\n.github/workflows/ci.yml\n", touch="a.py")
        self.assertFalse(any(c[:2] in (["git", "commit"], ["git", "push"]) for c in self.calls))
        self.assertFalse(any(c[:3] == ["pixi", "run", "recital"] for c in self.calls))
        self.assertIn(".github/workflows/ci.yml", out)
        # back in the owner's queue, and [f] there picks the work up in the worktree
        self.assertIn("back in your judge-review queue: #1 fanout-b1 · [f] there opens a session on the work in "
                      "cecelia-fix-fanout-b1", out)
        row = self.last_tried()["fanout-b1"]
        self.assertEqual((row["outcome"], row["tree"]), ("left", str(tree)))
        self.assertTrue(row["reason"].startswith("Stopped before the PR: the diff touches .github/workflows/ci.yml"))
        bug = self.record["bugs"][0]
        self.assertEqual(self.rv.auto_tree(bug), tree)
        brief = self.rv.fix_brief(self.record, bug)
        card = "\n".join(self.rv.describe({**self.record, "tried": self.last_tried()}, {"kind": "work", "ref": "#1"},
                                          use_colour=False))
        self.assertIn(f"already worked this in `{tree}`", brief)
        self.assertNotIn("bootstrap-worktree", brief)
        self.assertIn("because. Its work is in `cecelia-fix-fanout-b1`: [f] picks it up there", " ".join(card.split()))
        shutil.rmtree(tree)
        self.assertIsNone(self.rv.auto_tree(bug))   # pruned: [f] starts fresh again

    def left_behind(self, name="cecelia-fix-fanout-b1", pointer=True):
        """A worktree an earlier run left with no record, its `.git` pointer this repo's."""
        tree = self.main.parent / name
        gitdir = self.main / ".git" / "worktrees" / name
        tree.mkdir()
        gitdir.mkdir(parents=True)
        (gitdir / "gitdir").write_text(str(tree / ".git") + "\n", encoding="utf-8")
        (tree / ".git").write_text(f"gitdir: {gitdir if pointer else '/elsewhere'}\n", encoding="utf-8")
        return tree

    def test_a_worktree_left_without_a_record_goes_back_to_the_queue(self):
        tree = self.left_behind()
        self.changed = "a.py\n"
        spent, out = self.work(_answer())
        self.assertIsNone(spent)   # not a session
        self.assertEqual(self.prompts, [])
        row = self.last_tried()["fanout-b1"]
        self.assertEqual((row["outcome"], row["tree"], row["stage"]), ("left", str(tree), "staged"))
        self.assertIn("back in your judge-review queue: #1 fanout-b1 · [f] there opens a session on the work", out)

    def test_one_whose_pointer_isnt_ours_or_that_touches_the_fence_is_not_worked_in(self):
        for pointer, changed in ((False, "a.py\n"), (True, ".githooks/commit-msg\n")):
            with self.subTest(pointer=pointer):
                self.auto.unlink(missing_ok=True)
                tree = self.left_behind(pointer=pointer)
                self.changed = changed
                _, out = self.work(_answer())
                self.assertIsNone(self.last_tried()["fanout-b1"].get("tree"))
                self.assertIn("[f] there starts fresh", out)
                shutil.rmtree(tree)
                shutil.rmtree(self.main / ".git")

    def test_an_empty_one_is_removed_and_the_bundle_runs(self):
        tree = self.left_behind()
        self.work(_answer("not_real"))
        self.assertIn(["remove_worktree", str(tree)], self.calls)
        self.assertEqual(len(self.prompts), 1)   # the bundle ran

    def test_a_branch_left_without_its_worktree_and_no_commits_is_deleted_and_the_bundle_runs(self):
        self.branches = "  fix-fanout-b1\n"
        self.work(_answer("not_real"))
        firsts = [c[:3] for c in self.calls]
        bootstrap = firsts.index(["pixi", "run", "bootstrap-worktree"])
        self.assertLess(firsts.index(["git", "worktree", "prune"]), bootstrap)
        self.assertLess(self.calls.index(["git", "branch", "-D", "fix-fanout-b1"]), bootstrap)
        self.assertEqual(len(self.prompts), 1)   # the bundle ran

    def test_a_branch_left_with_commits_of_its_own_is_kept_and_goes_back_to_the_queue(self):
        self.branches, self.ahead = "  fix-fanout-b1\n", "2\n"
        spent, out = self.work(_answer())
        self.assertIsNone(spent)
        self.assertEqual(self.prompts, [])
        self.assertNotIn(["git", "branch", "-D", "fix-fanout-b1"], self.calls)
        self.assertFalse(any(c[:3] == ["pixi", "run", "bootstrap-worktree"] for c in self.calls))
        row = self.last_tried()["fanout-b1"]
        self.assertEqual(row["outcome"], "left")
        self.assertIn("branch fix-fanout-b1", row["reason"])
        self.assertIn("2 commits of its own", out)

    def test_a_failure_shows_gits_reason_not_only_the_stack_trace_after_it(self):
        err = ("fatal: a branch named 'fix-fanout-b1' already exists\nERROR: LoadError: failed process: "
               + "Process(`git worktree add`, ProcessExited(128))\n" + "Stacktrace:\n [1] pipeline_error\n" * 40)
        tail = self.af._tail(subprocess.CompletedProcess([], 1, "→ fetching origin\n", err))
        self.assertTrue(tail.startswith("fatal: a branch named 'fix-fanout-b1' already exists"))
        self.assertLess(len(tail), 600)
        short = subprocess.CompletedProcess([], 1, "", "error: boom")
        self.assertEqual(self.af._tail(short), "error: boom")   # already in the tail: not said twice




class ResumeTest(_AutoFixture):
    """`--auto --resume-stopped`: a fix stopped at the first fence goes on from its worktree."""

    def git_tree(self):
        """A real repo at `self.main` and its worktree `cecelia-fix-fanout-b1` on `fix-fanout-b1`, with
        uncommitted work and the bytecode cache a session's hook leaves under `.claude/hooks/`. Reached
        through a symlink where one can be made, as macOS's `/var` is: git records the resolved path."""
        if os.name != "nt":
            (self.tmp / "real").mkdir()
            (self.tmp / "link").symlink_to(self.tmp / "real", target_is_directory=True)
            self.main = self.tmp / "link" / "ws" / "cecelia-feijoa"
            self.main.mkdir(parents=True)
        run = lambda *a, cwd=self.main: subprocess.run(["git", *a], cwd=str(cwd), check=True,   # noqa: E731
                                                       capture_output=True, text=True, encoding="utf-8")
        run("init", "-q", "-b", "main")
        (self.main / ".claude" / "hooks").mkdir(parents=True)
        (self.main / ".claude" / "hooks" / "check.py").write_text("x = 1\n", encoding="utf-8")
        (self.main / ".gitignore").write_text("**/__pycache__/\n", encoding="utf-8")
        (self.main / "a.py").write_text("a = 1\n", encoding="utf-8")
        run("add", "-A")
        run("-c", "user.name=t", "-c", "user.email=t@t", "commit", "-qm", "base")
        run("update-ref", "refs/remotes/origin/main", "HEAD")
        tree = self.main.parent / "cecelia-fix-fanout-b1"
        run("worktree", "add", "-q", "-b", "fix-fanout-b1", str(tree), "HEAD")
        (tree / "a.py").write_text("a = 2\n", encoding="utf-8")
        (tree / ".claude" / "hooks" / "__pycache__").mkdir()
        (tree / ".claude" / "hooks" / "__pycache__" / "check.cpython-312.pyc").write_bytes(b"\x00")
        return tree

    def test_a_tree_with_only_bytecode_caches_on_its_surface_resumes(self):
        tree = self.git_tree()
        cache, other = self.af.surface_strays(tree, self.af.default_sh)
        self.assertEqual((cache, other), ([".claude/hooks/__pycache__/check.cpython-312.pyc"], []))
        self.assertIsNone(self.af.resume_problem(tree, "fix-fanout-b1", self.main, self.af.default_sh))

    def test_anything_else_on_the_surface_refuses_the_tree(self):
        tree = self.git_tree()
        for path, text in ((".claude/settings.local.json", "{}"), (".claude/hooks/check.py", "x = 2\n"),
                           (".claude/hooks/__pycache__/evil.py", "")):
            with self.subTest(path=path):
                before = (tree / path).read_text(encoding="utf-8") if (tree / path).exists() else None
                (tree / path).write_text(text, encoding="utf-8")
                why = self.af.resume_problem(tree, "fix-fanout-b1", self.main, self.af.default_sh)
                self.assertIn(path, why or "")
                if before is None:
                    (tree / path).unlink()
                else:
                    (tree / path).write_text(before, encoding="utf-8")
        self.assertIn("isn't on branch", self.af.resume_problem(tree, "fix-other", self.main, self.af.default_sh))

    def test_a_tree_stopped_at_its_open_pr_goes_on_only_with_nothing_unpushed(self):
        tree = self.git_tree()
        run = lambda *a: subprocess.run(["git", *a], cwd=str(tree), check=True,   # noqa: E731
                                        capture_output=True, text=True, encoding="utf-8")
        run("update-ref", "refs/remotes/origin/fix-fanout-b1", "HEAD")   # its PR's head, pushed
        state = {"state": "OPEN"}

        def sh(argv, cwd, **kw):   # git for real; `gh pr view` says what `state` holds
            if argv[:3] == ["gh", "pr", "view"]:
                return subprocess.CompletedProcess(argv, 0, json.dumps(state), "")
            return self.af.default_sh(argv, cwd, **kw)
        problem = lambda: self.af.pr_resume_problem(tree, "fix-fanout-b1", "u9", self.main, sh)   # noqa: E731
        self.assertIsNone(problem())   # uncommitted work: the follow-up the limit cut off
        state["state"] = "CLOSED"
        self.assertEqual(problem(), "its PR is closed")
        state["state"] = "OPEN"
        run("-c", "user.name=t", "-c", "user.email=t@t", "commit", "-qam", "local")
        self.assertEqual(problem(), "it has commits its PR lacks")
        run("update-ref", "refs/remotes/origin/fix-fanout-b1", "HEAD")
        self.assertIsNone(problem())   # nothing uncommitted either: it goes on to the PR's CI
        self.assertIn("isn't on branch", self.af.pr_resume_problem(tree, "fix-other", "u9", self.main, sh))

    def test_resumable_takes_a_stopped_bundle_by_its_rows_and_worktree(self):
        bugs = self.record["bugs"]
        row = lambda b, ts, **kw: {"ts": ts, "record": self.record["date"], "ref": b["id"], "key": b["key"],   # noqa: E731
                                   "outcome": "left", "reason": "Stopped before the PR: …", "pr_url": "", **kw}
        with self.auto.open("w", encoding="utf-8") as fh:
            for r in (row(bugs[0], "2026-11-05T08:00:00Z"), row(bugs[1], "2026-11-05T08:00:00Z"),
                      row(bugs[2], "2026-11-05T09:00:00Z", tree="/x")):   # handed to [f]: not resumed
                fh.write(json.dumps(r) + "\n")
        tree = self.main.parent / "cecelia-fix-bundle-fanout-b1"
        self.assertEqual(self.af.resumable(self.record, self.main, self.auto), [])   # no worktree: nothing
        tree.mkdir()
        self.assertEqual(self.af.resumable(self.record, self.main, self.auto), [(bugs[:2], tree)])
        for b in bugs[:2]:   # a resume logs the whole bundle, `resumed`: not taken again
            self.rv.append_auto(row(b, "2026-11-05T10:00:00Z", resumed=True), self.auto)
        self.assertEqual(self.af.resumable(self.record, self.main, self.auto), [])

    def resume(self, *answers, in_use=False):
        tree = self.main.parent / "cecelia-fix-fanout-b1"
        tree.mkdir(exist_ok=True)
        out = io.StringIO()
        with mock.patch.object(self.af, "resume_problem", return_value=None), \
                mock.patch.object(self.af, "_in_use", return_value=in_use), \
                mock.patch.object(self.af, "surface_strays", return_value=([], [])):
            spent = self.af.resume_one(self.record, [self.record["bugs"][0]], tree, main=self.main, out=out,
                                       session=self.session(*answers), sh=self.sh(),
                                       auto_log=self.auto)
        return tree, spent, out.getvalue()

    def test_a_resume_recaps_the_fix_then_ships_it_in_the_same_worktree(self):
        recap = {**_answer(), "bugs": [{"key": "#1", "outcome": "fixed", "reason": "because"}]}   # by its id
        _, spent, out = self.resume(recap, {"tags": ["[fanout-x1: fixed_pre_commit]"]})
        self.assertIn("That brief was worked already", self.prompts[0][0])
        self.assertEqual(self.prompts[1][1], "sid-1")   # tagging goes on from the recap
        self.assertFalse(any(c[:3] == ["pixi", "run", "bootstrap-worktree"] for c in self.calls))
        self.assertIn("fanout-b1", self.messages[0])
        row = self.last_tried()["fanout-b1"]
        self.assertEqual((row["outcome"], row.get("resumed")), ("fixed", True))
        self.assertIn("→ PR https://github.com/o/r/pull/9", out)

    def test_a_worktree_someone_is_in_is_neither_taken_over_nor_removed(self):
        (self.main.parent / "cecelia-fix-fanout-b1").mkdir()
        self.porcelain = ""   # nothing changed there yet: `adopt` would remove it
        with mock.patch.object(self.af, "_in_use", return_value=True):
            spent, out = self.work(_answer())
        self.assertIsNone(spent)
        self.assertIn("not started: a session or a process is in cecelia-fix-fanout-b1", out)
        self.assertEqual((self.calls, self.prompts), ([], []))
        self.assertFalse(self.auto.exists() and self.auto.read_text(encoding="utf-8"))

    def test_a_fix_someone_is_in_is_not_resumed_and_not_counted(self):
        before = self.auto.read_text(encoding="utf-8") if self.auto.exists() else ""
        _, spent, out = self.resume(_answer(), in_use=True)
        self.assertIsNone(spent)
        self.assertEqual(self.prompts, [])
        self.assertIn("not resumed: a session or a process is in", out)
        self.assertEqual(self.auto.read_text(encoding="utf-8") if self.auto.exists() else "", before)

    def test_a_failed_recap_keeps_the_fix_for_f(self):
        tree, _, out = self.resume(None)
        self.assertFalse(any(c[0] == "remove_worktree" for c in self.calls))
        row = self.last_tried()["fanout-b1"]
        self.assertEqual((row["outcome"], row["tree"], row.get("resumed")), ("left", str(tree), True))
        self.assertIn("the recap failed", row["reason"])
        self.assertIn("[f] there opens a session", out)

    def test_a_fix_stopped_by_its_cap_is_taken_on_twice_then_goes_to_the_owner(self):
        self.taken_on_twice("(cap $3)", cap=3.0)   # each call costs 1.5

    def test_a_fix_stopped_by_the_last_round_is_taken_on_twice_then_goes_to_the_owner(self):
        self.taken_on_twice(f"after {self.af.RECITAL_ROUNDS} recital rounds", cap=100.0)

    def taken_on_twice(self, why, cap):
        def run():
            self.calls, self.messages, self.prompts = [], [], []
            record = {**self.record, "bugs": self.record["bugs"][:1], "tried": self.last_tried()}
            out = io.StringIO()
            with mock.patch.object(self.af, "resume_problem", return_value=None), \
                    mock.patch.object(self.af, "surface_strays", return_value=([], [])), \
                    mock.patch.object(self.af, "BUNDLE_USD", cap):
                self.af.run(record, main=self.main, out=out,
                            session=self.session(_answer(), *[{"tags": []}] * self.af.RECITAL_ROUNDS),
                            sh=self.sh(diff=[f"d{i}" for i in range(self.af.RECITAL_ROUNDS + 2)]), auto_log=self.auto, gh=fake_gh(self.github))
            return self.last_tried()["fanout-b1"], out.getvalue()
        tree = self.main.parent / "cecelia-fix-fanout-b1"
        for n in range(self.rv.MAX_RESUMES + 1):
            row, out = run()
            tree.mkdir(exist_ok=True)   # the fake bootstrap makes none
            self.assertEqual(row.get("resumes", 0), n)
            self.assertIn(why, row["reason"])
            self.assertFalse(self.messages)   # its last diff wasn't reviewed: no commit, no PR
            again = n < self.rv.MAX_RESUMES
            self.assertEqual(row["stage"], "recital" if again else "staged")
            self.assertEqual("#1" in self.held(), again)
            self.assertEqual(bool([c for c, _ in self.github.calls if c[:2] == ["issue", "comment"]]), not again)
            if n:
                self.assertIn("What it last said of each", self.prompts[0][0])
        self.assertNotIn("#1", self.taken())
        run()
        self.assertEqual(self.prompts, [])

    def test_a_stopped_bundle_taken_on_is_reviewed_whole_and_opens_its_pr(self):
        tree = self.main.parent / "cecelia-fix-bundle-fanout-b1"
        tree.mkdir()
        for b, reason in zip(self.record["bugs"], ("Stopped before the PR: x.", "The maintainer's choice.")):
            self.rv.append_auto({"ref": b["id"], "key": b["key"], "outcome": "left", "reason": reason, "pr_url": "",
                                 "tree": str(tree), "stage": "recital"}, self.auto)
        record = {**self.record, "tried": self.last_tried()}
        (item,) = self.rv.stopped(record)
        self.assertEqual((item["refs"], item["tree"]), (["#1", "#2"], str(tree)))
        self.assertEqual(self.rv.auto_items(record)[0], item)
        held = {**record, "bugs": [{**b, "in_hand": b["id"] == "#2"} for b in record["bugs"]]}
        self.assertEqual(self.rv.stopped(held), [])   # the maintainer started a session on it
        with mock.patch.object(self.af, "resume_problem", return_value=None), \
                mock.patch.object(self.af, "surface_strays", return_value=([], [])):
            self.af.run(record, main=self.main, limit=1, out=io.StringIO(), auto_log=self.auto, sh=self.sh(),
                        session=self.session(_answer(), {"tags": ["[fanout-x1: fixed_pre_commit]"]}))
        self.assertEqual(len([c for c in self.calls if c[:3] == ["pixi", "run", "recital"]]), 1)
        self.assertEqual(len(self.messages), 1)
        self.assertEqual(self.last_tried()["fanout-b1"]["outcome"], "fixed")
        shutil.rmtree(tree)
        self.assertEqual(self.rv.stopped(record), [])   # its worktree is gone

    def test_the_cap_grows_with_the_bugs_up_to_a_limit(self):
        self.assertEqual([self.af.session_cap(n) for n in (1, 2, 4, 6, 8)], [10, 12, 16, 20, 20])
        job = lambda n, **mark: self.af.bug_job(self.record, self.record["bugs"][:n], self.tmp, "b", auto_log=self.auto,   # noqa: E731
                                                mark=mark)
        self.assertEqual((job(3).cap_usd, job(3, resumed=True, resumes=1).cap_usd, job(3, resumed=True).cap_usd), (14, 10, 10))

    def test_a_recital_call_that_fails_leaves_the_fix_for_a_later_run(self):
        _, out = self.work(_answer(), None)
        row = self.last_tried()["fanout-b1"]
        self.assertEqual(row["stage"], "recital")
        self.assertIn("tagging the recital: session failed", out)
        self.assertFalse(self.messages)
        shutil.rmtree(self.main.parent / "cecelia-fix-fanout-b1", ignore_errors=True)

    def test_an_answer_keyed_by_bug_id_counts_for_that_bug(self):
        self.work({**_answer(), "bugs": [{"key": "#1", "outcome": "fixed", "reason": "because"}]},
                  {"tags": []})
        self.assertEqual(self.last_tried()["fanout-b1"]["outcome"], "fixed")


class ResumeAtPrTest(_AutoFixture):
    """A fix the usage limit stopped at its open PR (stage `limit`) goes on from there, once."""
    PR = "https://github.com/o/r/pull/9"
    RED = {"statusCheckRollup": [_check("py", "FAILURE", job=7)], "mergeable": "MERGEABLE"}

    def row(self, b, ts="2026-12-20T18:19:46Z", **kw):
        return {"ts": ts, "record": self.record["date"], "ref": b["id"], "key": b["key"], "outcome": "left",
                "reason": "Stopped at its PR: usage limit.", "pr_url": self.PR, "stage": "limit",
                "tree": str(self.main.parent / "cecelia-fix-bundle-fanout-b1"), **kw}

    def test_resumable_at_pr_takes_limit_stops_by_pr_once(self):
        bugs = self.record["bugs"]
        for r in (self.row(bugs[0]), self.row(bugs[1]), self.row(bugs[2], stage="pr")):   # `pr`: the owner's
            self.rv.append_auto(r, self.auto)
        tree = self.main.parent / "cecelia-fix-bundle-fanout-b1"
        self.assertEqual(self.af.resumable_at_pr(self.record, self.main, self.auto), [])   # no worktree
        tree.mkdir()
        self.assertEqual(self.af.resumable_at_pr(self.record, self.main, self.auto), [(bugs[:2], tree, self.PR)])
        held = self.held()
        self.assertLessEqual({"#1", "#2"}, held)   # not on the owner's queue while the next run has it
        for b in bugs[:2]:
            self.rv.append_auto(self.row(b, ts="2026-12-21T01:00:00Z", resumed=True), self.auto)
        self.assertEqual(self.af.resumable_at_pr(self.record, self.main, self.auto), [])
        held = self.held()
        self.assertNotIn("#1", held)   # tried once: the owner's now

    def resume(self, session):
        tree = self.main.parent / "cecelia-fix-fanout-b1"
        tree.mkdir(exist_ok=True)
        out = io.StringIO()
        with mock.patch.object(self.af, "pr_resume_problem", return_value=None), \
                mock.patch.object(self.af, "_in_use", return_value=False), \
                mock.patch.object(self.af, "surface_strays", return_value=([], [])):
            spent = self.af.resume_at_pr(self.record, [self.record["bugs"][0]], tree, self.PR, main=self.main,
                                         out=out, session=session, sh=self.sh(), auto_log=self.auto)
        return tree, spent, out.getvalue()

    def recap(self):
        return {**_answer(), "title": "fix(test): read the template block", "summary": "CodeQL: no regex strip."}

    def test_the_cut_off_follow_up_goes_through_recital_onto_the_pr(self):
        _, spent, out = self.resume(self.session(self.recap(), {"tags": ["[fanout-x1: fixed_pre_commit]"]}))
        self.assertIn(f"opened {self.PR}", self.prompts[0][0])   # the recap knows it is at its PR
        self.assertIn(["pixi", "run", "recital"], [c[:3] for c in self.calls])
        self.assertFalse(any(c[:3] == ["gh", "pr", "create"] for c in self.calls))
        self.assertEqual(len(self.messages), 1)
        self.assertTrue(self.messages[0].startswith("fix(test): read the template block\n"))
        self.assertIn(f"Unattended follow-up on {self.PR}", self.messages[0])
        self.assertIn("[fanout-x1: fixed_pre_commit]", self.messages[0])
        row = self.last_tried()["fanout-b1"]
        self.assertEqual((row["outcome"], row["pr_url"], row.get("resumed")), ("fixed", self.PR, True))
        self.assertIn(f"green and mergeable: {self.PR}", out)
        self.assertEqual(spent, 3.0)

    def test_a_resumed_prs_new_text_keeps_the_issues_its_first_session_filed(self):
        self.made = "- Fixes #1: **fixed** — old\n- Found and left open: #12 Another defect\n"
        self.resume(self.session(self.recap(), {"tags": [], "new_reasons": [{"key": "fanout-b1", "outcome": "fixed", "reason": "New."}]}))
        self.assertIn("- Found and left open: #12 Another defect\n- Fixes #1: **fixed** — New.\n", self.bodies[-1])

    def test_a_resume_that_finds_a_fix_undone_corrects_the_prs_text(self):
        recap = self.recap()
        recap["bugs"] = [*recap["bugs"], {"key": "fanout-b2", "outcome": "left", "reason": "Reverted."}]
        tree = self.main.parent / "cecelia-fix-fanout-b1"
        tree.mkdir(exist_ok=True)
        self.porcelain = ""
        b1 = self.record["bugs"][0]
        with mock.patch.object(self.af, "pr_resume_problem", return_value=None), \
                mock.patch.object(self.af, "_in_use", return_value=False), \
                mock.patch.object(self.af, "surface_strays", return_value=([], [])):
            self.af.resume_at_pr(self.record, [b1, {**b1, "id": "#2", "key": "fanout-b2"}], tree, self.PR, main=self.main,
                                 out=io.StringIO(), session=self.session(recap), sh=self.sh(), auto_log=self.auto)
        self.assertIn("- Fixes #1: ", self.bodies[-1])
        self.assertIn("- #2: **left** — Reverted.", self.bodies[-1])   # merging leaves #2 open

    def test_a_pr_someone_is_working_on_is_left_alone(self):
        tree, out = self.main.parent / "cecelia-fix-fanout-b1", io.StringIO()
        with mock.patch.object(self.af, "_in_use", return_value=True):
            self.assertIsNone(self.af.resume_at_pr(self.record, [self.record["bugs"][0]], tree, self.PR, main=self.main,
                                                   out=out, session=self.session(self.recap()), sh=self.sh(), auto_log=self.auto))
        self.assertIn("a session or a process is in cecelia-fix-fanout-b1", out.getvalue())
        self.assertEqual((self.prompts, self.calls), ([], []))

    def test_with_nothing_uncommitted_it_goes_straight_to_the_prs_ci(self):
        self.porcelain = ""
        _, _, out = self.resume(self.session(self.recap()))
        self.assertFalse(any(c[:2] in (["git", "commit"], ["git", "push"]) for c in self.calls))
        self.assertNotIn(["pixi", "run", "recital"], [c[:3] for c in self.calls])
        self.assertEqual(self.last_tried()["fanout-b1"]["outcome"], "fixed")
        self.assertIn(f"on from its PR {self.PR}", out)

    def test_stopped_by_the_limit_again_it_is_the_owners(self):
        self.porcelain, self.views = "", [self.RED]
        inner = self.session(self.recap())
        calls = iter([inner])

        def session(prompt, cwd, schema, **kw):   # the recap answers; the CI fix hits the limit
            run = next(calls, None)
            if run is None:
                raise self.af.RateLimited("You've hit your limit · resets 1:40am")
            return run(prompt, cwd, schema, **kw)
        with self.assertRaises(self.af.RateLimited):
            self.resume(session)
        row = self.last_tried()["fanout-b1"]
        self.assertEqual((row["stage"], row.get("resumed")), ("pr", True))
        self.assertEqual(self.af.resumable_at_pr(self.record, self.main, self.auto), [])

    def test_a_failed_recap_keeps_it_at_its_pr_for_f(self):
        tree, _, out = self.resume(self.session(None))
        row = self.last_tried()["fanout-b1"]
        self.assertEqual((row["stage"], row["pr_url"], row["tree"]), ("pr", self.PR, str(tree)))
        self.assertIn("[f] there opens a session", out)

    def test_a_problem_hands_it_to_the_owner_untouched(self):
        tree = self.main.parent / "cecelia-fix-fanout-b1"
        tree.mkdir()
        out = io.StringIO()
        with mock.patch.object(self.af, "pr_resume_problem", return_value="its PR is merged"), \
                mock.patch.object(self.af, "_in_use", return_value=False):
            spent = self.af.resume_at_pr(self.record, [self.record["bugs"][0]], tree, self.PR, main=self.main,
                                         out=out, session=self.session(), sh=self.sh(),
                                         auto_log=self.auto)
        self.assertIsNone(spent)
        row = self.last_tried()["fanout-b1"]
        self.assertEqual((row["stage"], row.get("resumed")), ("pr", True))
        self.assertIn("not resumed at", out.getvalue())

    def test_resume_limited_starts_none_past_the_deadline(self):
        self.rv.append_auto(self.row(self.record["bugs"][0]), self.auto)
        (self.main.parent / "cecelia-fix-bundle-fanout-b1").mkdir()
        with mock.patch.object(self.af, "resume_at_pr", return_value=1.0) as went:
            self.assertEqual(self.af.resume_limited(self.record, self.main, out=io.StringIO(), until=10.0,
                                                    clock=lambda: 11.0, auto_log=self.auto), 0.0)
            went.assert_not_called()
            self.assertEqual(self.af.resume_limited(self.record, self.main, out=io.StringIO(), until=10.0,
                                                    clock=lambda: 9.0, auto_log=self.auto), 1.0)
            went.assert_called_once()


class AutoMergeTest(_AutoFixture):
    """A green bug PR merges on its own (`arm_merge`) unless it changes what is drawn or what a result says."""

    def impact(self, impact):
        self.record["bugs"][0]["verify"] = {**FIX, **({"impact": impact} if impact else {})}

    def test_merges_itself_only_for_user_or_convention_and_never_visual(self):
        for impact, visual, merges in (("user", False, True), ("convention", False, True), ("user", True, False),
                                       ("result", False, False), (None, False, False)):
            with self.subTest(impact=impact, visual=visual):
                self.impact(impact)
                self.assertEqual(self.af.merges_itself([self.record["bugs"][0]], {**_answer(visual=visual), self.af.KEPT_KEY: ""}), merges)
        self.impact("user")
        self.assertFalse(self.af.merges_itself([self.record["bugs"][0]], _answer()))   # nobody read its diff

    def test_the_files_decide_too_by_the_result_reviews_own_list(self):
        for path, why in (("app/src/tasks/track/x.jl", "can change results"), ("python/cecelia/utils/measure.py", "can change results"),
                          *((f, "the judge's own tooling") for f in (
                              "scripts/judge/older.py", "scripts/judge/backlog.py", "scripts/recital.py", "scripts/judge/verify.py",
                              "python/cecelia/effectiveness/recital.py", "python/cecelia/effectiveness/night.py",
                              ".claude/hooks/check_commit_recital.py", ".githooks/commit-msg", "docs/ai-assist/RESULT_REVIEW.md", "recital.json"))):
            with self.subTest(path=path):
                self.assertEqual(self.rv._backlog.kept_for_owner(["docs/UI.md", path]), f"it touches {path} ({why})")
        self.assertEqual(self.rv._backlog.kept_for_owner(["frontend/src/components/A.vue", "app/test/suite/x.jl"]), "")
        self.assertIn("can't be read", self.rv._backlog.kept_for_owner([]))
        with mock.patch.object(self.rv._backlog, "repo_result_paths", lambda root: []):
            self.assertIn("can't be read", self.rv._backlog.kept_for_owner(["docs/UI.md"]))

    def test_a_user_impact_pr_that_touches_a_result_path_or_cannot_be_read_waits(self):
        self.impact("user")
        for files, said in (("docs/UI.md\napp/src/tasks/x.jl\n", "it touches app/src/tasks/x.jl (can change results)"),
                            ("scripts/judge/older.py\n", "the judge's own tooling"), (None, "its changed files can't be read"),
                            ("", "its changed files can't be read")):
            with self.subTest(files=files):
                self.pr_files, self.calls, self.bodies, self.notes = files, [], [], []
                self.auto.unlink(missing_ok=True)
                WorkTest.work(self, _answer(), {"tags": []})
                self.assertFalse(any(c[:3] == ["gh", "pr", "merge"] for c in self.calls))
                self.assertIn(said, self.notes[0])
                self.assertIn("Nothing here is merged until you merge it", self.notes[0])
                self.assertNotIn("Changes what an analysis reports", self.notes[0])   # its label says it doesn't
                self.assertNotIn("merge", self.bodies[0])
                self.assertNotIn("merges", self.last_tried()["fanout-b1"])
                shutil.rmtree(self.main.parent / "cecelia-fix-fanout-b1", ignore_errors=True)

    def test_a_row_that_says_merges_does_not_outvote_the_prs_files_on_github(self):
        for files in ("app/src/tasks/x.jl\n", None):
            with self.subTest(files=files):
                self.pr_files, self.calls = files, []
                self.assertTrue(self.af.arm_merge("https://github.com/o/r/pull/9", self.main, self.sh()))
                self.assertFalse(any(c[:3] == ["gh", "pr", "merge"] for c in self.calls))

    def test_a_green_user_impact_pr_is_set_to_merge_and_its_comment_says_so(self):
        self.impact("user")
        _, out = WorkTest.work(self, _answer(), {"tags": []})
        self.assertIn(["gh", "pr", "merge", "https://github.com/o/r/pull/9", "--auto", "--squash"], self.calls)
        self.assertIn("auto-merge set", out)
        self.assertIn("GitHub merges this on its own", self.notes[0])
        self.assertTrue(self.last_tried()["fanout-b1"]["merges"])

    def test_a_result_impact_pr_waits_and_its_comment_says_why(self):
        self.impact("result")
        WorkTest.work(self, _answer(), {"tags": []})
        self.assertFalse(any(c[:3] == ["gh", "pr", "merge"] for c in self.calls))
        self.assertIn("Changes what an analysis reports", self.notes[0])
        self.assertIn("Nothing here is merged until you merge it", self.notes[0])
        self.assertNotIn("merge", self.bodies[0])
        self.assertNotIn("merges", self.last_tried()["fanout-b1"])

    def test_a_ci_repair_that_changes_what_is_drawn_comments_again(self):
        for new, notes in (({}, 1), ({"new_visual": True}, 2)):
            with self.subTest(new=new):
                self.setUp()
                self.impact("user")
                self.views = [WorkTest.RED, GREEN]
                WorkTest.work(self, _answer(), {"tags": []}, {"outcome": "fixed", "title": "t", "summary": "s", **new}, {"tags": []})
                self.assertEqual(len(self.notes), notes)
                self.assertEqual("look at it before you merge" in self.notes[-1], bool(new))

    def test_a_red_pr_that_stops_is_not_set_to_merge(self):
        self.impact("user")
        self.views = [WorkTest.RED]
        WorkTest.work(self, _answer(), {"tags": []}, None)
        self.assertFalse(any(c[:3] == ["gh", "pr", "merge"] for c in self.calls))

    def test_a_ci_infra_pr_green_later_is_set_to_merge_when_its_row_says(self):
        for merges in (True, False):
            with self.subTest(merges=merges):
                self.calls = []
                self.rv.append_auto({"record": self.record["date"], "ref": "#1", "key": "fanout-b1", "outcome": "left",
                                     "reason": "r", "pr_url": RecheckInfraTest.PR, "stage": "ci-infra",
                                     **({"merges": True} if merges else {})}, self.auto)
                self.views = [{**GREEN, "state": "OPEN"}]
                said = self.af.recheck_infra(self.main, out=io.StringIO(), sh=self.sh(), auto_log=self.auto)
                armed = ["gh", "pr", "merge", RecheckInfraTest.PR, "--auto", "--squash"] in self.calls
                self.assertEqual(armed, merges)
                self.assertEqual(said, {RecheckInfraTest.PR: "green: fixed" + (" · auto-merge set" if merges else "")})


class RecheckInfraTest(_AutoFixture):
    PR = "https://github.com/o/r/pull/9"

    def setUp(self):
        super().setUp()
        self.rv.append_auto({"record": self.record["date"], "ref": "#1", "key": "fanout-b1", "outcome": "left",
                             "reason": "Stopped at its PR: CI couldn't run. The agent had fixed it: because",
                             "pr_url": self.PR, "tree": "/x/cecelia-fix-fanout-b1", "stage": "ci-infra"}, self.auto)

    def recheck(self, *views, blob=False):
        self.views, self.blob, out = list(views), blob, io.StringIO()
        said = self.af.recheck_infra(self.main, out=out, sh=self.sh(), auto_log=self.auto)
        return said, self.last_tried()["fanout-b1"]

    def test_green_on_a_later_run_is_fixed_with_its_fix_session(self):
        said, row = self.recheck({**GREEN, "state": "OPEN"})
        self.assertEqual(said, {self.PR: "green: fixed"})
        self.assertEqual(row["outcome"], "fixed")
        self.assertNotIn("stage", row)
        self.assertNotIn("tree", row)
        self.assertNotIn("#1", self.held())

    def test_still_lost_is_re_run_until_its_rechecks_run_out_then_the_owners(self):
        red = {**WorkTest.RED, "state": "OPEN"}
        for n in range(1, self.af.INFRA_RECHECKS + 1):
            said, row = self.recheck(red, blob=True)
            self.assertEqual((row["stage"], row["rechecks"]), ("ci-infra", n))
            self.assertIn("#1", self.held())
        self.assertEqual(sum(c[:3] == ["gh", "run", "rerun"] for c in self.calls), self.af.INFRA_RECHECKS)
        said, row = self.recheck(red, blob=True)
        self.assertEqual((row["outcome"], row["stage"]), ("left", "pr"))
        self.assertIn("GitHub's storage kept failing", row["reason"])
        self.assertNotIn("#1", self.held())

    def test_a_real_failure_conflict_or_close_is_the_owners_and_a_run_still_going_waits(self):
        for view, what in (({**WorkTest.RED, "state": "OPEN"}, "CI fails for a reason of its own"),
                           ({"statusCheckRollup": [], "mergeable": "CONFLICTING", "state": "OPEN"}, "conflicts with main"),
                           ({**GREEN, "state": "CLOSED"}, "closed")):
            with self.subTest(what=what):
                self.setUp()
                said, row = self.recheck(view)
                self.assertEqual((said, row["stage"]), ({self.PR: what}, "pr"))
        self.setUp()
        running = {"statusCheckRollup": [_check("py", None, "IN_PROGRESS")], "mergeable": "MERGEABLE", "state": "OPEN"}
        said, row = self.recheck(running)
        self.assertEqual((said, row["stage"]), ({}, "ci-infra"))


class ExpireTest(_AutoFixture):
    """`expire_stranded`: a stopped fix's worktree nobody touched for `STRANDED_DAYS` is removed, its
    diff kept, and its bug back in the `--auto` queue (or the owner's, when the fix is fenced)."""
    git_tree = ResumeTest.git_tree
    NOW = time.time()   # the files git_tree writes are new: as old as this, for `age_files=False`
    OLD = time.strftime("%Y-%m-%dT%H:%M:%SZ", time.gmtime(NOW - 45 * 86400))

    def stranded(self, ts=OLD, age_files=True, reason="Stopped before the PR: …"):
        tree = self.git_tree()
        if age_files:   # the changed file, as old as the row
            then = self.NOW - 40 * 86400
            os.utime(tree / "a.py", (then, then))
        b = self.record["bugs"][0]
        self.rv.append_auto({"record": self.record["date"], "ref": b["id"], "key": b["key"], "outcome": "left",
                             "reason": reason, "pr_url": "", "tree": str(tree),
                             "stage": "staged"}, self.auto)
        rows = [json.loads(ln) for ln in self.auto.read_text(encoding="utf-8").splitlines()]
        rows[-1]["ts"] = ts
        self.auto.write_text("".join(json.dumps(r) + "\n" for r in rows), encoding="utf-8")
        return tree

    def expire(self):
        out = io.StringIO()
        with mock.patch.object(self.af, "_in_use", return_value=False):
            gone = self.af.expire_stranded(self.main, out=out, auto_log=self.auto, now=self.NOW)
        return gone, out.getvalue()

    def test_an_untouched_tree_is_removed_its_diff_kept_and_its_bug_back_in_the_queue(self):
        tree = self.stranded()
        self.assertEqual(self.taken(), [])   # left: skipped
        gone, out = self.expire()
        self.assertEqual(gone, [tree.name])
        self.assertIn(["remove_worktree", str(tree)], self.calls)
        patch = self.tmp / "expired" / f"{tree.name}-{datetime.date.fromtimestamp(self.NOW).isoformat()}.patch"
        self.assertIn("+a = 2", patch.read_text(encoding="utf-8"))
        row = self.last_tried()["fanout-b1"]
        self.assertEqual(row["outcome"], "expired")
        self.assertNotIn("tree", row)
        self.assertIn(str(patch), row["reason"])
        self.assertIn("back in the --auto queue", out)
        self.assertEqual(self.taken(),
                         ["#1"])

    def test_a_recent_stop_keeps_the_tree(self):
        self.stranded(ts=time.strftime("%Y-%m-%dT%H:%M:%SZ", time.gmtime(self.NOW - 3 * 86400)))
        self.assertEqual(self.expire()[0], [])
        self.assertEqual(self.last_tried()["fanout-b1"]["outcome"], "left")

    def test_a_recent_edit_keeps_the_tree(self):   # the owner opened it with [f] and worked there
        self.stranded(age_files=False)
        self.assertEqual(self.expire()[0], [])
        self.assertEqual(self.last_tried()["fanout-b1"]["outcome"], "left")

    def test_a_tree_with_a_commit_or_a_process_in_it_stays(self):
        tree = self.stranded()
        with mock.patch.object(self.af, "_in_use", return_value=True):
            self.assertEqual(self.af.expire_stranded(self.main, out=io.StringIO(), auto_log=self.auto, now=self.NOW), [])
        subprocess.run(["git", "-c", "user.name=t", "-c", "user.email=t@t", "commit", "-qam", "wip"], cwd=str(tree),
                       check=True, capture_output=True)
        self.assertEqual(self.expire()[0], [])

    def test_a_file_added_but_not_staged_is_in_the_patch_and_one_that_cannot_be_kept_keeps_the_tree(self):
        tree = self.stranded()
        (tree / "mine.py").write_text("mine = 1\n", encoding="utf-8")
        then = self.NOW - 40 * 86400
        os.utime(tree / "mine.py", (then, then))
        with mock.patch.object(self.af._prune(), "save_patch", return_value="its patch didn't restore the same files"):
            gone, out = self.expire()
        self.assertEqual((gone, self.last_tried()["fanout-b1"]["outcome"]), ([], "left"))
        self.assertIn("didn't restore", out)
        self.assertEqual(self.expire()[0], [tree.name])
        [patch] = (self.tmp / "expired").glob("*.patch")
        self.assertIn("+mine = 1", patch.read_text(encoding="utf-8"))

    def test_a_locked_tree_and_a_parked_sessions_are_in_use(self):
        tree = self.git_tree()
        root = os.path.normpath(str(tree))
        prune = self.af._prune()
        with mock.patch.object(prune, "scan_processes", lambda: []), \
                mock.patch.object(self.af, "live_sessions", lambda: []), \
                mock.patch.object(prune, "parked_records", lambda: parked):
            parked = []
            self.assertFalse(self.in_use(tree))
            parked = [{"session": "0123456789", "worktree": root}]
            self.assertTrue(self.in_use(tree))
            parked = []
            git_dir = subprocess.run(["git", "rev-parse", "--absolute-git-dir"], cwd=str(tree), capture_output=True,
                                     text=True, encoding="utf-8", check=True).stdout.strip()
            (pathlib.Path(git_dir) / "locked").write_text("mine\n", encoding="utf-8")   # what `git worktree lock` writes
            self.assertTrue(self.in_use(tree))

    def test_a_fix_held_by_a_protected_test_is_removed_but_stays_the_owners(self):
        """It touched no `PROTECTED` file, so only its stop says a later run would stop there again: the
        repro guard refuses the commit whoever runs it. Both wordings count, and each sits inside a
        longer reason, so a prefix match would miss them."""
        for said in (f"Stopped before the PR: {self.af.NEEDS_OWNER}: `app/test/suite/x.jl` holds the repro.",
                     "Stopped before the PR: `git commit` failed: check_commit_recital: BLOCKED — This "
                     "commit changes the result review's own test: - `app/test/suite/x.jl`"):
            with self.subTest(said=said[:60]):
                self.setUp()
                tree = self.stranded(reason=said)
                gone, out = self.expire()
                self.assertEqual(gone, [tree.name])
                row = self.last_tried()["fanout-b1"]
                self.assertEqual(row["outcome"], "left")         # not `expired`: not back in the queue
                self.assertIn("result-review repro", row["reason"])
                self.assertIn("stays yours", out)
                self.assertEqual(self.taken(), [])

    def test_an_ordinary_stop_is_not_read_as_one_the_owner_must_lift(self):
        self.assertFalse(self.af.needs_owner("Stopped before the PR: its diff still changed after recital round 2."))
        self.assertTrue(self.af.needs_owner(f"Stopped before the PR: {self.af.NEEDS_OWNER}: `a.jl`."))

    def test_a_fenced_fix_is_removed_but_stays_the_owners(self):
        tree = self.stranded()
        (tree / ".github").mkdir()
        (tree / ".github" / "ci.yml").write_text("x\n", encoding="utf-8")   # not staged: fenced all the same
        then = self.NOW - 40 * 86400
        os.utime(tree / ".github" / "ci.yml", (then, then))
        gone, out = self.expire()
        self.assertEqual(gone, [tree.name])
        row = self.last_tried()["fanout-b1"]
        self.assertEqual(row["outcome"], "left")
        self.assertNotIn("tree", row)
        self.assertIn(".github/ci.yml", row["reason"])
        self.assertEqual(self.taken(), [])

    def test_the_last_recital_round_asks_for_no_more_reach(self):
        self.assertNotIn("last round", self.af.tags_brief("body", self.af.RECITAL_ROUNDS - 1))
        last = self.af.tags_brief("body", self.af.RECITAL_ROUNDS)
        self.assertIn("This is the last round", last)

    BODY = ("- [fanout-aaaa0001] **api/src/x.jl:12** — the mean skips frame 0 [**plausible**]\n"
            "- [result-bbbb0002] **a.py:3** — wrong unit [**inferred**]\n")

    def _file_tags(self, *tags, older=None, have=(), create=None):
        """`file_tags` for findings shown to be older, on a faked `agent_found.file_issue`: (tags, issues, what it filed)."""
        filed, real = [], self.rv._load_sibling("agent_found")

        def file_issue(gh, *, title, text, where, uids, found, new, at_main):
            if create:
                raise real.AgentFoundError(create)
            filed.append({"title": title, "where": where, "text": text, "found": found, "new": new})
            return 41, "filed"
        have = [self.github.add(title, body, labels=[real.LABEL]) for title, body in have]
        found = {f.slug: f for f in self.af.slugged_findings(self.BODY)}
        with mock.patch.object(real, "file_issue", file_issue), mock.patch.object(self.af._issues, "known_uids", lambda: ()):
            out, issues = self.af.file_tags({self.af._tag_slug(t): t for t in tags}, found,
                                            older or {slug: self.OLDER for slug in found}, "fix-b1", self.head, gh=fake_gh(self.github))
        return list(out.values()), issues, filed, *have

    def base_rows(self):
        path = self.tmp / "events.jsonl"
        rows = [json.loads(x) for x in path.read_text(encoding="utf-8").splitlines()] if path.exists() else []
        return [r["payload"] for r in rows if r["event"] == "base_check"]

    def test_several_older_findings_go_into_one_issue_and_its_number_in_each_tag(self):
        tags, issues, filed = self._file_tags("[fanout-aaaa0001: filed: means skip the first frame]",
                                              "[result-bbbb0002: filed: areas are in pixels, not micrometres]")
        self.assertEqual(tags, ["[fanout-aaaa0001: filed: #41 means skip the first frame]",
                                "[result-bbbb0002: filed: #41 areas are in pixels, not micrometres]"])
        self.assertEqual(issues, [(41, "means skip the first frame, and 1 similar")])
        [one] = filed
        self.assertEqual((one["where"], one["new"]), ("api/src/x.jl:12", True))
        self.assertEqual(one["text"], "Wrong result: means skip the first frame\nWho hits it: any image with one frame\n\n"
                                      "- Also: `a.py:3`: areas are in pixels, not micrometres")
        real = self.rv._load_sibling("agent_found")
        self.assertIsNone(real.refusal(one["title"], one["text"], one["where"]))   # what `pixi run agent-found` takes
        for part in ("the mean skips frame 0", "wrong unit", "julia t.jl"):   # the whole findings and their proof, for the log
            self.assertIn(part, one["found"])
        self.assertEqual([(r["slug"], r["file"], r["issue"], r["output"]) for r in self.base_rows()],
                         [("fanout-aaaa0001", "api/src/x.jl", 41, "0.5"), ("result-bbbb0002", "a.py", 41, "0.5")])

    def test_a_finding_filed_by_an_earlier_run_of_the_fix_keeps_its_issue(self):
        tags, issues, filed = self._file_tags("[fanout-aaaa0001: filed: means skip the first frame]",
                                              older={"fanout-aaaa0001": {**self.OLDER, "issue": 7}})
        self.assertEqual((tags, issues, filed), (["[fanout-aaaa0001: filed: #7 means skip the first frame]"], [], []))

    def test_a_declined_place_keeps_its_answer_and_a_fixed_or_merged_one_is_filed(self):
        unusual = [self.af._issues.DECLINED_LABEL, self.af._issues.GUARD_LABEL]
        for reason, labels, seen in (("not_planned", unusual, True), ("not_planned", unusual[:1], False), ("completed", [], False),
                                     ("not_planned", [*unusual, self.af._issues.DUPLICATE_LABEL], False)):
            with self.subTest(reason=reason, labels=labels):
                n = self.github.add("means skip the first frame", "**Where:** `api/src/x.jl:12`\n", labels=["agent-found", *labels],
                                    state="closed", reason=reason)
                tags, _, filed = self._file_tags("[fanout-aaaa0001: filed: means skip the first frame]")
                self.assertEqual((f"filed: #{n} " in tags[0], filed == []), (seen, seen))
                del self.github.rows[n]

    def test_a_finding_an_open_issue_lists_already_gets_that_ones_number(self):
        tags, issues, filed, n = self._file_tags(
            "[fanout-aaaa0001: filed: means skip the first frame]", "[result-bbbb0002: filed: wrong unit]",
            have=[("Totals are off", "Wrong result: x\n\n- Also: `api/src/x.jl:12`: means skip the first frame\n")])
        self.assertEqual(tags, [f"[fanout-aaaa0001: filed: #{n} means skip the first frame]", "[result-bbbb0002: filed: #41 wrong unit]"])
        self.assertEqual((issues, [f["where"] for f in filed]), ([(41, "wrong unit")], ["a.py:3"]))

    def test_the_follow_up_issue_of_one_night_is_found_by_the_next(self):
        older = {"fanout-aaaa0001": self.OLDER, "result-bbbb0002": self.OLDER}
        found = {f.slug: f for f in self.af.slugged_findings(self.BODY)}
        tags = {"fanout-aaaa0001": "[fanout-aaaa0001: filed: means skip the first frame]", "result-bbbb0002": "[result-bbbb0002: filed: wrong unit]"}
        with mock.patch.object(self.af._issues, "known_uids", lambda: ()):   # the real `file_issue`, on the faked GitHub
            _, [(n, _)] = self.af.file_tags(tags, found, older, "fix-b1", self.head, gh=fake_gh(self.github))
            again, issues = self.af.file_tags({**tags, "fanout-aaaa0001": "[fanout-aaaa0001: filed: the means skip a first frame]"},
                                              found, older, "fix-b2", self.head, gh=fake_gh(self.github))
        self.assertEqual(issues, [])
        for tag in again.values():
            self.assertIn(f"filed: #{n} ", tag)

    def test_an_older_finding_links_to_its_line_before_the_fix(self):   # the fix may have changed its files since the review
        real, found = self.rv._load_sibling("agent_found"), {f.slug: f for f in self.af.slugged_findings(self.BODY)}
        older = {"fanout-aaaa0001": {**self.OLDER, "base": "a" * 40, "base_at": "api/src/x.jl:10"}, "result-bbbb0002": self.OLDER}
        tags = {"fanout-aaaa0001": "[fanout-aaaa0001: filed: means skip the first frame]", "result-bbbb0002": "[result-bbbb0002: filed: wrong unit]"}
        with mock.patch.object(self.af._issues, "known_uids", lambda: ()), \
                mock.patch.object(real, "has_line", lambda where, commit: (where, commit) == ("api/src/x.jl:10", "a" * 40)):
            _, [(n, _)] = self.af.file_tags(tags, found, older, "fix-b1", self.head, gh=fake_gh(self.github))
            again, issues = self.af.file_tags(tags, found, older, "fix-b2", self.head, gh=fake_gh(self.github))
        body = self.github.rows[n]["body"]
        self.assertRegex(body, r"^\*\*Where:\*\* \[`api/src/x\.jl:10`\]\(\S+/blob/a{40}/api/src/x\.jl#L10\)\n")
        self.assertIn("- Also: `a.py:3` (line may differ on main): wrong unit", body)   # the check logged no line for it
        self.assertEqual((issues, [f"filed: #{n} " in t for t in again.values()]), ([], [True, True]))   # and found by that line
        self.assertEqual([r.get("base_at") for r in self.base_rows()], ["api/src/x.jl:10", None] * 2)
        self.assertIn("api/src/x.jl:10 (", (self.tmp / "events.jsonl").read_text(encoding="utf-8"))   # the evidence names the line the issue does

    def test_two_older_findings_on_one_line_of_different_reviews_keep_their_own_places(self):
        real = self.rv._load_sibling("agent_found")
        body = "- [fanout-aaaa0001] **a.py:60** — first [**confirmed**]\n- [result-bbbb0002] **a.py:60** — second [**confirmed**]\n"
        found = {f.slug: f for f in self.af.slugged_findings(body)}
        tags = {"fanout-aaaa0001": "[fanout-aaaa0001: filed: means skip a frame]", "result-bbbb0002": "[result-bbbb0002: filed: wrong unit]"}
        for second, line in (("a.py:40", r"\[`a\.py:40`\]\(\S+#L40\)"), (None, r"`a\.py:60` \(line may differ on main\)")):
            older = {s: {**self.OLDER, "base": "a" * 40, "base_at": at} for s, at in zip(found, ("a.py:50", second))}
            with self.subTest(second), mock.patch.object(self.af._issues, "known_uids", lambda: ()), \
                    mock.patch.object(real, "has_line", lambda where, commit: True):
                self.github.rows.clear()
                _, [(n, _)] = self.af.file_tags(tags, found, older, "fix-b1", self.head, gh=fake_gh(self.github))
                self.assertRegex(self.github.rows[n]["body"], r"^\*\*Where:\*\* \[`a\.py:50`\]\(\S+#L50\)\n")
                self.assertRegex(self.github.rows[n]["body"], rf"- Also: {line}: wrong unit")

    def test_a_defect_the_fix_agent_reports_is_compared_in_its_own_worktree(self):   # its lines are not this checkout's
        real, tree, asked = self.rv._load_sibling("agent_found"), self.tmp / "cecelia-fix-b1", []
        with mock.patch.object(self.af._issues, "known_uids", lambda: ()), \
                mock.patch.object(real, "on_main", lambda where, root, *, moved: asked.append((where, root, moved)) or (where, None)):
            self.af.file_found({"found": [{"title": "Other bug", "where": "b.py:1", "what": "w", "kind": "Wrong result",
                                           "evidence": "e"}]}, gh=fake_gh(self.github), tree=tree)
        self.assertEqual(asked, [("b.py:1", tree, False)])

    def test_a_neighbour_like_the_fixs_own_bug_is_not_put_under_the_issue_its_pr_closes(self):
        def add(place):
            return self.github.add("Track speed skips the first frame", f"Wrong result: x\n\n**Where:** `{place}`\n", labels=["agent-found"])
        own, near = add("a.py:12"), add("a.py:80")
        f = self.af.slugged_findings(self.TWO)[0]
        tags = {f.slug: f"[{f.slug}: filed: track displacement skips the first frame]"}
        with mock.patch.object(self.af._issues, "known_uids", lambda: ()):
            _, [(n, _)] = self.af.file_tags(tags, {f.slug: f}, {f.slug: self.OLDER}, "fix-b1", self.head, gh=fake_gh(self.github), own={own})
        self.assertNotIn(n, (own, near))
        self.assertIn("`a.py:12`", self.github.rows[n]["body"])

    def test_older_findings_that_cannot_be_filed_stop_the_fix_and_are_named(self):
        with self.assertRaisesRegex(self.af.CantFile, "fanout-aaaa0001, result-bbbb0002 couldn't be filed: HTTP 502"):
            self._file_tags("[fanout-aaaa0001: filed: means skip the first frame]", "[result-bbbb0002: filed: wrong unit]",
                            create="HTTP 502")

    def rounds(self, *bodies, refuse=()):
        """`sh` whose recitals print `bodies` in turn and whose first commits are refused with `refuse`."""
        inner, bodies, refuse = self.sh(diff=self.diffs), iter(bodies), iter(refuse)

        def sh(argv, cwd, **kw):
            done = inner(argv, cwd, **kw)
            if pathlib.Path(argv[1]).name == "recital.py":
                return subprocess.CompletedProcess(argv, 0, next(bodies), "")
            if self.calls[-1][:2] == ["git", "commit"] and (why := next(refuse, None)):
                return subprocess.CompletedProcess(argv, 1, "", f"check_commit_recital: BLOCKED — {why}")
            return done
        return sh

    def ship(self, sh, *answers):
        out = io.StringIO()
        self.af.work_one(self.record, self.record["bugs"][:1], main=self.main, out=out, session=self.session(*answers),
                         sh=sh, auto_log=self.auto, gh=fake_gh(self.github))
        self.addCleanup(shutil.rmtree, self.main.parent / "cecelia-fix-fanout-b1", ignore_errors=True)
        return out.getvalue()

    STAMP = "\n_Recital stamp: fix-fanout-b1@bbbbbbbbbbbb_\n"
    PLAIN = "_Fanout audit: run_\n" + STAMP

    def logged(self, slug, branch="fix-fanout-b1", **over):
        """A finding the recital of an earlier session logged on this branch and parent commit."""
        with (self.tmp / "events.jsonl").open("a", encoding="utf-8") as fh:
            fh.write(json.dumps({"event": "result_review_finding", "commit": self.head, "branch": branch,
                                 "ts": "2026-12-21T19:16:08Z", "payload": {
                                     "slug": slug, "file": "m.py", "line": 34, "marker": "reproduced",
                                     "desc": "one track alone scores 0", **over}}) + "\n")

    def refusal(self, message, night=False):
        """What the commit hook itself says to `message` on this branch and commit; `night`: as `auto_fix` commits."""
        spec = importlib.util.spec_from_file_location("_hook", _REPO / ".claude" / "hooks" / "check_commit_recital.py")
        hook = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(hook)
        with mock.patch.object(hook, "_current_head_sha", lambda: self.head), \
                mock.patch.object(hook, "_branch_changed_files", lambda: {"a.py"}), \
                mock.patch.object(hook, "_git", lambda *a: "command\ttrue" if night else None), \
                mock.patch.object(hook, "_current_branch", lambda: "fix-fanout-b1"):
            return hook.check(message)

    def filing(self, n=41, fail=None):
        """`agent_found.file_issue` faked: what it was called with, in `self.filed`."""
        self.filed, real = [], self.rv._load_sibling("agent_found")

        def file_issue(gh, **kw):
            if fail:
                raise real.AgentFoundError(fail)
            self.filed.append(kw)
            return n, "filed"
        patch = mock.patch.object(real, "file_issue", file_issue)
        patch.start()
        self.addCleanup(patch.stop)

    #: Two findings of one review, both in the file the fix changes.
    TWO = ("- [fanout-aaaa0001] **a.py:12** — the mean skips frame 0 [**confirmed**]\n"
           "- [result-bbbb0002] **a.py:30** — wrong unit [**reproduced**]\n")
    TWO_TAGS = {"tags": ["[fanout-aaaa0001: filed: means skip the first frame]", "[result-bbbb0002: filed: areas are in pixels]"]}

    def test_older_neighbours_in_a_changed_file_ship_with_one_follow_up_issue(self):
        self.filing()
        # its own issue reads like the first one: the PR closes it, so nothing may be put there
        self.github.rows[1].update(title="means skip the first frame", body="**Where:** `a.py:12`\n", labels=[{"name": "agent-found"}])
        self.diffs, self.base_says = "d1", {"fanout-aaaa0001": self.OLDER, "result-bbbb0002": self.OLDER}
        self.wide = "diff --git a/a.py b/a.py\n--- a/a.py\n+++ b/a.py\n@@ -1,2 +1,4 @@\n+x\n+x\n one\n two\n"
        for slug, line in (("fanout-aaaa0001", 12), ("result-bbbb0002", 30)):
            self.logged(slug, file="a.py", line=line)
        with (self.tmp / "events.jsonl").open("a", encoding="utf-8") as fh:
            fh.write(json.dumps({"event": "fanout_audit_run", "commit": self.head, "branch": "fix-fanout-b1",
                                 "ts": "2026-12-21T19:16:07Z", "payload": {"duration_s": 1.0}}) + "\n")
        self.ship(self.rounds(self.TWO + self.STAMP), _answer(), self.TWO_TAGS)
        self.assertEqual(self.last_tried()["fanout-b1"]["outcome"], "fixed")
        self.assertEqual(len(self.filed), 1)
        [(asked, base)] = self.base_asked
        self.assertEqual(base, "a" * 40)   # main's commit, not the branch's
        self.assertEqual({r["slug"]: r["base_at"] for r in self.base_rows()}, {"fanout-aaaa0001": "a.py:10", "result-bbbb0002": "a.py:28"})
        self.assertIn(self.record["bugs"][0]["title"], asked)
        self.assertIn("[fanout-aaaa0001: filed: #41 means skip the first frame]", self.messages[0])
        self.assertIn("[result-bbbb0002: filed: #41 areas are in pixels]", self.messages[0])
        self.assertIn("#41", self.bodies[0])
        self.assertIn("cecelia.nightFix", self.git_c)
        self.assertIsNone(self.refusal(self.messages[0], night=True))   # what the real hook says to it
        self.assertIn("this branch changes `a.py`", self.refusal(self.messages[0]))   # and to anyone else

    def test_a_finding_repeated_from_an_earlier_round_gets_no_place_from_this_diff(self):   # its line is of another one
        self.filing()
        self.diffs, self.base_says = "d1", {"fanout-aaaa0001": self.OLDER, "result-bbbb0002": self.OLDER}
        self.wide = "diff --git a/a.py b/a.py\n--- a/a.py\n+++ b/a.py\n@@ -1,2 +1,4 @@\n+x\n+x\n one\n two\n"
        old, new = self.TWO.splitlines()
        self.ship(self.rounds("_Fanout audit — earlier rounds on this change (already logged; tag them as usual):_\n\n" + old
                              + "\n\n_Result review (evidence):_\n\n" + new + "\n" + self.STAMP), _answer(), self.TWO_TAGS)
        self.assertEqual({r["slug"]: r["base_at"] for r in self.base_rows()}, {"fanout-aaaa0001": None, "result-bbbb0002": "a.py:28"})

    def test_a_short_path_into_our_own_tooling_is_dropped(self):
        f = self.af.slugged_findings(self.BODY)[0]._replace(file="auto_fix.py")
        for at, dropped in (("scripts/judge/auto_fix.py:9", True), ("app/src/auto_fix.py:9", False), (None, False)):
            with self.subTest(at):
                self.assertEqual("own tooling" in self.af.why_dropped(f, {**self.OLDER, "base_at": at}), dropped)

    def test_a_regression_in_the_same_file_blocks(self):
        self.filing()
        self.diffs = "d1"
        self.base_says = {"fanout-aaaa0001": self.OLDER, "result-bbbb0002": {**self.OLDER, "on_base": False, "how": "gives µm here"}}
        self.ship(self.rounds(self.TWO + self.STAMP), _answer(), self.TWO_TAGS,
                  {"tags": ["[result-bbbb0002: dropped_no_action: minor]"]})
        self.assertIn("gives µm here", self.prompts[2][0])
        self.assertNotIn("fanout-aaaa0001", self.prompts[2][0])
        row = self.last_tried()["fanout-b1"]
        self.assertEqual(row["outcome"], "left")
        self.assertRegex(row["reason"], "its own fault: result-bbbb0002")
        self.assertEqual(self.messages, [])
        self.assertEqual([(f["title"], f["where"]) for f in self.filed], [("means skip the first frame", "a.py:12")])   # the older one isn't lost with the fix

    def test_older_findings_of_a_stopped_fix_are_filed_once(self):
        """A fix whose diff never settles, taken on again, then worked afresh from another commit."""
        self.diffs = [f"d{i}" for i in range(20)]
        self.base_says = {"fanout-aaaa0001": self.OLDER, "result-bbbb0002": self.OLDER}
        for slug, line in (("fanout-aaaa0001", 12), ("result-bbbb0002", 30)):
            self.logged(slug, file="a.py", line=line)
        with mock.patch.object(self.af._issues, "known_uids", lambda: ()):   # the real `file_issue`, on the faked GitHub
            had = set(self.github.rows)
            out = self.ship(self.rounds(*[self.TWO + self.STAMP] * 4), _answer(), *[self.TWO_TAGS] * 4)
            self.assertIn("still changed after 4 recital rounds", self.last_tried()["fanout-b1"]["reason"])
            [n] = set(self.github.rows) - had
            self.assertIn(f"2 finding(s) older than the fix are in #{n}", out)
            self.assertIn("areas are in pixels", self.github.rows[n]["body"])
            self.assertEqual(self.af.file_unfiled(self.main, out=io.StringIO(), auto_log=self.auto), [])   # settled in the log
            shutil.rmtree(self.main.parent / "cecelia-fix-fanout-b1", ignore_errors=True)
            self.diffs = "d1"
            self.ship(self.rounds(self.TWO + self.STAMP), _answer(), self.TWO_TAGS)   # again, on the same commit
            self.assertIn(f"[fanout-aaaa0001: filed: #{n} means skip the first frame]", self.messages[0])
            shutil.rmtree(self.main.parent / "cecelia-fix-fanout-b1", ignore_errors=True)
            self.head = "c" * 40
            self.ship(self.rounds(self.TWO + self.STAMP), _answer(), self.TWO_TAGS)   # and on a later one
        self.assertEqual(set(self.github.rows) - had, {n})
        self.assertIn(f"[fanout-aaaa0001: filed: #{n} means skip the first frame]", self.messages[1])

    def test_a_usage_limit_that_ends_the_run_does_not_lose_them(self):
        self.filing()
        self.diffs, self.base_says = ["d1", "d2"], {"fanout-aaaa0001": self.OLDER, "result-bbbb0002": self.OLDER}
        inner = self.session(_answer(), self.TWO_TAGS)

        def session(*a, **kw):
            if len(self.prompts) == 2:
                raise self.af.RateLimited("weekly limit")
            return inner(*a, **kw)
        with self.assertRaises(self.af.RateLimited):
            self.af.work_one(self.record, self.record["bugs"][:1], main=self.main, out=io.StringIO(), session=session,
                             sh=self.rounds(*[self.TWO + self.STAMP] * 2), auto_log=self.auto, gh=fake_gh(self.github))
        self.assertEqual(self.last_tried()["fanout-b1"]["stage"], "recital")
        self.assertEqual(len(self.filed), 1)

    def test_one_answered_another_way_before_the_stop_is_not_filed(self):
        self.filing()
        self.diffs, self.base_says = [f"d{i}" for i in range(9)], {"fanout-aaaa0001": self.OLDER, "result-bbbb0002": self.OLDER}
        wrong = {"tags": ["[fanout-aaaa0001: false_positive: a.py:9 starts at frame 0]"]}
        self.ship(self.rounds(*[self.TWO + self.STAMP] * 4), _answer(), self.TWO_TAGS, wrong, wrong, wrong)
        self.assertEqual([f["where"] for f in self.filed], ["a.py:30"])
        self.assertEqual({r["slug"]: r.get("dropped") for r in self.base_rows()}["fanout-aaaa0001"], "tagged false_positive after that")

    def test_what_an_earlier_run_left_only_in_the_log_is_filed_by_the_next(self):
        self.filing()
        log = self.af._older.log
        found = {f.slug: f for f in self.af.slugged_findings(self.TWO)}
        found["fanout-dddd0004"] = found["fanout-aaaa0001"]._replace(slug="fanout-dddd0004")
        for slug, f in found.items():
            self.logged(slug, file="a.py", line=f.line)
            log(f, commit=self.head, branch="fix-fanout-b1", older=True, **self.OLDER)
        self.logged("fanout-cccc0003")   # a finding nobody checked
        # one whose fix committed: the hook logged its outcome
        append_event("fanout_audit_finding_resolved", {"slug": "fanout-dddd0004", "outcome": "false_positive"}, commit=self.head,
                     branch="fix-fanout-b1")
        self.assertEqual(self.af.file_unfiled(self.main, out=io.StringIO(), auto_log=self.auto), [41])
        self.assertEqual(len(self.filed), 1)
        self.assertIn("a.py:12", self.filed[0]["where"])
        self.assertIn("a.py:30", self.filed[0]["text"])
        self.assertNotIn("dddd0004", self.filed[0]["found"])
        self.assertEqual(self.af.file_unfiled(self.main, out=io.StringIO(), auto_log=self.auto), [])

    HELD = "`app/test/suite/x.jl` holds the repro for `result-aaaa1111`\n"

    def test_a_changed_protected_test_is_put_back_before_a_round_is_spent(self):
        self.diffs, self.protected = ["d1", "d2"], [self.HELD, ""]
        self.ship(self.rounds(self.PLAIN), _answer(), {"outcome": "fixed", "title": "t", "summary": "put back"}, {"tags": []})
        self.assertIn("result-aaaa1111", self.prompts[1][0])
        self.assertEqual(self.prompts[1][1], "sid-1")
        self.assertEqual(self.last_tried()["fanout-b1"]["outcome"], "fixed")
        self.assertEqual(self.recital_input, "d2")

    def test_a_protected_test_it_has_to_change_stops_the_fix_unreviewed_whatever_it_tags(self):
        self.diffs, self.protected = "d1", [self.HELD]
        self.ship(self.rounds(), _answer(), {"outcome": "stuck", "title": "t", "summary": "It expects 0; 1 is right. "
                                             "[result-aaaa1111: false_positive: wrong]"})
        row = self.last_tried()["fanout-b1"]
        self.assertEqual((row["outcome"], row["stage"]), ("left", "staged"))
        self.assertIn("needs the maintainer: changes a protected test: " + self.HELD.strip(), row["reason"])
        self.assertIn("It expects 0; 1 is right.", row["reason"])
        self.assertEqual(self.messages, [])
        self.assertFalse(any(c[:3] == ["pixi", "run", "recital"] for c in self.calls))

    def test_the_reviewers_cost_is_shown_and_ends_no_session(self):
        self.reviewer_usd, self.diffs = 50.0, ["d1", "d2", "d2"]
        with mock.patch.dict(self.af._reviewed, clear=True):
            out = self.ship(self.rounds(self.PLAIN, self.PLAIN), _answer(), {"tags": []}, {"tags": []})
            self.assertEqual(self.af.reviewers_usd(), 100.0)
        self.assertEqual(self.last_tried()["fanout-b1"]["outcome"], "fixed")   # far over the cap, had they counted
        self.assertIn("$4.50 + $100.00 reviewers", out)

    def test_an_own_fault_fixed_when_asked_again_is_reviewed_and_ships(self):
        self.filing()
        self.diffs = ["d1", "d1", "d2"]
        self.base_says = {"fanout-aaaa0001": self.OLDER, "result-bbbb0002": {**self.OLDER, "part_of_bug": True}}
        self.ship(self.rounds(self.TWO + self.STAMP, self.TWO + self.STAMP), _answer(), self.TWO_TAGS,
                  {"tags": ["[result-bbbb0002: fixed_pre_commit]"]}, {"tags": [self.TWO_TAGS["tags"][0]]})
        self.assertEqual(self.last_tried()["fanout-b1"]["outcome"], "fixed")
        self.assertEqual(len(self.base_asked), 1)   # settled in round 1, not checked again
        self.assertIn("[result-bbbb0002: fixed_pre_commit]", self.messages[0])

    def test_a_finding_shown_older_is_its_own_once_the_fix_changes_beside_it(self):
        self.filing()
        tree = self.main.parent / "cecelia-fix-fanout-b1"
        for who, again in (("any image", self.TWO_TAGS), ("", {"tags": []})):   # filed, or dropped by the script and not tagged again
            with self.subTest(who=who):
                shutil.rmtree(tree, ignore_errors=True)
                (self.tmp / "events.jsonl").unlink(missing_ok=True)
                self.wide, self.base_asked[:], self.filed[:] = "", [], []
                self.diffs = ["d1", "d2", "d2"]
                self.base_says = {s: {**self.OLDER, "who_hits": who} for s in ("fanout-aaaa0001", "result-bbbb0002")}
                sh = self.rounds(self.TWO + self.STAMP, self.TWO + self.STAMP)

                def widened(argv, cwd, **kw):   # round 2 reviews a diff that changes line 12
                    if self.base_asked and "-W" in argv:
                        self.wide = "diff --git a/a.py b/a.py\n--- a/a.py\n+++ b/a.py\n@@ -11,2 +11,3 @@\n x\n+y\n z\n"
                    return sh(argv, cwd, **kw)
                self.ship(widened, _answer(), self.TWO_TAGS, again, {"tags": []})
                self.assertEqual((self.messages, [f["where"] for f in self.filed]), ([], ["a.py:30"] if who else []))   # the other one
                self.assertRegex(self.last_tried()["fanout-b1"]["reason"], "its own fault: fanout-aaaa0001: it is in the lines")

    def test_a_dropped_finding_a_new_check_says_somebody_hits_is_filed(self):
        self.filing()
        one = self.TWO.splitlines(True)[0]
        self.diffs, self.base_says = ["d1", "d2", "d2"], {"fanout-aaaa0001": {**self.OLDER, "command": "", "output": "", "who_hits": ""}}
        sh = self.rounds(one + self.STAMP, one + self.STAMP)

        def widened(argv, cwd, **kw):   # round 2's diff changes that function, far from line 12: it takes a run now
            if self.base_asked and "-W" in argv:
                self.base_says = {"fanout-aaaa0001": self.OLDER}
                self.wide = ("diff --git a/a.py b/a.py\n--- a/a.py\n+++ b/a.py\n@@ -10,12 +10,13 @@\n" + " x\n" * 12 + "+y\n")
            return sh(argv, cwd, **kw)
        self.ship(widened, _answer(), {"tags": [self.TWO_TAGS["tags"][0]]}, {"tags": []})
        self.assertEqual((len(self.base_asked), len(self.filed)), (2, 1))
        self.assertIn("[fanout-aaaa0001: filed: #41 the mean skips frame 0]", self.messages[0])

    def test_an_own_fault_called_fixed_with_no_change_blocks(self):
        self.diffs, self.base_says = "d1", {"fanout-aaaa0001": self.OLDER, "result-bbbb0002": {**self.OLDER, "on_base": False}}
        self.ship(self.rounds(self.TWO + self.STAMP), _answer(), self.TWO_TAGS, {"tags": ["[result-bbbb0002: fixed_pre_commit]"]})
        self.assertRegex(self.last_tried()["fanout-b1"]["reason"], "calls its own fault fixed")
        self.assertEqual(self.messages, [])

    def test_what_cannot_be_shown_to_be_older_blocks(self):
        for name, said in (("no answer", {}), ("no run", {"result-bbbb0002": {**self.OLDER, "command": "", "output": ""}})):
            with self.subTest(name=name):
                self.auto.unlink(missing_ok=True)
                (self.tmp / "events.jsonl").unlink(missing_ok=True)
                self.diffs, self.base_says = "d1", said
                tags = {"tags": ["[result-bbbb0002: filed: areas are in pixels]"]}
                self.ship(self.rounds(self.TWO.splitlines(True)[1] + self.STAMP), _answer(), tags, tags)
                row = self.last_tried()["fanout-b1"]
                self.assertEqual((row["outcome"], row["stage"]), ("left", "staged"))
                self.assertEqual(self.messages, [])
                shutil.rmtree(self.main.parent / "cecelia-fix-fanout-b1", ignore_errors=True)

    def test_a_drop_of_a_shown_wrong_result_is_checked_too(self):
        self.diffs, self.base_says = "d1", {"result-bbbb0002": {**self.OLDER, "on_base": False}}
        tags = {"tags": ["[result-bbbb0002: dropped_no_action: the same on main already]"]}
        self.ship(self.rounds(self.TWO.splitlines(True)[1] + self.STAMP), _answer(), tags, tags)
        self.assertEqual((len(self.base_asked), self.messages), (1, []))
        self.assertIn("its own fault: result-bbbb0002", self.last_tried()["fanout-b1"]["reason"])

    def test_a_number_the_agent_gives_itself_does_not_skip_the_check(self):
        self.diffs, self.base_says = "d1", {}
        tags = {"tags": ["[result-bbbb0002: filed: #7 areas are in pixels]"]}
        self.ship(self.rounds(self.TWO.splitlines(True)[1] + self.STAMP), _answer(), tags, tags)
        self.assertEqual((len(self.base_asked), self.messages), (1, []))

    def test_an_older_finding_ordinary_use_does_not_hit_is_dropped_and_logged(self):
        self.filing()
        self.diffs, self.base_says = "d1", {"result-bbbb0002": {**self.OLDER, "who_hits": ""}}
        self.ship(self.rounds(self.TWO.splitlines(True)[1] + self.STAMP), _answer(),
                  {"tags": ["[result-bbbb0002: filed: areas are in pixels]"]})
        self.assertEqual(self.filed, [])
        self.assertIn("[result-bbbb0002: dropped_no_action: older than this fix, and ordinary use doesn't hit it]", self.messages[0])
        last = self.base_rows()[-1]
        self.assertEqual((last["slug"], last["file"], last["dropped"], last["command"]),
                         ("result-bbbb0002", "a.py", "ordinary use doesn't hit it", "julia t.jl"))

    def test_a_follow_up_issue_that_cannot_be_opened_keeps_the_fix_and_its_findings(self):
        self.filing(fail="HTTP 502")
        self.diffs, self.base_says = "d1", {"fanout-aaaa0001": self.OLDER, "result-bbbb0002": self.OLDER}
        self.ship(self.rounds(self.TWO + self.STAMP), _answer(), self.TWO_TAGS)
        row = self.last_tried()["fanout-b1"]
        self.assertEqual((row["outcome"], row["stage"]), ("left", "recital"))   # a later run takes it on
        self.assertIn("fanout-aaaa0001, result-bbbb0002 couldn't be filed: HTTP 502", row["reason"])
        self.assertEqual(self.messages, [])
        self.assertEqual([r["slug"] for r in self.base_rows()], ["fanout-aaaa0001", "result-bbbb0002"])

    def test_a_base_check_that_does_not_run_leaves_the_fix_for_a_later_run(self):
        self.diffs, self.base_says = "d1", self.af._older.CheckFailed("the agent timed out", 1.0)
        self.ship(self.rounds(self.TWO + self.STAMP), _answer(), self.TWO_TAGS)
        row = self.last_tried()["fanout-b1"]
        self.assertEqual(row["stage"], "recital")
        self.assertIn("the agent timed out", row["reason"])

    def test_findings_an_earlier_session_left_untagged_are_asked_for_in_the_rounds(self):
        # a resumed fix is on the same parent commit, so the hook also wants the tags of the session before it
        self.diffs = "d1"
        self.logged("result-97cc9ad2")
        self.logged("result-0000ffff", branch="another")
        self.ship(self.rounds(self.PLAIN), _answer(), {"tags": ["[result-97cc9ad2: fixed_pre_commit]"]})
        self.assertIn("- [result-97cc9ad2] m.py:34 (reproduced): one track alone scores 0", self.prompts[1][0])
        self.assertNotIn("result-0000ffff", self.prompts[1][0])
        self.assertIsNone(self.refusal(self.messages[0]))

    def test_a_commit_refused_over_a_tag_asks_the_same_agent_once_more(self):
        self.diffs = "d1"
        self.logged("result-97cc9ad2")
        why = self.refusal("no tags")
        self.assertIn("result-97cc9ad2", why)
        out = self.ship(self.rounds(self.PLAIN, refuse=[why]), _answer(), {"tags": []},
                        {"tags": ["[result-97cc9ad2: false_positive: two tracks\nare needed]"]})
        prompt, resumed = self.prompts[2]
        self.assertEqual(resumed, "sid-1")
        self.assertIn(why, prompt)
        self.assertIn("one track alone scores 0", prompt)
        self.assertEqual(len(self.messages), 2)
        self.assertIsNone(self.refusal(self.messages[1]))   # on one line: the hook reads it
        self.assertEqual(self.last_tried()["fanout-b1"]["outcome"], "fixed")
        self.assertIn("asking for them once more", out)

    def test_the_hooks_tag_refusals_are_told_from_its_others(self):
        self.logged("result-97cc9ad2")
        for message in ("no tags", "[result-97cc9ad2: false_positive]", "[result-97cc9ad2: shipped_with_finding: x]",
                        "[result-97cc9ad2: filed: no number]", "- [conv-0000aaaa] **a.py:1** — x [**should reuse**]"):
            with self.subTest(message=message):
                self.assertRegex(f"BLOCKED — {self.refusal(message)}", self.af._TAGS_REFUSED)
        self.logged("tv-0000aaaa", file="?")   # nothing shows the branch leaves its file alone
        filed = self.refusal("[tv-0000aaaa: filed: #7 x] [result-97cc9ad2: fixed_pre_commit]")
        self.assertRegex(f"BLOCKED — {filed}", self.af._TAGS_REFUSED)
        stamped = "_Recital stamp: other@aaaaaaaaaaaa_"
        self.assertNotRegex(f"BLOCKED — {self.refusal(stamped)}", self.af._TAGS_REFUSED)

    def test_refused_twice_the_fix_stays_for_a_later_run_and_the_log_names_the_slug(self):
        self.diffs = "d1"
        self.logged("result-97cc9ad2")
        why = self.refusal("no tags")
        self.ship(self.rounds(self.PLAIN, refuse=[why] * 3), _answer(), {"tags": []}, {"tags": []})
        self.assertEqual(len(self.messages), 2)   # one more ask, not a loop
        row = self.last_tried()["fanout-b1"]
        self.assertEqual(row["stage"], "recital")
        self.assertIn("result-97cc9ad2", row["reason"])
        self.assertFalse(any(c[:2] == ["git", "push"] for c in self.calls))

    def test_a_recital_that_dies_leaves_the_fix_for_a_later_run(self):
        self.diffs = "d1"
        self.ship(self.rounds("no stamp"), _answer())
        row = self.last_tried()["fanout-b1"]
        self.assertIn("recital failed", row["reason"])
        self.assertEqual(row["stage"], "recital")

    def test_a_refusal_that_no_tag_answers_goes_to_the_owner(self):
        self.diffs = "d1"
        self.ship(self.rounds(self.PLAIN, refuse=["the message carries recital output for a different change"]), _answer(),
                  {"tags": []})
        self.assertEqual((len(self.prompts), self.last_tried()["fanout-b1"]["stage"]), (2, "staged"))

    def test_a_diff_changed_while_tagging_again_is_not_committed(self):
        self.diffs = ["d1", "d1", "d2"]
        self.logged("result-97cc9ad2")
        self.ship(self.rounds(self.PLAIN, refuse=[self.refusal("no tags")]), _answer(), {"tags": []},
                  {"tags": ["[result-97cc9ad2: fixed_pre_commit]"]})
        self.assertEqual(len(self.messages), 1)   # the refused one
        self.assertEqual(self.last_tried()["fanout-b1"]["stage"], "recital")

    def test_every_round_is_limited_to_the_fixs_own_bug(self):
        for n in range(1, self.af.RECITAL_ROUNDS + 1):
            self.assertIn(self.af.OWN_BRIEF, self.af.tags_brief("body", n))
        self.assertNotIn("sibling", self.af.fix_brief(self.record, self.record["bugs"][:1], self.main, "b"))


class GatingTest(unittest.TestCase):
    """macOS checks don't gate a fix PR; a job no runner took is GitHub's, not the change's."""
    af = _load("auto_fix")

    @staticmethod
    def sh(*outs):
        outs = list(outs)
        return lambda argv, cwd, **k: subprocess.CompletedProcess(argv, *(outs.pop(0) if len(outs) > 1 else outs[0]))

    def test_macos_checks_are_neither_waited_for_nor_counted(self):
        view = {"statusCheckRollup": [_check("ubuntu-latest — py"), _check("macos-latest — py", "FAILURE"),
                                      _check("macos-latest — julia", None, "QUEUED")], "mergeable": "MERGEABLE"}
        verdict, red = self.af.watch("pr", pathlib.Path("."), self.sh((0, json.dumps(view), "")), out=io.StringIO())
        self.assertEqual((verdict, red), ("pass", []))

    def test_a_cancelled_job_no_runner_took_never_ran(self):
        cancelled = _check("windows-latest — py", "CANCELLED", job=3)
        self.assertTrue(self.af.never_ran(cancelled, pathlib.Path("."), self.sh((0, "\n", ""))))
        self.assertFalse(self.af.never_ran(cancelled, pathlib.Path("."), self.sh((0, "GitHub Actions 1\n", ""))))
        self.assertFalse(self.af.never_ran(cancelled, pathlib.Path("."), self.sh((1, "", "HTTP 502"))))
        self.assertFalse(self.af.never_ran(_check("py", "FAILURE", job=3), pathlib.Path("."), self.sh((0, "", ""))))
        self.assertTrue(self.af.infra_failure([cancelled], pathlib.Path("."), self.sh((0, "", ""))))

    def test_open_fix_prs_counts_and_none_when_gh_cant_say(self):
        with mock.patch.object(self.af, "merged_pr_heads", return_value=[{"headRefName": "fix-a"}] * 2) as heads:
            self.assertEqual(self.af.open_fix_prs(pathlib.Path(".")), 2)
        self.assertEqual((heads.call_args.kwargs["state"], heads.call_args.kwargs["prefix"]), ("open", "fix-"))
        with mock.patch.object(self.af, "merged_pr_heads", return_value=None):
            self.assertIsNone(self.af.open_fix_prs(pathlib.Path(".")))



class RerunHeldTest(unittest.TestCase):
    """`rerun_held`: a fix PR's cancelled jobs and red macOS ones are re-run until GitHub's attempts run out."""

    def setUp(self):
        self.af = _load("auto_fix")
        self.calls, self.prs, self.runs = [], [], {}

    def sh(self, argv, cwd, input=None, **_):
        self.calls.append(list(argv))
        if argv[:3] == ["gh", "pr", "list"]:
            return subprocess.CompletedProcess(argv, 0, json.dumps(self.prs), "")
        if argv[:2] == ["gh", "api"]:
            run_id = argv[2].rsplit("/", 1)[1]
            return subprocess.CompletedProcess(argv, 0, self.runs.get(run_id, "") + "\n", "")
        return subprocess.CompletedProcess(argv, 0, "", "")

    def pr(self, *checks, branch="fix-fanout-b1"):
        self.prs.append({"number": len(self.prs) + 1, "headRefName": branch, "statusCheckRollup": list(checks)})

    def run_it(self):
        return self.af.rerun_held(pathlib.Path("."), out=io.StringIO(), sh=self.sh)

    def test_a_cancelled_macos_job_on_a_green_pr_is_re_run(self):
        self.pr(_check("ubuntu-latest — py"), _check("macos-latest — py", "CANCELLED", job=7))
        self.runs["5"] = "completed\t1"
        self.assertEqual(self.run_it(), ["5"])
        self.assertIn(["gh", "run", "rerun", "5", "--failed"], self.calls)

    def test_a_red_macos_job_on_a_green_pr_is_re_run(self):
        self.pr(_check("ubuntu-latest — py"), _check("macos-latest — api", "FAILURE", job=7))
        self.runs["5"] = "completed\t2"
        self.assertEqual(self.run_it(), ["5"])
        self.assertIn(["gh", "run", "rerun", "5", "--failed"], self.calls)

    def test_no_re_run_past_the_attempts_while_running_or_beside_a_real_failure(self):
        cancelled = _check("macos-latest — py", "CANCELLED", job=7)
        for runs, extra, branch in (({"5": f"completed\t{self.af.RERUN_ATTEMPTS}"}, [], "fix-a"),
                                    ({"5": "in_progress\t1"}, [], "fix-a"),
                                    ({"5": "completed\t1"}, [_check("ubuntu-latest — py", "FAILURE", job=8)], "fix-a"),
                                    ({"5": "completed\t1"}, [], "feature-x")):
            with self.subTest(runs=runs, extra=extra, branch=branch):
                self.calls, self.prs, self.runs = [], [], runs
                self.pr(cancelled, *extra, branch=branch)
                self.assertEqual(self.run_it(), [])
                self.assertFalse(any(c[:3] == ["gh", "run", "rerun"] for c in self.calls))

    def test_gh_failing_to_list_re_runs_nothing(self):
        bad = lambda argv, cwd, **_: subprocess.CompletedProcess(argv, 1, "", "HTTP 502")   # noqa: E731
        self.assertEqual(self.af.rerun_held(pathlib.Path("."), out=io.StringIO(), sh=bad), [])



class UpkeepTest(_AutoFixture):
    """`upkeep` (the night tick's, every 15 min): one GraphQL read of the open PRs, `rerun_held` on them,
    then the green fix PRs a session would have set to merge on their own (`arm_green`)."""

    def setUp(self):
        super().setUp()
        self.nodes, self.runs, self.graphql = [], {"5": "completed\t1"}, 0

    def gh(self, argv, cwd, input=None, **_):
        argv = list(argv)
        self.calls.append(argv)
        if argv[:3] == ["gh", "api", "graphql"]:
            self.graphql += 1
            data = {"data": {"repository": {"pullRequests": {"nodes": self.nodes}}}}
            return subprocess.CompletedProcess(argv, 0, json.dumps(data), "")
        if argv[:2] == ["gh", "api"] and argv[2].endswith("/files"):
            return subprocess.CompletedProcess(argv, 0, "docs/UI.md\n", "")
        if argv[:2] == ["gh", "api"]:
            return subprocess.CompletedProcess(argv, 0, self.runs.get(argv[2].rsplit("/", 1)[1], "") + "\n", "")
        return subprocess.CompletedProcess(argv, 0, "", "")

    def node(self, n, *checks, branch=None, mergeable="MERGEABLE", armed=False, disabled=0):
        """A PR as `_OPEN_PRS_QUERY` returns it (the shape checked against GitHub on 2026-12-19)."""
        self.nodes.append({"number": n, "url": f"https://github.com/o/r/pull/{n}", "headRefName": branch or f"fix-k{n}",
                           "mergeable": mergeable, "autoMergeRequest": {"enabledAt": "x"} if armed else None,
                           "timelineItems": {"filteredCount": disabled},
                           "commits": {"nodes": [{"commit": {"statusCheckRollup": {"contexts": {"nodes": [
                               {"__typename": "CheckRun", **c} for c in checks]}}}}]}})

    def row(self, n, *, outcome="fixed", merges=True, key=None):
        self.rv.append_auto({"record": self.record["date"], "ref": "#1", "key": key or f"k{n}", "outcome": outcome,
                             "reason": "r", "pr_url": f"https://github.com/o/r/pull/{n}",
                             **({"merges": True} if merges else {})}, self.auto)

    def upkeep(self):
        out = io.StringIO()
        code = self.af.upkeep(self.main, out=out, sh=self.gh, auto_log=self.auto)
        return code, out.getvalue()

    def armed(self):
        return [c[3] for c in self.calls if c[:3] == ["gh", "pr", "merge"]]

    def test_green_fix_prs_a_session_would_arm_are_armed_and_held_jobs_re_run_from_one_read(self):
        green = (_check("ubuntu-latest — py"),)
        self.node(1, *green, _check("macos-latest — py", "CANCELLED", job=7))   # fixed, merges: armed, macOS re-run
        self.node(2, *green)                       # result impact (no `merges`): waits for the owner
        self.node(3, *green, armed=True)           # set already
        self.node(4, *green, disabled=1)           # the owner turned it off
        self.node(5, _check("ubuntu-latest — py", "FAILURE", job=8))   # red
        self.node(6, *green, mergeable="CONFLICTING")
        self.node(7, *green, branch="feature-x")   # not a fix PR
        self.node(8, *green)                       # a bundle with one bug `left`: the owner's
        for n in (1, 3, 4, 5, 6, 7):
            self.row(n)
        self.row(2, merges=False)
        self.row(8, key="k8a")
        self.row(8, key="k8b", outcome="left")
        code, out = self.upkeep()
        self.assertEqual(code, 0)
        self.assertEqual(self.graphql, 1)
        self.assertEqual(self.armed(), ["https://github.com/o/r/pull/1"])
        self.assertEqual([c for c in self.calls if c[:3] == ["gh", "run", "rerun"]], [["gh", "run", "rerun", "5", "--failed"]])
        self.assertIn("7 open fix PR(s) · 1 run(s) re-run · 1 set to auto-merge", out)

    def test_a_held_job_on_another_pr_set_to_auto_merge_is_re_run_and_nothing_else_is_done_to_it(self):
        # a parked session's PR: its run has ended, and only the cancelled macOS job keeps it out
        self.node(1, _check("ubuntu-latest — py"), _check("macos-latest — py", "CANCELLED", job=7), branch="docs/x", armed=True)
        self.node(2, _check("ubuntu-latest — py"), _check("macos-latest — py", "CANCELLED", job=7), branch="docs/y")
        self.row(1)
        code, out = self.upkeep()
        self.assertEqual((code, self.armed()), (0, []))
        self.assertEqual([c for c in self.calls if c[:3] == ["gh", "run", "rerun"]], [["gh", "run", "rerun", "5", "--failed"]])
        self.assertIn("0 open fix PR(s) · 1 run(s) re-run · 0 set to auto-merge", out)

    def test_a_pr_with_no_row_is_left_alone(self):
        self.node(1, _check("ubuntu-latest — py"))   # opened by hand, or before `merges` rows existed
        self.assertEqual((self.upkeep()[0], self.armed()), (0, []))

    def test_gh_or_the_network_failing_does_nothing_and_says_so(self):
        for done in ((1, "", "error connecting to api.github.com"), (0, "<html>502</html>", ""), (0, '{"data": null}', "")):
            with self.subTest(done=done):
                self.calls = []
                bad = lambda argv, cwd, **_: (self.calls.append(list(argv)),   # noqa: E731
                                              subprocess.CompletedProcess(argv, *done))[1]
                out = io.StringIO()
                self.assertEqual(self.af.upkeep(self.main, out=out, sh=bad, auto_log=self.auto), 1)
                self.assertEqual(len(self.calls), 1)
                self.assertIn("couldn't list the open fix PRs", out.getvalue())

    def test_the_script_runs_upkeep_then_the_main_watch_on_its_own_checkout(self):
        main_ci = self.rv._load_sibling("main_ci")
        for night in (False, True):   # an issue is filed only when a fix run can take it
            with self.subTest(night=night), mock.patch.object(self.af, "upkeep", return_value=0) as up, \
                    mock.patch.object(self.af, "is_night", return_value=night), mock.patch.object(main_ci, "watch") as watch:
                self.assertEqual(self.af.main(["--upkeep"]), 0)
                self.assertEqual((up.call_args.args[0], watch.call_args.args[0]), (self.af._REPO, self.af._REPO))
                self.assertEqual(watch.call_args.kwargs["file"] is not None, night)


class RatchetsBriefTest(_AutoFixture):
    """Every brief whose work is pushed asks for the Julia ratchets: #3100's fix went red on every OS from one."""

    def test_fix_ci_and_conflict_briefs_name_the_ratchets_task(self):
        bugs = [self.record["bugs"][0]]
        for brief in (self.af.fix_brief(self.record, bugs, self.main, "fix-a"), self.af.ci_brief("pr", ["py"], "log"),
                      self.af.conflict_brief(["a.py"])):
            self.assertIn("pixi run test-ratchets", brief)

    def test_the_ratchets_task_exists_and_runs_ratchets_jl(self):
        import tomllib
        tasks = tomllib.loads((_REPO / "pixi.toml").read_text(encoding="utf-8"))["tasks"]
        self.assertIn("test/suite/ratchets.jl", tasks["test-ratchets"]["cmd"])
        self.assertTrue((_REPO / tasks["test-ratchets"]["cwd"] / "test" / "suite" / "ratchets.jl").is_file())


af = load_judge("auto_fix")


class ClosingTest(unittest.TestCase):
    """Only the session's own `Fixes #N` closes an issue: GitHub reads the squash commit and the PR's text."""

    def test_an_issue_the_agent_or_a_review_names_is_not_closed(self):
        bugs = [{"key": "issue-7", "number": 7, "id": "#7"}, {"key": "issue-8", "number": 8, "id": "#8"}]
        said = {"title": "fix: a, closes GH-9", "summary": "The old commit fixes #3260 too.",
                "found": [{"title": "resolves https://github.com/o/r/issues/11"}], "bugs": [
                    {"key": "issue-7", "outcome": "fixed", "reason": "done"},
                    {"key": "issue-8", "outcome": "left", "reason": "closes #3331 first"}]}
        answer, cost = af.quiet_reply((said, 1.5))
        self.assertEqual((cost, answer["title"], answer["found"][0]["title"]), (1.5, "fix: a, closes issue 9", "resolves issue 11"))
        recital = public_text.quiet_closing("- [plan-0aecb0df] #3260 (`issue-3260`) is open; it says Fixes #3260, resolved: o/r#3331")
        self.assertIn("#3260 (`issue-3260`) is open", recital)   # a mention is left as it is
        answer[af.FOUND_KEY] = [(12, "Another defect")]   # filed just now, not fixed
        for text in (af.commit_message({}, bugs, answer, [], recital), af.pr_body({}, bugs, answer)):
            self.assertEqual({int(m[3]) for m in public_text.CLOSES.finditer(text)}, {7}, text)


if __name__ == "__main__":
    unittest.main()
