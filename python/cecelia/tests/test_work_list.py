"""The work list (`effectiveness.work`, `work_view`): where each piece of work lands, and the keys.

`_pr` is a record as `gh pr list --json …` returned it for #3536, with the fields a case changes.
"""
import dataclasses
import datetime as dt
import json
import os
import pathlib
import subprocess
import sys
import tempfile
import textwrap
import time
import unittest
from unittest import mock

from cecelia.effectiveness import git_context, work
from cecelia.effectiveness.agents import AgentRow, PrCache
from cecelia.effectiveness.work import (ENDED, HOLD, MERGED, RUNNING, NEEDS_YOU, IDLE, STUCK, PARKED, Conflicts, Job, Snapshot,
                                        apply_notes, build, hold_note, load_notes, questions, read_jobs, save_note, settle)
from cecelia.effectiveness.console import _ANSI_RE, DashboardState
from cecelia.effectiveness.work_view import _SELECTED, FOLDED, WorkView

SINCE = dt.datetime(2026, 12, 29, 18, tzinfo=dt.timezone.utc)
GREEN = {"__typename": "CheckRun", "completedAt": "2026-12-29T21:58:11Z", "conclusion": "SUCCESS", "name": "api",
         "startedAt": "2026-12-29T21:46:02Z", "status": "COMPLETED", "workflowName": "CI"}
RED = {**GREEN, "conclusion": "FAILURE"}
PENDING = {**GREEN, "completedAt": "0001-01-01T00:00:00Z", "conclusion": "", "status": "IN_PROGRESS"}


def _pr(number=3536, branch="feat/correction-one-row", **fields):
    return {"autoMergeRequest": None, "baseRefName": "main", "headRefName": branch, "headRefOid": f"{number:040x}",
            "isDraft": False, "mergeable": "MERGEABLE", "mergedAt": None, "number": number, "state": "OPEN",
            "statusCheckRollup": [GREEN], "title": f"PR {number}", **fields}


def _merged(number, branch, at="2026-12-29T19:37:37Z", **fields):
    return _pr(number, branch, state="MERGED", mergedAt=at, mergeable="UNKNOWN", **fields)


def _build(prs, rows=(), **kw):
    return build(prs, rows, since=SINCE, **kw)


def _on(pr, name="window", status="idle", **kw):
    """A window sitting on that PR's branch."""
    return AgentRow(name, status, "wt", pr["headRefName"], pr=pr["number"], pr_state=pr["state"], session_id=name, **kw)


class PrSectionTest(unittest.TestCase):
    def one(self, pr, rows=(), **kw):
        found = [w for w in _build([pr], rows, **kw) if w.pr == pr["number"]]
        self.assertEqual(len(found), 1)
        return found[0]

    def test_what_github_says_decides_when_no_session_does(self):
        for fields, section, why in (
                ({}, NEEDS_YOU, "green, not set to merge"),
                ({"statusCheckRollup": [GREEN, RED]}, STUCK, "1 check red, no session on it"),
                ({"mergeable": "CONFLICTING"}, STUCK, "conflicts with main, no session on it"),
                ({"statusCheckRollup": [GREEN, PENDING]}, RUNNING, "checks running"),
                ({"autoMergeRequest": {"mergeMethod": "SQUASH"}}, RUNNING, "merges by itself"),
                ({"autoMergeRequest": {"mergeMethod": "SQUASH"}, "statusCheckRollup": [RED]}, STUCK, "1 check red, no session on it"),
                ({"isDraft": True}, STUCK, "a draft, no session on it"),
                ({"statusCheckRollup": []}, STUCK, "no checks ran, no session on it"),
                ({"mergeable": "UNKNOWN"}, RUNNING, "GitHub is still checking for conflicts")):
            with self.subTest(fields=fields):
                got = self.one(_pr(**fields))
                self.assertEqual((got.section, got.why), (section, why))

    def test_a_session_at_work_moves_a_red_or_green_pr_and_an_idle_one_does_not(self):
        red, green = _pr(statusCheckRollup=[RED]), _pr()
        self.assertEqual(self.one(red, [_on(red, status="busy")]).section, RUNNING)
        self.assertEqual(self.one(green, [_on(green, status="busy")]).section, RUNNING)
        idle = self.one(red, [_on(red)])
        self.assertEqual((idle.section, idle.why), (STUCK, "1 check red, its session is idle"))
        self.assertEqual(self.one(green, [_on(green)]).section, NEEDS_YOU)

    def test_a_question_outranks_running_checks_and_is_quoted(self):
        pr = _pr(statusCheckRollup=[PENDING])
        got = self.one(pr, [_on(pr)], asks={"window": ["Which colour?", "And the width?"]})
        self.assertEqual((got.section, got.why), (NEEDS_YOU, "(2 questions) Which colour?"))

    def test_a_window_behind_the_usage_limit_needs_the_maintainer_a_background_run_does_not(self):
        pr = _pr(statusCheckRollup=[RED])
        stop = {"window": "You've hit your 5-hour limit"}
        self.assertEqual(self.one(pr, [_on(pr)], limit_stops=stop).section, NEEDS_YOU)
        why = "limit, resumable from Wed 23:02"
        self.assertEqual(self.one(pr, [_on(pr, bg=True)], limit_stops=stop, stalled=[({"session": "window"}, why)]).section, RUNNING)
        out = "limit, resumed 3 times today, again once a day has passed"
        self.assertEqual(self.one(pr, [_on(pr, bg=True)], stalled=[({"session": "window"}, out)]).section, STUCK)

    def test_a_pr_whose_session_moved_on_or_ended_still_has_its_row(self):
        old, new = _pr(3474, "feat/a", statusCheckRollup=[RED]), _pr(3475, "feat/b")
        got = {w.pr: w for w in _build([new, old], [_on(new)], jobs=[Job("s-old", "fix run", frozenset({3474}))])}
        self.assertEqual((got[3474].section, got[3474].why), (STUCK, "1 check red, its session ended"))
        self.assertEqual((got[3474].session_id, got[3474].bg), ("s-old", True))   # Enter opens it

    def test_a_parked_pr_waits_for_the_night_even_when_it_is_red(self):
        pr = _pr(statusCheckRollup=[RED])
        got = _build([pr], parked=[{"session": "p", "name": "x", "branch": pr["headRefName"]}])
        self.assertEqual([(w.section, w.pr) for w in got], [(PARKED, 3536)])   # and no second row for the session


class StackTest(unittest.TestCase):
    """GitHub says merged of a PR that went into another PR's branch; `main` doesn't have it."""

    def test_a_pr_merged_into_an_open_prs_branch_is_named_there_not_listed_as_merged(self):
        got = _build([_merged(3537, "docs/guide", baseRefName="feat/correction-one-row"), _pr()])
        self.assertEqual([(w.pr, w.notes) for w in got], [(3536, ("also holds #3537",))])

    def test_it_counts_as_merged_only_if_its_base_merged_after_it(self):
        top = _merged(3537, "docs/guide", baseRefName="feat/correction-one-row")
        for base_at, section in (("2026-12-29T22:00:00Z", MERGED), ("2026-12-29T19:00:00Z", STUCK)):
            with self.subTest(base_at=base_at):
                got = {w.pr: w for w in _build([top, _merged(3536, "feat/correction-one-row", base_at)])}
                self.assertEqual(got[3537].section, section)
        self.assertEqual(got[3537].why, "merged into feat/correction-one-row, not main")

    def test_a_green_stacked_pr_names_the_one_to_merge_first(self):
        got = {w.pr: w for w in _build([_pr(3536, baseRefName="feat/quick"), _pr(3534, "feat/quick")])}
        self.assertEqual((got[3536].section, got[3536].why), (STUCK, "merge #3534 first, no session on it"))


class SessionRowTest(unittest.TestCase):
    def test_sessions_without_a_pr(self):
        rows = [AgentRow("idle", "idle", None, None, session_id="a", recap=("t", "The README is\nmerged.")),
                AgentRow("busy", "busy", "wt", "feat/x", session_id="b"),
                AgentRow("watch", "shell", None, None, session_id="c"),
                AgentRow("asks", "idle", None, None, session_id="d"),
                AgentRow("night fix", "busy", None, None, session_id="e", auto=True)]
        got = {w.title: (w.section, w.why) for w in _build([], rows, asks={"d": ["Go?"]})}
        self.assertEqual(got, {"idle": (IDLE, "The README is merged."), "busy": (RUNNING, "working"),
                               "watch": (RUNNING, "waits for a command it runs"), "asks": (NEEDS_YOU, "Go?")})

    def test_a_session_whose_pr_merged_keeps_what_it_says(self):
        pr, job = _merged(2, "feat/a"), Job("s", "run", frozenset({2}))
        on_next = AgentRow("run", "busy", "wt", "feat/next", session_id="s")
        parked = {"session": "s", "name": "run", "branch": "feat/a"}
        for rows, kw, section in (([on_next], {"jobs": [job]}, RUNNING),
                                  ([_on(pr, "s")], {"jobs": [job], "asks": {"s": ["Which one?"]}}, NEEDS_YOU),
                                  ([_on(pr, "s")], {}, IDLE),
                                  ([], {"jobs": [Job("s", "run", frozenset({2}), blocked="a channel")]}, NEEDS_YOU),
                                  ([], {"jobs": [job], "asked": [(parked, "review it")]}, NEEDS_YOU),
                                  ([], {"jobs": [job], "parked": [parked]}, PARKED)):
            with self.subTest(section=section, kw=kw):
                got = _build([pr], rows, **kw)
                self.assertEqual([(w.section, w.key) for w in got], [(MERGED, "pr-2"), (section, "session-s")])

    def test_a_red_pr_says_its_session_is_on_other_work_and_that_session_has_a_row(self):
        old = _pr(3474, "feat/a", statusCheckRollup=[RED])
        row = AgentRow("w", "idle", "wt", "feat/b", session_id="s")
        got = _build([old], [row], jobs=[Job("s", "w", frozenset({3474}))], asks={"s": ["Go?"]})
        self.assertEqual([(w.section, w.why) for w in got],
                         [(STUCK, "1 check red, its session is on other work"), (NEEDS_YOU, "Go?")])

    def test_a_parked_session_with_a_green_pr_has_one_row(self):
        got = _build([_pr()], parked=[{"session": "s", "name": "x", "branch": "feat/correction-one-row"}])
        self.assertEqual([w.section for w in got], [NEEDS_YOU])

    def test_a_parked_session_that_moved_to_another_branch_keeps_its_question(self):
        row = AgentRow("w", "idle", "wt", "feat/b", session_id="s")
        got = _build([_pr(branch="feat/a")], [row], asks={"s": ["Go?"]},
                     parked=[{"session": "s", "name": "w", "branch": "feat/a"}])
        self.assertEqual([(w.pr, w.why) for w in got], [(3536, "green, not set to merge"), (None, "Go?")])

    def test_old_merges_are_not_loaded_as_a_backlog(self):
        self.assertEqual(_build([_merged(3500, "a", "2026-12-28T10:00:00Z")]), [])

    def test_what_an_ended_session_left_keeps_a_row(self):
        got = _build([], jobs=[Job("s1", "lab run", blocked="which channel?")],
                     asked=[({"session": "s2", "name": "audit"}, "ended without a PR")],
                     parked=[{"session": "s3", "name": "later", "branch": "b"}])
        self.assertEqual({(w.title, w.section, w.session_id) for w in got},
                         {("lab run", NEEDS_YOU, "s1"), ("audit", NEEDS_YOU, "s2"), ("later", PARKED, "")})


class ReadingTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.dir = pathlib.Path(tmp.name)

    def test_jobs_as_claude_code_writes_them(self):
        def put(short, **fields):
            (self.dir / "jobs" / short).mkdir(parents=True)
            (self.dir / "jobs" / short / "state.json").write_text(json.dumps(
                {"state": "done", "name": short, "sessionId": f"{short}-id", "updatedAt": "2026-12-08T09:52:38.152Z",
                 "children": [{"id": "2822", "href": "https://github.com/schienstockd/cecelia/pull/2822", "kind": "pr"}],
                 **fields}), encoding="utf-8")
        put("done")
        put("asks", state="blocked", needs="pick a channel", updatedAt="2026-12-30T01:00:00Z", children=[])
        put("resumed", state="blocked", updatedAt="2026-12-30T01:00:00Z", children=[])   # idle, asks nothing
        put("old", state="blocked", needs="stale", children=[])   # asked before the list began
        (self.dir / "jobs" / "bad").mkdir()
        (self.dir / "jobs" / "bad" / "state.json").write_text("{", encoding="utf-8")
        self.assertEqual(set(read_jobs(SINCE, self.dir)),
                         {Job("done-id", "done", frozenset({2822})), Job("asks-id", "asks", blocked="pick a channel")})

    def test_a_question_counts_when_the_reply_goes_on_after_it_until_it_is_answered(self):
        folder = self.dir / "projects" / "p"
        folder.mkdir(parents=True)
        said = {"type": "assistant", "timestamp": "2026-12-29T05:53:08.557Z", "message": {"content": [{"type": "text", "text":
                "Still open:\n\n1. **Eight fixes:** should I commit them?\n2. Close `#3342`?\n\n\"Yes to all\" covers both."}]}}
        typed = {"type": "user", "timestamp": "2026-12-29T06:00:00.000Z", "message": {"role": "user", "content": "yes to all"}}
        path = folder / "abc.jsonl"
        path.write_text(json.dumps(said) + "\n", encoding="utf-8")
        self.assertEqual(questions("abc", self.dir), ["1. Eight fixes: should I commit them?", "2. Close #3342?"])
        path.write_text(json.dumps(said) + "\n" + json.dumps(typed) + "\n", encoding="utf-8")
        self.assertEqual(questions("abc", self.dir), [])

    def test_prs_that_conflict_only_with_each_other(self):
        run = lambda *a: subprocess.run(["git", "-c", "user.name=t", "-c", "user.email=t@t", *a], cwd=self.dir,
                                        check=True, capture_output=True, text=True, encoding="utf-8").stdout.strip()
        run("init", "-q", "-b", "main")
        api = self.dir / "API.md"
        def commit(text):
            api.write_text(text, encoding="utf-8")
            run("add", "API.md")
            run("commit", "-qm", "x")
            return run("rev-parse", "HEAD")
        commit("a\n")
        heads = []
        for text in ("b\n", "c\n", "b\n"):
            run("checkout", "-q", "-B", f"t{len(heads)}", "main")
            heads.append(commit(text))
        calls = []

        def test(a, b):
            calls.append((a, b))
            return git_context.merge_conflicts(a, b, cwd=str(self.dir))
        prs = [_pr(n, f"b{n}", headRefOid=sha) for n, sha in zip((1, 2, 3), heads)]
        prs.append(_pr(4, "b4", headRefOid="0" * 39 + "4"))   # not in this clone: unknown, not clean
        found = Conflicts(test)
        self.assertEqual(found.pairs(prs), {1: [(2, ["API.md"])], 2: [(1, ["API.md"]), (3, ["API.md"])], 3: [(2, ["API.md"])]})
        self.assertIsNone(git_context.merge_conflicts(heads[0], "0" * 39 + "4", cwd=str(self.dir)))
        before = len(calls)
        found.pairs(prs[:3])
        self.assertEqual(len(calls), before)   # same heads: not tested again
        got = _build(prs[:2], conflicts={1: [(2, ["API.md"])]})
        self.assertEqual({w.pr: w.notes for w in got}, {1: ("conflicts with #2 in API.md",), 2: ()})

    def test_the_list_starts_the_first_time_it_is_opened_and_keeps_that_time(self):
        first = work.started(self.dir / "work")
        self.assertLess(abs((dt.datetime.now(dt.timezone.utc) - first).total_seconds()), 5)
        self.assertEqual(work.started(self.dir / "work"), first)

    def test_a_row_names_its_worktree_with_or_without_a_live_session(self):
        prs = [_pr(1, "feat/a"), _pr(2, "feat/b"), _pr(3, "feat/c")]
        got = _build(prs, [_on(prs[0]), AgentRow("w", "idle", "cecelia-new", "feat/d", session_id="d")],
                     parked=[{"session": "p", "name": "later", "branch": "feat/e"}],
                     worktrees={"feat/a": "other", "feat/b": "cecelia-b", "feat/e": "cecelia-e"})
        self.assertEqual({w.title: w.worktree for w in got},
                         {"PR 1": "wt", "PR 2": "cecelia-b", "PR 3": "", "w": "cecelia-new", "later": "cecelia-e"})

    def test_a_worktree_is_found_by_the_branch_it_is_on(self):
        out = "worktree /x/cecelia-a\nHEAD 1\nbranch refs/heads/feat/a\n\nworktree /x/cecelia-b\nHEAD 2\ndetached\n"
        with mock.patch.object(git_context, "git_output", return_value=out):
            self.assertEqual(git_context.branch_worktrees(), {"feat/a": "cecelia-a"})
        with mock.patch.object(git_context, "git_output", return_value=None):
            self.assertEqual(git_context.branch_worktrees(), {})

    def test_a_hold_goes_with_the_work_when_its_session_opens_a_pr(self):
        pr, session = _pr(9, "feat/x"), AgentRow("w", "idle", "wt", "feat/x", session_id="s")
        save_note("session-s", hold_note("until #4"), self.dir)
        work.follow_holds(_build([], [session]), self.dir)
        self.assertEqual(set(load_notes(self.dir)), {"session-s"})
        works = _build([pr], [dataclasses.replace(session, pr=9, pr_state="OPEN")])
        work.follow_holds(works, self.dir)
        self.assertEqual({k: v["until"] for k, v in load_notes(self.dir).items()}, {"pr-9": 4})
        self.assertEqual([w.section for w in apply_notes(Snapshot(works), load_notes(self.dir))], [HOLD])

    def test_gather_folds_what_ended_before_the_list_began_unless_it_asks_something(self):
        (self.dir / "started").write_text(SINCE.isoformat(), encoding="utf-8")
        def rec(name, day):
            return {"session": name, "name": name, "releases": [{"at": f"2026-12-{day}T09:00:00Z"}]}
        waiting = [(rec("old", 10), work.park.NO_PR), (rec("asks", 10), "look at the images"), (rec("new", 30), work.park.NO_PR)]
        with mock.patch.multiple(work, recent_prs=lambda **_k: [], merged_prs_since=lambda *_a, **_k: [],
                                 live_sessions=lambda: [], read_jobs=lambda _s: []), \
                mock.patch.multiple(work.park, load=lambda: [], waiting_on_you=lambda *_a: waiting):
            snap = work.gather(Conflicts(lambda *_: []), self.dir)
        self.assertEqual({w.title: w.section for w in snap.works}, {"old": ENDED, "asks": NEEDS_YOU, "new": NEEDS_YOU})

    def test_gather_keeps_the_last_list_when_github_does_not_answer(self):
        with mock.patch.object(work, "recent_prs", return_value=None), \
                mock.patch.object(work, "merged_prs_since", return_value=[]):
            self.assertIsNone(work.gather(Conflicts(), self.dir))

    def test_gather_lists_a_merge_that_left_the_newest_prs_and_ends_its_hold(self):
        (self.dir / "started").write_text(SINCE.isoformat(), encoding="utf-8")
        save_note("pr-3536", hold_note("until #7 is merged"), self.dir)
        save_note("pr-1", hold_note("until #8 is merged"), self.dir)
        with mock.patch.multiple(work, recent_prs=lambda **_k: [_pr()], merged_prs_since=lambda *_a, **_k: [_merged(7, "old")],
                                 live_sessions=lambda: [], read_jobs=lambda _s: [],
                                 settle=lambda folder, off: settle(folder, off, {"7": "MERGED", "8": "OPEN"}.get)), \
                mock.patch.object(work.park, "load", return_value=[]):
            snap = work.gather(Conflicts(lambda *_: []), self.dir)
        self.assertEqual({(w.pr, w.section) for w in snap.works}, {(3536, NEEDS_YOU), (7, MERGED)})
        self.assertEqual(set(load_notes(self.dir)), {"pr-1"})   # the met one is gone for good

    def test_a_hold_lasts_while_its_pr_is_only_in_another_prs_branch(self):
        save_note("pr-1", hold_note("until #3537"), self.dir)
        settle(self.dir, {3537}, lambda _n: "MERGED")
        self.assertEqual(set(load_notes(self.dir)), {"pr-1"})
        settle(self.dir, set(), lambda _n: "MERGED")
        self.assertEqual(load_notes(self.dir), {})


class ViewTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.dir = pathlib.Path(tmp.name)
        prs = [_pr(9, "a"), _pr(8, "b", statusCheckRollup=[RED]), _merged(7, "c"), _merged(6, "d")]
        self.snap = Snapshot(_build(prs, [_on(prs[0])], jobs=[Job("0123456789", "bg run", frozenset({8}))]))
        self.ran = []
        self.view = self.make(self.snap)

    def make(self, snap, answer="waits for the lab", state=None):
        def run(argv, **_kw):
            self.ran.append(argv[1:])
            return subprocess.CompletedProcess(argv, 0)
        cache = mock.Mock(spec=PrCache)
        cache.get.return_value = [snap]
        view = WorkView(self.dir, run=run, ask=lambda _q: answer, snapshots=cache, state=state)
        view.render(100, 30)
        return view

    def shown(self, view=None):
        return (view or self.view).render(120, 30, use_colour=False)

    def test_enter_attaches_a_background_session_and_names_the_window_of_another(self):
        self.assertIsNone(self.view.press("\n"))
        self.assertIn("open in its own window: window", self.shown())
        self.view.press("down")
        with mock.patch("cecelia.effectiveness.work_view.resolve_claude_bin", return_value="/bin/claude"):
            call = self.view.press("\n")
        self.assertEqual(self.ran, [])   # not before the console has handed the terminal over
        call()
        self.assertEqual(self.ran, [["attach", "01234567"]])

    def test_h_holds_a_row_with_its_reason_and_ends_the_hold(self):
        self.view.press("h")()
        self.assertIn("›   PR 9", self.shown())
        self.assertIn("waits for the lab", self.shown())
        self.view.press("h")
        self.assertNotIn("ON HOLD", self.shown())

    def test_done_is_for_merged_work_and_ends_when_a_session_says_something_new(self):
        self.view.press("d")
        self.assertIn("#9 is still open", self.shown())
        self.view.press("down")
        self.view.press("down")
        self.assertEqual(self.view._selected, FOLDED)
        self.view.press("d")
        self.assertIn("2 marked done", self.shown())
        self.assertNotIn("to look over", self.shown())
        asks = lambda at: Snapshot(_build([], [AgentRow("w", "idle", None, None, session_id="s", recap=(at, "x"))]))
        view = self.make(asks("t1"))
        view.press("d")
        self.assertEqual(apply_notes(asks("t1"), load_notes(self.dir)), [])
        self.assertEqual(len(apply_notes(asks("t2"), load_notes(self.dir))), 1)

    def test_the_selected_row_is_one_bar_across_the_screen(self):
        frame = self.view.render(100, 30).splitlines()
        bars = [line for line in frame if line.startswith(_SELECTED)]
        self.assertEqual(len(bars), 1)
        self.assertIn("PR 9", bars[0])
        self.assertEqual(len(_ANSI_RE.sub("", bars[0])), 100)
        inside = bars[0].removesuffix("\033[0m")   # every colour in it goes back to the bar's
        self.assertEqual(inside.count("\033[0m"), inside.count("\033[0m" + _SELECTED))

    def busy_view(self):
        """A session with two findings, one open; an idle one; and a log."""
        def finding(slug, desc):
            return {"event": "fanout_finding", "ts": "2026-12-30T01:00:00Z", "branch": "a", "session": "s1",
                    "payload": {"slug": slug, "marker": "confirmed", "file": "a.py", "line": 3, "desc": desc}}
        pr = _pr(9, "a", title="A long piece of work")
        agent = _on(pr, "s1", rounds=2, open_findings=1, context_pct=71.0,
                    findings=((finding("x", "still open"), "unresolved", None), (finding("y", "was fixed"), "fixed_pre_commit", None)))
        idle = AgentRow("quiet", "idle", None, None, session_id="s2", recap=("t", "All done here."))
        state = DashboardState()
        state.agents = [agent, idle]
        state.add(finding("z", "seen by all"))
        asks = ("Do you want me to merge it?", "And which name?")
        return self.make(Snapshot(_build([pr], state.agents, asks={"s1": asks})), state=state), state

    def test_the_pane_says_all_about_the_selected_row(self):
        view, _ = self.busy_view()
        frame = self.shown(view)
        row = next(line for line in frame.splitlines() if line.startswith("›"))
        for text in ("wt", " 71%", "#9", "1 open finding · (2 questions) merge it?"):
            self.assertIn(text, row)
        pane = frame.split("── A long piece of work")[1]
        for text in ("Do you want me to merge it?", "And which name?", "in its own window", "a in wt", "2 runs · 1 open finding", "still open"):
            self.assertIn(text, pane)
        self.assertNotIn("was fixed", pane)
        view.press("right")
        self.assertIn("was fixed", self.shown(view))
        view.press("down")
        self.assertIn("last said  All done here.", self.shown(view))

    def test_f_and_l_swap_the_pane_and_give_the_row_back(self):
        view, _ = self.busy_view()
        view.press("down")
        self.assertIn("quiet", view._row_at().title)
        view.press("f")
        frame = self.shown(view)
        self.assertIn("── recent findings", frame)
        self.assertIn("seen by all", frame)
        self.assertIn("1 row, back when the pane below closes", frame)
        view.press("l")
        self.assertIn("── activity", self.shown(view))
        self.assertNotIn("── recent findings", self.shown(view))
        view.press("l")
        self.shown(view)
        self.assertEqual(view._row_at().title, "quiet")

    def test_what_went_wrong_stands_on_top(self):
        view, state = self.busy_view()
        state.auto_run = ("finished", "judge --auto finished")
        self.assertNotIn("judge --auto", self.shown(view))
        state.auto_run, state.not_started = ("died", "judge --auto died"), [f"x: {work.park.REFUSED_WHY}"]
        head = view.render(120, 30, use_colour=False, judge_warning="Judge: no work last night").split("── ")[0]
        for text in ("judge --auto died", "not started x", work.park.RESTART_SERVICE, "Judge: no work last night"):
            self.assertIn(text, head)

    def test_a_list_longer_than_its_room_says_how_much_is_beyond(self):
        view = self.make(Snapshot(_build([_pr(n, f"b{n}") for n in range(40, 0, -1)])))
        self.assertRegex(view.render(100, 40, use_colour=False), r"\n    ↓ \d+ more\n")
        seen = 0
        for _ in range(39):
            view.press("down")
            frame = view.render(100, 40, use_colour=False)
            self.assertEqual(sum(line.startswith("›") for line in frame.splitlines()), 1)
            seen += "↑" in frame.split("↑↓ select")[0]
        self.assertGreater(seen, 0)

    def test_a_background_session_is_marked_also_when_its_name_is_cut(self):
        works = _build([], [AgentRow(name, "idle", None, None, session_id=name, bg=bg)
                            for name, bg in (("short", True), ("long " * 20, True), ("window", False))])
        rows = self.make(Snapshot(works)).render(100, 30, use_colour=False).splitlines()
        self.assertIn("& background, no window", rows[2])
        self.assertTrue(any("short& " in r for r in rows))
        self.assertTrue(any("long lo" in r and "…& " in r for r in rows))
        self.assertTrue(any(" window " in r and "&" not in r for r in rows[3:]))
        self.assertNotIn("&", self.make(Snapshot([w for w in works if not w.bg])).render(100, 30, use_colour=False))

    def test_a_blank_line_parts_two_sections(self):
        lines = self.view.lines(100, use_colour=False)[0]
        rules = [i for i, line in enumerate(lines) if line.startswith("── ")]
        self.assertEqual([lines[i].split(" ─")[0] for i in rules], ["── waiting for you", "── stuck", "── to look over"])
        self.assertTrue(all(lines[i - 1] == "" for i in rules[1:]))

    def test_a_list_that_can_no_longer_be_read_says_how_old_it_is(self):
        now = dt.datetime.now(dt.timezone.utc)
        self.assertNotIn("min old", self.shown(self.make(self.snap._replace(at=now))))
        old = self.make(self.snap._replace(at=now - dt.timedelta(minutes=12)))
        self.assertIn("12 min old, GitHub does not answer", self.shown(old))

    def test_the_cursor_stays_on_screen_in_a_short_terminal(self):
        works = _build([_pr(n, f"b{n}") for n in range(60, 0, -1)])
        view = self.make(Snapshot(works))
        for _ in range(59):
            view.press("down")
            frame = view.render(80, 12, use_colour=False)
            self.assertIn("›", frame)
            self.assertEqual(len(frame.splitlines()), 12)
            self.assertLessEqual(max(map(len, frame.splitlines())), 80)
        self.assertIn("›   PR 1 ", frame)


@unittest.skipIf(os.name == "nt", "the console reads no keys on Windows")
class TerminalTest(unittest.TestCase):
    """The real key loop in a pseudo-terminal: a conversation gets the terminal as the shell had it."""

    SCRIPT = textwrap.dedent("""
        import io, pathlib, sys, termios
        from cecelia.effectiveness import console, work_view
        from cecelia.effectiveness.work import Snapshot, Work, NEEDS_YOU
        console.refresh_agents = lambda *a: None
        console.recent_prs = lambda *a: []
        snap = Snapshot([Work("pr-1", NEEDS_YOU, "A piece of work", "green", 1, (), "0123456789", "run", True)])
        work_view.work.gather = lambda *a: snap
        work_view.resolve_claude_bin = lambda: "claude"
        def run(argv, **kw):
            print("ATTACH", argv[2], bool(termios.tcgetattr(0)[3] & termios.ICANON), flush=True)
            return type("R", (), {"returncode": 0})
        work_view.WorkView.__init__.__kwdefaults__["run"] = run
        console.main(["--log-path", sys.argv[1]])
        print("LEFT", bool(termios.tcgetattr(0)[3] & termios.ICANON), flush=True)
    """)

    def test_enter_hands_the_terminal_over_and_takes_it_back(self):
        import pty
        import select
        with tempfile.TemporaryDirectory() as d:
            pid, fd = pty.fork()
            if pid == 0:
                os.environ.update(CECELIA_EFFECTIVENESS_LOG=f"{d}/events.jsonl", TERM="xterm")
                os.execv(sys.executable, [sys.executable, "-c", self.SCRIPT, f"{d}/events.jsonl"])
            seen = b""

            def until(text):
                nonlocal seen
                end = time.monotonic() + 30
                while text not in seen:
                    self.assertLess(time.monotonic(), end, f"never saw {text!r} in {seen[-600:]!r}")
                    if select.select([fd], [], [], 0.2)[0]:
                        seen += os.read(fd, 65536)
                seen = seen.split(text, 1)[1]
            try:
                until(b"A piece of work")
                os.write(fd, b"\r")
                until(b"ATTACH 01234567 True")      # line editing back on for the conversation
                until(b"A piece of work")           # and the list again after it
                os.write(fd, b"l")
                until(b"\xe2\x94\x80 activity")   # the pane under it
                os.write(fd, b"l")
                until(b"f all findings")
                os.write(fd, b"\x03")
                until(b"LEFT True")
            finally:
                try:
                    os.kill(pid, 9)
                except ProcessLookupError:
                    pass
                os.waitpid(pid, 0)
                os.close(fd)


if __name__ == "__main__":
    unittest.main()
