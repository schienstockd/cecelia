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

from cecelia.effectiveness import git_context, stranded, work
from cecelia.effectiveness.night import prune_script
from cecelia.effectiveness.agents import AgentRow, PrCache
from cecelia.effectiveness.claude_sessions import Session
from cecelia.effectiveness.work import (ENDED, HOLD, MERGED, RUNNING, NEEDS_YOU, NOBODY, IDLE, STUCK, PARKED, REBOOT, Conflicts, Job, Snapshot,
                                        apply_notes, build, hold_note, load_notes, questions, read_jobs, save_note, settle)
from cecelia.effectiveness.console import _ANSI_RE, DashboardState
from cecelia.effectiveness.request_block import is_generated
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

    def test_only_an_idle_background_session_with_nothing_else_open_is_over_with_its_pr(self):
        pr, other = _merged(7, "c"), _pr(8, "b")
        row, job = _on(pr, "s", bg=True), Job("s", "s", frozenset({7}))

        def over(row, job=job, prs=(pr, other), **kw):
            return next(w for w in _build(prs, [row], jobs=[job], **kw) if w.pr == 7).over
        moved = lambda branch: dataclasses.replace(row, branch=branch, pr=None, pr_state=None)
        self.assertEqual(over(row), ("s",))
        self.assertEqual(over(moved("main")), ("s",))   # its worktree is gone already
        self.assertEqual(over(moved("feat/next")), ())
        own = lambda row, jobs: next(w for w in _build([pr], [row], jobs=jobs) if w.key == "session-s").over
        self.assertEqual(own(row, []), ("s",))
        self.assertEqual(own(moved("main"), [job]), ("s",))
        closed = _pr(7, "c", state="CLOSED")
        self.assertEqual({w.over for w in _build([closed], [_on(closed, "s", bg=True)], jobs=[job])}, {()})
        stacked = _merged(7, "c", baseRefName="b")
        kept = _build([stacked, other], [_on(stacked, "s", bg=True)], jobs=[job])
        self.assertEqual({w.over for w in kept}, {()})   # merged into an open PR, not into main
        landed = _merged(6, "main-one")
        kept = _build([stacked, other, landed], [_on(landed, "s", bg=True)], jobs=[Job("s", "s", frozenset({6, 7}))])
        self.assertEqual({w.over for w in kept}, {()})
        self.assertEqual(own(moved("main"), []), ())   # nothing of it merged: `d` only marks it
        self.assertEqual(over(dataclasses.replace(row, bg=False)), ())
        self.assertEqual(over(dataclasses.replace(row, status="busy")), ())
        self.assertEqual(over(row, asks={"s": ["Shall I go on?"]}), ())
        self.assertEqual(over(row, limit_stops={"s": "usage limit"}), ())
        self.assertEqual(over(row, dataclasses.replace(job, blocked="look at the images")), ())
        self.assertEqual(over(row, Job("s", "s", frozenset({7, 8}))), ())
        self.assertEqual(over(row, parked=[{"session": "s", "branch": "c"}]), ())

    def test_old_merges_are_not_loaded_as_a_backlog(self):
        self.assertEqual(_build([_merged(3500, "a", "2026-12-28T10:00:00Z")]), [])

    def test_a_merged_pr_leaves_after_a_day_unless_it_is_on_hold(self):
        works = _build([_merged(7, "a", "2026-12-30T10:00:00Z"), _merged(6, "b", "2026-12-30T12:00:00Z")])
        at = dt.datetime(2026, 12, 31, 11, tzinfo=dt.timezone.utc)
        self.assertEqual([w.pr for w in apply_notes(Snapshot(works, at), {})], [6])
        self.assertEqual([(w.pr, w.section) for w in apply_notes(Snapshot(works, at), {"pr-7": hold_note("tell the lab")})],
                         [(7, HOLD), (6, MERGED)])
        ended = {"pr-7": {"hold_ended": "2026-12-31T10:30:00+00:00"}}   # what the hold waited for is news now
        self.assertEqual([w.pr for w in apply_notes(Snapshot(works, at), ended)], [7, 6])

    def test_what_an_ended_session_left_keeps_a_row(self):
        got = _build([], jobs=[Job("s1", "lab run", blocked="which channel?")],
                     asked=[({"session": "s2", "name": "audit"}, "ended without a PR")],
                     parked=[{"session": "s3", "name": "later", "branch": "b"}])
        self.assertEqual({(w.title, w.section, w.session_id) for w in got},
                         {("lab run", NEEDS_YOU, "s1"), ("audit", NEEDS_YOU, "s2"), ("later", PARKED, "")})


REBOOTED = {"session": "0123456789", "name": "Drawing tools", "cwd": "/ws", "model": "claude-opus-5-6", "kind": "window",
            "last_seen": "2026-12-30T11:05:00+11:00", "asks": [], "recap": "The outline\nis drawn.", "branch": "feat/draw",
            "worktree": "cecelia-draw"}


class RebootTest(unittest.TestCase):
    """A session the reboot closed is listed once: on its open PR, else in a row of its own."""

    def test_it_has_a_row_of_its_own_with_what_it_said_last(self):
        got, = _build([], reboot=[REBOOTED])
        self.assertEqual((got.section, got.title, got.reopen, got.bg, got.branch, got.worktree),
                         (REBOOT, "Drawing tools", REBOOTED, False, "feat/draw", "cecelia-draw"))
        self.assertRegex(got.why, r"^open until \w{3} \d\d:\d\d · The outline is drawn\.$")
        asks = ["Which colour?", "How wide?"]
        got, = _build([_merged(4, "feat/draw", "2026-12-01T00:00:00Z")], reboot=[{**REBOOTED, "asks": asks}])
        self.assertRegex(got.why, r" · merged · \(2 questions\) Which colour\?$")
        self.assertEqual((got.pr, got.asks), (4, tuple(asks)))

    def test_with_an_open_pr_it_is_that_prs_row(self):
        red = _pr(5, "feat/draw", statusCheckRollup=[RED])
        got, = _build([red], reboot=[REBOOTED])
        self.assertEqual((got.key, got.section, got.why), ("pr-5", STUCK, "1 check red, the reboot closed its session"))
        self.assertEqual((got.session_id, got.session_name, got.reopen), (REBOOTED["session"], "Drawing tools", REBOOTED))
        got, = _build([_pr(5, "feat/draw", statusCheckRollup=[PENDING])], reboot=[{**REBOOTED, "asks": ["Which colour?"]}])
        self.assertEqual((got.section, got.why, got.asks), (NEEDS_YOU, "Which colour?", ("Which colour?",)))

    def test_a_pr_another_session_is_on_keeps_that_one(self):
        pr = _pr(5, "feat/draw")
        got = {w.key: w for w in _build([pr], [_on(pr)], reboot=[REBOOTED])}
        self.assertEqual((got["pr-5"].session_id, got["pr-5"].reopen), ("window", None))
        self.assertEqual(got["session-0123456789"].section, REBOOT)

    def test_its_worktree_is_not_listed_again_as_nobodys(self):
        stray = stranded.Stray("/ws/cecelia-draw", "feat/draw", "the outline", "2 uncommitted changes")
        snap = Snapshot(_build([], reboot=[REBOOTED], strays=[stray]))
        row, = apply_notes(snap, {})
        self.assertEqual(row.section, REBOOT)
        # done with the conversation, not with what it left unsaved
        self.assertEqual([w.section for w in apply_notes(snap, {row.key: {"done": row.stamp}})], [NOBODY])

    def test_one_that_needs_you_or_is_stuck_keeps_that_row_beside_an_open_pr(self):
        rec, pr = {"session": REBOOTED["session"], "name": "x", "branch": ""}, _pr(5, "feat/draw", statusCheckRollup=[PENDING])
        for section, lists in ((NEEDS_YOU, {"asked": [(rec, "look at the images")]}), (STUCK, {"stalled": [(rec, "out of tries")]}),
                               (PARKED, {"parked": [rec]}), (NEEDS_YOU, {"jobs": [Job(rec["session"], "x", frozenset(), "pick one")]})):
            with self.subTest(lists=lists):
                got = {w.key: w for w in _build([pr], reboot=[REBOOTED], **lists)}
                self.assertEqual(got.pop("pr-5").reopen, None)
                self.assertEqual([w.section for w in got.values()], [section])

    def test_not_when_it_is_live_or_listed_for_something_else(self):
        sid = REBOOTED["session"]
        live = AgentRow("w", "idle", None, None, session_id=sid)
        self.assertEqual([w.section for w in _build([], [live], reboot=[REBOOTED])], [IDLE])
        unreadable = AgentRow("w", "?", None, None, session_id=sid, readable=False)
        self.assertEqual(_build([], [unreadable], reboot=[REBOOTED]), [])
        parked = {"session": sid, "name": "x", "branch": ""}
        self.assertEqual([w.section for w in _build([], parked=[parked], reboot=[REBOOTED])], [PARKED])
        got, = _build([_pr()], jobs=[Job(sid, "x", frozenset({3536}))], reboot=[REBOOTED])
        self.assertEqual((got.section, got.why, got.bg, got.reopen), (NEEDS_YOU, "green, not set to merge", True, None))

    def test_a_background_sessions_question_stays_on_its_pr_after_a_reboot(self):
        job, asks = Job(REBOOTED["session"], "x", frozenset({3536})), {**REBOOTED, "asks": ["Which colour?"]}
        got, = _build([_pr(statusCheckRollup=[PENDING])], jobs=[job], reboot=[asks])
        self.assertEqual((got.section, got.why, got.asks, got.bg), (NEEDS_YOU, "Which colour?", ("Which colour?",), True))

    def test_done_takes_it_off_until_it_was_open_again(self):
        with tempfile.TemporaryDirectory() as d:
            folder = pathlib.Path(d)
            works = _build([], reboot=[REBOOTED])
            save_note(works[0].key, {"done": works[0].stamp}, folder)
            self.assertEqual(apply_notes(Snapshot(works), load_notes(folder)), [])
            later = _build([], reboot=[{**REBOOTED, "last_seen": "2027-01-04T09:00:00+11:00"}])
            self.assertEqual(len(apply_notes(Snapshot(later), load_notes(folder))), 1)

    def test_what_it_said_and_where_it_worked_come_from_its_transcript(self):
        with tempfile.TemporaryDirectory() as d:
            repo = pathlib.Path(d) / "cecelia-draw"
            subprocess.run(["git", "init", "-q", "-b", "feat/draw", str(repo)], check=True)
            path = pathlib.Path(d) / "projects" / "-ws" / "0123456789.jsonl"
            path.parent.mkdir(parents=True)

            def turn(text, cwd=str(repo)):
                return {"type": "assistant", "cwd": cwd, "message": {"content": [{"type": "text", "text": text}]}}
            recap = {"type": "system", "subtype": "away_summary", "content": "Plots are merged.", "timestamp": "t"}
            saved = {k: REBOOTED[k] for k in ("session", "name", "cwd")}
            left = [{"type": "user", "message": {"content": f"<{tag}>x</{tag}>"}} for tag in ("command-name", "local-command-stdout")]
            for rows, said in (([turn("Which colour?"), *left], (["Which colour?"], "", "feat/draw", "cecelia-draw")),   # `/exit`
                               ([turn("Done."), recap, *left], ([], "Plots are merged.", "feat/draw", "cecelia-draw")),
                               ([turn("Which colour?\nHow wide?")], (["Which colour?", "How wide?"], "", "feat/draw", "cecelia-draw")),
                               ([turn("Done."), recap], ([], "Plots are merged.", "feat/draw", "cecelia-draw")),
                               ([turn("Done.", d + "/removed")], ([], "", "", ""))):
                path.write_text("".join(json.dumps(r) + "\n" for r in rows), encoding="utf-8")
                with self.subTest(said=said), mock.patch.dict(os.environ, {"CLAUDE_CONFIG_DIR": d}), \
                        mock.patch.object(work.open_sessions, "before_reboot", return_value=[saved]):
                    got, = work.before_reboot()
                    self.assertEqual((got["asks"], got["recap"], got["branch"], got["worktree"]), said)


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
        for text, asked in (("Merged.\n- **NEEDS YOU: the outline's colour**", ["the outline's colour"]),
                            ("NEEDS YOU: which colour?", ["NEEDS YOU: which colour?"])):   # once, not twice
            said["message"]["content"][0]["text"] = text
            path.write_text(json.dumps(said) + "\n", encoding="utf-8")
            self.assertEqual(questions("abc", self.dir), asked)

    def test_a_session_is_asked_again_right_before_it_is_stopped(self):
        # an entry of `claude agents --json`, 2.1.358
        entry = {"pid": 3309896, "id": "3f41346d", "cwd": "/w", "kind": "background", "startedAt": 1798591135518,
                 "sessionId": "3f41346d-b9db", "name": "run", "status": "idle", "state": "done"}

        none = {"tasks": 0, "queued": 0, "kinds": [], "drainableMonitors": 0}

        def stops(asks=(), needs=None, limit=None, wake=None, flight=none, **fields):
            run = lambda argv, **_kw: subprocess.CompletedProcess(argv, 0, json.dumps([{**entry, **fields}]))
            with mock.patch.object(work, "resolve_claude_bin", return_value="claude"), \
                    mock.patch.object(work.park, "resolve_claude_bin", return_value="claude"), \
                    mock.patch.object(work, "questions", return_value=list(asks)), \
                    mock.patch.object(work, "job_state", return_value={"needs": needs, "selfWake": wake, "inFlight": flight}), \
                    mock.patch.object(work.park, "limit_stop", return_value=limit), \
                    mock.patch.object(work.park, "stop_run", return_value=True) as stop:
                return work.stop_over("3f41346d-b9db", run), [c.args[0] for c in stop.call_args_list]
        self.assertEqual(stops(), (True, ["3f41346d"]))
        self.assertEqual(stops(sessionId="another"), (True, []))   # ended by itself
        for kept in ({"status": "busy"}, {"status": "shell"}, {"kind": "interactive"}, {"asks": ["Go on?"]},
                     {"needs": "look"}, {"limit": object()}, {"wake": True}, {"flight": {**none, "tasks": 1}},
                     {"flight": {**none, "queued": 1}}):
            self.assertEqual(stops(**kept), (False, []), kept)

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

    def test_a_worktree_nobody_is_on_is_listed_with_what_is_left_in_it(self):
        prune = prune_script()
        facts = lambda name, **kw: prune.Facts(f"/w/{name}", name, "c0ffee", in_main=True, **kw)
        rows = [facts("night", age_seconds=3600, status=["M  a.py"] * 2), facts("held", locked=True), facts("clean"),
                facts("used", status=["M  a.py"], sessions=[("s", "idle")]), facts("next-release", status=["M  a.py"], parked=["p"]),
                facts("landed", stashes=1), prune.Facts("/w/ahead", "ahead", "beef"), prune.Facts("/w/unknown", "unknown", "beef", merged_heads=None), prune.Facts("/w/pr", "pr", "beef", open_pr=True)]
        said = "Stopped before the PR: its diff still changed after 4 recital rounds. The agent had fixed it: a lot."
        got = {s.name: s for s in stranded.pick([(f, *prune.classify(f)) for f in rows], prune, locks={"/w/held": "until spring"},
                                                stopped={"/w/landed": [{"ref": "#3", "reason": said}], "/w/night": [{"ref": "#1", "reason": said}, {"ref": "B2", "reason": said}]},
                                                goes_on=lambda rows: len(rows) == 2)}
        self.assertEqual(set(got), {"night", "held", "landed", "ahead"})
        self.assertEqual((got["landed"].title, got["landed"].why), ("landed", "1 stash entry"))
        self.assertEqual((got["night"].title, got["night"].why), ("night fix #1", "2 uncommitted changes, stopped before the "
                                                                  "PR: its diff still changed after 4 recital rounds, "
                                                                  "the next night run may go on with it"))
        self.assertEqual(got["held"].held, "until spring")

    def test_a_worktree_has_one_row_and_a_pr_or_a_session_comes_first(self):
        stray = lambda name: stranded.Stray(f"/w/{name}", name, name, "1 uncommitted change")
        pr = _pr(9, "a")
        works = _build([pr], [AgentRow("s", "idle", "b", "main", session_id="s")],
                       strays=[stray("a"), stray("b"), stray("c"), dataclasses.replace(stray("d"), held="until spring")])
        self.assertEqual([(w.key, w.section, w.why) for w in works if w.stray],
                         [("tree-c", NOBODY, "1 uncommitted change"), ("tree-d", HOLD, "until spring")])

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

    def test_prs_on_main_are_read_from_the_commit_subjects(self):
        out = {"rev-parse": "c0ffee", "log": "T1 Fix #12 again (#34)\nT2 Merge pull request #56 from a/b\nT3 no PR here"}
        self.addCleanup(git_context._prs_in.cache_clear)
        with mock.patch.object(git_context, "git_output", side_effect=lambda cmd, *_a, **_k: out[cmd]):
            self.assertEqual(git_context.prs_on_main(), {34: "T1", 56: "T2"})
        with mock.patch.object(git_context, "git_output", return_value=None):
            self.assertEqual(git_context.prs_on_main(), {})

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
        waiting = [(rec("old", 10), work.park.NO_PR), (rec("asks", 10), "look at the images"), (rec("new", 30), work.park.NO_PR),
                   (rec("others", 30), work.park.DELIVERED)]
        with mock.patch.multiple(work, recent_prs=lambda **_k: [], merged_prs_since=lambda *_a, **_k: [],
                                 live_sessions=lambda: [], before_reboot=lambda: [], read_jobs=lambda _s: []), \
                mock.patch.multiple(work.park, load=lambda: [], waiting_on_you=lambda *_a, **_k: waiting,
                                    delivered=lambda _r: dt.datetime(2026, 12, 20, tzinfo=dt.timezone.utc)):
            snap = work.gather(Conflicts(lambda *_: []), self.dir)
        self.assertEqual({w.title: w.section for w in snap.works}, {"old": ENDED, "asks": NEEDS_YOU, "new": NEEDS_YOU, "others": MERGED})
        shown = lambda **notes: {w.title for w in apply_notes(snap, notes)}   # noqa: E731
        self.assertEqual(shown(), {"old", "asks", "new"})   # over with for more than a day, unless on hold
        self.assertIn("others", shown(**{"session-others": hold_note("rerun the crops")}))
        self.assertIn("others", shown(**{"session-others": {"hold_ended": snap.at.isoformat()}}))
        self.assertNotIn("old", shown(**{"session-old": {"done": work.park.NO_PR}}))

    def test_gather_leaves_the_parked_out_of_what_a_reboot_closed(self):
        parked = {"session": "parked", "name": "p", "branch": ""}
        closed = [{**REBOOTED, "session": s} for s in ("parked", "mine")]
        with mock.patch.multiple(work, recent_prs=lambda **_k: [], merged_prs_since=lambda *_a, **_k: [],
                                 live_sessions=lambda: [], before_reboot=lambda: closed, read_jobs=lambda _s: []), \
                mock.patch.multiple(work.park, load=lambda: [parked], waiting=lambda _r: True, waiting_on_you=lambda *_a, **_k: []):
            snap = work.gather(Conflicts(lambda *_: []), self.dir)
        self.assertEqual([r["session"] for r in snap.reboot], ["mine"])

    def test_the_automatic_fix_run_never_waits_for_the_maintainer(self):
        pr = _pr(5, "b", statusCheckRollup=[RED])
        auto = Session(1, "auto-fix", "idle", "/w", True, session_id="s", auto=True)
        asked, limit = mock.Mock(return_value=["which one?"]), mock.Mock()
        with mock.patch.multiple(work, recent_prs=lambda **_k: [pr], merged_prs_since=lambda *_a, **_k: [], live_sessions=lambda: [auto],
                                 read_jobs=lambda _s: [], agent_rows=lambda *_a: [_on(pr, "s", auto=True)], questions=asked), \
                mock.patch.multiple(work.park, load=lambda: [], limit_stop=limit):
            snap = work.gather(Conflicts(lambda *_: []), self.dir)
        self.assertEqual([w.section for w in snap.works], [STUCK])
        asked.assert_not_called()
        limit.assert_not_called()

    def test_gather_keeps_the_last_list_when_github_does_not_answer(self):
        with mock.patch.object(work, "recent_prs", return_value=None), \
                mock.patch.object(work, "merged_prs_since", return_value=[]):
            self.assertIsNone(work.gather(Conflicts(), self.dir))

    def test_gather_lists_a_merge_that_left_the_newest_prs_and_ends_its_hold(self):
        (self.dir / "started").write_text(SINCE.isoformat(), encoding="utf-8")
        save_note("pr-3536", hold_note("until #7 is merged"), self.dir)
        save_note("pr-1", hold_note("until #8 is merged"), self.dir)
        with mock.patch.multiple(work, recent_prs=lambda **_k: [_pr()], merged_prs_since=lambda *_a, **_k: [_merged(7, "old")],
                                 live_sessions=lambda: [], before_reboot=lambda: [], read_jobs=lambda _s: [],
                                 settle=lambda folder, off: settle(folder, off, {"7": "MERGED", "8": "OPEN"}.get)), \
                mock.patch.object(work.park, "load", return_value=[]):
            snap = work.gather(Conflicts(lambda *_: []), self.dir)
        self.assertEqual({(w.pr, w.section) for w in snap.works}, {(3536, NEEDS_YOU), (7, MERGED)})
        self.assertEqual({k for k, n in load_notes(self.dir).items() if n.get("hold")}, {"pr-1"})   # the met one is over

    def test_a_hold_lasts_while_its_pr_is_only_in_another_prs_branch(self):
        save_note("pr-1", hold_note("until #3537"), self.dir)
        settle(self.dir, {3537}, lambda _n: "MERGED")
        self.assertEqual(set(load_notes(self.dir)), {"pr-1"})
        settle(self.dir, set(), lambda _n: "MERGED")
        self.assertEqual(list(load_notes(self.dir)["pr-1"]), ["hold_ended"])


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

    def test_a_main_checkout_the_night_could_not_update_stands_under_the_title(self):
        self.assertNotIn("behind origin/main", self.shown())
        kept = "cecelia-feijoa is 3 commits behind origin/main: session x (idle)"
        self.assertIn(kept, self.shown(self.make(self.snap._replace(main_kept=kept))))

    def test_enter_attaches_a_background_session_and_names_the_window_of_another(self):
        self.assertIsNone(self.view.press("\n"))
        self.assertIn("open in its own window: window", self.shown())
        self.view.press("down")
        with mock.patch("cecelia.effectiveness.work_view.resolve_claude_bin", return_value="/bin/claude"):
            call = self.view.press("\n")
        self.assertEqual(self.ran, [])   # not before the console has handed the terminal over
        call()
        self.assertEqual(self.ran, [["attach", "01234567"]])

    def test_enter_on_work_nobody_is_on_starts_a_session_there_after_a_yes(self):
        stray = stranded.Stray(str(self.dir), "fix-x", "night fix #1", "2 uncommitted changes", refs=("#1",))
        for answer, starts in (("", False), ("y", True)):
            self.ran.clear()
            view = self.make(Snapshot(_build([], strays=[stray])), answer=answer)
            with mock.patch("cecelia.effectiveness.work_view.resolve_claude_bin", return_value="/bin/claude"), \
                    mock.patch.object(work.park, "start_background", side_effect=lambda argv, cwd, run: run(argv) and (None, "it crashed")):
                view.press("\n")()
            self.assertEqual("can't start it: it crashed" in self.shown(view), starts)
            self.assertEqual([a[:3] for a in self.ran], [["--bg", "-n", f"finish-{self.dir.name}"]] if starts else [])
        self.assertIn("Do NOT commit", self.ran[0][3])
        for text in (self.ran[0][3], work.open_sessions.go_on({**REBOOTED, "cut": "working"})):
            self.assertTrue(is_generated(text), text)   # never quoted in the request ledger as typed
        self.assertIn("#1", self.ran[0][3])
        view = self.make(Snapshot(_build([], strays=[dataclasses.replace(stray, held="until spring")])))
        with mock.patch("cecelia.effectiveness.work_view.resolve_claude_bin", return_value="/bin/claude"):
            self.assertIsNone(view.press("\n"))
        self.assertIsNone(view.press("h"))
        self.assertIn("git worktree unlock", self.shown(view))

    def test_n_opens_an_empty_session_and_the_same_one_until_it_is_used(self):
        view = self.make(Snapshot(()))   # with no row to select
        self.assertIn("n new session", self.shown(view))
        started, live, written = iter(("aaaaaaaa", "bbbbbbbb")), [], []

        def start(argv, cwd, run):
            self.ran.append([*argv[1:], cwd])
            live.append({"id": next(started)})
            live[-1]["sessionId"] = live[-1]["id"] + "-full"
            return live[-1]["id"], ""
        new_a, open_a, open_b = ["--bg", str(pathlib.Path("/ws"))], ["attach", "aaaaaaaa"], ["attach", "bbbbbbbb"]
        with mock.patch("cecelia.effectiveness.work_view.resolve_claude_bin", return_value="/bin/claude"), \
                mock.patch("cecelia.effectiveness.work_view.main_checkout", return_value=pathlib.Path("/ws/main")), \
                mock.patch("cecelia.effectiveness.work_view.session_transcripts", side_effect=lambda s: [s] if s in written else []), \
                mock.patch.object(work.park, "background_agents", side_effect=lambda _run: live), \
                mock.patch.object(work.park, "start_background", side_effect=start) as starts, mock.patch("builtins.print"):
            self.ran.clear()
            call = view.press("n")
            self.assertEqual(self.ran, [])   # not before the console has handed the terminal over
            call()
            self.assertEqual(self.ran, [new_a, open_a])
            view.press("n")()                # nothing sent in it yet
            self.assertEqual(self.ran, [new_a, open_a, open_a])
            written.append("aaaaaaaa-full")
            view.press("n")()
            self.assertEqual(self.ran[3:], [new_a, open_b])
            with mock.patch.object(work.park, "background_agents", return_value=None):
                view.press("n")()            # it may be there still
            self.assertEqual(self.ran[5:], [])
            self.assertIn("press n again", self.shown(view))
            live.clear()                     # the unused one was closed
            starts.side_effect = lambda argv, cwd, run: (None, "it crashed")
            view.press("n")()
            self.assertEqual(self.ran[5:], [])
            self.assertIn("can't start a session: it crashed", self.shown(view))

    def test_enter_brings_a_session_from_before_the_reboot_back_and_then_attaches(self):
        for failed, ran, saves in ((None, [["attach", "01234567"]], 1), ("no conversation found", [], 0)):
            with self.subTest(failed=failed), \
                    mock.patch("cecelia.effectiveness.work_view.resolve_claude_bin", return_value="/bin/claude"), \
                    mock.patch.object(work.open_sessions, "reopen", return_value=failed) as reopen, \
                    mock.patch.object(work.open_sessions, "save") as save, mock.patch("builtins.print"):
                rec = {**REBOOTED, "asks": ["Which colour?", "How wide?"]}
                view = self.make(Snapshot(_build([], reboot=[rec])))
                self.assertIn("How wide?", self.shown(view))
                self.assertIn("── open before the reboot", self.shown(view))
                self.assertIn("closed, Enter opens it here", self.shown(view))
                self.ran.clear()
                call = view.press("\n")
                reopen.assert_not_called()   # not before the console has handed the terminal over
                call()
                self.assertEqual((reopen.call_args.args, self.ran, save.call_count), ((rec, "/bin/claude"), ran, saves))
                if failed:
                    self.assertIn("can't open Drawing tools: no conversation found", self.shown(view))

    def test_a_brings_all_back_and_only_those_cut_off_go_on(self):
        recs = [{**REBOOTED, "session": s, "name": s, "branch": "", "cut": cut} for s, cut in
                (("idle", ""), ("busy", "working"), ("held", "working"), ("done", "working"))]
        save_note("session-held", hold_note("later"), self.dir)
        save_note("session-done", {"done": REBOOTED["last_seen"]}, self.dir)
        snap = Snapshot(_build([], reboot=recs), reboot=recs)
        refused = f"{work.park.REFUSED_WHY}; restart it"
        for answer, says, told, shown in (("", None, [], ""), ("y", None, ["idle", "busy"], "2 of 2 back"),
                                          ("y", "it crashed", ["idle", "busy"], "0 of 2 back, not idle: it crashed; busy: it crashed"),
                                          ("y", refused, ["idle"], f"0 of 2 back, then: {refused}")):
            with self.subTest(answer=answer, says=says), \
                    mock.patch("cecelia.effectiveness.work_view.resolve_claude_bin", return_value="/bin/claude"), \
                    mock.patch.object(work.open_sessions, "reopen", return_value=says) as reopen, \
                    mock.patch.object(work.open_sessions, "save"), mock.patch("builtins.print"):
                view = self.make(snap, answer=answer)
                self.assertIn("a all sessions back", self.shown(view))
                view.press("a")()
                if view._bringing:
                    view._bringing.join()
                sent = {c.args[0]["name"]: c.args[2] for c in reopen.call_args_list}
                self.assertEqual(list(sent), told)
                self.assertEqual([k for k, v in sent.items() if v], [k for k in told if k == "busy"])
                self.assertIn(shown, view.message)

    def test_while_a_is_at_work_neither_it_nor_enter_starts_a_second_resume(self):
        view = self.make(Snapshot(_build([], reboot=[REBOOTED]), reboot=[REBOOTED]))
        view._bringing = mock.Mock(is_alive=lambda: True)
        with mock.patch("cecelia.effectiveness.work_view.resolve_claude_bin", return_value="/bin/claude"):
            for key in ("a", "\n"):
                self.assertIsNone(view.press(key))
                self.assertIn("still bringing them back", self.shown(view))

    def test_a_without_a_reboot_does_nothing(self):
        self.assertNotIn("a all sessions back", self.shown())
        self.assertIsNone(self.view.press("a"))

    def done(self, view):
        """`d`, and again where it asks to be sure."""
        view.press("d")
        if view.message.startswith("d again"):
            view.press("d")

    def test_d_asks_once_more_before_a_row_with_a_session_goes(self):
        row = lambda at: Snapshot(_build([], [AgentRow("w", "idle", None, None, session_id="s", recap=(at, "x"))]))
        view = self.make(row("t1"))
        view.press("d")
        self.assertIn("d again: takes this row off the list, its session stays open", self.shown(view))
        view.press("down")                   # any other key cancels
        view.press("d")
        self.assertEqual(load_notes(self.dir), {})
        view._cache.get.return_value = [row("t2")]   # it said something new in between
        self.shown(view)
        view.press("d")
        self.assertEqual(load_notes(self.dir), {})
        view.press("d")
        self.assertEqual(list(load_notes(self.dir)), ["session-s"])

    def test_d_asks_once_more_on_a_question_whose_session_has_ended(self):
        view = self.make(Snapshot([work.Work("session-e", NEEDS_YOU, "Position check", "merge #1?", session_id="e", bg=True, ended=True, stamp="q"),
                                   work.Work("session-f", ENDED, "Old run", session_id="f", bg=True, ended=True)]))
        view.press("d")
        self.assertIn("though it still waits for you", self.shown(view))
        self.assertEqual(load_notes(self.dir), {})
        view.press("d")
        self.assertEqual(list(load_notes(self.dir)), ["session-e"])
        save_note("session-e", hold_note("later"), self.dir)
        view._note()
        view._selected = "session-e"
        view.press("d")                      # held: its reason would go too
        self.assertIn("and ends its hold", self.shown(view))
        self.assertIn("hold", load_notes(self.dir)["session-e"])
        view._unfolded, view._selected = True, "session-f"
        view.press("d")                      # nothing asked, nothing open
        self.assertIn("session-f", load_notes(self.dir))

    def test_d_names_the_hold_it_ends_and_not_a_lock(self):
        pr = _merged(7, "c", dt.datetime.now(dt.timezone.utc).isoformat())
        save_note("pr-7", hold_note("keep"), self.dir)
        view = self.make(Snapshot(_build([pr], [_on(pr, "bg-run", bg=True)])))
        view._selected = "pr-7"
        self.shown(view)
        view.press("d")
        self.assertRegex(view.message, "stops its session .* ends its hold")
        stray = stranded.Stray(str(self.dir), "fix-x", "night fix #1", "changes", refs=("#1",), held="until spring")
        view = self.make(Snapshot(_build([], strays=[stray])))
        view.press("d")
        self.assertIn("its worktree stays locked", self.shown(view))

    def test_d_says_that_it_stops_a_session_before_it_does(self):
        pr = _merged(7, "c", dt.datetime.now(dt.timezone.utc).isoformat())
        view = self.make(Snapshot(_build([pr], [_on(pr, "bg-run", bg=True)])))
        with mock.patch.object(work, "stop_over", return_value=True) as stop:
            view.press("d")
            self.assertIn("d again: stops its session", self.shown(view))
            self.assertIsNone(view._stopping)
            view.press("d")
            view._stopping.join(5)
        self.assertEqual([c.args[0] for c in stop.call_args_list], ["bg-run"])

    def test_done_on_a_closed_session_only_marks_it(self):
        view = self.make(Snapshot(_build([_merged(4, "feat/draw", "2026-12-01T00:00:00Z")], reboot=[REBOOTED])))
        self.assertRegex(self.shown(view), r"Drawing tools +closed +draw ")
        with mock.patch.object(work, "stop_over") as stop:
            self.done(view)
        stop.assert_not_called()
        self.assertNotIn("Drawing tools  ", self.shown(view))

    def test_h_holds_a_row_with_its_reason_and_ends_the_hold(self):
        self.view.press("h")()
        self.assertIn("›   PR 9", self.shown())
        self.assertIn("waits for the lab", self.shown())
        self.view.press("h")
        self.assertNotIn("ON HOLD", self.shown())

    def test_done_is_for_merged_work_and_ends_when_a_session_says_something_new(self):
        self.done(self.view)
        self.assertIn("#9 is still open", self.shown())
        self.view.press("down")
        self.view.press("down")
        self.assertEqual(self.view._selected, FOLDED)
        self.done(self.view)
        self.assertIn("2 marked done", self.shown())
        self.assertNotIn("to look over", self.shown())
        asks = lambda at, recap=None: Snapshot(_build([], [AgentRow("w", "idle", None, None, session_id="s", said_at=at, recap=recap)]))
        view = self.make(asks("t1"))
        self.done(view)
        self.assertEqual(apply_notes(asks("t1"), load_notes(self.dir)), [])
        self.assertEqual(apply_notes(asks("t1", ("t2", "You sent a test.")), load_notes(self.dir)), [])   # a recap is nothing new
        self.assertEqual(len(apply_notes(asks("t2"), load_notes(self.dir))), 1)

    def test_done_on_a_merged_pr_stops_its_background_session(self):
        pr = _merged(7, "c", dt.datetime.now(dt.timezone.utc).isoformat())   # beside the real clock: off the list a day later
        snap = Snapshot(_build([pr], [_on(pr, "bg-run", bg=True)]), dt.datetime.now(dt.timezone.utc))
        said_last = mock.patch.object(work, "last_reply", return_value=["Merged.", "The write-up is still to do."])
        said_last.start()
        self.addCleanup(said_last.stop)
        for ends, said in ((True, "stopped its session"), (False, "still open")):
            view = self.make(snap)
            view._selected = FOLDED
            view.press("right")
            view.press("down")
            self.assertEqual(view._selected, "pr-7")
            self.assertRegex(self.shown(view), r"d stops +bg-run, whose last reply ends: Merged. The write-up is still to do")
            with mock.patch.object(work, "stop_over", return_value=ends) as stop:
                self.done(view)
                view._stopping.join(5)
            self.assertEqual([c.args[0] for c in stop.call_args_list], ["bg-run"])
            self.assertIn(said, self.shown(view))
            self.assertEqual([w.key for w in view._works], [] if ends else ["session-bg-run"])
            work.save_note("pr-7", None, self.dir)
        view = self.make(snap)
        with mock.patch.object(work, "stop_over", return_value=True) as stop:
            view._selected = FOLDED
            self.done(view)   # many at once, their last words unseen
            self.assertIsNone(view._stopping)
            self.assertEqual([w.key for w in view._works], ["session-bg-run"])
            for pane in ("f", None):   # not while another pane hides those words
                if pane:
                    view.press(pane)
                view._selected = "session-bg-run"
                self.shown(view)
                self.done(view)
                if pane:
                    self.assertIsNone(view._stopping)
                    self.assertNotIn("session-bg-run", load_notes(self.dir))   # it runs on, so its row stays
                    view.press(pane)
            view._stopping.join(5)
        self.assertEqual([c.args[0] for c in stop.call_args_list], ["bg-run"])
        work.save_note("pr-7", None, self.dir)
        work.save_note("session-bg-run", work.hold_note("keep it"), self.dir)
        view = self.make(snap)
        view.press("right")
        view._selected = "pr-7"
        self.shown(view)
        self.done(view)
        self.assertIsNone(view._stopping)

    def test_a_reply_that_does_not_fit_the_pane_does_not_count_as_shown(self):
        pr = _merged(7, "c")
        view = self.make(Snapshot(_build([pr], [_on(pr, "bg-run", bg=True)])))
        with mock.patch.object(work, "last_reply", return_value=["word " * 70 + "please decide on the name."]), \
                mock.patch.object(work, "stop_over", return_value=True):
            for width, height, fits in ((100, 40, True), (24, 30, False)):
                view._snap = None
                screen = view.render(width, height, use_colour=False)
                self.assertEqual("on the name." in " ".join(screen.split()), fits)
                self.done(view)
                self.assertEqual(view._stopping is not None, fits)
                if fits:
                    view._stopping.join(5)
                view._stopping, view._stopped = None, {}
                work.save_note("session-bg-run", None, self.dir)

    def test_a_session_that_could_not_be_stopped_keeps_its_row(self):
        pr = _merged(7, "c", dt.datetime.now(dt.timezone.utc).isoformat())   # beside the real clock: off the list a day later
        view = self.make(Snapshot(_build([pr], [_on(pr, "bg-run", bg=True)]), dt.datetime.now(dt.timezone.utc)))
        self.assertEqual(view._selected, "session-bg-run")
        with mock.patch.object(work, "stop_over", return_value=False):
            self.done(view)
            view._stopping.join(5)
        self.assertIn("session-bg-run", [w.key for w in view._works])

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

    def test_a_row_says_whether_its_conversation_is_in_a_window_or_the_background(self):
        rows = [AgentRow("one", "idle", None, None, session_id="1", bg=True), AgentRow("two", "idle", None, None, session_id="2")]
        lines = self.make(Snapshot(_build([_pr(5, "b")], rows))).render(100, 30, use_colour=False).splitlines()
        def row(name):
            return next(line for line in lines if name in line)
        self.assertIn("  bg  ", row("  one "))
        self.assertIn(" window ", row("  two "))
        self.assertNotRegex(row("PR 5"), "window| bg ")   # nobody is on it

    def test_the_automatic_fix_run_is_not_shown_as_a_window(self):
        pr = _pr(5, "b", mergeable="CONFLICTING")
        view = self.make(Snapshot(_build([pr], [_on(pr, "auto-fix", "busy", auto=True)])))
        self.assertIn(" auto   ", next(line for line in self.shown(view).splitlines() if "PR 5" in line))
        self.assertIsNone(view.press("\n"))
        self.assertIn("the automatic fix run works on it, in no window", self.shown(view))
        self.assertNotIn("its own window", self.shown(view))

    def test_a_background_session_that_ended_is_not_marked_as_running_and_can_still_be_opened(self):
        works = _build([_pr(5, "b")], jobs=[Job("0123456789", "run", frozenset({5}))])
        self.assertTrue(works[0].bg and works[0].ended)
        view = self.make(Snapshot(works))
        lines = self.shown(view).splitlines()
        self.assertNotIn(" bg ", next(line for line in lines if "PR 5" in line))
        self.assertIn("run · ended, Enter opens it again", self.shown(view))
        with mock.patch("cecelia.effectiveness.work_view.resolve_claude_bin", return_value="/bin/claude"):
            view.press("\n")()
        self.assertEqual(self.ran, [["attach", "01234567"]])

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
                until(b"f findings")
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
