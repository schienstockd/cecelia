"""Tests for `cecelia.effectiveness.park` — `pixi run park` / `release` / `park-finish`.

No test reaches the real `claude` or `gh`: the runner is a fake, and `merged` is patched. The fake's
`claude agents --json` entry and `claude --bg` output are copied from Claude Code 2.1.335's real output
(a throwaway session resumed in the background, 2026-12-03).

Design: docs/todo/PARK_RELEASE_PLAN.md. Run with `pixi run test-py`.
"""
from __future__ import annotations

import datetime as dt
import io
import json
import pathlib
import subprocess
import tempfile
import unittest
from unittest import mock

from cecelia.effectiveness import park

SID = "ed431782-41f2-4903-b1bf-bcb0e5e08164"
#: `claude agents --json`, one background entry as 2.1.335 prints it.
BG = {"pid": 1978916, "id": "ed431782", "cwd": "/home/me/ws", "kind": "background", "startedAt": 1796271647884,
      "sessionId": SID, "name": "single word reply test", "status": "idle", "state": "done"}
#: …and an open window.
WINDOW = {"pid": 17087, "cwd": "/home/me/ws", "kind": "interactive", "startedAt": 1795990990174,
          "sessionId": SID, "name": "cecelia-47", "status": "busy"}
#: `claude --bg --resume <id> "<message>"`'s stdout.
BACKGROUNDED = ("backgrounded · ed431782\n  claude agents             list sessions\n"
                "  claude attach ed431782    open in this terminal\n")


#: The CLI's own turn when the usage limit refuses a session, as 2.1.337 wrote it to a transcript
#: (2026-12-06, a parked session released at 20:00 onto a spent five-hour window), trimmed.
LIMIT_ROW = {"type": "assistant", "isSidechain": False, "timestamp": "2026-12-06T09:00:37.764Z",
             "message": {"model": "<synthetic>", "role": "assistant", "type": "message",
                         "content": [{"type": "text", "text": "You've hit your 5-hour limit · resets 8:50pm (Australia/Sydney)"}]},
             "apiError": "usage_limit_reached",
             "quotaLimits": {"status": "rejected", "resetsAt": 1796550600, "rateLimitType": "five_hour"}}
LIFTS = dt.datetime.fromtimestamp(1796550600, dt.timezone.utc)   # 2026-12-06 20:50 Sydney
RELEASE_PROMPT = {"type": "user", "isSidechain": False, "timestamp": "2026-12-06T09:00:22.000Z",
                  "message": {"role": "user", "content": park.DEFAULT_MESSAGE}}


#: The org spend cap as 2.1.353 wrote it to a parked session's transcript (2026-12-19, a session
#: released at 20:00), trimmed: no text the limit regex knows needs to be in it, `isApiErrorMessage`,
#: `error` and `quotaLimits` say it.
SPEND_LIMIT_ROW = {"type": "assistant", "isSidechain": False, "timestamp": "2026-12-19T09:12:23.387Z",
                   "message": {"model": "<synthetic>", "role": "assistant", "type": "message", "content": [
                       {"type": "text", "text": "You've hit your org's monthly spend limit · run /usage-credits to ask "
                                                "your admin for a higher limit · your 5-hour limit resets 12:50am (Australia/Sydney)"}]},
                   "apiError": "usage_limit_reached", "error": "rate_limit", "isApiErrorMessage": True, "apiErrorStatus": 429,
                   "quotaLimits": {"status": "rejected", "resetsAt": 1797688200, "rateLimitType": "five_hour"}}
SPEND_LIFTS = dt.datetime.fromtimestamp(1797688200, dt.timezone.utc)   # 2026-12-20 00:50 Sydney
#: What followed it in that transcript: a reminder-only meta entry, then a background task's notification.
META_REMINDER = {"type": "user", "isSidechain": False, "isMeta": True, "timestamp": "2026-12-19T09:12:26.704Z",
                 "message": {"role": "user", "content": "<system-reminder>\n<tools-used-before-summary>Edit"
                                                         "</tools-used-before-summary>\n</system-reminder>"}}
TASK_NOTIFICATION = {"type": "user", "isSidechain": False, "timestamp": "2026-12-19T10:33:59.845Z",
                     "origin": {"kind": "task-notification", "producer": "session-task"},
                     "message": {"role": "user", "content": "<task-notification>\n<task-id>bjtmn117s</task-id>\n"
                                 "<status>completed</status>\n<summary>Background command \"Watch PR CI\" completed "
                                 "(exit code 0)</summary>\n</task-notification>"}}
#: A server error as 2.1.348 wrote it (2026-12-16, a released session cut off mid-turn), trimmed.
SERVER_ERROR_ROW = {"type": "assistant", "isSidechain": False, "timestamp": "2026-12-16T13:16:11.034Z",
                    "message": {"model": "<synthetic>", "role": "assistant", "type": "message", "content": [
                        {"type": "text", "text": "API Error: The response stopped arriving. The response above may be incomplete."}]},
                    "apiError": "stream_idle_timeout", "error": "server_error", "isApiErrorMessage": True}
SERVER_ERROR_AT = dt.datetime(2026, 12, 16, 13, 16, 11, 34000, dt.timezone.utc)
#: The agent's own last word.
DONE_ROW = {"type": "assistant", "isSidechain": False, "timestamp": "2026-12-19T10:30:00.000Z",
            "message": {"model": "claude-opus-5-5", "role": "assistant", "type": "message",
                        "content": [{"type": "text", "text": "Merged #3169; done."}]}}


#: `jobs/<short id>/state.json` of a start the background service refused, as 2.1.354 wrote it, trimmed.
UPDATING = "Claude Code is updating — run your command again to use the new version"


def job_file(home: pathlib.Path, short: str, state: str, detail: str, at: dt.datetime) -> None:
    path = home / "jobs" / short / "state.json"
    path.parent.mkdir(parents=True, exist_ok=True)
    stamp = at.astimezone(dt.timezone.utc).strftime("%Y-%m-%dT%H:%M:%S.%f")[:-3] + "Z"
    path.write_text(json.dumps({"state": state, "detail": detail, "tempo": "idle", "updatedAt": stamp}), encoding="utf-8")


def quiet_starts(test: unittest.TestCase, home: pathlib.Path) -> None:
    """Look once for a crash on start, without waiting (nor for a stop), and never in the real `~/.claude`."""
    for p in (mock.patch.object(park, "START_WATCH", 0), mock.patch.object(park, "STOP_WAIT", 0),
              mock.patch.object(park, "proc_start", return_value=None),   # a fake's pid may be a real process here
              mock.patch.dict("os.environ", CLAUDE_CONFIG_DIR=str(home))):
        p.start()
        test.addCleanup(p.stop)


class CrashingClaude:
    """Wraps a fake runner: `claude --bg` still prints its short id and exits 0, but the session has
    crashed on start with `detail`, at most `times` times."""

    def __init__(self, fake, home: pathlib.Path, short: str, detail: str = UPDATING, times: int = 99):
        self.fake, self.home, self.short, self.detail, self.times = fake, home, short, detail, times

    def __call__(self, argv, **kw):
        done = self.fake(argv, **kw)
        if argv[1:2] == ["--bg"]:
            crash, self.times = self.times > 0, self.times - 1
            job_file(self.home, self.short, *(("failed", self.detail) if crash else ("working", "")),
                     dt.datetime.now(dt.timezone.utc))
        return done


class FakeClaude:
    """`resume_out` None: what `--bg` prints for a session that keeps its id, as a resume does. `stops`
    False: a stopped run stays on the list."""
    stops = True

    def __init__(self, agents: list[dict] | None, resume_out: str | None = None, resume_rc: int = 0):
        self.agents, self.resume_out, self.resume_rc, self.calls = agents, resume_out, resume_rc, []

    def __call__(self, argv, **kw):
        self.calls.append((argv[1:], kw.get("cwd")))
        if argv[1:3] == ["agents", "--json"]:
            return subprocess.CompletedProcess(argv, 0, "not json" if self.agents is None else json.dumps(self.agents), "")
        if argv[1] == "--bg":
            own = BACKGROUNDED.replace("ed431782", argv[3][:8]) if argv[2] == "--resume" else BACKGROUNDED
            return subprocess.CompletedProcess(argv, self.resume_rc, own if self.resume_out is None else self.resume_out, "")
        if argv[1] == "stop" and self.stops:
            self.agents = [a for a in self.agents or [] if a.get("id") != argv[2]]
        return subprocess.CompletedProcess(argv, 0, "stopped ed431782\n", "")

    def argv(self) -> list[list[str]]:
        return [a for a, _ in self.calls if a[:2] != ["agents", "--json"]]


class ParkTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.dir = pathlib.Path(tmp.name)
        quiet_starts(self, self.dir / "home")
        self.real_merged = park.merged
        for p in (mock.patch.object(park, "resolve_claude_bin", return_value="/bin/claude"),
                  mock.patch.object(park, "merged", return_value=False)):
            self.patched = p.start()
            self.addCleanup(p.stop)

    def parked(self, **extra) -> dict:
        rec = {**park.park_record(SID, cwd="/home/me/ws", worktree="/home/me/ws/wt", branch="fix/x", name="cecelia-47",
                                  message=park.DEFAULT_MESSAGE, now="2026-12-03T11:00:00+11:00", folder=self.dir), **extra}
        park.save(rec, self.dir)
        return rec

    def release(self, fake: FakeClaude) -> tuple[int, str]:
        out = io.StringIO()
        rc = park.release(self.dir, run=fake, out=out)
        return rc, out.getvalue()

    def test_release_resumes_from_the_launch_folder_and_records_the_short_id(self):
        self.parked()
        fake = FakeClaude([])
        self.assertEqual(self.release(fake)[0], 0)
        self.assertEqual(fake.calls[-1], (["--bg", "--resume", SID, park.told(park.DEFAULT_MESSAGE)], "/home/me/ws"))
        rec = park.load(self.dir)[0]
        self.assertEqual(rec["releases"][0]["id"], "ed431782")
        self.assertFalse(park.waiting(rec))

    def ran_on(self, *rows: dict) -> None:
        path = self.dir / "home" / "projects" / "ws" / f"{SID}.jsonl"
        path.parent.mkdir(parents=True)
        path.write_text("".join(json.dumps(r) + "\n" for r in rows), encoding="utf-8")

    def test_a_window_is_released_on_its_own_model_also_after_a_limit_turn(self):
        self.parked()
        self.ran_on(DONE_ROW, LIMIT_ROW)
        fake = FakeClaude([])
        self.release(fake)
        self.assertEqual(fake.argv(), [["--bg", "--resume", SID, "--model", "claude-opus-5-5", park.told(park.DEFAULT_MESSAGE)]])

    def test_one_that_was_in_the_background_before_gets_no_flag_which_would_copy_it(self):
        self.parked()
        self.ran_on(DONE_ROW)
        job_file(self.dir / "home", SID[:8], "done", "", dt.datetime(2026, 12, 3, tzinfo=dt.timezone.utc))
        fake = FakeClaude([])
        self.release(fake)
        self.assertEqual(fake.argv(), [["--bg", "--resume", SID, park.told(park.DEFAULT_MESSAGE)]])

    def test_a_released_session_is_not_released_again_until_parked_again(self):
        self.parked()
        self.release(FakeClaude([]))
        fake = FakeClaude([BG])
        self.release(fake)
        self.assertEqual(fake.argv(), [])
        rec = park.load(self.dir)[0]
        rec2 = park.park_record(SID, cwd="/home/me/ws", worktree="/home/me/ws/wt", branch="fix/x", name="cecelia-47",
                                message="answer: use the default", now="2099-01-01T00:00:00+11:00", folder=self.dir)
        self.assertEqual(rec2["releases"], rec["releases"])   # re-parking keeps the ledger's marker
        park.save(rec2, self.dir)
        fake = FakeClaude([BG])
        self.release(fake)
        # left idle in the background from the first release: stopped first, or the resume would copy it
        self.assertEqual(fake.argv(), [["stop", "ed431782"], ["--bg", "--resume", SID, park.told("answer: use the default")]])
        self.assertEqual(len(park.load(self.dir)[0]["releases"]), 2)

    def test_a_limit_releases_that_many_oldest_parked_first_and_the_rest_wait(self):
        # the night scheduler's cap (night.MAX_PARKED): the rest stay parked for its next tick
        sids = [f"{n}d431782-41f2-4903-b1bf-bcb0e5e08164" for n in "abc"]
        for n, sid in enumerate(sids):
            self.parked(session=sid, name=f"s{n}", parked_at=f"2026-12-03T1{n}:00:00+11:00")
        went, out = [], io.StringIO()
        self.assertEqual(park.release(self.dir, run=FakeClaude([]), out=out, limit=2, went=went), 0)
        self.assertEqual(went, sids[:2])
        self.assertIn("queue s2", out.getvalue())
        self.assertEqual([park.waiting(r) for r in park.load(self.dir)], [False, False, True])

    def test_an_open_window_or_a_busy_background_run_is_skipped(self):
        for live, word in ((WINDOW, "window is still open"), ({**BG, "status": "busy"}, "still working")):
            with self.subTest(word=word):
                self.parked()
                fake = FakeClaude([live])
                rc, out = self.release(fake)
                self.assertEqual((rc, fake.argv()), (0, []))
                self.assertIn(word, out)
                self.assertTrue(park.waiting(park.load(self.dir)[0]))

    def test_an_unreadable_agent_list_releases_nothing(self):
        self.parked()
        fake = FakeClaude(None)
        self.assertEqual(self.release(fake)[0], 1)
        self.assertEqual(fake.argv(), [])

    def test_a_failed_resume_stays_parked(self):
        self.parked()
        rc, out = self.release(FakeClaude([], resume_out="Workspace not trusted. Run `claude` in /x once", resume_rc=1))
        self.assertIn("fail", out)
        self.assertTrue(park.waiting(park.load(self.dir)[0]))

    def test_a_session_that_crashes_on_start_stays_parked_and_the_next_one_still_starts(self):
        other = "aa431782-41f2-4903-b1bf-bcb0e5e08164"
        self.parked()
        self.parked(session=other, name="s2", parked_at="2026-12-03T12:00:00+11:00")
        fake = CrashingClaude(FakeClaude([]), self.dir / "home", "ed431782", "spawn failed", times=1)   # the oldest
        went, out = [], io.StringIO()
        self.assertEqual(park.release(self.dir, run=fake, out=out, went=went), 0)
        self.assertIn("crashed on start: spawn failed", out.getvalue())
        self.assertEqual(went, [other])
        recs = park.load(self.dir)
        self.assertEqual({r["session"]: park.waiting(r) for r in recs}, {SID: True, other: False})
        self.assertEqual([(r["session"], why) for r, why in park.failed_starts(recs)],
                         [(SID, "crashed on start: spawn failed")])
        with mock.patch.object(park, "load", return_value=recs), mock.patch("sys.stdout", new=io.StringIO()) as listed:
            park.main(["list"])
        self.assertEqual(listed.getvalue().count("last start failed: crashed on start: spawn failed"), 1)
        self.release(FakeClaude([]))   # it goes at the next pass, and the old reason with it
        self.assertEqual(park.failed_starts(park.load(self.dir)), [])
        self.assertNotIn("start_failed", park.load(self.dir)[0])

    def test_a_background_service_that_refuses_starts_ends_the_pass_with_the_queue_intact(self):
        for n in "abc":
            self.parked(session=f"{n}d431782-41f2-4903-b1bf-bcb0e5e08164", name=n)
        fake = FakeClaude([], resume_out=BACKGROUNDED)
        rc, out = self.release(CrashingClaude(fake, self.dir / "home", "ed431782"))
        self.assertEqual((rc, len(fake.argv())), (1, 1))   # one try, not the whole queue
        self.assertIn("claude daemon stop --any --keep-workers", out)
        self.assertEqual([park.waiting(r) for r in park.load(self.dir)], [True] * 3)

    def test_a_crash_a_moment_after_the_start_is_seen(self):
        self.parked()
        home = self.dir / "home"
        with mock.patch.object(park, "START_WATCH", 30), \
                mock.patch.object(park.time, "sleep", side_effect=lambda _: job_file(
                    home, "ed431782", "failed", UPDATING, dt.datetime.now(dt.timezone.utc))):
            self.assertEqual(self.release(FakeClaude([]))[0], 1)
        self.assertTrue(park.waiting(park.load(self.dir)[0]))

    def test_a_failure_from_an_earlier_run_is_not_this_starts(self):
        self.parked()
        job_file(self.dir / "home", "ed431782", "failed", UPDATING,
                 dt.datetime.now(dt.timezone.utc) - dt.timedelta(minutes=1))
        self.assertEqual(self.release(FakeClaude([]))[0], 0)
        self.assertFalse(park.waiting(park.load(self.dir)[0]))

    def test_a_parked_session_whose_pr_already_merged_is_still_released(self):
        # parked right after its PR merged, with more work queued for the release
        self.parked()
        self.patched.return_value = True
        fake = FakeClaude([])
        self.release(fake)
        self.assertEqual(fake.argv(), [["--bg", "--resume", SID, park.told(park.DEFAULT_MESSAGE)]])
        self.assertNotIn("finished", park.load(self.dir)[0])

    def test_merged_counts_only_a_pr_merged_since_the_release(self):
        rec = self.parked()
        pr = {"headRefOid": "abc", "mergedAt": "2026-12-03T00:30:00Z"}   # 11:30 Sydney, after parking at 11:00
        git = {("rev-parse", "HEAD"): "abc", ("branch", "--show-current"): "fix/x"}
        with (mock.patch.object(park, "merged", self.real_merged),
              mock.patch.object(park, "session_checkout", return_value=str(self.dir)),
              mock.patch.object(park, "merged_pr_heads", return_value=[pr]),
              mock.patch.object(park, "git_output", side_effect=lambda *a, cwd=None: git[a])):
            self.assertFalse(park.merged(rec))   # never released: its merged PR is from before the run
            rec["releases"] = [{"message": "m", "at": "2026-12-03T20:00:00+11:00", "id": "x"}]
            self.assertFalse(park.merged(rec))   # merged before the release
            self.assertTrue(park.merged(rec, before_run=True))   # finish: idle, head still that PR's
            git[("rev-parse", "HEAD")] = "def"   # committed since
            self.assertFalse(park.merged(rec, before_run=True))
            pr.update(headRefOid="def", mergedAt="2026-12-03T10:00:00Z")   # 21:00 Sydney
            self.assertTrue(park.merged(rec))
            rec["parked_at"] = "2026-12-04T09:00:00+11:00"   # parked again: that release was an earlier run
            self.assertFalse(park.merged(rec))

    def test_merged_follows_the_branch_the_session_works_on_now(self):
        rec = {**self.parked(), "releases": [{"message": "m", "at": "2026-12-03T20:00:00+11:00", "id": "x"}]}
        pr = {"headRefOid": "new", "mergedAt": "2026-12-03T10:00:00Z"}
        with (mock.patch.object(park, "merged", self.real_merged),
              mock.patch.object(park, "session_checkout", return_value=str(self.dir)),
              mock.patch.object(park, "merged_pr_heads", side_effect=lambda b, cwd=None: [pr] if b == "fix/y" else []),
              mock.patch.object(park, "git_output", side_effect=lambda *a, cwd=None: "fix/y" if "--show-current" in a else "new")):
            self.assertTrue(park.merged(rec))   # parked on fix/x; the queued work merged from fix/y

    def test_an_unparked_session_is_not_released(self):
        self.parked()
        self.assertTrue(park.unpark("cecelia-47", self.dir))
        self.assertFalse(park.unpark("cecelia-47", self.dir))
        fake = FakeClaude([])
        self.release(fake)
        self.assertEqual(fake.argv(), [])
        self.assertEqual(park.released_texts(SID, self.dir), set())
        self.assertIn("finished", park.load(self.dir)[0])

    def test_finish_stops_a_merged_idle_session_and_keeps_the_rest(self):
        self.parked()
        self.release(FakeClaude([]))
        out = io.StringIO()
        for live, merged, stops, kept in (({**BG, "status": "busy"}, True, [], True),
                                          (BG, False, [], True),
                                          (WINDOW, True, [], True),
                                          (BG, True, [["stop", "ed431782"]], False)):
            with self.subTest(live=live["kind"], status=live["status"], merged=merged):
                self.patched.return_value = merged
                fake = FakeClaude([live])
                park.finish(self.dir, run=fake, out=out)
                self.assertEqual(fake.argv(), stops)
                rec = park.load(self.dir)[0]
                self.assertEqual("finished" not in rec, kept)
        self.assertEqual(rec["releases"][0]["message"], park.told(park.DEFAULT_MESSAGE))   # kept for a later ledger rescan
        fake = FakeClaude([])
        park.finish(self.dir, run=fake, out=out)   # finished once is finished
        self.assertEqual(fake.argv(), [])
        self.release(fake)
        self.assertEqual(fake.argv(), [])

    def test_finish_counts_an_earlier_merge_and_leaves_a_session_the_cli_stopped(self):
        self.parked()
        self.release(FakeClaude([]))
        for stop, calls in ((park.Stop("limit", LIFTS, True), 0), (None, 1)):
            with self.subTest(limit=stop is not None), mock.patch.object(park, "limit_stop", return_value=stop):
                self.patched.reset_mock()
                park.finish(self.dir, run=FakeClaude([BG]), out=io.StringIO())
                self.assertEqual(self.patched.call_count, calls)
                if calls:
                    self.patched.assert_called_once_with(mock.ANY, before_run=True)

    def test_finish_leaves_a_parked_session_that_was_never_released(self):
        self.parked()
        self.patched.return_value = True
        park.finish(self.dir, run=FakeClaude([]), out=io.StringIO())
        self.assertEqual(len(park.load(self.dir)), 1)

    def test_the_ledger_reads_every_release_text_of_the_session(self):
        self.parked(releases=[{"message": "go  ahead:\ncommit", "at": "x", "id": "a"}, {"message": "continue", "at": "y", "id": "b"}])
        self.assertEqual(park.released_texts(SID, self.dir), {"go ahead: commit", "continue"})
        self.assertEqual(park.released_texts("other", self.dir), set())

    def test_the_checkout_comes_from_where_the_session_works_not_where_pixi_ran(self):
        repo = self.dir / "ws" / "wt"
        repo.mkdir(parents=True)
        subprocess.run(["git", "init", "-q", "-b", "fix/x", str(repo)], check=True)
        home = self.dir / "claude"
        (home / "projects" / "ws").mkdir(parents=True)
        # a transcript line keeps its `cwd`; the newest last, its shell since reset to the (non-git) root
        lines = [{"type": "user", "cwd": str(repo), "sessionId": SID},
                 {"type": "assistant", "cwd": str(self.dir / "ws"), "sessionId": SID}]
        (home / "projects" / "ws" / f"{SID}.jsonl").write_text(
            "".join(json.dumps(e, separators=(",", ":")) + "\n" for e in lines), encoding="utf-8")
        self.assertEqual(pathlib.Path(park.session_checkout(SID, home)).resolve(), repo.resolve())
        self.assertIsNone(park.session_checkout("0000", home))

    def test_park_outside_a_session_says_how_to_run_it(self):
        out = io.StringIO()
        with mock.patch.object(park, "calling_session", return_value=None):
            self.assertEqual(park.park(None, out=out), 2)
        self.assertIn("! pixi run park", out.getvalue())

    # --- resume after the usage limit ---------------------------------------------------------------

    def transcript(self, *rows: dict) -> None:
        path = self.dir / "home" / "projects" / "-ws" / f"{SID}.jsonl"
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text("".join(json.dumps(r) + "\n" for r in rows), encoding="utf-8")

    def resume(self, fake: FakeClaude, now: dt.datetime) -> str:
        out = io.StringIO()
        self.assertEqual(park.resume_limited(self.dir, run=fake, out=out, now=now, home=self.dir / "home"), 0)
        return out.getvalue()

    def test_a_refused_resume_is_not_counted_and_goes_again_at_the_next_pass(self):
        self.released()
        self.transcript(RELEASE_PROMPT, LIMIT_ROW)
        now, home = LIFTS + dt.timedelta(minutes=5), self.dir / "home"
        crashing = CrashingClaude(FakeClaude([]), home, "ed431782")
        self.assertEqual(park.resume_limited(self.dir, run=crashing, out=io.StringIO(), now=now, home=home), 1)
        self.assertEqual(len(park.load(self.dir)[0]["releases"]), 1)   # only the release
        (_, why), = park.stalled(park.load(self.dir), home=home, now=now)
        self.assertIn("refuses new sessions", why)
        job_file(home, "ed431782", "working", "", dt.datetime.now(dt.timezone.utc))
        self.resume(FakeClaude([]), now)
        self.assertEqual(len(park.load(self.dir)[0]["releases"]), 2)

    def released(self) -> None:
        self.parked()
        self.release(FakeClaude([]))

    def test_a_session_the_limit_stopped_is_resumed_with_continue_once_it_lifts(self):
        self.released()
        self.transcript(RELEASE_PROMPT, LIMIT_ROW)
        fake = FakeClaude([BG])
        self.assertIn("went", self.resume(fake, LIFTS + dt.timedelta(minutes=5)))
        self.assertEqual(fake.argv(), [["stop", "ed431782"], ["--bg", "--resume", SID, park.told(park.CONTINUE_MESSAGE)]])
        rec = park.load(self.dir)[0]
        self.assertTrue(rec["releases"][-1]["resume"])
        self.assertFalse(park.waiting(rec))   # still released: the 20:00 run doesn't send it again
        self.assertIn(park.told(park.CONTINUE_MESSAGE).replace("\n\n", " "), park.released_texts(SID, self.dir))   # not an ask in the ledger

    def test_limit_resets_reads_every_sessions_five_hour_refusals(self):
        home = self.dir / "home"
        weekly = {**LIMIT_ROW, "quotaLimits": {**LIMIT_ROW["quotaLimits"], "rateLimitType": "seven_day", "resetsAt": 1796900000}}
        quoted = {"type": "user", "timestamp": "2026-12-06T09:00:37Z", "message": {"content": json.dumps(SPEND_LIMIT_ROW)}}
        for path, rows in (("-a/one.jsonl", (LIMIT_ROW, RELEASE_PROMPT)), ("-a/one/subagents/x.jsonl", (SPEND_LIMIT_ROW,)),
                           ("-b/two.jsonl", (LIMIT_ROW, weekly)), ("-b/three.jsonl", (quoted,))):
            file = home / "projects" / path
            file.parent.mkdir(parents=True, exist_ok=True)
            file.write_text("".join(json.dumps(r) + "\n" for r in rows), encoding="utf-8")
        self.assertEqual(park.limit_resets(LIFTS - dt.timedelta(hours=10), home), [LIFTS, SPEND_LIFTS])
        self.assertEqual(park.limit_resets(LIFTS + dt.timedelta(minutes=1), home), [SPEND_LIFTS])
        self.assertEqual(park.limit_resets(LIFTS, self.dir / "nobody"), [])

    def test_it_waits_while_the_limit_holds(self):
        self.released()
        self.transcript(RELEASE_PROMPT, LIMIT_ROW)
        fake = FakeClaude([BG])
        self.assertIn("lifts", self.resume(fake, LIFTS - dt.timedelta(minutes=30)))
        self.assertEqual(fake.argv(), [])

    def test_the_reset_is_read_from_the_text_as_of_when_it_was_written(self):
        self.released()
        row = {**LIMIT_ROW, "quotaLimits": None}   # no resetsAt: "resets 8:50pm" the evening it was written
        self.transcript(RELEASE_PROMPT, row)
        self.assertEqual(park.limit_stop(SID, self.dir / "home")[1], LIFTS)

    def test_a_session_that_went_on_after_the_limit_is_left_alone(self):
        self.released()
        later = {**RELEASE_PROMPT, "timestamp": "2026-12-06T10:00:00.000Z", "message": {"role": "user", "content": "go on"}}
        self.transcript(RELEASE_PROMPT, LIMIT_ROW, later)
        fake = FakeClaude([BG])
        self.assertEqual(self.resume(fake, LIFTS + dt.timedelta(hours=1)), "")
        self.assertEqual(fake.argv(), [])

    def test_a_parked_unreleased_finished_busy_or_open_session_is_not_resumed(self):
        self.parked()
        self.transcript(RELEASE_PROMPT, LIMIT_ROW)
        later = LIFTS + dt.timedelta(hours=1)
        fake = FakeClaude([BG])
        self.resume(fake, later)   # parked, never released
        self.release(FakeClaude([]))
        for agents in ([{**BG, "status": "busy"}], [WINDOW]):
            fake = FakeClaude(agents)
            self.resume(fake, later)
            self.assertEqual(fake.argv(), [])
        park.mark_finished(park.load(self.dir)[0], self.dir)
        fake = FakeClaude([BG])
        self.resume(fake, later)
        self.assertEqual(fake.argv(), [])

    def test_release_and_finish_wait_for_the_lock_and_resume_gives_way(self):
        waits = {}

        def held(path, wait=False):   # someone else holds it: record whether the caller would wait
            waits[cmd] = wait

        with mock.patch.object(park, "try_lock", side_effect=held), \
                mock.patch.object(park, "parked_dir", return_value=self.dir), mock.patch("sys.stdout", io.StringIO()):
            for cmd in ("release", "finish", "resume"):
                park.main([cmd])
        self.assertEqual(waits, {"release": True, "finish": True, "resume": False})

    def test_which_picks_the_records_to_resume_and_limit_caps_them(self):
        self.released()
        self.transcript(RELEASE_PROMPT, LIMIT_ROW)
        now = LIFTS + dt.timedelta(minutes=5)
        for which, limit, resumed in ((lambda r: False, None, False), (None, 0, False), (lambda r: True, 1, True)):
            fake, went = FakeClaude([BG]), []
            park.resume_limited(self.dir, run=fake, out=io.StringIO(), now=now, home=self.dir / "home", which=which,
                                limit=limit, went=went)
            self.assertEqual((bool(went), any(a[0] == "--bg" for a in fake.argv())), (resumed, resumed))

    def test_resumes_after_the_limit_stop_at_the_day_cap(self):
        self.released()
        self.transcript(RELEASE_PROMPT, LIMIT_ROW)
        now = LIFTS + dt.timedelta(minutes=5)
        rec = park.load(self.dir)[0]
        recent = (now - dt.timedelta(hours=1)).astimezone().isoformat(timespec="seconds")
        rec["releases"] += [{"message": park.CONTINUE_MESSAGE, "at": recent, "id": "x", "resume": True}] * park.MAX_LIMIT_RESUMES
        park.save(rec, self.dir)
        fake = FakeClaude([BG])
        self.assertIn("hold", self.resume(fake, now))
        self.assertEqual(fake.argv(), [])


    # --- stops the CLI made: hidden by a notification, an API error ------------------------------------

    def test_a_limit_a_task_notification_follows_still_stops_the_session(self):
        self.released()
        self.transcript(RELEASE_PROMPT, SPEND_LIMIT_ROW, META_REMINDER, TASK_NOTIFICATION)
        stop = park.limit_stop(SID, self.dir / "home")
        self.assertEqual((stop.limit, stop.lifts), (True, SPEND_LIFTS))
        fake = FakeClaude([BG])
        self.assertIn("went", self.resume(fake, SPEND_LIFTS + dt.timedelta(minutes=5)))
        self.assertEqual(fake.argv()[-1], ["--bg", "--resume", SID, park.told(park.CONTINUE_MESSAGE)])

    def test_finish_keeps_a_merged_session_the_limit_stopped_open_and_resume_takes_it(self):
        self.released()
        self.transcript(RELEASE_PROMPT, SPEND_LIMIT_ROW, TASK_NOTIFICATION)
        self.patched.return_value = True   # its own PR merged; work it started elsewhere may not have
        park.finish(self.dir, run=FakeClaude([BG]), out=io.StringIO(), home=self.dir / "home")
        self.assertNotIn("finished", park.load(self.dir)[0])
        fake = FakeClaude([BG])
        self.assertIn("went", self.resume(fake, SPEND_LIFTS + dt.timedelta(minutes=5)))

    def test_a_server_error_is_resumed_after_the_backoff_and_held_after_the_cap(self):
        self.released()
        self.transcript(RELEASE_PROMPT, SERVER_ERROR_ROW)
        stop = park.limit_stop(SID, self.dir / "home")
        self.assertEqual((stop.limit, stop.lifts), (False, SERVER_ERROR_AT + park.ERROR_BACKOFF))
        self.assertEqual(stop.message, "API Error: The response stopped arriving. The response above may be incomplete.")
        fake = FakeClaude([BG])
        self.assertIn("wait", self.resume(fake, SERVER_ERROR_AT + dt.timedelta(minutes=1)))
        self.assertEqual(fake.argv(), [])
        later = SERVER_ERROR_AT + park.ERROR_BACKOFF + park.RESET_GRACE
        self.assertIn("went", self.resume(fake, later))
        self.assertEqual(fake.argv()[-1], ["--bg", "--resume", SID, park.told(park.ERROR_MESSAGE)])
        self.assertEqual(park.load(self.dir)[0]["releases"][-1]["stop"], "error")
        resumed = {**RELEASE_PROMPT, "timestamp": "2026-12-16T13:30:00.000Z", "message": {"role": "user", "content": park.ERROR_MESSAGE}}
        self.transcript(RELEASE_PROMPT, SERVER_ERROR_ROW, resumed)   # the resume's prompt: it went on
        self.assertEqual(park.stalled(park.load(self.dir), home=self.dir / "home", now=later), [])
        # it errors again each time: after MAX_ERROR_RESUMES this run it is left for him, and shows
        rec = park.load(self.dir)[0]
        iso = lambda t: t.astimezone().isoformat(timespec="seconds")
        rec["releases"] = [{**rec["releases"][0], "at": iso(SERVER_ERROR_AT - dt.timedelta(hours=1))}] + [
            {**rec["releases"][-1], "at": iso(SERVER_ERROR_AT - dt.timedelta(minutes=50 - 10 * k))}
            for k in range(park.MAX_ERROR_RESUMES)]
        park.save(rec, self.dir)
        self.transcript(RELEASE_PROMPT, SERVER_ERROR_ROW)
        far = SERVER_ERROR_AT + dt.timedelta(days=2)   # past the day cap: only the error cap holds it
        fake = FakeClaude([BG])
        self.assertIn("after an API error this run", self.resume(fake, far))
        self.assertEqual(fake.argv(), [])
        [(_, why)] = park.stalled(park.load(self.dir), home=self.dir / "home", now=far)
        self.assertIn("API error", why)
        self.assertEqual(park.stalled(park.load(self.dir), busy={SID}, home=self.dir / "home", now=far), [])

    def test_a_finished_turn_a_notification_follows_is_not_a_stop_and_finishes(self):
        self.released()
        self.transcript(RELEASE_PROMPT, SPEND_LIMIT_ROW, {**RELEASE_PROMPT, "message": {"role": "user", "content": "go on"}},
                        DONE_ROW, TASK_NOTIFICATION, META_REMINDER)
        self.assertIsNone(park.limit_stop(SID, self.dir / "home"))
        self.patched.return_value = True
        park.finish(self.dir, run=FakeClaude([BG]), out=io.StringIO(), home=self.dir / "home")
        self.assertIn("finished", park.load(self.dir)[0])
        self.assertEqual(park.stalled(park.load(self.dir), home=self.dir / "home"), [])

    # --- a resume that starts a copy ------------------------------------------------------------------

    def test_a_resume_that_starts_a_copy_stops_it_and_goes_again_until_the_cap(self):
        self.parked()
        copying = FakeClaude([], resume_out=BACKGROUNDED.replace("ed431782", "8956ec70"))
        for n in range(1, park.MAX_COPIES + 1):
            _, out = self.release(copying)
            self.assertEqual(copying.argv()[-1], ["stop", "8956ec70"])
            self.assertIn("started a copy", out)
            rec = park.load(self.dir)[0]
            self.assertEqual((park.waiting(rec), rec["copies"], rec["releases"]), (True, n, []))
        sent = len(copying.argv())
        self.assertIn("hold", self.release(copying)[1])
        self.assertEqual(len(copying.argv()), sent)   # each copy reads the whole conversation: no fourth
        self.parked()   # parked again: starts over
        self.release(FakeClaude([]))
        rec = park.load(self.dir)[0]
        self.assertNotIn("copies", rec)
        self.assertFalse(park.waiting(rec))
        self.assertEqual([(c["id"], bool(c["stopped"])) for c in rec["copied"]], [("8956ec70", True)] * park.MAX_COPIES)   # kept

    def test_a_copy_still_listed_after_its_stop_is_recorded_as_such(self):
        self.parked()
        copy = {**BG, "id": "8956ec70", "sessionId": "8956ec70" + SID[8:]}
        fake = FakeClaude([copy], resume_out=BACKGROUNDED.replace("ed431782", "8956ec70"))
        fake.stops = False
        self.assertIn("still listed: claude stop 8956ec70", self.release(fake)[1])
        fake.calls.clear()
        self.assertIn("still running", self.release(fake)[1])
        self.assertEqual(fake.argv(), [["stop", "8956ec70"]])   # not resumed beside it
        self.assertEqual([c["stopped"] for c in park.load(self.dir)[0]["copied"]], [None])
        self.patched.return_value = True
        rec = park.load(self.dir)[0]
        park.save({**rec, "releases": [{"message": "", "at": "2026-12-03T20:00:00+11:00", "id": "x"}]}, self.dir)
        park.finish(self.dir, run=fake, out=io.StringIO(), home=self.dir / "home")
        self.assertNotIn("finished", park.load(self.dir)[0])   # not closed beside it either
        park.save(rec, self.dir)
        self.patched.return_value = False
        fake.stops, fake.resume_out = True, None
        self.release(fake)
        rec = park.load(self.dir)[0]
        self.assertFalse(park.waiting(rec))
        self.assertTrue(rec["copied"][0]["stopped"])

    def test_a_copy_left_by_a_held_session_is_stopped_again_until_gone(self):
        left = {"at": "2026-12-03T20:00:00+11:00", "id": "8956ec70", "stopped": None}
        self.parked(copies=park.MAX_COPIES, copied=[left])
        fake = FakeClaude([{**BG, "id": "8956ec70", "sessionId": "8956ec70" + SID[8:]}])
        park.stop_copies(self.dir, run=fake)
        self.assertEqual(fake.argv(), [["stop", "8956ec70"]])
        self.assertTrue(park.load(self.dir)[0]["copied"][0]["stopped"])
        park.stop_copies(self.dir, run=fake)
        self.assertEqual(len(fake.argv()), 1)   # seen gone: left alone

    def test_a_run_off_the_list_whose_process_is_still_there_is_not_resumed(self):
        self.parked()
        fake = FakeClaude([BG])
        with mock.patch.object(park, "proc_start", return_value="123") as proc:
            self.release(fake)
        self.assertEqual(proc.call_args[0][0], BG["pid"])
        self.assertEqual(fake.argv(), [["stop", BG["id"]]])
        self.release(fake)   # ended since
        self.assertEqual(fake.argv()[-1][:2], ["--bg", "--resume"])

    def test_a_stop_that_hangs_counts_as_not_stopped(self):
        def hangs(argv, **kw):
            raise subprocess.TimeoutExpired(argv, 60)
        self.parked(copied=[{"at": "2026-12-03T20:00:00+11:00", "id": "8956ec70", "stopped": None}])
        park.stop_copies(self.dir, run=hangs)
        self.assertIsNone(park.load(self.dir)[0]["copied"][0]["stopped"])

    def test_a_run_still_listed_after_its_stop_is_neither_resumed_nor_closed(self):
        self.parked()
        fake = FakeClaude([BG])
        fake.stops = False
        self.assertIn("still listed", self.release(fake)[1])
        self.assertEqual(fake.argv(), [["stop", BG["id"]]])
        self.assertTrue(park.waiting(park.load(self.dir)[0]))
        self.released()
        self.patched.return_value = True
        park.finish(self.dir, run=fake, out=io.StringIO(), home=self.dir / "home")
        self.assertNotIn("finished", park.load(self.dir)[0])

    def test_a_limit_stopped_session_that_only_copies_is_held_and_shown_so(self):
        self.released()
        self.transcript(RELEASE_PROMPT, LIMIT_ROW)
        park.save({**park.load(self.dir)[0], "copies": park.MAX_COPIES}, self.dir)
        now, fake = LIFTS + dt.timedelta(minutes=5), FakeClaude([BG])
        self.assertIn("hold", self.resume(fake, now))
        self.assertEqual(fake.argv(), [])
        [(_, why)] = park.stalled(park.load(self.dir), home=self.dir / "home", now=now)
        self.assertIn("park it again", why)

    def test_the_resume_waits_until_the_stopped_run_is_off_the_list(self):
        self.parked()
        fake, looks = FakeClaude([BG]), []
        fake.stops = False

        def gone(_):
            looks.append(len(fake.argv()))
            if len(looks) == 2:
                fake.agents = []
        with mock.patch.object(park, "STOP_WAIT", 30), mock.patch.object(park.time, "sleep", side_effect=gone):
            self.release(fake)
        self.assertEqual(looks[:2], [1, 1])   # only the stop had been sent while it was still listed
        self.assertEqual(fake.argv()[1][:2], ["--bg", "--resume"])

    # --- how a run ended: done, or waiting for him -----------------------------------------------------

    def job(self, state: str, *prs: str, at: dt.datetime | None = None, **extra) -> None:
        """The job file as Claude Code 2.1.355 wrote it for a finished parked session, trimmed."""
        stamp = (at or dt.datetime.now(dt.timezone.utc) + dt.timedelta(minutes=1)).strftime("%Y-%m-%dT%H:%M:%S.000Z")
        path = self.dir / "home" / "jobs" / "ed431782" / "state.json"
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(json.dumps({"state": state, "updatedAt": stamp, "children": [
            {"id": p, "href": f"https://github.com/o/r/pull/{p}", "kind": "pr"} for p in prs] or None, **extra}), encoding="utf-8")

    def test_finish_closes_a_done_session_whose_worktree_is_gone_once_none_of_its_prs_is_open(self):
        self.released()   # `merged` is False throughout: it can't tell without the worktree
        self.transcript(RELEASE_PROMPT, DONE_ROW)
        home, earlier = self.dir / "home", dt.datetime(2026, 1, 1, tzinfo=dt.timezone.utc)
        for state, prs, states, at, closed in (("done", ("1", "2"), {"1": "MERGED", "2": "OPEN"}, None, False),
                                               ("done", ("1",), {"1": None}, None, False),   # gh can't say
                                               ("done", (), {}, None, False),
                                               ("working", ("1",), {"1": "MERGED"}, None, False),
                                               ("done", ("1",), {"1": "MERGED"}, earlier, False),   # an earlier run's
                                               ("done", ("1", "2"), {"1": "MERGED", "2": "CLOSED"}, None, True)):
            with self.subTest(state=state, states=states, at=at), \
                    mock.patch.object(park, "pr_url_state", side_effect=lambda url: states[url.rsplit("/", 1)[1]]):
                self.job(state, *prs, at=at)
                park.finish(self.dir, run=FakeClaude([BG]), out=io.StringIO(), home=home)
                self.assertEqual("finished" in park.load(self.dir)[0], closed)

    def test_a_session_that_needs_him_is_listed_with_what_for_and_not_finished(self):
        self.released()
        home = self.dir / "home"
        said = lambda text: {**DONE_ROW, "message": {**DONE_ROW["message"], "content": [{"type": "text", "text": text}]}}   # noqa: E731
        listed = lambda **kw: [why for _, why in park.waiting_on_you(park.load(self.dir), home=home, **kw)]   # noqa: E731
        self.job("done", "1")
        with mock.patch.object(park, "pr_url_state", return_value="MERGED"):
            self.transcript(RELEASE_PROMPT, said("The rest merged.\n\n**NEEDS YOU:** keep NaN tracks, or drop them?"), TASK_NOTIFICATION)
            self.assertEqual(listed(), ["keep NaN tracks, or drop them?"])
            self.assertEqual(listed(busy={SID}), [])
            park.finish(self.dir, run=FakeClaude([BG]), out=io.StringIO(), home=home)
            self.assertNotIn("finished", park.load(self.dir)[0])
            self.patched.return_value = True   # its own PR merged too: the question still stands
            park.finish(self.dir, run=FakeClaude([BG]), out=io.StringIO(), home=home)
            self.assertNotIn("finished", park.load(self.dir)[0])
        self.transcript(RELEASE_PROMPT, said("Merged #1; done."))
        self.assertEqual(listed(), [])
        self.job("done")
        self.assertEqual(listed(), ["ended without a PR"])
        with mock.patch.object(park, "prs_on_main", return_value=dict.fromkeys((2, 3), "2026-01-01T00:00:00Z")):
            for result, reply, out in (("PRs #2 and #3 are merged", "All merged.", []),
                                       ("#2 merged, #4 waits for its checks", "All merged.", [park.NO_PR]),
                                       ("nothing to commit", "All merged.", [park.NO_PR]),
                                       ("#2 merged", "Merged.\n\nKeep the old worktree?", [park.NO_PR])):
                with self.subTest(result=result, reply=reply):
                    # parked from the workspace folder, which is no checkout: `prs_on_main` takes no folder
                    self.job("done", output={"result": result})
                    self.transcript(RELEASE_PROMPT, said(reply))
                    self.assertEqual(listed(), out)
            self.job("done", detail="#3 merged", output=None)
            self.transcript(RELEASE_PROMPT, said("Merged."))
            self.assertEqual((listed(), listed(over=True)), ([], [park.DELIVERED]))
            # over when it ended, or when the last PR landed after that
            ended, rec = dt.datetime.now(dt.timezone.utc), park.load(self.dir)[0]
            self.assertLess(abs(park.delivered(rec, home) - ended), dt.timedelta(minutes=2))
            park.prs_on_main.return_value = {3: "2027-06-01T10:00:00+10:00"}
            self.assertEqual(park.delivered(rec, home), dt.datetime(2027, 6, 1, tzinfo=dt.timezone.utc))
        self.transcript(RELEASE_PROMPT, LIMIT_ROW)   # cut off by the limit, whatever its job file says
        self.assertEqual(listed(), [])
        self.transcript(RELEASE_PROMPT, DONE_ROW)
        self.job("blocked", needs="which colour?")
        self.assertEqual(listed(), ["which colour?"])
        self.transcript(RELEASE_PROMPT, LIMIT_ROW)   # the limit's: stalled, not his
        self.assertEqual(listed(), [])
        self.transcript(RELEASE_PROMPT, DONE_ROW)
        self.assertTrue(park.unpark("cecelia-47", self.dir))   # dealt with: closed by hand
        self.assertEqual(listed(), [])
        self.assertIn("finished", park.load(self.dir)[0])


if __name__ == "__main__":
    unittest.main()
