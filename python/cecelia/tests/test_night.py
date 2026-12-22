"""Tests for `cecelia.effectiveness.night` — the night scheduler's tick (`pixi run night`).

No test reaches the real `claude`, `gh` or `systemctl`: `claude` is `test_park.FakeClaude` (its
fixtures are copied from Claude Code's real output), systemd a fake that keeps unit state, and
`merged` is patched. The clock is passed in.

Design: docs/todo/NIGHT_SCHEDULER_PLAN.md. Run with `pixi run test-py`.
"""
from __future__ import annotations

import datetime as dt
import io
import json
import pathlib
import tempfile
import unittest
from unittest import mock

from cecelia.effectiveness import night, park
from cecelia.tests.test_park import (BG, LIMIT_ROW, LIFTS, RELEASE_PROMPT, SERVER_ERROR_AT, SERVER_ERROR_ROW,
                                     SPEND_LIMIT_ROW, TASK_NOTIFICATION, CrashingClaude, FakeClaude, quiet_starts)

SYD = dt.timezone(dt.timedelta(hours=11))
TUESDAY = dt.date(2026, 12, 15)


def at(day: int, hour: int, minute: int = 0) -> dt.datetime:
    return dt.datetime(2026, 12, day, hour, minute, tzinfo=SYD)


def sid(n: int) -> str:
    return f"{n:08x}-41f2-4903-b1bf-bcb0e5e08164"


class FakeSystemd:
    """`night.Systemd`'s three calls over a dict: a start sets the unit running and stamps it, unless
    `skip` (systemd's `ConditionACPower` on battery: nothing happens, no stamp)."""

    def __init__(self, now: dt.datetime, skip: bool = False):
        self.now, self.skip, self.ac = now, skip, True
        self.active: set[str] = set()
        self.stamps: dict[str, float] = {}
        self.starts: list[str] = []

    def running(self, unit: str) -> bool:
        return unit in self.active

    def started_at(self, unit: str) -> float | None:
        return self.stamps.get(unit)

    def start(self, unit: str) -> bool:
        self.starts.append(unit)
        if not self.skip:
            self.active.add(unit)
            self.stamps[unit] = self.now.timestamp()
        return True

    def on_ac(self) -> bool:
        return self.ac

    def finish(self, unit: str) -> None:
        self.active.discard(unit)


class NightTickTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        root = pathlib.Path(tmp.name)
        self.parked_dir, self.night_dir, self.store, self.home = (root / "parked", root / "night", root / "judge-runs",
                                                                 root / "home")
        self.cron_lock = root / "cron" / ".lock"
        self.tidies = 0
        quiet_starts(self, self.home)
        for p in (mock.patch.object(park, "resolve_claude_bin", return_value="/bin/claude"),
                  mock.patch.object(park, "merged", return_value=False),
                  mock.patch.object(night, "hand_auto_alive", return_value=False)):
            p.start()
            self.addCleanup(p.stop)

    def park_one(self, n: int, *, released: str | None = None, parked_at: str = "2026-12-15T11:00:00+11:00") -> dict:
        rec = park.park_record(sid(n), cwd="/home/me/ws", worktree="/home/me/ws/wt", branch=f"fix/{n}", name=f"s{n}",
                               message=park.DEFAULT_MESSAGE, now=parked_at, folder=self.parked_dir)
        if released:
            rec["releases"] = [{"message": park.DEFAULT_MESSAGE, "at": released, "id": f"{n:08x}"}]
        park.save(rec, self.parked_dir)
        return rec

    def limit_stopped(self, n: int, *rows: dict) -> None:
        """Its transcript ends on the CLI's limit refusal (lifts `LIFTS`, 6 Dec 20:50), or on `rows`."""
        path = self.home / "projects" / "-ws" / f"{sid(n)}.jsonl"
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text("".join(json.dumps(r) + "\n" for r in (RELEASE_PROMPT, *(rows or (LIMIT_ROW,)))), encoding="utf-8")

    def record(self, date: str, kind: str = "pass") -> None:
        """A run record with the fields `scripts/judge/record.validate` requires (it skips one without)."""
        self.store.mkdir(exist_ok=True)
        rec = ({"schema_version": 1, "kind": "pass", "date": date, "run": {"ts": f"{date}T13:00:00Z", "sha": "abc", "spend": {}},
                "bugs": [], "rules": [], "proposals": [], "queue": []} if kind == "pass" else
               {"schema_version": 1, "kind": "failure", "date": date, "run": {"stage": "bugs", "error": "limit", "sha": "abc"}})
        (self.store / f"{date}.json").write_text(json.dumps(rec), encoding="utf-8")

    def tick(self, now: dt.datetime, agents: list[dict] | None = None, systemd: FakeSystemd | None = None,
             fake: FakeClaude | None = None) -> tuple[str, str, FakeClaude]:
        fake = fake or FakeClaude(agents or [])
        out = io.StringIO()

        def tidy(_out, _run):
            self.tidies += 1

        word = night.tick(now, systemd=systemd or FakeSystemd(now), run=fake, out=out, folder=self.night_dir,
                          parked_folder=self.parked_dir, store=self.store, home=self.home, cron_lock=self.cron_lock,
                          tidy=tidy)
        return word, out.getvalue(), fake

    def resumed(self, fake: FakeClaude) -> list[str]:
        return [a[2] for a in fake.argv() if a[:2] == ["--bg", "--resume"]]

    # --- the day ------------------------------------------------------------------------------------

    def test_by_day_only_work_started_by_day_is_resumed_after_the_limit(self):
        # D5: the night's work waits for 20:00; an ask run at once at 10:00 goes on by day
        self.park_one(1, released="2026-12-06T20:00:00+11:00", parked_at="2026-12-06T09:00:00+11:00")
        self.park_one(2, released="2026-12-06T10:00:00+11:00", parked_at="2026-12-06T09:00:00+11:00")
        for n in (1, 2):
            self.limit_stopped(n)
        word, _, fake = self.tick(at(7, 9))   # well after LIFTS
        self.assertEqual(word, "day")
        self.assertEqual(self.resumed(fake), [sid(2)])
        self.assertEqual(self.tidies, 0)

    def test_by_day_a_waiting_record_is_not_released(self):
        self.park_one(1)
        word, _, fake = self.tick(at(16, 14))
        self.assertEqual((word, self.resumed(fake)), ("day", []))

    # --- parked work first --------------------------------------------------------------------------

    def test_the_first_tick_of_a_night_tidies_once(self):
        self.tick(at(16, 20))
        self.tick(at(16, 20, 15))
        self.tick(at(17, 2))   # same night
        self.assertEqual(self.tidies, 1)
        self.tick(at(17, 20))
        self.assertEqual(self.tidies, 2)

    def test_at_most_four_parked_sessions_run_and_the_oldest_go_first(self):
        self.record("2026-12-15")   # this week's pass is done
        for n in range(6):
            self.park_one(n, parked_at=f"2026-12-16T1{n}:00:00+11:00")
        word, _, fake = self.tick(at(16, 20))
        self.assertEqual(word, "parked")
        self.assertEqual(self.resumed(fake), [sid(n) for n in range(4)])
        busy = [{**BG, "sessionId": sid(n), "id": f"{n:08x}", "status": "busy"} for n in range(4)]
        word, _, fake = self.tick(at(16, 20, 15), agents=busy)
        self.assertEqual((word, self.resumed(fake)), ("wait-parked", []))
        word, _, fake = self.tick(at(16, 20, 30), agents=busy[1:])   # one finished its turn
        self.assertEqual(self.resumed(fake), [sid(4)])

    def test_sessions_the_limit_stopped_go_before_new_ones(self):
        self.park_one(1, released="2026-12-06T20:00:00+11:00", parked_at="2026-12-06T09:00:00+11:00")
        self.limit_stopped(1)
        for n in range(2, 6):
            self.park_one(n)
        self.record("2026-12-15")
        word, out, fake = self.tick(at(16, 20))
        self.assertEqual(self.resumed(fake), [sid(1), sid(2), sid(3), sid(4)])
        self.assertIn("limit lifted", out)   # resumed with "continue", not released again

    def test_a_service_that_refuses_a_resume_is_not_asked_to_start_the_rest(self):
        self.park_one(1, released="2026-12-06T20:00:00+11:00", parked_at="2026-12-06T09:00:00+11:00")
        self.limit_stopped(1)
        self.park_one(2)
        self.record("2026-12-15")
        fake = FakeClaude([])
        systemd = FakeSystemd(at(16, 20))
        word, out, _ = self.tick(at(16, 20), systemd=systemd, fake=CrashingClaude(fake, self.home, "ed431782"))
        self.assertEqual(self.resumed(fake), [sid(1)])
        # nothing parked is running, so the fix doesn't wait for 00:45
        self.assertEqual((word, systemd.starts), ("fix", [night.FIX_UNIT]))
        self.assertIn("refuses new sessions", out)
        self.assertTrue(park.waiting(next(r for r in park.load(self.parked_dir) if r["session"] == sid(2))))

    def test_nothing_starts_while_a_usage_limit_holds(self):
        self.park_one(1, released="2026-12-06T20:00:00+11:00", parked_at="2026-12-06T09:00:00+11:00")
        self.limit_stopped(1)
        self.park_one(2)
        word, out, fake = self.tick(LIFTS.astimezone(SYD) - dt.timedelta(minutes=30))
        self.assertEqual((word, self.resumed(fake)), ("limit", []))
        self.assertIn("usage limit until", out)

    def test_a_server_error_is_resumed_at_night_and_holds_nothing_else(self):
        self.park_one(1, released="2026-12-16T20:00:00+11:00", parked_at="2026-12-16T09:00:00+11:00")
        self.limit_stopped(1, SERVER_ERROR_ROW)
        self.park_one(2)
        self.record("2026-12-15")
        soon = SERVER_ERROR_AT.astimezone(SYD) + dt.timedelta(minutes=1)   # 00:17, before D9's 00:45
        word, _, fake = self.tick(soon)
        self.assertEqual((word, self.resumed(fake)), ("parked", [sid(2)]))   # not "limit": the backoff is its own
        word, out, fake = self.tick(soon + dt.timedelta(minutes=15))
        self.assertEqual(self.resumed(fake), [sid(1)])
        self.assertIn("after an API error", out)

    def test_a_server_error_in_its_backoff_keeps_parked_work_from_reading_as_done(self):
        self.park_one(1, released="2026-12-16T20:00:00+11:00", parked_at="2026-12-16T09:00:00+11:00")
        self.limit_stopped(1, SERVER_ERROR_ROW)
        self.record("2026-12-15")
        systemd = FakeSystemd(SERVER_ERROR_AT.astimezone(SYD))
        word, _, fake = self.tick(SERVER_ERROR_AT.astimezone(SYD) + dt.timedelta(minutes=1), systemd=systemd)
        self.assertEqual((word, systemd.starts, self.resumed(fake)), ("wait-parked", [], []))   # not the fix

    def test_a_limit_a_task_notification_follows_still_holds_the_night(self):
        self.park_one(1, released="2026-12-19T20:00:00+11:00", parked_at="2026-12-19T09:00:00+11:00")
        self.limit_stopped(1, SPEND_LIMIT_ROW, TASK_NOTIFICATION)
        self.park_one(2)
        word, _, fake = self.tick(at(19, 22))   # the spend cap's five-hour window lifts 00:50
        self.assertEqual((word, self.resumed(fake)), ("limit", []))

    # --- then the weekly pass, then the fix --------------------------------------------------------

    def test_parked_work_done_on_tuesday_starts_the_weekly_pass_then_the_fix(self):
        systemd = FakeSystemd(at(15, 22))
        word, _, _ = self.tick(at(15, 22), systemd=systemd)
        self.assertEqual((word, systemd.starts), ("weekly", [night.WEEKLY_UNIT]))
        word, _, _ = self.tick(at(15, 22, 15), systemd=systemd)
        self.assertEqual(word, "wait")   # the pass is running: no fix beside it
        systemd.finish(night.WEEKLY_UNIT)
        self.record("2026-12-15")
        systemd.now = at(16, 2)
        word, _, _ = self.tick(at(16, 2), systemd=systemd)
        self.assertEqual((word, systemd.starts), ("fix", [night.WEEKLY_UNIT, night.FIX_UNIT]))

    def test_parked_work_running_holds_the_fix(self):
        self.park_one(1, released="2026-12-16T20:00:00+11:00")
        systemd = FakeSystemd(at(16, 21))
        self.record("2026-12-15")
        word, _, _ = self.tick(at(16, 21), agents=[{**BG, "sessionId": sid(1), "status": "busy"}], systemd=systemd)
        self.assertEqual((word, systemd.starts), ("wait-parked", []))

    def test_the_fix_runs_once_a_night(self):
        self.record("2026-12-15")
        systemd = FakeSystemd(at(16, 20))
        self.assertEqual(self.tick(at(16, 20), systemd=systemd)[0], "fix")
        systemd.finish(night.FIX_UNIT)
        self.assertEqual(self.tick(at(16, 23), systemd=systemd)[0], "done")
        systemd.now = at(17, 20)
        self.assertEqual(self.tick(at(17, 20), systemd=systemd)[0], "fix")   # the next night
        self.assertEqual(systemd.starts, [night.FIX_UNIT, night.FIX_UNIT])

    def test_a_start_systemd_skipped_on_battery_is_tried_again(self):
        self.record("2026-12-15")
        systemd = FakeSystemd(at(16, 20), skip=True)
        self.tick(at(16, 20), systemd=systemd)
        self.tick(at(16, 20, 15), systemd=systemd)
        self.assertEqual(systemd.starts, [night.FIX_UNIT, night.FIX_UNIT])

    def test_a_hand_started_auto_run_or_a_held_cron_lock_makes_the_night_wait(self):
        self.record("2026-12-15")
        systemd = FakeSystemd(at(16, 21))
        with mock.patch.object(night, "hand_auto_alive", return_value=True):
            self.assertEqual(self.tick(at(16, 21), systemd=systemd)[0], "wait")
        with mock.patch.object(night, "lock_free", return_value=False):
            self.assertEqual(self.tick(at(16, 21, 15), systemd=systemd)[0], "wait")
        self.assertEqual(systemd.starts, [])

    def test_nothing_new_after_the_cut_off(self):
        self.park_one(1)
        systemd = FakeSystemd(at(17, 6))
        word, _, fake = self.tick(at(17, 6), systemd=systemd)
        self.assertEqual((word, self.resumed(fake), systemd.starts), ("day", [], []))

    # --- from 00:45 the fix goes first (D9) -----------------------------------------------------------

    def test_from_0045_no_parked_session_starts_and_the_fix_does(self):
        self.record("2026-12-15")
        for n in range(2):
            self.park_one(n)
        systemd = FakeSystemd(at(17, 0, 30))
        word, _, fake = self.tick(at(17, 0, 30), systemd=systemd)   # before 00:45: parked first, as before
        self.assertEqual((word, self.resumed(fake), systemd.starts), ("parked", [sid(0), sid(1)], []))
        self.park_one(2)
        busy = [{**BG, "sessionId": sid(n), "id": f"{n:08x}", "status": "busy"} for n in range(2)]
        systemd.now = at(17, 0, 45)
        word, out, fake = self.tick(at(17, 0, 45), agents=busy, systemd=systemd)
        self.assertEqual((word, self.resumed(fake), systemd.starts), ("fix", [], [night.FIX_UNIT]))
        self.assertIn("2 running, 1 waiting", out)   # the running ones keep running
        word, _, fake = self.tick(at(17, 1), agents=busy, systemd=systemd)
        self.assertEqual((word, self.resumed(fake)), ("done", []))   # the fix is running: still no parked start

    def test_once_the_fix_has_run_parked_work_starts_again_until_the_cut_off(self):
        self.record("2026-12-15")
        self.park_one(1)
        systemd = FakeSystemd(at(17, 1))
        self.assertEqual(self.tick(at(17, 1), systemd=systemd)[0], "fix")
        systemd.finish(night.FIX_UNIT)
        word, _, fake = self.tick(at(17, 3), systemd=systemd)
        self.assertEqual((word, self.resumed(fake)), ("parked", [sid(1)]))

    def test_on_battery_the_fix_turn_holds_no_parked_work(self):
        self.record("2026-12-15")
        self.park_one(1)
        systemd = FakeSystemd(at(17, 1), skip=True)   # ConditionACPower skips the fix's start
        systemd.ac = False
        word, _, fake = self.tick(at(17, 1), systemd=systemd)
        self.assertEqual((word, self.resumed(fake)), ("parked", [sid(1)]))

    def test_the_fix_window_belongs_to_the_small_hours_only(self):
        self.assertEqual([night.fix_first(at(17, h, m)) for h, m in ((20, 0), (23, 59), (0, 44), (0, 45), (5, 59), (6, 0))],
                         [False, False, False, True, True, False])

    # --- an overdue weekly pass ---------------------------------------------------------------------

    def test_an_overdue_weekly_pass_goes_first_and_holds_parked_work(self):
        # Tuesday's pass never ran: on Wednesday night it starts before the parked sessions (D6)
        self.park_one(1)
        systemd = FakeSystemd(at(16, 20))
        word, _, fake = self.tick(at(16, 20), systemd=systemd)
        self.assertEqual((word, systemd.starts, self.resumed(fake)), ("weekly", [night.WEEKLY_UNIT], []))
        word, _, fake = self.tick(at(16, 20, 15), systemd=systemd)
        self.assertEqual((word, self.resumed(fake)), ("wait-weekly", []))
        systemd.finish(night.WEEKLY_UNIT)
        self.record("2026-12-15")
        word, _, fake = self.tick(at(16, 21), systemd=systemd)
        self.assertEqual((word, self.resumed(fake)), ("parked", [sid(1)]))

    def test_an_overdue_weekly_pass_waiting_for_the_cron_lock_holds_parked_work_too(self):
        self.park_one(1)
        systemd = FakeSystemd(at(16, 20))
        with mock.patch.object(night, "lock_free", return_value=False):
            word, _, fake = self.tick(at(16, 20), systemd=systemd)
        self.assertEqual((word, systemd.starts, self.resumed(fake)), ("wait-weekly", [], []))

    def test_a_weekly_pass_that_failed_tonight_is_not_rerun_tonight_and_stops_after_three_runs(self):
        systemd = FakeSystemd(at(15, 21))
        self.tick(at(15, 21), systemd=systemd)   # Tuesday: runs, fails (no record)
        systemd.finish(night.WEEKLY_UNIT)
        self.assertEqual(self.tick(at(15, 23), systemd=systemd)[0], "fix")   # not again tonight: the fix
        systemd.finish(night.FIX_UNIT)
        for day in (16, 17):   # overdue: first on the next nights
            systemd.now = at(day, 20)
            self.assertEqual(self.tick(at(day, 20), systemd=systemd)[0], "weekly")
            systemd.finish(night.WEEKLY_UNIT)
        systemd.now = at(18, 20)
        self.assertEqual(self.tick(at(18, 20), systemd=systemd)[0], "fix")   # three runs: left to the status issue
        self.assertEqual(systemd.starts.count(night.WEEKLY_UNIT), 3)

    def test_a_failure_record_is_not_a_done_pass(self):
        self.record("2026-12-15", kind="failure")
        self.assertFalse(night.weekly_done(TUESDAY, self.store))
        (self.store / "2026-12-16.json").write_text('{"kind": "pass"}', encoding="utf-8")
        self.assertFalse(night.weekly_done(TUESDAY, self.store))   # not a valid record
        self.record("2026-12-16")
        self.assertTrue(night.weekly_done(TUESDAY, self.store))
        self.assertFalse(night.weekly_done(dt.date(2026, 12, 22), self.store))

    def test_the_night_belongs_to_its_evening_and_its_tuesday(self):
        self.assertEqual(night.evening(at(16, 2)), dt.date(2026, 12, 15))
        self.assertEqual(night.last_tuesday(dt.date(2026, 12, 15)), TUESDAY)
        self.assertEqual(night.last_tuesday(dt.date(2026, 12, 21)), TUESDAY)   # Monday night
        self.assertEqual(night.last_tuesday(dt.date(2026, 12, 22)), dt.date(2026, 12, 22))

    def test_an_unreadable_agent_list_starts_nothing(self):
        systemd = FakeSystemd(at(16, 21))
        self.assertEqual(self.tick(at(16, 21), systemd=systemd, fake=FakeClaude(None))[0], "no-agents")
        self.assertEqual(systemd.starts, [])


class UpkeepTest(unittest.TestCase):
    """The fix PRs' GitHub upkeep runs every tick, in its own process; nothing it meets fails the tick.
    `run` is faked: nothing reaches `gh`."""

    def test_runs_auto_fix_upkeep_and_echoes_its_lines(self):
        import subprocess
        calls = []

        def run(argv, **kw):
            calls.append((argv, kw))
            return subprocess.CompletedProcess(argv, 0, "  ci re-run  #3 · held jobs of run 5 (attempt 2/4)\n"
                                                        "upkeep: 4 open fix PR(s) · 1 run(s) re-run · 0 set to auto-merge\n", "")
        out = io.StringIO()
        self.assertTrue(night.upkeep(out, run))
        argv, kw = calls[0]
        self.assertEqual(argv[1:], [str(night.REPO / "scripts" / "judge" / "auto_fix.py"), "--upkeep"])
        self.assertEqual(kw["timeout"], night.UPKEEP_TIMEOUT)
        self.assertEqual(out.getvalue().splitlines(), ["night: ci re-run  #3 · held jobs of run 5 (attempt 2/4)",
                                                       "night: upkeep: 4 open fix PR(s) · 1 run(s) re-run · 0 set to auto-merge"])

    def test_a_hang_a_missing_python_or_a_failure_is_one_line(self):
        import subprocess

        def hang(argv, **kw):
            raise subprocess.TimeoutExpired(argv, kw["timeout"])

        def gone(argv, **kw):
            raise FileNotFoundError(argv[0])

        def fails(argv, **kw):
            return subprocess.CompletedProcess(argv, 1, "upkeep: couldn't list the open fix PRs (gh or the network); next tick\n",
                                               "Traceback …\nOSError: network down\n")
        for run, said in ((hang, "timed out"), (gone, "upkeep failed"), (fails, "OSError: network down")):
            with self.subTest(said=said):
                out = io.StringIO()
                self.assertFalse(night.upkeep(out, run))
                self.assertIn(said, out.getvalue())

    def test_every_tick_runs_it_even_when_a_release_by_hand_holds_the_lock(self):
        with mock.patch.object(night, "upkeep") as up, mock.patch.object(night, "try_lock", return_value=None), \
                mock.patch.object(night, "tick") as tick:
            self.assertEqual(night.main([]), 0)
        self.assertEqual((up.call_count, tick.call_count), (1, 0))


class SystemdTest(unittest.TestCase):
    def test_reads_the_unix_stamp_and_the_running_states(self):
        import subprocess

        def run(argv, **kw):
            out = {"is-active": "activating\n", "show": "@1797515121\n"}.get(argv[2], "")
            return subprocess.CompletedProcess(argv, 0, out, "")

        sd = night.Systemd(run=run, binary="/bin/systemctl")
        self.assertTrue(sd.running(night.FIX_UNIT))   # a oneshot at work is `activating`
        self.assertEqual(sd.started_at(night.FIX_UNIT), 1797515121.0)
        never = night.Systemd(run=lambda argv, **kw: subprocess.CompletedProcess(argv, 0, "\n", ""), binary="x")
        self.assertIsNone(never.started_at(night.FIX_UNIT))


if __name__ == "__main__":
    unittest.main()
