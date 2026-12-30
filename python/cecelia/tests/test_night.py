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
import os
import pathlib
import tempfile
import unittest
from unittest import mock

from cecelia.effectiveness import night, park
from cecelia.tests.test_park import (BACKGROUNDED, BG, LIMIT_ROW, LIFTS, RELEASE_PROMPT, SERVER_ERROR_AT, SERVER_ERROR_ROW,
                                     SPEND_LIMIT_ROW, TASK_NOTIFICATION, CrashingClaude, FakeClaude, quiet_starts)

SYD = dt.timezone(dt.timedelta(hours=11))


def at(day: int, hour: int, minute: int = 0) -> dt.datetime:
    return dt.datetime(2026, 12, day, hour, minute, tzinfo=SYD)


def sid(n: int) -> str:
    return f"{n:08x}-41f2-4903-b1bf-bcb0e5e08164"


class FakeSystemd:
    """`night.Systemd`'s calls: a start sets the unit running, and the run stamps itself in `folder` as
    `cron_pass.sh` does once it has the lock. `skip`: systemd's `ConditionACPower` on battery, nothing
    happens. `locked`: the lock is taken, so the unit ends at once with no stamp."""

    def __init__(self, now: dt.datetime, skip: bool = False):
        self.now, self.skip, self.ac, self.locked = now, skip, True, False
        self.folder: pathlib.Path | None = None   # `NightTickTest.tick` sets it
        self.active: set[str] = set()
        self.starts: list[str] = []

    def running(self, unit: str) -> bool:
        return unit in self.active

    def start(self, unit: str) -> bool:
        self.starts.append(unit)
        if not self.skip and not self.locked:
            self.active.add(unit)
            self.folder.mkdir(parents=True, exist_ok=True)
            with open(self.folder / night.RUN_FILE, "a", encoding="utf-8") as f:
                f.write(f"{int(self.now.timestamp())}\n")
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
        self.parked_dir, self.night_dir, self.home = root / "parked", root / "night", root / "home"
        self.cron_lock = root / "cron" / ".lock"
        self.tidies = 0
        self.auto: dict = {}   # `auto_run.json`; the night files are read for real
        read = night.auto_run.read
        quiet_starts(self, self.home)
        for p in (mock.patch.dict(os.environ, {"CECELIA_EFFECTIVENESS_LOG": str(root / "events.jsonl")}),
                  mock.patch.object(park, "resolve_claude_bin", return_value="/bin/claude"),
                  mock.patch.object(park, "merged", return_value=False),
                  mock.patch.object(night, "hand_auto_alive", return_value=False),
                  mock.patch.object(night, "_queued", return_value=38),
                  mock.patch.object(night.auto_run, "read", side_effect=lambda path=None: read(path) if path else self.auto)):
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

    def tick(self, now: dt.datetime, agents: list[dict] | None = None, systemd: FakeSystemd | None = None,
             fake: FakeClaude | None = None) -> tuple[str, str, FakeClaude]:
        fake = fake or FakeClaude(agents or [])
        out = io.StringIO()

        def tidy(_out, _run):
            self.tidies += 1

        systemd = systemd or FakeSystemd(now)
        systemd.folder = self.night_dir
        word = night.tick(now, systemd=systemd, run=fake, out=out, folder=self.night_dir,
                          parked_folder=self.parked_dir, home=self.home, cron_lock=self.cron_lock,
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
        word, out, fake = self.tick(at(16, 20))
        self.assertEqual(self.resumed(fake), [sid(1), sid(2), sid(3), sid(4)])
        self.assertIn("limit lifted", out)   # resumed with "continue", not released again

    def test_a_service_that_refuses_a_resume_is_not_asked_to_start_the_rest(self):
        self.park_one(1, released="2026-12-06T20:00:00+11:00", parked_at="2026-12-06T09:00:00+11:00")
        self.limit_stopped(1)
        self.park_one(2)
        fake = FakeClaude([], resume_out=BACKGROUNDED)
        systemd = FakeSystemd(at(16, 20))
        word, out, _ = self.tick(at(16, 20), systemd=systemd, fake=CrashingClaude(fake, self.home, "ed431782"))
        self.assertEqual(self.resumed(fake), [sid(1)])
        self.assertEqual((word, systemd.starts), ("fix", [night.FIX_UNIT]))   # none of it would start
        self.assertIn("refuses new sessions", out)
        self.assertTrue(park.waiting(next(r for r in park.load(self.parked_dir) if r["session"] == sid(2))))

    def test_a_session_whose_resumes_only_copy_is_not_pending(self):
        self.park_one(1)
        rec = park.load(self.parked_dir)[0]
        park.save({**rec, "copies": park.MAX_COPIES}, self.parked_dir)
        self.assertEqual(night.parked_state(park.load(self.parked_dir), [], at(16, 20), self.home).pending, 0)

    def test_a_copy_left_running_is_stopped_on_any_tick(self):
        left = {"at": "2026-12-06T20:00:00+11:00", "id": "8956ec70", "stopped": None}
        self.limit_stopped(1)
        for now in (LIFTS.astimezone(SYD) - dt.timedelta(minutes=30), at(16, 23), at(16, 12)):   # limit, night, day
            with self.subTest(now=now):
                rec = self.park_one(1, released="2026-12-06T20:00:00+11:00", parked_at="2026-12-06T09:00:00+11:00")
                park.save({**rec, "copies": park.MAX_COPIES, "copied": [left]}, self.parked_dir)
                _, _, fake = self.tick(now)
                self.assertEqual(fake.argv(), [["stop", "8956ec70"]])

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
        soon = SERVER_ERROR_AT.astimezone(SYD) + dt.timedelta(minutes=1)   # 00:17
        word, _, fake = self.tick(soon)
        self.assertEqual((word, self.resumed(fake)), ("parked", [sid(2)]))   # not "limit": the backoff is its own
        word, out, fake = self.tick(soon + dt.timedelta(minutes=15))
        self.assertEqual(self.resumed(fake), [sid(1)])
        self.assertIn("after an API error", out)

    def test_a_server_error_in_its_backoff_keeps_parked_work_from_reading_as_done(self):
        self.park_one(1, released="2026-12-16T20:00:00+11:00", parked_at="2026-12-16T09:00:00+11:00")
        self.limit_stopped(1, SERVER_ERROR_ROW)
        systemd = FakeSystemd(SERVER_ERROR_AT.astimezone(SYD))
        word, _, fake = self.tick(SERVER_ERROR_AT.astimezone(SYD) + dt.timedelta(minutes=1), systemd=systemd)
        self.assertEqual((word, systemd.starts, self.resumed(fake)), ("wait-parked", [], []))   # not the fix

    def test_a_limit_a_task_notification_follows_still_holds_the_night(self):
        self.park_one(1, released="2026-12-19T20:00:00+11:00", parked_at="2026-12-19T09:00:00+11:00")
        self.limit_stopped(1, SPEND_LIMIT_ROW, TASK_NOTIFICATION)
        self.park_one(2)
        word, _, fake = self.tick(at(19, 22))   # the spend cap's five-hour window lifts 00:50
        self.assertEqual((word, self.resumed(fake)), ("limit", []))

    # --- parked work first, then the fix (weeknights, D10) -----------------------------------------------

    def refused(self, *rows: dict, name: str = "elsewhere") -> None:
        """Another session of this machine, not a parked one, that the limit refused."""
        path = self.home / "projects" / "-other" / f"{name}.jsonl"
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text("".join(json.dumps(r) + "\n" for r in rows), encoding="utf-8")

    def test_the_fix_waits_until_no_parked_session_waits_or_runs(self):
        self.park_one(1)
        systemd = FakeSystemd(at(17, 1))
        busy = [{**BG, "sessionId": sid(1), "id": f"{1:08x}", "status": "busy"}]
        self.assertEqual(self.tick(at(17, 1), systemd=systemd)[0], "parked")
        self.assertEqual(self.tick(at(17, 1, 15), agents=busy, systemd=systemd)[0], "wait-parked")
        self.assertEqual(systemd.starts, [])
        self.assertEqual(self.tick(at(17, 1, 30), systemd=systemd)[0], "fix")   # it finished its turn
        self.assertEqual(systemd.starts, [night.FIX_UNIT])

    def test_a_session_parked_while_the_fix_runs_starts_beside_it(self):
        systemd = FakeSystemd(at(16, 20))
        self.assertEqual(self.tick(at(16, 20), systemd=systemd)[0], "fix")   # nothing parked: from 20:00
        self.assertEqual(self.tick(at(16, 20, 15), systemd=systemd)[0], "done")
        self.park_one(1)
        word, _, fake = self.tick(at(16, 20, 30), systemd=systemd)
        self.assertEqual((word, self.resumed(fake)), ("parked", [sid(1)]))

    def test_a_night_given_to_parked_work_is_noted_and_one_with_another_cause_is_not(self):
        self.park_one(1, released="2026-12-16T20:00:00+11:00")
        busy = [{**BG, "sessionId": sid(1), "status": "busy"}]
        self.tick(at(17, 5, 30), agents=busy)
        with mock.patch.object(night, "lock_free", return_value=False):
            self.tick(at(17, 5, 45))   # its turn came, and the lock held it
        self.tick(at(17, 6))
        self.assertFalse(self.summary()["gave_way"])
        (self.night_dir / "2026-12-16.json").unlink()
        self.tick(at(17, 5, 45), agents=busy)
        self.tick(at(17, 6))
        self.assertTrue(self.summary()["gave_way"])

    def test_a_refusal_of_any_session_holds_the_fix(self):
        self.refused(LIMIT_ROW)   # lifts 20:50
        systemd = FakeSystemd(at(6, 20, 45))
        self.park_one(0)
        word, _, fake = self.tick(at(6, 20, 45), systemd=systemd)
        self.assertEqual((word, self.resumed(fake), systemd.starts), ("limit", [], []))

    def test_parked_work_running_holds_the_fix(self):
        self.park_one(1, released="2026-12-16T20:00:00+11:00")
        systemd = FakeSystemd(at(16, 21))
        word, _, _ = self.tick(at(16, 21), agents=[{**BG, "sessionId": sid(1), "status": "busy"}], systemd=systemd)
        self.assertEqual((word, systemd.starts), ("wait-parked", []))

    def test_the_fix_runs_once_a_night(self):
        systemd = FakeSystemd(at(17, 0, 45))
        self.assertEqual(self.tick(at(17, 0, 45), systemd=systemd)[0], "fix")
        systemd.finish(night.FIX_UNIT)
        self.assertEqual(self.tick(at(17, 3), systemd=systemd)[0], "done")
        systemd.now = at(18, 0, 45)
        self.assertEqual(self.tick(at(18, 0, 45), systemd=systemd)[0], "fix")   # the next night
        self.assertEqual(systemd.starts, [night.FIX_UNIT, night.FIX_UNIT])

    def test_a_start_systemd_skipped_on_battery_is_tried_again(self):
        systemd = FakeSystemd(at(17, 1), skip=True)
        self.tick(at(17, 1), systemd=systemd)
        self.tick(at(17, 1, 15), systemd=systemd)
        self.assertEqual(systemd.starts, [night.FIX_UNIT, night.FIX_UNIT])

    def test_a_hand_started_auto_run_or_a_held_cron_lock_makes_the_night_wait(self):
        systemd = FakeSystemd(at(17, 1))
        with mock.patch.object(night, "hand_auto_alive", return_value=True):
            self.assertEqual(self.tick(at(17, 1), systemd=systemd)[0], "wait")
        with mock.patch.object(night, "lock_free", return_value=False):
            self.assertEqual(self.tick(at(17, 1, 15), systemd=systemd)[0], "wait")
        self.assertEqual(systemd.starts, [])

    def test_nothing_new_after_the_cut_off(self):
        self.park_one(1)
        systemd = FakeSystemd(at(17, 6))
        word, _, fake = self.tick(at(17, 6), systemd=systemd)
        self.assertEqual((word, self.resumed(fake), systemd.starts), ("day", [], []))

    def test_a_weeknight_fix_on_battery_or_locked_out_leaves_parked_work_alone(self):
        systemd = FakeSystemd(at(17, 1))
        systemd.locked = True
        words = [self.tick(at(17, 1, m), systemd=systemd)[0] for m in (0, 15, 30, 45)]
        self.assertEqual(words, ["fix"] * 3 + ["done"])
        self.park_one(1)
        word, _, fake = self.tick(at(17, 2), systemd=systemd)
        self.assertEqual((word, self.resumed(fake), len(systemd.starts)), ("parked", [sid(1)], 3))
        self.tick(at(17, 6), systemd=systemd)
        self.assertEqual(self.summary()["why"], "the fix window never got going in 3 starts")   # not "started 1 parked"
        self.assertFalse(self.summary()["gave_way"])

    # --- the weekend: the fix first (Saturday 19 December 20:00 to Monday 21 December 06:00) ---------------

    def test_the_weekend_runs_from_saturday_evening_to_monday_morning(self):
        for now, weekend, evening in ((at(19, 19, 45), False, 19), (at(19, 20), True, 19), (at(20, 5), True, 19),
                                      (at(20, 6), True, 19), (at(20, 19, 45), True, 19), (at(20, 20), True, 19),
                                      (at(21, 5, 45), True, 19), (at(21, 12), False, 21), (at(19, 2), False, 18)):
            with self.subTest(now=now):
                self.assertEqual((night.is_weekend(now), night.evening(now)), (weekend, dt.date(2026, 12, evening)))
        self.assertEqual([night.last_night(dt.date(2026, 12, d)).day for d in (19, 21, 22)], [18, 19, 21])
        self.assertTrue(night.is_night(at(20, 13)))
        self.assertFalse(night.is_night(at(19, 13)))

    def test_parking_says_when_the_release_is(self):
        for now, said in ((at(18, 15), "20:00"), (at(19, 5), "20:00"), (at(19, 9), "Monday"), (at(20, 13), "Monday"),
                          (at(21, 3), "Monday"), (at(21, 9), "20:00")):
            with self.subTest(now=now):
                self.assertTrue(park.release_when(now).startswith(said))

    def test_at_the_weekend_the_fix_goes_before_parked_work_by_day_too(self):
        self.park_one(1)
        for now in (at(19, 20), at(20, 13), at(21, 3)):
            with self.subTest(now=now):
                systemd = FakeSystemd(now)
                word, _, fake = self.tick(now, systemd=systemd)
                self.assertEqual((word, self.resumed(fake), systemd.starts), ("fix", [], [night.FIX_UNIT]))
                word, _, fake = self.tick(now + dt.timedelta(minutes=15), systemd=systemd)
                self.assertEqual((word, self.resumed(fake)), ("done", []))
                (self.night_dir / night.RUN_FILE).unlink()

    def test_a_weekend_fix_cut_short_starts_again_and_a_finished_one_gives_way(self):
        self.park_one(1)
        systemd = FakeSystemd(at(20, 8))
        self.tick(at(20, 8), systemd=systemd)
        systemd.finish(night.FIX_UNIT)
        for end, again in (("usage limit", 60), ("past the deadline", 60), ("done", 300), ("12-PR cap reached", 300)):
            with self.subTest(end=end):
                self.auto = {"started": at(20, 8, 1).isoformat(), "end": end}
                last = at(20, 8).timestamp()
                self.assertFalse(night.goes_again(last, at(20, 8) + dt.timedelta(minutes=again - 15)))
                self.assertTrue(night.goes_again(last, at(20, 8) + dt.timedelta(minutes=again)))
        self.auto = {"started": at(20, 8, 1).isoformat(), "end": "done"}
        word, _, fake = self.tick(at(20, 12), systemd=systemd)   # nothing left to fix: parked work
        self.assertEqual((word, self.resumed(fake)), ("parked", [sid(1)]))
        self.auto["end"] = "usage limit"
        self.assertEqual(self.tick(at(20, 12, 15), systemd=systemd)[0], "fix")
        self.assertEqual(len(systemd.starts), 2)

    def test_the_weekend_is_one_night_with_one_summary_of_all_its_runs(self):
        systemd = FakeSystemd(at(20, 15))
        self.tick(at(20, 15), systemd=systemd)
        self.auto = {"started": at(20, 15, 1).isoformat(), "done": 5, "end": "done"}
        systemd.finish(night.FIX_UNIT)
        self.assertEqual(self.tick(at(20, 19, 45), systemd=systemd)[0], "done")
        systemd.now = at(20, 20)
        self.assertEqual(self.tick(at(20, 20), systemd=systemd)[0], "fix")   # 5 h after the last, not at 20:00 as such
        self.auto = {"started": at(20, 20, 1).isoformat(), "done": 0, "end": "12-PR cap reached"}
        systemd.finish(night.FIX_UNIT)
        self.assertEqual(self.tick(at(20, 20, 15), systemd=systemd)[0], "done")
        self.tick(at(21, 6), systemd=systemd)
        s = json.loads((self.night_dir / "2026-12-19.json").read_text(encoding="utf-8"))["summary"]
        self.assertEqual((s["fix_runs"], s["fix_sessions"]), (2, 5))
        self.assertEqual(self.tidies, 1)

    def test_an_older_auto_run_does_not_say_how_this_one_ended(self):
        self.auto = {"started": at(20, 3).isoformat(), "end": "usage limit"}
        self.assertFalse(night.goes_again(at(20, 8).timestamp(), at(20, 10)))

    def test_a_weekend_fix_that_cannot_start_does_not_hold_parked_work(self):
        self.park_one(1)
        systemd = FakeSystemd(at(20, 9), skip=True)
        systemd.ac = False
        word, _, fake = self.tick(at(20, 9), systemd=systemd)
        self.assertEqual((word, self.resumed(fake)), ("parked", [sid(1)]))
        self.park_one(2)
        systemd = FakeSystemd(at(20, 10))
        systemd.locked = True
        words = [self.tick(at(20, 10, m), systemd=systemd)[0] for m in (0, 15, 30, 45)]
        self.assertEqual(words, ["fix"] * 3 + ["parked"])

    def test_on_battery_nothing_starts_and_no_try_is_used_up(self):
        systemd = FakeSystemd(at(17, 1), skip=True)
        systemd.ac = False
        self.assertEqual([self.tick(at(17, 1, m), systemd=systemd)[0] for m in (0, 15, 30, 45)], ["done"] * 4)
        self.assertEqual(systemd.starts, [])
        self.assertIn("on battery", json.loads((self.night_dir / "2026-12-16.json").read_text(encoding="utf-8"))["last"])
        systemd.ac, systemd.skip = True, False   # plugged in
        self.assertEqual(self.tick(at(17, 2), systemd=systemd)[0], "fix")

    # --- the morning after ----------------------------------------------------------------------------

    def summary(self) -> dict | None:
        return json.loads((self.night_dir / "2026-12-16.json").read_text(encoding="utf-8")).get("summary")

    def test_the_first_day_tick_writes_what_the_night_did(self):
        systemd = FakeSystemd(at(17, 1))
        self.tick(at(17, 1), systemd=systemd)
        self.auto = {"started": at(17, 1, 5).isoformat(), "done": 5, "end": "past the deadline"}
        self.tick(at(17, 6), systemd=systemd)
        self.assertIsNone(self.summary())   # the fix's last session is still going
        systemd.finish(night.FIX_UNIT)
        self.park_one(1)
        expired = self.night_dir.parent / "expired"
        expired.mkdir()
        still = str(expired)   # any folder that is there: its removal failed
        for name, when, path in (("cecelia-a-old-2026-12-16", at(16, 20), "/gone"), ("cecelia-c-old-2026-12-16", at(16, 20), still), ("cecelia-b-old-2026-12-15", at(15, 20), "/gone"),
                           ("cecelia-fix-1-2026-12-16", at(16, 20), "/gone")):   # tonight's, an earlier night's, a night fix's
            (expired / f"{name}.patch").write_bytes(f"{path}\nAt commit x\n".encode())
            os.utime(expired / f"{name}.patch", (when.timestamp(),) * 2)
        self.tick(at(17, 6, 15), systemd=systemd)
        self.assertEqual(self.summary(), {"fix_runs": 1, "fix_sessions": 5, "gave_way": False, "queued": 38,
                                          "parked_waiting": 1, "why": "past the deadline", "saved": ["cecelia-a"]})
        self.auto = {}
        self.tick(at(17, 6, 30), systemd=systemd)
        self.assertEqual(self.summary()["fix_sessions"], 5)   # written once

    def test_a_night_without_a_fix_says_what_held_it_and_ignores_an_older_run(self):
        self.auto = {"started": at(16, 9).isoformat(), "done": 7, "end": "done"}   # by hand, the day before
        with mock.patch.object(night, "lock_free", return_value=False):
            self.tick(at(17, 5, 30))
        self.tick(at(17, 6))
        s = self.summary()
        self.assertEqual((s["fix_runs"], s["fix_sessions"], s["why"]), (0, 0, "another cron pass holds the lock"))

    def test_a_night_the_scheduler_never_ran_gets_no_summary(self):
        self.tick(at(17, 9))
        self.assertFalse((self.night_dir / "2026-12-16.json").exists())

    def test_the_night_belongs_to_its_evening(self):
        self.assertEqual(night.evening(at(16, 2)), dt.date(2026, 12, 15))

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
                mock.patch.object(night, "tick") as tick, mock.patch.object(night.open_sessions, "save") as save:
            self.assertEqual(night.main([]), 0)
        self.assertEqual((up.call_count, save.call_count, tick.call_count), (1, 1, 0))


class SystemdTest(unittest.TestCase):
    def test_reads_the_running_states(self):
        import subprocess

        def run(argv, **kw):
            return subprocess.CompletedProcess(argv, 0, {"is-active": "activating\n"}.get(argv[2], ""), "")

        sd = night.Systemd(run=run, binary="/bin/systemctl")
        self.assertTrue(sd.running(night.FIX_UNIT))   # a oneshot at work is `activating`
        idle = night.Systemd(run=lambda argv, **kw: subprocess.CompletedProcess(argv, 3, "inactive\n", ""), binary="x")
        self.assertFalse(idle.running(night.FIX_UNIT))


if __name__ == "__main__":
    unittest.main()
