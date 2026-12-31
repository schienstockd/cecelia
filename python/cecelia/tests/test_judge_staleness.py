"""Tests for `cecelia.effectiveness.judge_staleness` — the recital console's warnings about the judge's work.

Design: docs/ai-assist/WEEKLY_JUDGE.md. Run with `pixi run test-py`.
"""
import datetime as dt
import json
import pathlib
import tempfile
import unittest

from cecelia.effectiveness.judge_staleness import COHERENCE_DAYS, JudgeWarning, coherence_warning, main_warning, night_warning


class NightWarningTest(unittest.TestCase):
    """The console's line for a night that did not do its work."""

    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.root = pathlib.Path(tmp.name)
        self.folder = self.root / "night"
        self.folder.mkdir()
        (self.folder / "2026-12-21.json").write_text("{}", encoding="utf-8")   # the scheduler runs here

    def night(self, **summary) -> None:
        good = {"fix_runs": 1, "fix_sessions": 5, "queued": 38, "parked_waiting": 0,
                "why": "past the deadline"}
        (self.folder / "2026-12-22.json").write_text(json.dumps({"summary": {**good, **summary}}), encoding="utf-8")

    def line(self, hour: int = 9) -> str | None:
        return night_warning(self.folder, dt.datetime(2026, 12, 23, hour, 0))

    def test_a_night_that_worked_is_silent(self):
        self.night()
        self.assertIsNone(self.line())
        self.night(fix_sessions=0, queued=0)   # nothing to fix
        self.assertIsNone(self.line())

    def test_a_night_that_did_nothing_says_what_and_why(self):
        self.night(fix_runs=0, fix_sessions=0, parked_waiting=16, why="usage limit until 05:12")
        self.assertEqual(self.line(), "Last night: no fix session ran, 38 queued (usage limit until 05:12); 16 parked waiting")

    def test_a_night_given_to_parked_work_is_silent(self):
        self.night(fix_runs=0, fix_sessions=0, parked_waiting=7, gave_way=True)
        self.assertIsNone(self.line())

    def test_old_work_saved_as_a_patch_is_named_after_a_good_night_too(self):
        self.night(saved=["cecelia-a", "cecelia-b"])
        self.assertEqual(self.line(), "Last night: old worktrees removed, saved in expired/: cecelia-a, cecelia-b")

    def test_sunday_says_nothing_about_a_night_still_going(self):
        self.assertIsNone(night_warning(self.folder, dt.datetime(2026, 12, 27, 12)))
        self.assertIn("never ran", night_warning(self.folder, dt.datetime(2026, 12, 28, 12)))
        self.night()   # the 22nd's
        (self.folder / "2026-12-22.json").rename(self.folder / "2026-12-26.json")   # Monday reads Saturday's
        self.assertIsNone(night_warning(self.folder, dt.datetime(2026, 12, 28, 12)))

    def test_an_unreadable_queue_is_not_an_empty_one(self):
        self.night(fix_sessions=0, queued=None)
        self.assertIn("an unknown number queued", self.line())

    def test_a_missing_file_or_summary_is_the_alarm(self):
        self.assertIsNone(self.line(6))
        self.assertIn("never ran", self.line(7))
        (self.folder / "2026-12-22.json").write_text('{"tidied": "x"}', encoding="utf-8")
        self.assertIsNone(self.line(11))   # a fix run may still be going
        self.assertIn("no summary", self.line(12))

    def test_silent_where_the_scheduler_never_ran(self):
        (self.folder / "2026-12-21.json").unlink()
        self.assertIsNone(self.line(12))
        self.assertIsNone(night_warning(self.root / "nowhere", dt.datetime(2026, 12, 23, 12)))

    def test_an_open_console_picks_up_the_night_file(self):
        judge = JudgeWarning(self.root, now=lambda: dt.datetime(2026, 12, 23, 9))
        self.assertIn("never ran", judge.get())
        self.night(fix_sessions=0)
        self.assertIn("no fix session ran", judge.get())
        (self.root / "coherence.json").write_text('{"date": "2026-12-23", "rose": {"cycles": [6, 9]}}', encoding="utf-8")
        self.assertIn(" · Coherence, up on last month: cycles 6 to 9", judge.get())


class CoherenceWarningTest(unittest.TestCase):
    TODAY = dt.date(2027, 1, 1)

    def line(self, text: str | None, after: int = 0) -> str | None:
        with tempfile.TemporaryDirectory() as tmp:
            path = pathlib.Path(tmp) / "coherence.json"
            if text is not None:
                path.write_text(text, encoding="utf-8")
            return coherence_warning(path, self.TODAY + dt.timedelta(days=after))

    def test_a_jump_shows_for_a_week(self):
        month = '{"date": "2027-01-01", "rose": {"cycles": [6, 9], "clones": [170, 190]}}'
        self.assertEqual(self.line(month), "Coherence, up on last month: clones 170 to 190, cycles 6 to 9")
        self.assertIsNotNone(self.line(month, COHERENCE_DAYS - 1))
        self.assertIsNone(self.line(month, COHERENCE_DAYS))

    def test_silent_with_no_jump_no_file_or_a_broken_one(self):
        for text in (None, "{", "[]", "{}", '{"date": "2027-01-01", "rose": {}}', '{"date": "x", "rose": {"a": [1, 9]}}'):
            self.assertIsNone(self.line(text), text)


class MainWarningTest(unittest.TestCase):
    NOW = dt.datetime(2026, 12, 31, 9, tzinfo=dt.timezone.utc)

    def line(self, *runs, hours=0):
        with tempfile.TemporaryDirectory() as tmp:
            path = pathlib.Path(tmp) / "main_ci.json"
            path.write_text(json.dumps({"checked": self.NOW.isoformat(), "runs": {r["event"]: r for r in runs}}), encoding="utf-8")
            return main_warning(path, self.NOW + dt.timedelta(hours=hours))

    def run_of(self, event="push", red=True, tests=(), jobs=("windows — API",)):
        return {"event": event, "sha": "a" * 40, "red": red, "tests": list(tests), "jobs": list(jobs)}

    def test_a_red_main_names_the_test_or_the_job(self):
        self.assertEqual(self.line(self.run_of(tests=["test_a (test_m)", "test_b (test_m)"]), self.run_of("schedule")),
                         "main fails CI: test_a (test_m) and 1 more (aaaaaaaaa); windows — API (nightly macOS run of aaaaaaaaa)")

    def test_silent_when_green_old_or_unreadable(self):
        self.assertIsNone(self.line(self.run_of(red=False)))
        self.assertIsNone(self.line(self.run_of(), hours=4))
        self.assertIsNone(main_warning(pathlib.Path("/no/such/file"), self.NOW))


if __name__ == "__main__":
    unittest.main()
