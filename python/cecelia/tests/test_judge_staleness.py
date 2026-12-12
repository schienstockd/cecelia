"""Tests for `cecelia.effectiveness.judge_staleness` — the recital console's stopped-judge warning.

Design: docs/ai-assist/WEEKLY_JUDGE.md. Run with `pixi run test-py`.
"""
import datetime as dt
import json
import pathlib
import tempfile
import unittest

from cecelia.effectiveness.judge_staleness import JudgeWarning, judge_record_warning


class JudgeStalenessTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.store = pathlib.Path(tmp.name) / "judge-runs"
        self.store.mkdir()

    def _record(self, date, kind="pass"):
        (self.store / f"{date}.json").write_text(json.dumps({"kind": kind}), encoding="utf-8")

    def test_fires_on_an_old_store(self):
        self._record("2026-09-01")
        msg = judge_record_warning(self.store, today=dt.date(2026, 9, 15))
        self.assertIn("no run record for 14 days", msg)

    def test_silent_on_a_fresh_store(self):
        self._record("2026-09-01")
        self._record("2026-09-08")
        self.assertIsNone(judge_record_warning(self.store, today=dt.date(2026, 9, 17)))   # 9 = 7 + 2

    def test_a_recent_failure_says_so(self):
        self._record("2026-09-08", kind="failure")
        self.assertIn("pass failed", judge_record_warning(self.store, today=dt.date(2026, 9, 9)))

    def test_a_pass_with_a_failed_judge_says_so(self):
        (self.store / "2026-09-08.json").write_text(json.dumps(
            {"kind": "pass", "run": {"failed": {"sweep": "boom", "rules": "boom"}}}), encoding="utf-8")
        msg = judge_record_warning(self.store, today=dt.date(2026, 9, 9))
        self.assertIn("its rules and sweep judge failed", msg)

    def test_a_pass_whose_gh_failed_says_so(self):
        for run, what in (({"issues": {"error": "GhError: gh api exited 1"}}, "its issue mirror failed"),
                          ({"status_comment": {"error": "GhError: x"}}, "its status comment failed")):
            with self.subTest(what=what):
                (self.store / "2026-09-08.json").write_text(json.dumps({"kind": "pass", "run": run}), encoding="utf-8")
                self.assertIn(what, judge_record_warning(self.store, today=dt.date(2026, 9, 9)))
        (self.store / "2026-09-08.json").write_text(json.dumps(
            {"kind": "pass", "run": {"issues": {"filed": []}}}), encoding="utf-8")
        self.assertIsNone(judge_record_warning(self.store, today=dt.date(2026, 9, 9)))

    def test_a_long_running_console_drops_a_superseded_failure(self):
        (self.store / "2026-09-08.json").write_text(json.dumps(
            {"kind": "pass", "run": {"issues": {"error": "GhError: 502"}}}), encoding="utf-8")
        today = [dt.date(2026, 9, 9)]
        judge = JudgeWarning(self.store, today=lambda: today[0])
        self.assertIn("issue mirror failed", judge.get())
        self._record("2026-09-15")   # the next pass mirrors fine
        today[0] = dt.date(2026, 9, 16)
        self.assertIsNone(judge.get())
        today[0] = dt.date(2026, 9, 30)   # and a stopped timer still surfaces, from the date alone
        self.assertIn("no run record for 15 days", judge.get())

    def _pass(self, date, waiting):
        (self.store / f"{date}.json").write_text(json.dumps(
            {"kind": "pass", "bugs": [{"status": "unjudged"}] * waiting + [{"status": "open"}]}), encoding="utf-8")

    def test_a_backlog_that_grew_two_passes_in_a_row_says_so(self):
        for date, n in (("2026-09-01", 5), ("2026-09-08", 3), ("2026-09-15", 4)):
            self._pass(date, n)
        self.assertIsNone(judge_record_warning(self.store, today=dt.date(2026, 9, 16)))   # grew once
        self._record("2026-09-19", kind="failure")
        self._pass("2026-09-22", 9)
        msg = judge_record_warning(self.store, today=dt.date(2026, 9, 23))
        self.assertIn("backlog grew 2 passes in a row (3 → 4 → 9 waiting for the judge)", msg)
        self.assertIn("9 no budget holds", msg)   # no `why`: raising a budget wouldn't move them
        self.assertNotIn("raise", msg)

    def test_the_backlog_warning_names_the_budget_that_held_it(self):
        # 2026-12-08: 104 of 114 waited for a mutation rerun while the sweep spent $6.37 of its $10;
        # the line used to say "raise SWEEP_USD" whatever held them
        for date, n in (("2026-11-24", 19), ("2026-12-01", 72)):
            self._pass(date, n)
        bugs = ([{"status": "unjudged", "why": "waiting for a mutation rerun (the 60 min a pass are spent)"}] * 104
                + [{"status": "unjudged", "why": "waiting for the judge (over the $10 sweep budget)"}] * 6
                + [{"status": "unjudged", "why": "no function to mutate again"}] * 4 + [{"status": "open"}])
        (self.store / "2026-12-08.json").write_text(json.dumps({"kind": "pass", "bugs": bugs}), encoding="utf-8")
        msg = judge_record_warning(self.store, today=dt.date(2026, 12, 9))
        self.assertEqual(msg, "Weekly judge: the backlog grew 2 passes in a row (19 → 72 → 114 waiting for the judge): "
                              "104 wait for a mutation rerun (raise RERUN_BUDGET_S in scripts/judge/bugs.py); "
                              "6 wait for the sweep budget (raise SWEEP_USD in scripts/judge/bugs.py); "
                              "4 no budget holds (judge failed, no verdict or nothing to mutate: see the record)")

    def test_a_backlog_that_held_steady_is_silent(self):
        for date, n in (("2026-09-01", 0), ("2026-09-08", 0), ("2026-09-15", 0)):
            self._pass(date, n)
        self.assertIsNone(judge_record_warning(self.store, today=dt.date(2026, 9, 16)))

    def test_no_store_is_silent(self):
        self.assertIsNone(judge_record_warning(self.store.parent / "missing"))

    def test_files_that_are_not_dated_records_are_ignored(self):
        (self.store / "notes.json").write_text("{}", encoding="utf-8")
        self.assertIsNone(judge_record_warning(self.store, today=dt.date(2026, 9, 9)))


if __name__ == "__main__":
    unittest.main()
