"""Tests for `scripts/judge/cron_pass.sh` — the timer's wrapper, and its wait-out-the-limit loop.

Design: docs/ai-assist/WEEKLY_JUDGE.md. `pixi` and the sleep are stubs on a temp PATH: no pass runs,
nothing waits. The stub `pixi` plays one exit per call from `PLAN` (`75r` = usage limit, retry;
`75n` = usage limit, no retry; a number = that exit) and writes `judge-ratelimit.json` like weekly.py.

Run with `pixi run test-py`.
"""
from __future__ import annotations

import os
import pathlib
import shutil
import subprocess
import sys
import tempfile
import unittest

_REPO = pathlib.Path(__file__).resolve().parents[3]
_SCRIPT = _REPO / "scripts" / "judge" / "cron_pass.sh"

_PIXI = r"""#!/usr/bin/env bash
n=$(( $(wc -l < "$STUB_DIR/calls" 2>/dev/null || echo 0) + 1 ))
echo "$JUDGE_RETRY_LEFT $*" >> "$STUB_DIR/calls"
step=$(echo "$PLAN" | cut -d, -f"$n")
case "$step" in
    75r|75n)
        retry=false; [ "$step" = 75r ] && retry=true
        printf '{"reset": "%s", "message": "resets", "retry": %s, "stage": "bugs"}\n' \
            "$(date -Iseconds -d '+10 min')" "$retry" > "$STATE_DIR/judge-ratelimit.json"
        exit 75 ;;
    *) exit "$step" ;;
esac
"""
_SLEEP = '#!/usr/bin/env bash\necho "$1" >> "$STUB_DIR/sleeps"\n'
_SYSTEMCTL = '#!/usr/bin/env bash\necho "$*" >> "$STUB_DIR/systemctl"\n'
# `git` fails `fetch` as often as $FETCH_FAILS says, then succeeds; every call is recorded
_GIT = r"""#!/usr/bin/env bash
echo "${*:3}" >> "$STUB_DIR/git"
if [ "$3" = fetch ] && [ "$(grep -c '^fetch' "$STUB_DIR/git")" -le "${FETCH_FAILS:-0}" ]; then exit 1; fi
"""


@unittest.skipUnless(sys.platform.startswith("linux") and all(shutil.which(t) for t in ("flock", "ionice", "bash")),
                     "the wrapper runs under systemd on Linux (GNU date, flock, ionice)")
class CronPassTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.tmp = pathlib.Path(tmp.name)
        self.bin = self.tmp / "bin"
        self.bin.mkdir()
        for name, text in (("pixi", _PIXI), ("fake-sleep", _SLEEP), ("git", _GIT),
                           ("fake-systemctl", _SYSTEMCTL)):
            (self.bin / name).write_text(text, encoding="utf-8")
            (self.bin / name).chmod(0o755)
        (self.tmp / "state").mkdir()

    def run_wrapper(self, plan: str, mode: str = "--pinned", **env_extra: str) -> subprocess.CompletedProcess:
        env = {"PATH": f"{self.bin}{os.pathsep}/usr/bin{os.pathsep}/bin", "HOME": str(self.tmp), "PLAN": plan,
               "STUB_DIR": str(self.tmp), "STATE_DIR": str(self.tmp / "state"),
               "CECELIA_EFFECTIVENESS_LOG": str(self.tmp / "state" / "events.jsonl"),
               "CECELIA_EVAL_CRON_LOG_DIR": str(self.tmp / "cron"), "CECELIA_JUDGE_SLEEP": "fake-sleep",
               "CECELIA_JUDGE_SYSTEMCTL": "fake-systemctl",
               "JUDGE_DEPS_FIX": "0", "JUDGE_GAPS_FIX": "0", "JUDGE_REQUESTS": "0", "JUDGE_TIDY": "0",
               "JUDGE_VERIFY_TOPUP": "0",
               **env_extra}   # their own tests switch them on
        return subprocess.run(["bash", str(_SCRIPT), mode], env=env, capture_output=True, text=True,
                              encoding="utf-8", timeout=60, check=False)

    def lines(self, name: str) -> list[str]:
        path = self.tmp / name
        return path.read_text(encoding="utf-8").splitlines() if path.is_file() else []

    def test_the_script_parses(self):
        subprocess.run(["bash", "-n", str(_SCRIPT)], check=True)

    def test_a_clean_pass_runs_once(self):
        self.assertEqual(self.run_wrapper("0", JUDGE_AUTO_FIX="0").returncode, 0)
        self.assertEqual(self.lines("calls"), ["2 run judge-weekly --ref HEAD"])
        self.assertEqual(self.lines("sleeps"), [])

    def test_a_usage_limit_waits_past_the_reset_and_reruns_with_fewer_retries_left(self):
        proc = self.run_wrapper("75r,75r,0", JUDGE_AUTO_FIX="0")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        # every attempt pins the same commit: `--ref HEAD`; the last has no retry left
        self.assertEqual(self.lines("calls"), [f"{n} run judge-weekly --ref HEAD" for n in (2, 1, 0)])
        waits = [int(s) for s in self.lines("sleeps")]
        self.assertEqual(len(waits), 2)
        for w in waits:   # reset 10 min off + 5 min after it
            self.assertTrue(14 * 60 <= w <= 15 * 60 + 5, w)
        log = "".join(p.read_text(encoding="utf-8") for p in (self.tmp / "cron").glob("judge-*.log"))
        self.assertIn("then attempt 2/3 (lock held)", log)
        self.assertIn("(attempt 3/3)", log)

    def test_no_retry_stops_with_the_limit_exit(self):
        self.assertEqual(self.run_wrapper("75n").returncode, 75)
        self.assertEqual((len(self.lines("calls")), self.lines("sleeps")), (1, []))

    def test_three_attempts_at_most(self):
        # weekly.py says no retry on the last attempt; even if it didn't, the wrapper stops
        self.assertEqual(self.run_wrapper("75r,75r,75r,0").returncode, 75)
        self.assertEqual((len(self.lines("calls")), len(self.lines("sleeps"))), (3, 2))

    def test_another_failure_is_not_retried(self):
        self.assertEqual(self.run_wrapper("1").returncode, 1)
        self.assertEqual(len(self.lines("calls")), 1)

    def test_the_request_ledger_runs_once_before_the_pass_and_never_fails_it(self):
        for plan, rc, said in (("0,0", 0, None), ("1,0", 0, "requests exited 1"), ("0,75r,0", 0, None), ("0,1", 1, None)):
            with self.subTest(plan=plan):
                (self.tmp / "calls").unlink(missing_ok=True)
                proc = self.run_wrapper(plan, JUDGE_REQUESTS="1", JUDGE_AUTO_FIX="0")
                self.assertEqual(proc.returncode, rc, proc.stderr)
                calls = self.lines("calls")
                self.assertTrue(calls[0].startswith(" run requests --until "), calls)   # first, once
                self.assertEqual(sum(c.startswith(" run requests") for c in calls), 1, calls)
                self.assertTrue(all("judge-weekly" in c for c in calls[1:]), calls)
                if said:
                    self.assertIn(said, proc.stderr)
        self.assertTrue(list((self.tmp / "cron").glob("requests-*.log")))

    def test_the_request_ledger_switched_off(self):
        self.assertEqual(self.run_wrapper("0", JUDGE_AUTO_FIX="0").returncode, 0)
        self.assertEqual(self.lines("calls"), ["2 run judge-weekly --ref HEAD"])

    _RESET = ["checkout --quiet --detach", "reset --quiet --hard origin/main"]

    def test_sync_resets_to_origin_main_retrying_the_fetch_and_runs_nothing(self):
        proc = self.run_wrapper("0", "--sync", FETCH_FAILS="2")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(self.lines("git"), ["fetch --quiet origin"] * 3 + self._RESET)
        self.assertEqual((self.lines("sleeps"), self.lines("calls")), (["30", "30"], []))
        self.assertEqual(self.lines("systemctl"), ["--user daemon-reload"])   # the linked units may have changed

    def test_a_missing_or_failing_systemctl_never_fails_the_sync(self):
        for cmd in ("no-such-systemctl", "false"):
            proc = self.run_wrapper("0", "--sync", CECELIA_JUDGE_SYSTEMCTL=cmd)
            self.assertEqual(proc.returncode, 0, proc.stderr)

    def test_chart_resets_then_pushes_the_chart(self):
        proc = self.run_wrapper("0", "--chart")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(self.lines("git"), ["fetch --quiet origin", *self._RESET])
        self.assertEqual(self.lines("calls"), [" run effectiveness-chart -- --push"])   # no JUDGE_RETRY_LEFT
        self.assertEqual(self.run_wrapper("1", "--chart").returncode, 1)   # a failed push shows red

    def test_a_clean_pass_then_works_the_fix_bugs_before_a_deadline(self):
        proc = self.run_wrapper("0,0")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        calls = self.lines("calls")
        self.assertEqual(calls[0], "2 run judge-weekly --ref HEAD")
        self.assertTrue(calls[1].startswith(" run judge-review --auto --until "), calls)   # no JUDGE_RETRY_LEFT
        until = int(calls[1].split()[-1])   # 8h after the wrapper started, 4h before the unit's timeout
        self.assertTrue(abs(until - (int(__import__("time").time()) + 8 * 3600)) < 120, until)
        self.assertTrue(list((self.tmp / "cron").glob("auto-*.log")))

    def test_a_failed_or_limited_auto_fix_never_fails_the_pass(self):
        for plan, said in (("0,1", "exited 1"), ("0,75", "the rest wait for the next run")):
            with self.subTest(plan=plan):
                (self.tmp / "calls").unlink(missing_ok=True)
                proc = self.run_wrapper(plan)
                self.assertEqual((proc.returncode, len(self.lines("calls"))), (0, 2))
                self.assertIn(said, proc.stderr)

    def test_no_auto_fix_after_a_failed_pass_or_when_switched_off(self):
        self.assertEqual(self.run_wrapper("1").returncode, 1)
        self.assertEqual(len(self.lines("calls")), 1)
        (self.tmp / "calls").unlink()
        self.assertEqual(self.run_wrapper("0", JUDGE_AUTO_FIX="0").returncode, 0)
        self.assertEqual(self.lines("calls"), ["2 run judge-weekly --ref HEAD"])

    def test_red_dependency_prs_are_worked_before_the_fix_bugs_with_the_same_deadline(self):
        proc = self.run_wrapper("0,0,0", JUDGE_DEPS_FIX="1")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        calls = self.lines("calls")
        self.assertEqual(len(calls), 3, calls)
        self.assertTrue(calls[1].startswith(" run judge-deps --until "), calls)
        self.assertTrue(calls[2].startswith(" run judge-review --auto --until "), calls)
        self.assertEqual(calls[1].split()[-1], calls[2].split()[-1])
        self.assertTrue(list((self.tmp / "cron").glob("deps-*.log")))

    def test_a_failed_or_limited_deps_fix_never_fails_the_pass_or_skips_the_fix_bugs(self):
        for plan, said in (("0,1,0", "judge-deps exited 1"), ("0,75,0", "judge-deps stopped on the usage limit")):
            with self.subTest(plan=plan):
                (self.tmp / "calls").unlink(missing_ok=True)
                proc = self.run_wrapper(plan, JUDGE_DEPS_FIX="1")
                self.assertEqual((proc.returncode, len(self.lines("calls"))), (0, 3))
                self.assertIn(said, proc.stderr)

    def test_coherence_gaps_are_worked_last_with_the_same_deadline(self):
        proc = self.run_wrapper("0,0,0", JUDGE_GAPS_FIX="1")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        calls = self.lines("calls")
        self.assertEqual(len(calls), 3, calls)
        self.assertTrue(calls[1].startswith(" run judge-review --auto --until "), calls)
        self.assertTrue(calls[2].startswith(" run judge-gaps --until "), calls)
        self.assertEqual(calls[1].split()[-1], calls[2].split()[-1])
        self.assertTrue(list((self.tmp / "cron").glob("gaps-*.log")))

    def test_a_failed_gaps_fix_never_fails_the_pass(self):
        proc = self.run_wrapper("0,0,1", JUDGE_GAPS_FIX="1")
        self.assertEqual((proc.returncode, len(self.lines("calls"))), (0, 3))
        self.assertIn("judge-gaps exited 1", proc.stderr)

    def test_no_deps_fix_after_a_failed_pass(self):
        self.assertEqual(self.run_wrapper("1", JUDGE_DEPS_FIX="1").returncode, 1)
        self.assertEqual(len(self.lines("calls")), 1)

    def test_the_night_ends_by_finishing_released_sessions_then_pruning_worktrees(self):
        for mode, plan, before in (("--fix", "0,0,0", 1), ("--pinned", "0,0,0,0", 2)):
            with self.subTest(mode=mode):
                (self.tmp / "calls").unlink(missing_ok=True)
                self.assertEqual(self.run_wrapper(plan, mode, JUDGE_TIDY="1").returncode, 0)
                calls = self.lines("calls")
                self.assertEqual([c.strip() for c in calls[before:]],
                                 ["run park-finish", "run prune-worktrees --remove"], calls)

    def test_a_failed_tidy_never_fails_the_run_and_a_failed_finish_still_prunes(self):
        proc = self.run_wrapper("0,0,1,1", JUDGE_TIDY="1")
        self.assertEqual(proc.returncode, 0)
        self.assertEqual([c.strip() for c in self.lines("calls")[2:]],
                         ["run park-finish", "run prune-worktrees --remove"])

    def test_no_tidy_after_a_failed_pass(self):
        self.run_wrapper("1", JUDGE_TIDY="1")
        self.assertEqual(len(self.lines("calls")), 1)

    def test_the_nightly_fix_syncs_then_works_the_fix_bugs_only_with_a_4h_deadline(self):
        proc = self.run_wrapper("0", "--fix")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        calls = self.lines("calls")
        self.assertEqual(len(calls), 1, calls)   # no judge-weekly, no deps or gaps
        self.assertTrue(calls[0].startswith(" run judge-review --auto --until "), calls)
        until = int(calls[0].split()[-1])
        self.assertTrue(abs(until - (int(__import__("time").time()) + 4 * 3600)) < 120, until)
        self.assertIn("reset --quiet --hard origin/main", self.lines("git"))
        self.assertTrue(list((self.tmp / "cron").glob("auto-*.log")))
        self.assertTrue(list((self.tmp / "cron").glob("fix-*.log")))

    def test_the_nightly_fix_verifies_what_waits_before_the_fix_bugs_with_the_same_deadline(self):
        proc = self.run_wrapper("0,0", "--fix", JUDGE_VERIFY_TOPUP="1")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        calls = self.lines("calls")
        self.assertTrue(calls[0].startswith(" run judge-verify --write --until "), calls)
        self.assertTrue(calls[1].startswith(" run judge-review --auto --until "), calls)
        self.assertEqual(calls[0].split()[-1], calls[1].split()[-1])
        self.assertTrue(list((self.tmp / "cron").glob("verify-*.log")))

    def test_a_limited_or_failed_verify_topup_still_works_the_fix_bugs(self):
        for plan in ("75,0", "1,0"):
            with self.subTest(plan=plan):
                (self.tmp / "calls").unlink(missing_ok=True)
                self.assertEqual(self.run_wrapper(plan, "--fix", JUDGE_VERIFY_TOPUP="1").returncode, 0, plan)
                self.assertTrue(self.lines("calls")[1].startswith(" run judge-review --auto"), self.lines("calls"))

    def test_a_limited_or_failed_nightly_fix_still_exits_clean(self):
        for plan in ("75", "1"):
            self.assertEqual(self.run_wrapper(plan, "--fix").returncode, 0, plan)

    def test_chart_and_sync_skip_while_a_pass_holds_the_lock(self):
        import fcntl   # POSIX only; the class runs on Linux alone
        (self.tmp / "cron").mkdir()
        with open(self.tmp / "cron" / ".lock", "wb") as held:
            fcntl.flock(held, fcntl.LOCK_EX)   # a pass's lock: flock(1) locks the same way
            for mode in ("--chart", "--sync", "--fix"):
                self.assertEqual(self.run_wrapper("0", mode).returncode, 0)
        self.assertEqual((self.lines("git"), self.lines("calls")), ([], []))


if __name__ == "__main__":
    unittest.main()
