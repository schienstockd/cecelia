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
# `install-timers --links-only`: recorded, exits $INSTALL_RC
_INSTALL = '#!/usr/bin/env bash\necho "$*" >> "$STUB_DIR/install"\nexit "${INSTALL_RC:-0}"\n'


def _hm(minutes: float) -> str:
    """The clock time `minutes` from now, as NIGHT_CUTOFF takes it."""
    import datetime as dt
    return (dt.datetime.now() + dt.timedelta(minutes=minutes)).strftime("%H:%M")
# `git` fails `fetch` as often as $FETCH_FAILS says, then succeeds; every call is recorded
_GIT = r"""#!/usr/bin/env bash
echo "${*:3}" >> "$STUB_DIR/git"
# $FETCH_LEAVES: like `git gc --auto`, a process that outlives the fetch, with whatever it inherited
if [ "$3" = fetch ] && [ -n "$FETCH_LEAVES" ]; then
    setsid sleep "$FETCH_LEAVES" >/dev/null 2>&1 & echo $! >> "$STUB_DIR/left"
fi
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
                           ("fake-systemctl", _SYSTEMCTL), ("fake-install", _INSTALL)):
            (self.bin / name).write_text(text, encoding="utf-8")
            (self.bin / name).chmod(0o755)
        (self.tmp / "state").mkdir()

    def run_wrapper(self, plan: str, mode: str = "--pinned", **env_extra: str) -> subprocess.CompletedProcess:
        env = {"PATH": f"{self.bin}{os.pathsep}/usr/bin{os.pathsep}/bin", "HOME": str(self.tmp), "PLAN": plan,
               "STUB_DIR": str(self.tmp), "STATE_DIR": str(self.tmp / "state"),
               **({"TZ": os.environ["TZ"]} if "TZ" in os.environ else {}),   # the script reads the test's clock
               "CECELIA_EFFECTIVENESS_LOG": str(self.tmp / "state" / "events.jsonl"),
               "CECELIA_EVAL_CRON_LOG_DIR": str(self.tmp / "cron"), "CECELIA_JUDGE_SLEEP": "fake-sleep",
               "CECELIA_JUDGE_SYSTEMCTL": "fake-systemctl", "CECELIA_JUDGE_INSTALL_TIMERS": "fake-install --links-only",
               "NIGHT_CUTOFF": _hm(6 * 60),   # a night deadline 6 h off; their own tests move it
               "JUDGE_DEPS_FIX": "0", "JUDGE_GAPS_FIX": "0", "JUDGE_REQUESTS": "0", "JUDGE_TIDY": "0",
               "JUDGE_VERIFY_TOPUP": "0", "JUDGE_REJECTIONS": "0",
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

    def test_no_retry_that_would_start_after_the_cut_off(self):
        # the reset is 10 min off, the cut-off 5: the morning keeps its window, the next night reruns it
        proc = self.run_wrapper("75r,0", JUDGE_AUTO_FIX="0", NIGHT_CUTOFF=_hm(5))
        self.assertEqual(proc.returncode, 75, proc.stderr)
        self.assertEqual((len(self.lines("calls")), self.lines("sleeps")), (1, []))
        self.assertIn("cut-off, no retry", proc.stderr)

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
        # main may have added or removed a unit: re-link, enabling nothing
        self.assertEqual((self.lines("install"), self.lines("systemctl")), (["--links-only"], []))

    def test_a_process_the_syncs_fetch_leaves_behind_does_not_hold_the_lock(self):
        self.addCleanup(lambda: [subprocess.run(["kill", pid], check=False, capture_output=True)
                                 for pid in self.lines("left")])
        for mode in ("--sync", "--fix"):
            with self.subTest(mode=mode):
                (self.tmp / "calls").unlink(missing_ok=True)
                self.assertEqual(self.run_wrapper("0", mode, FETCH_LEAVES="30").returncode, 0)
                proc = self.run_wrapper("0,0")
                self.assertEqual(proc.returncode, 0, proc.stderr)
                self.assertIn("judge-weekly --ref HEAD", self.lines("calls")[-1])
        for pid in self.lines("left"):   # it was there all along
            self.assertTrue(pathlib.Path(f"/proc/{pid}").exists(), pid)

    def test_a_run_is_stamped_only_once_it_has_the_lock(self):
        import fcntl
        stamps = lambda: {m: len(self.lines(f"state/night/runs-{m}")) for m in ("pass", "fix")}  # noqa: E731
        (self.tmp / "cron").mkdir()
        with open(self.tmp / "cron" / ".lock", "wb") as held:
            fcntl.flock(held, fcntl.LOCK_EX)
            for mode in ("--pinned", "--fix"):   # did no work: not a run, and not a success
                self.assertEqual(self.run_wrapper("0", mode, CECELIA_JUDGE_LOCK_WAIT="1").returncode, 73, mode)
        self.assertEqual(stamps(), {"pass": 0, "fix": 0})
        for mode in ("--sync", "--chart", "--pinned", "--fix"):
            self.run_wrapper("0", mode)
        self.assertEqual(stamps(), {"pass": 1, "fix": 1})

    def test_a_failed_relink_still_reloads_and_never_fails_the_sync(self):
        proc = self.run_wrapper("0", "--sync", INSTALL_RC="1")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(self.lines("systemctl"), ["--user daemon-reload"])
        self.assertIn("install-timers --links-only failed", proc.stderr)

    def test_a_missing_or_failing_systemctl_never_fails_the_sync(self):
        for cmd in ("no-such-systemctl", "false"):
            proc = self.run_wrapper("0", "--sync", CECELIA_JUDGE_SYSTEMCTL=cmd, INSTALL_RC="1")
            self.assertEqual(proc.returncode, 0, proc.stderr)

    def test_chart_resets_then_pushes_the_chart(self):
        proc = self.run_wrapper("0", "--chart")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(self.lines("git"), ["fetch --quiet origin", *self._RESET])
        self.assertEqual(self.lines("calls"), [" run effectiveness-chart -- --push"])   # no JUDGE_RETRY_LEFT
        self.assertEqual(self.run_wrapper("1", "--chart").returncode, 1)   # a failed push shows red

    def test_the_weekly_pass_runs_no_fix_session(self):
        # deps, the fix bugs and gaps are the nightly window's: the pass finds and sorts
        proc = self.run_wrapper("0", JUDGE_DEPS_FIX="1", JUDGE_GAPS_FIX="1")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(self.lines("calls"), ["2 run judge-weekly --ref HEAD"])
        self.assertFalse(list((self.tmp / "cron").glob("auto-*.log")))

    def test_the_nightly_fix_order_deps_then_fix_bugs_then_gaps_with_one_deadline(self):
        self.record("2026-12-15")
        proc = self.run_wrapper("0,0,0,0,0", "--fix", JUDGE_VERIFY_TOPUP="1", JUDGE_DEPS_FIX="1",
                                JUDGE_REJECTIONS="1", JUDGE_GAPS_FIX="1")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        calls = self.lines("calls")
        self.assertEqual([" ".join(c.split()[1:3]) for c in calls],
                         ["judge-verify --write", "judge-deps --until", "judge-rejections --nightly", "judge-review --auto",
                          "judge-gaps --until"], calls)
        self.assertEqual(len({c.split()[-1] for c in calls}), 1, calls)
        for name in ("verify", "deps", "rejections", "auto", "gaps"):
            self.assertTrue(list((self.tmp / "cron").glob(f"{name}-*.log")), name)

    def record(self, date: str, kind: str = "pass") -> None:
        store = self.tmp / "state" / "judge-runs"
        store.mkdir(exist_ok=True)
        # the fields `scripts/judge/record.validate` requires: `pass_records` skips a record without them
        rec = ({"schema_version": 1, "kind": "pass", "date": date, "run": {"ts": f"{date}T13:00:00Z", "sha": "abc", "spend": {}},
                "bugs": [], "rules": [], "proposals": [], "queue": []} if kind == "pass" else
               {"schema_version": 1, "kind": "failure", "date": date, "run": {"stage": "bugs", "error": "limit", "sha": "abc"}})
        (store / f"{date}.json").write_text(__import__("json").dumps(rec), encoding="utf-8")

    def gaps_runs(self) -> int:
        return sum(c.split()[1] == "judge-gaps" for c in self.lines("calls"))

    def test_gaps_run_once_per_new_weekly_record(self):
        # the fix window can start Tuesday evening, after midnight or Wednesday evening: the record decides
        self.assertEqual(self.run_wrapper("0", "--fix", JUDGE_GAPS_FIX="1").returncode, 0)
        self.assertEqual(self.gaps_runs(), 0)   # no record yet
        self.record("2026-12-15")
        for _ in range(2):
            self.assertEqual(self.run_wrapper("0,0", "--fix", JUDGE_GAPS_FIX="1").returncode, 0)
        self.assertEqual(self.gaps_runs(), 1)   # once for that record
        self.record("2026-12-22", kind="failure")
        self.run_wrapper("0,0", "--fix", JUDGE_GAPS_FIX="1")
        self.assertEqual(self.gaps_runs(), 1)   # a failed pass is no new week
        (self.tmp / "state" / "judge-runs" / "2026-12-22.json").write_text('{"kind": "pass"}', encoding="utf-8")
        self.run_wrapper("0,0", "--fix", JUDGE_GAPS_FIX="1")
        self.assertEqual(self.gaps_runs(), 1)   # nor is a file that isn't a valid record
        self.record("2026-12-22")
        self.run_wrapper("0,0", "--fix", JUDGE_GAPS_FIX="1")
        self.assertEqual(self.gaps_runs(), 2)

    def test_a_failed_or_limited_deps_or_gaps_fix_never_fails_the_night_or_skips_the_rest(self):
        for plan, said in (("1,0,0", "judge-deps exited 1"), ("75,0,0", "judge-deps stopped on the usage limit"),
                           ("0,0,1", "judge-gaps exited 1")):
            with self.subTest(plan=plan):
                (self.tmp / "calls").unlink(missing_ok=True)
                (self.tmp / "state" / "gaps-record").unlink(missing_ok=True)
                self.record("2026-12-15")
                proc = self.run_wrapper(plan, "--fix", JUDGE_DEPS_FIX="1", JUDGE_GAPS_FIX="1")
                self.assertEqual((proc.returncode, len(self.lines("calls"))), (0, 3))
                self.assertIn(said, proc.stderr)

    def test_the_night_ends_by_finishing_released_sessions_then_pruning_worktrees(self):
        for mode, plan, before in (("--fix", "0,0,0", 1), ("--pinned", "0,0,0", 1)):
            with self.subTest(mode=mode):
                (self.tmp / "calls").unlink(missing_ok=True)
                self.assertEqual(self.run_wrapper(plan, mode, JUDGE_TIDY="1").returncode, 0)
                calls = self.lines("calls")
                self.assertEqual([c.strip() for c in calls[before:]],
                                 ["run park-finish", "run prune-worktrees --remove"], calls)

    def test_a_failed_tidy_never_fails_the_run_and_a_failed_finish_still_prunes(self):
        proc = self.run_wrapper("0,1,1", JUDGE_TIDY="1")
        self.assertEqual(proc.returncode, 0)
        self.assertEqual([c.strip() for c in self.lines("calls")[1:]],
                         ["run park-finish", "run prune-worktrees --remove"])

    def test_no_tidy_after_a_failed_pass(self):
        self.run_wrapper("1", JUDGE_TIDY="1")
        self.assertEqual(len(self.lines("calls")), 1)

    def test_the_nightly_fix_syncs_then_works_the_fix_bugs_only_until_the_cut_off(self):
        proc = self.run_wrapper("0", "--fix")   # the cut-off 6 h off
        self.assertEqual(proc.returncode, 0, proc.stderr)
        calls = self.lines("calls")
        self.assertEqual(len(calls), 1, calls)   # no judge-weekly, no deps or gaps
        self.assertTrue(calls[0].startswith(" run judge-review --auto --until "), calls)
        until = int(calls[0].split()[-1])
        self.assertTrue(abs(until - (int(__import__("time").time()) + 6 * 3600)) < 120, until)
        self.assertIn("reset --quiet --hard origin/main", self.lines("git"))
        self.assertTrue(list((self.tmp / "cron").glob("auto-*.log")))
        self.assertTrue(list((self.tmp / "cron").glob("fix-*.log")))

    def test_a_fix_started_by_day_gets_4h(self):
        # more than 10 h before the cut-off: by hand in the day, not the night's window
        self.assertEqual(self.run_wrapper("0", "--fix", NIGHT_CUTOFF=_hm(11 * 60)).returncode, 0)
        until = int(self.lines("calls")[0].split()[-1])
        self.assertTrue(abs(until - (int(__import__("time").time()) + 4 * 3600)) < 120, until)

    def test_the_nightly_fix_verifies_what_waits_before_the_fix_bugs_with_the_same_deadline(self):
        proc = self.run_wrapper("0,0", "--fix", JUDGE_VERIFY_TOPUP="1")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        calls = self.lines("calls")
        self.assertTrue(calls[0].startswith(" run judge-verify --write --unless-queued 20 --cap 5 --until "), calls)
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
            for mode in ("--chart", "--sync"):
                self.assertEqual(self.run_wrapper("0", mode, CECELIA_JUDGE_LOCK_WAIT="1").returncode, 0)
        self.assertEqual((self.lines("git"), self.lines("calls")), ([], []))

    def test_the_nightly_fix_waits_for_a_pass_holding_the_lock(self):
        import fcntl
        import threading
        (self.tmp / "cron").mkdir()
        held = open(self.tmp / "cron" / ".lock", "wb")
        fcntl.flock(held, fcntl.LOCK_EX)
        threading.Timer(2, held.close).start()   # the pass ends while the window waits
        proc = self.run_wrapper("0", "--fix", CECELIA_JUDGE_LOCK_WAIT="30")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertTrue(self.lines("calls")[0].startswith(" run judge-review --auto --until "), self.lines("calls"))


if __name__ == "__main__":
    unittest.main()
