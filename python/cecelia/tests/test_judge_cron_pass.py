"""Tests for `scripts/judge/cron_pass.sh` — the timers' wrapper.

Design: docs/ai-assist/WEEKLY_JUDGE.md. `pixi` and the sleep are stubs on a temp PATH: no step runs,
nothing waits. The stub `pixi` plays one exit per call from `PLAN` (75 = the usage limit).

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
echo " $*" >> "$STUB_DIR/calls"
exit "$(echo "$PLAN" | cut -d, -f"$n")"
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

    def run_wrapper(self, plan: str, mode: str = "--fix", **env_extra: str) -> subprocess.CompletedProcess:
        env = {"PATH": f"{self.bin}{os.pathsep}/usr/bin{os.pathsep}/bin", "HOME": str(self.tmp), "PLAN": plan,
               "STUB_DIR": str(self.tmp), "STATE_DIR": str(self.tmp / "state"),
               **({"TZ": os.environ["TZ"]} if "TZ" in os.environ else {}),   # the script reads the test's clock
               "CECELIA_EFFECTIVENESS_LOG": str(self.tmp / "state" / "events.jsonl"),
               "CECELIA_EVAL_CRON_LOG_DIR": str(self.tmp / "cron"), "CECELIA_JUDGE_SLEEP": "fake-sleep",
               "CECELIA_JUDGE_SYSTEMCTL": "fake-systemctl", "CECELIA_JUDGE_INSTALL_TIMERS": "fake-install --links-only",
               "NIGHT_CUTOFF": _hm(6 * 60),   # a night deadline 6 h off; their own tests move it
               "JUDGE_DEPS_FIX": "0", "JUDGE_COHERENCE": "0", "JUDGE_REQUESTS": "0", "JUDGE_TIDY": "0",
               "JUDGE_VERIFY_TOPUP": "0", "JUDGE_REJECTIONS": "0",
               **env_extra}   # their own tests switch them on
        return subprocess.run(["bash", str(_SCRIPT), mode], env=env, capture_output=True, text=True,
                              encoding="utf-8", timeout=60, check=False)

    def today(self, day: str) -> None:
        """The script's calendar day (`date +%Y%m%d`); every other `date` call is the real one."""
        fake = self.bin / "date"
        fake.write_text(f'#!/bin/bash\n[ "$*" = "+%Y%m%d" ] && {{ echo {day}; exit; }}\nexec {shutil.which("date")} "$@"\n',
                        encoding="utf-8")
        fake.chmod(0o755)

    def lines(self, name: str) -> list[str]:
        path = self.tmp / name
        return path.read_text(encoding="utf-8").splitlines() if path.is_file() else []

    def test_the_script_parses(self):
        subprocess.run(["bash", "-n", str(_SCRIPT)], check=True)

    def test_called_with_nothing_it_knows_it_does_nothing(self):
        # `--pinned` was the weekly pass: a unit still installed as a copy must fail, not run something else
        for mode in ("", "--pinned"):
            proc = self.run_wrapper("0", mode)
            self.assertEqual((proc.returncode, self.lines("calls"), self.lines("git")), (2, [], []), mode)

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
                self.assertEqual(self.run_wrapper("0", mode, FETCH_LEAVES="30").returncode, 0)
                (self.tmp / "calls").unlink(missing_ok=True)
                proc = self.run_wrapper("0", CECELIA_JUDGE_LOCK_WAIT="1")
                self.assertEqual(proc.returncode, 0, proc.stderr)
                self.assertEqual(len(self.lines("calls")), 1)
        for pid in self.lines("left"):   # it was there all along
            self.assertTrue(pathlib.Path(f"/proc/{pid}").exists(), pid)

    def test_a_run_is_stamped_only_once_it_has_the_lock(self):
        import fcntl
        stamps = lambda: len(self.lines("state/night/runs-fix"))  # noqa: E731
        (self.tmp / "cron").mkdir()
        with open(self.tmp / "cron" / ".lock", "wb") as held:
            fcntl.flock(held, fcntl.LOCK_EX)
            # did no work: not a run, and not a success
            self.assertEqual(self.run_wrapper("0", CECELIA_JUDGE_LOCK_WAIT="1").returncode, 73)
        self.assertEqual(stamps(), 0)
        for mode in ("--sync", "--chart", "--fix"):
            self.run_wrapper("0", mode)
        self.assertEqual(stamps(), 1)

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
        self.assertEqual(self.lines("calls"), [" run effectiveness-chart -- --push"])
        self.assertEqual(self.run_wrapper("1", "--chart").returncode, 1)   # a failed push shows red

    _ORDER = ["requests --nightly", "judge-verify --write", "judge-deps --until", "judge-rejections --nightly",
              "judge-review --auto", "judge-coherence --monthly"]
    _ALL_ON = dict.fromkeys(("JUDGE_REQUESTS", "JUDGE_VERIFY_TOPUP", "JUDGE_DEPS_FIX", "JUDGE_REJECTIONS",
                             "JUDGE_COHERENCE"), "1")

    def test_every_step_in_order_with_one_deadline_and_its_own_log(self):
        proc = self.run_wrapper("0,0,0,0,0,0", **self._ALL_ON)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        calls = self.lines("calls")
        self.assertEqual([" ".join(c.split()[1:3]) for c in calls], self._ORDER, calls)
        self.assertEqual(len({c.split()[-1] for c in calls}), 1, calls)
        for name in ("requests", "verify", "deps", "rejections", "auto", "coherence"):
            self.assertTrue(list((self.tmp / "cron").glob(f"{name}-*.log")), name)

    def test_a_failed_or_limited_step_never_fails_the_night_or_skips_the_rest(self):
        for i, step in enumerate(self._ORDER):
            for rc, said in ((1, "exited 1"), (75, "stopped on the usage limit")):
                with self.subTest(step=step, rc=rc):
                    (self.tmp / "calls").unlink(missing_ok=True)
                    proc = self.run_wrapper(",".join(str(rc) if j == i else "0" for j in range(6)), **self._ALL_ON)
                    self.assertEqual((proc.returncode, len(self.lines("calls"))), (0, 6), proc.stderr)
                    self.assertRegex(proc.stderr, f"{step.split()[0]}.* {said}")

    def test_the_night_ends_by_finishing_released_sessions_then_pruning_worktrees(self):
        for plan in ("0,0,0", "0,1,1"):   # a failed finish still prunes, and neither fails the run
            with self.subTest(plan=plan):
                (self.tmp / "calls").unlink(missing_ok=True)
                self.assertEqual(self.run_wrapper(plan, JUDGE_TIDY="1").returncode, 0)
                self.assertEqual([c.strip() for c in self.lines("calls")[1:]],
                                 ["run park-finish", "run prune-worktrees --remove"])

    def test_the_nightly_fix_syncs_then_works_the_fix_bugs_only_until_the_cut_off(self):
        proc = self.run_wrapper("0", "--fix")   # the cut-off 6 h off
        self.assertEqual(proc.returncode, 0, proc.stderr)
        calls = self.lines("calls")
        self.assertEqual(len(calls), 1, calls)   # the others are switched off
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
        self.today("20270115")
        proc = self.run_wrapper("0,0", "--fix", JUDGE_VERIFY_TOPUP="1")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        calls = self.lines("calls")
        self.assertTrue(calls[0].startswith(" run judge-verify --write --unless-queued 20 --cap 5 --until "), calls)
        self.assertTrue(calls[1].startswith(" run judge-review --auto --until "), calls)
        self.assertEqual(calls[0].split()[-1], calls[1].split()[-1])
        self.assertTrue(list((self.tmp / "cron").glob("verify-*.log")))

    def test_verify_gets_more_until_14_january_2027(self):
        self.today("20270114")
        self.assertEqual(self.run_wrapper("0,0", "--fix", JUDGE_VERIFY_TOPUP="1").returncode, 0)
        self.assertIn(" --cap 15 --until ", self.lines("calls")[0])

    def test_chart_and_sync_skip_while_a_run_holds_the_lock(self):
        import fcntl   # POSIX only; the class runs on Linux alone
        (self.tmp / "cron").mkdir()
        with open(self.tmp / "cron" / ".lock", "wb") as held:
            fcntl.flock(held, fcntl.LOCK_EX)   # a run's lock: flock(1) locks the same way
            for mode in ("--chart", "--sync"):
                self.assertEqual(self.run_wrapper("0", mode, CECELIA_JUDGE_LOCK_WAIT="1").returncode, 0)
        self.assertEqual((self.lines("git"), self.lines("calls")), ([], []))

    def test_the_nightly_fix_waits_for_a_run_holding_the_lock(self):
        import fcntl
        import threading
        (self.tmp / "cron").mkdir()
        held = open(self.tmp / "cron" / ".lock", "wb")
        fcntl.flock(held, fcntl.LOCK_EX)
        threading.Timer(2, held.close).start()   # the run ends while the window waits
        proc = self.run_wrapper("0", "--fix", CECELIA_JUDGE_LOCK_WAIT="30")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertTrue(self.lines("calls")[0].startswith(" run judge-review --auto --until "), self.lines("calls"))


if __name__ == "__main__":
    unittest.main()
