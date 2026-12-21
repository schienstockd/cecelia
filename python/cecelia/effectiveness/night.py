"""`pixi run night` — the night scheduler's tick: what runs next, every 15 minutes (`night.timer`).

One 5-hour usage window is shared by the parked sessions (`park.py`), the weekly judge pass and the
nightly fix window (`scripts/judge/cron_pass.sh`). Started on their own clocks they raced: the
parked sessions took every window and the fix started on a spent one. The tick starts them in the
order the maintainer chose (docs/todo/NIGHT_SCHEDULER_PLAN.md, decisions D1–D9):

- **Every tick**, day or night, limit or not: the fix PRs' GitHub upkeep (`upkeep`: re-run their held
  CI jobs, set green ones to merge on their own). It only calls `gh`, so it spends no usage.

- **Night** (20:00 to the 06:00 cut-off, D4):
  1. the first tick tidies (`park.finish`, then `prune-worktrees --remove`);
  2. while a usage limit holds (a released session's last real turn is the CLI's refusal and its
     reset has not passed), nothing starts; an API error holds only its own session (`park.ERROR_BACKOFF`);
  3. an overdue weekly pass (not done since Tuesday, tonight is later in the week) goes first: while
     it runs nothing else starts (D6);
  4. parked work: up to `MAX_PARKED` sessions run at once (D1); sessions the limit or an API error
     stopped first, then waiting records, oldest parked first (D5, D8). From `FIX_START` (00:45) until
     tonight's fix has run, no parked session starts and those still running don't hold the fix (D9);
  5. once parked work is done, or none of it would start (`park._launch`): Tuesday's weekly pass (D2), else the nightly fix, once a night, not
     while a hand-started `--auto` run is alive (D7).
- **Day**: only sessions whose run started by day (an ask run at once, a release by hand) are
  resumed after a limit, as `park-resume.timer` did all day; night work waits for 20:00 (D5).

The weekly pass and the fix are their systemd units (`weekly-judge.service`, `nightly-fix.service`),
started with `systemctl --user start --no-block`, and only while the cron lock (`cron/.lock`, held
by `cron_pass.sh`) is free: under a held lock a pass exits at once, which systemd records as a run.
"Started tonight" is systemd's own `InactiveExitTimestamp`; a start `ConditionACPower` skipped
leaves it alone, so a later tick tries again.
"""
from __future__ import annotations

import argparse
import dataclasses
import datetime as _dt
import importlib.util
import json
import pathlib
import shutil
import subprocess
import sys
import typing as _t

from cecelia.effectiveness import auto_run, park
from cecelia.effectiveness.proc_tree import run_tree
from cecelia.effectiveness.judge_staleness import judge_store
from cecelia.effectiveness.state import state_dir, try_lock
from cecelia.utils.atomic_io import write_json_atomic

#: D1: parked sessions running at once.
MAX_PARKED = 4
#: D4: the night runs from `NIGHT_START` to `CUTOFF` (local hours).
NIGHT_START, CUTOFF = 20, 6
#: D9: from here to the cut-off the nightly fix goes first: no parked session starts until it has run.
FIX_START = _dt.time(0, 45)
#: How long the fix PRs' upkeep may take before the tick gives up on it (one GraphQL read, a few re-runs).
UPKEEP_TIMEOUT = 300
#: The weekly pass: the most runs a week, so a pass failing on something other than the limit stops
#: being retried (its failure is on the status issue).
MAX_WEEKLY_RUNS = 3
WEEKLY_UNIT, FIX_UNIT = "weekly-judge.service", "nightly-fix.service"
_RUNNING = {"active", "activating", "deactivating", "reloading"}

Runner = _t.Callable[..., subprocess.CompletedProcess]
#: The checkout this module runs from (`python/cecelia/effectiveness/` is three folders down).
REPO = pathlib.Path(__file__).resolve().parents[3]


def night_dir() -> pathlib.Path:
    return state_dir() / "night"


def cron_lock_path() -> pathlib.Path:
    """The lock `cron_pass.sh` holds: `.lock` in its log folder (the same folder `auto_run.log_dir` names)."""
    return auto_run.log_dir() / ".lock"


def is_night(now: _dt.datetime) -> bool:
    return now.hour >= NIGHT_START or now.hour < CUTOFF


def fix_first(now: _dt.datetime) -> bool:
    """D9: past `FIX_START` and before the cut-off, the fix's part of the night."""
    return FIX_START <= now.time() and now.hour < CUTOFF


def evening(now: _dt.datetime) -> _dt.date:
    """The date the night began: 02:00 on the 19th belongs to the night of the 18th."""
    return (now - _dt.timedelta(hours=12)).date()


def night_start(now: _dt.datetime) -> _dt.datetime:
    return _dt.datetime.combine(evening(now), _dt.time(NIGHT_START), tzinfo=now.tzinfo)


def last_tuesday(night: _dt.date) -> _dt.date:
    """The newest Tuesday on or before the night's evening: the night the weekly pass belongs to."""
    return night - _dt.timedelta(days=(night.weekday() - 1) % 7)


def _judge_record() -> _t.Any:
    """`scripts/judge/record.py`, the one reader of run records (it validates them), loaded by path:
    the judge's scripts are not a package."""
    spec = importlib.util.spec_from_file_location("judge_record", REPO / "scripts" / "judge" / "record.py")
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def weekly_done(tuesday: _dt.date, store: pathlib.Path | None = None) -> bool:
    """A valid pass record dated on or after `tuesday`, read as `record.pass_records` reads them
    (`record.load` validates; failures and files that don't validate don't count). A record is named
    by the UTC date its pass started, which from 20:00 to 06:00 Sydney time is the evening's date."""
    store = store or judge_store()
    record = _judge_record()
    for path in store.glob("*.json") if store.is_dir() else []:
        try:
            if _dt.date.fromisoformat(path.stem) < tuesday:
                continue
            rec = record.load(path)
        except (ValueError, record.RecordError):
            continue
        if rec.get("kind") == "pass":
            return True
    return False


@dataclasses.dataclass
class Systemd:
    """`systemctl --user` for the two units; tests stand a fake runner in."""
    run: Runner = subprocess.run
    binary: str | None = dataclasses.field(default_factory=lambda: shutil.which("systemctl"))

    def _call(self, *args: str) -> str | None:
        if self.binary is None:
            return None
        try:
            proc = self.run([self.binary, "--user", *args], capture_output=True, text=True, encoding="utf-8",
                            timeout=60, check=False)
        except (OSError, subprocess.TimeoutExpired):
            return None
        return (proc.stdout or "").strip()

    def running(self, unit: str) -> bool:
        return self._call("is-active", unit) in _RUNNING

    def started_at(self, unit: str) -> float | None:
        """When the unit last left `inactive` (epoch seconds), or None when it never has."""
        out = self._call("show", unit, "-p", "InactiveExitTimestamp", "--value", "--timestamp=unix") or ""
        try:
            return float(out.lstrip("@")) if out.startswith("@") else None
        except ValueError:
            return None

    def start(self, unit: str) -> bool:
        return self._call("start", "--no-block", unit) is not None

    def on_ac(self) -> bool:
        """Mains power, as the units' `ConditionACPower=true` reads it (`systemd-ac-power`); True when it
        can't say. On battery the fix can't start, so D9 doesn't hold parked work for it."""
        binary = shutil.which("systemd-ac-power")
        if binary is None:
            return True
        try:
            return self.run([binary], capture_output=True, timeout=30, check=False).returncode == 0
        except (OSError, subprocess.TimeoutExpired):
            return True


def lock_free(path: pathlib.Path | None = None) -> bool:
    lock = try_lock(path or cron_lock_path())
    if lock is None:
        return False
    lock.close()
    return True


def hand_auto_alive() -> bool:
    """A `judge-review --auto` run still going that no unit started (a daytime run by hand, D7)."""
    state = auto_run.read()
    return bool(state) and not state.get("finished") and auto_run.alive(state)


@dataclasses.dataclass
class Parked:
    running: int   # released, unfinished sessions whose background run is busy, or in an API error's backoff
    pending: int   # waiting records, and ones the CLI stopped (limit, API error) that may resume now
    limit_until: _dt.datetime | None   # the latest reset still ahead, when a limit holds


def parked_state(records: _t.Sequence[dict], agents: _t.Sequence[dict], now: _dt.datetime,
                 home: pathlib.Path | None = None) -> Parked:
    by_session = {a.get("sessionId"): a for a in agents}
    running = pending = 0
    holds: list[_dt.datetime] = []
    for rec, action, _ in park.plan(records, agents):
        pending += action in ("start", "release", "restart")
    for rec in records:
        if park.waiting(rec) or rec.get("finished") or not rec["session"] or not rec.get("releases"):
            continue
        live = by_session.get(rec["session"])
        if live is not None and live.get("kind") == "background" and live.get("status") == "busy":
            running += 1
            continue
        if live is not None and live.get("kind") != "background":
            continue   # its window is open: his
        stop = park.limit_stop(rec["session"], home)
        if stop is None:
            continue   # finished its turn: merged, or waiting on him
        lifts = stop.lifts + park.RESET_GRACE
        if now < lifts:
            if stop.limit:
                holds.append(lifts)
            else:   # an API error's backoff holds only its own session, and counts as work going on, so
                running += 1   # the fix or the weekly pass doesn't start as if parked work were done
            continue
        if park.out_of_resumes(rec, stop, now) is None:   # out of resumes: stalled, the console shows it
            pending += 1
    return Parked(running, pending, max(holds) if holds else None)


def started_by_day(rec: dict, tz: _dt.tzinfo | None = None) -> bool:
    """`tz`: the clock the night is read on (the tick's `now`'s); the machine's when None."""
    started = park.run_started(rec)
    return started is not None and not is_night(started.astimezone(tz))


def _weekly_runs(tuesday: _dt.date, stamp: float | None, folder: pathlib.Path,
                 tz: _dt.tzinfo | None = None) -> int:
    """Runs of the weekly pass since Tuesday's night began, as distinct `InactiveExitTimestamp`s seen
    (`night/weekly.json`)."""
    path = folder / "weekly.json"
    try:
        seen = json.loads(path.read_text(encoding="utf-8"))
    except (OSError, ValueError):
        seen = {}
    runs = list(seen.get("runs") or []) if seen.get("week") == tuesday.isoformat() else []
    begin = _dt.datetime.combine(tuesday, _dt.time(NIGHT_START), tzinfo=tz).astimezone().timestamp()
    if stamp is not None and stamp >= begin and stamp not in runs:
        runs.append(stamp)
        folder.mkdir(parents=True, exist_ok=True)
        write_json_atomic(path, {"week": tuesday.isoformat(), "runs": runs})
    return len(runs)


def _tidy(out: _t.TextIO, run: Runner) -> None:
    """What `park-release.service` did before its release: stop merged sessions, remove merged worktrees."""
    park.finish(run=run, out=out)
    try:   # `pixi run prune-worktrees --remove`, without a second pixi
        run([sys.executable, str(REPO / "scripts" / "prune_worktrees.py"), "--remove"], cwd=REPO, check=False,
            timeout=600)
    except (OSError, subprocess.TimeoutExpired) as e:
        print(f"night: prune-worktrees failed: {e}", file=out)


def tick(now: _dt.datetime | None = None, *, systemd: Systemd | None = None, run: Runner = subprocess.run,
         out: _t.TextIO = sys.stdout, folder: pathlib.Path | None = None, parked_folder: pathlib.Path | None = None,
         store: pathlib.Path | None = None, home: pathlib.Path | None = None,
         cron_lock: pathlib.Path | None = None, tidy: _t.Callable[[_t.TextIO, Runner], None] = _tidy) -> str:
    """One tick. Returns what it did, one word (`day`, `weekly`, `wait-weekly`, `limit`, `parked`,
    `wait-parked`, `fix`, `wait`, `done`, `no-agents`), and prints a line saying why."""
    # an aware `now` keeps its zone (a test's clock); a naive one or none is the machine's
    now = now if now is not None and now.tzinfo is not None else (now or _dt.datetime.now()).astimezone()
    systemd = systemd or Systemd(run=run)
    folder = folder or night_dir()
    agents = park.background_agents(run)
    if agents is None:
        print("night: can't read `claude agents --json`; nothing started", file=out)
        return "no-agents"
    records = park.load(parked_folder)

    def say(word: str, why: str) -> str:
        print(f"{now:%a %H:%M} night: {why}", file=out)
        return word

    if not is_night(now):
        went: list[str] = []
        busy = parked_state(records, agents, now, home).running
        park.resume_limited(parked_folder, run=run, out=out, now=now, home=home, limit=max(0, MAX_PARKED - busy),
                            which=lambda r: started_by_day(r, now.tzinfo), went=went)
        return say("day", f"day: resumed {len(went)} session(s) started by day" if went else
                   "day: night work waits for 20:00")

    night = evening(now)
    marker = folder / f"{night.isoformat()}.json"
    if not marker.exists():
        tidy(out, run)
        folder.mkdir(parents=True, exist_ok=True)
        write_json_atomic(marker, {"tidied": now.isoformat(timespec="seconds")})
        records = park.load(parked_folder)   # the tidy marks merged ones finished

    begin = night_start(now).timestamp()
    tuesday = last_tuesday(night)
    weekly_running = systemd.running(WEEKLY_UNIT)
    weekly_stamp = systemd.started_at(WEEKLY_UNIT)
    weekly_runs = _weekly_runs(tuesday, weekly_stamp, folder, now.tzinfo)
    weekly_due = not weekly_done(tuesday, store)
    weekly_may_start = (weekly_due and not weekly_running and weekly_runs < MAX_WEEKLY_RUNS
                        and not (weekly_stamp is not None and weekly_stamp >= begin))
    state = parked_state(records, agents, now, home)
    fix_stamp = systemd.started_at(FIX_UNIT)
    fix_ran = fix_stamp is not None and fix_stamp >= begin
    # D9: from 00:45 parked work neither starts nor holds the fix, until the fix has run tonight (on
    # battery the fix can't start, so parked work isn't held for it)
    fix_turn = fix_first(now) and not (fix_ran and not systemd.running(FIX_UNIT)) and systemd.on_ac()
    if state.limit_until is not None:   # anything started now would stop on it (a pass would use up a run)
        return say("limit", f"usage limit until {state.limit_until.astimezone(now.tzinfo):%H:%M}; nothing starts")
    if weekly_due and night != tuesday:   # D6: overdue, first
        if weekly_running:
            return say("wait-weekly", "the overdue weekly pass is running; nothing else starts")
        if weekly_may_start:   # it goes first: a held lock makes the night wait, not parked work start
            if not lock_free(cron_lock):
                return say("wait-weekly", "the overdue weekly pass waits for the cron lock; nothing else starts")
            if systemd.start(WEEKLY_UNIT):
                return say("weekly", f"started the overdue weekly pass (Tuesday {tuesday}, run {weekly_runs + 1})")
    none_started = False
    if state.pending and not weekly_running and not fix_turn:
        slots = MAX_PARKED - state.running
        if slots <= 0:
            return say("wait-parked", f"{state.running} parked session(s) running, {state.pending} waiting their turn")
        went: list[str] = []
        refused = park.resume_limited(parked_folder, run=run, out=out, now=now, home=home, limit=slots, went=went)
        if not refused and len(went) < slots:   # the service refusing one start refuses them all
            park.release(parked_folder, run=run, out=out, limit=slots - len(went), went=went, home=home)
        if went or state.running:
            return say("parked", f"started {len(went)} parked session(s); {state.running} were running")
        none_started = True   # no parked work is going on, so it doesn't hold what comes after it (D3)
    if (state.running or state.pending) and not fix_turn and not none_started:
        return say("wait-parked", f"{state.running} parked session(s) running, {state.pending} waiting")
    done = ("parked work done" if not (state.running or state.pending) else
            f"no parked session would start ({state.pending} waiting)" if none_started else
            f"past {FIX_START:%H:%M}, parked work no longer holds the fix ({state.running} running, {state.pending} waiting)")

    if weekly_running:
        return say("wait", "the weekly pass is running")
    if weekly_may_start and lock_free(cron_lock) and systemd.start(WEEKLY_UNIT):
        return say("weekly", f"{done}: started the weekly pass (run {weekly_runs + 1} this week)")
    if fix_ran:
        return say("done", "the fix window already ran tonight" if not systemd.running(FIX_UNIT)
                   else "the fix window is running")
    if hand_auto_alive():
        return say("wait", "a `judge-review --auto` run started by hand is still going")
    if not lock_free(cron_lock):
        return say("wait", "another cron pass holds the lock")
    if systemd.start(FIX_UNIT):
        return say("fix", f"{done}: started the nightly fix window")
    return say("wait", "couldn't start the nightly fix window (no systemctl?)")


def upkeep(out: _t.TextIO = sys.stdout, run: Runner = run_tree) -> bool:
    """The fix PRs' GitHub upkeep (`scripts/judge/auto_fix.py --upkeep`: `rerun_held`, then arming the
    green ones), in its own process so that a hung `gh`, the network or an import error costs this tick
    one line, not the tick. `run_tree`: a timeout kills the `gh` it started too, which would otherwise
    hold the output pipe open. True when it ran through."""
    try:
        done = run([sys.executable, str(REPO / "scripts" / "judge" / "auto_fix.py"), "--upkeep"], cwd=REPO,
                   text=True, encoding="utf-8", timeout=UPKEEP_TIMEOUT)
    except (OSError, subprocess.SubprocessError) as e:
        print(f"night: upkeep failed: {e}", file=out)
        return False
    for line in (done.stdout or "").splitlines():
        if line.strip():
            print(f"night: {line.strip()}", file=out)
    if done.returncode != 0:
        tail = (done.stderr or "").strip().splitlines()[-1:] or [f"exit {done.returncode}"]
        print(f"night: upkeep failed: {tail[0]}", file=out)
    return done.returncode == 0


def main(argv: _t.Sequence[str] | None = None) -> int:
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.parse_args(argv)
    upkeep()   # every tick, before the lock: a release by hand doesn't hold the PRs' upkeep
    lock = try_lock(park.parked_dir() / ".lock")   # a release, resume or finish by hand: next tick
    if lock is None:
        print("night: a release, resume or finish is running; next tick")
        return 0
    with lock:
        tick()
    return 0


if __name__ == "__main__":
    sys.exit(main())
