"""`pixi run night` — the night scheduler's tick: what runs next, every 15 minutes (`night.timer`).

One 5-hour usage window is shared by the parked sessions (`park.py`), the weekly judge pass and the
nightly fix window (`scripts/judge/cron_pass.sh`). Started on their own clocks they raced: the
parked sessions took every window and the fix started on a spent one. So the fix gets one reserved
turn a night, on a fresh window (docs/todo/NIGHT_SCHEDULER_PLAN.md; the turn: JUDGE_BACKLOG_PLAN.md D8):

- **Every tick**, day or night, limit or not: the fix PRs' GitHub upkeep (`upkeep`: re-run their held
  CI jobs, set green ones to merge on their own). It only calls `gh`, so it spends no usage. And a copy of a
  parked session still listed after its stop is stopped again (`park.stop_copies`).

- **Night** (20:00 to the 06:00 cut-off, D4):
  1. the first tick tidies (`park.finish`, then `prune-worktrees --remove`);
  2. while a usage limit holds (any session of this machine was refused by the 5-hour one, or a released
     session by any, and the reset has not passed),
     nothing starts; an API error holds only its own session (`park.ERROR_BACKOFF`);
  3. the fix's turn: from the first limit reset after 20:00 (`turn_start`; 00:45 when none is known)
     the nightly fix goes, once a night, not while a hand-started `--auto` run is alive (D7). The turn
     ends when the fix is done, or after `TURN` (5 h, `turn_ends`). During it no parked session starts;
     those running carry on, and so does a fix still going when it ends;
  4. after the turn, a weekly pass not done since Tuesday, if it can be done by the cut-off: while it runs
     nothing else starts;
  5. before and after the turn, parked work: up to `MAX_PARKED` sessions run at once (D1); sessions the
     limit or an API error stopped first, then waiting records, oldest parked first (D5, D8).
- **Day**: only sessions whose run started by day (an ask run at once, a release by hand) are
  resumed after a limit, as `park-resume.timer` did all day; night work waits for 20:00 (D5).

The weekly pass and the fix are their systemd units (`weekly-judge.service`, `nightly-fix.service`),
started with `systemctl --user start --no-block`, and only while the cron lock (`cron/.lock`, held
by `cron_pass.sh`) is free. A run is what `cron_pass.sh` stamps once it has that lock (`night/runs-pass`,
`night/runs-fix`), not systemd's `InactiveExitTimestamp`: systemd forgets an idle unit and its times. A
start that never becomes a run (the lock was taken, the unit failed first) is tried `MAX_STARTS` times a
night, then the rest of the night goes on without it. On battery neither is started (`ConditionACPower`
would skip it), so neither holds parked work.

The first tick after the cut-off with neither unit running writes the night's `summary` to its file
(`night/<evening>.json`), which `judge_staleness.night_warning` turns into the console's morning line.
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
#: The fix's turn on a night with no known limit reset (`turn_start`), and how long it is reserved (from when: `turn_ends`).
FIX_START = _dt.time(0, 45)
TURN = _dt.timedelta(hours=5)
#: What a weekly pass takes: none starts later than this before the cut-off, so it leaves the morning its usage.
WEEKLY_TAKES = _dt.timedelta(hours=4)
#: How far before 20:00 a limit's reset still says when the next ones come: two windows.
RESETS_BACK = 2 * park.WINDOW
#: How long the fix PRs' upkeep may take before the tick gives up on it (one GraphQL read, a few re-runs).
UPKEEP_TIMEOUT = 300
#: The weekly pass: the most runs a week, so a pass failing on something other than the limit stops
#: being retried (its failure is on the status issue).
MAX_WEEKLY_RUNS = 3
#: Starts of one unit a night, runs or not: one that never gets the lock must not take every tick.
MAX_STARTS = 3
WEEKLY_UNIT, FIX_UNIT = "weekly-judge.service", "nightly-fix.service"
#: unit → the file `cron_pass.sh` appends a run's epoch second to, once it holds the lock.
RUN_FILES = {WEEKLY_UNIT: "runs-pass", FIX_UNIT: "runs-fix"}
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


def evening(now: _dt.datetime) -> _dt.date:
    """The date the night began: 02:00 on the 19th belongs to the night of the 18th."""
    return (now - _dt.timedelta(hours=12)).date()


def night_start(now: _dt.datetime) -> _dt.datetime:
    return begins(evening(now), now.tzinfo)


def begins(night: _dt.date, tz: _dt.tzinfo | None) -> _dt.datetime:
    """20:00 on the evening `night`, on the clock `tz` (the machine's when None)."""
    return _dt.datetime.combine(night, _dt.time(NIGHT_START), tzinfo=tz).astimezone(tz)


def turn_start(night: _dt.date, tz: _dt.tzinfo | None, resets: _t.Sequence[_dt.datetime]) -> _dt.datetime:
    """When the fix's turn starts on the night of `night`: the first limit reset after 20:00, so it has a
    whole window. `resets`: the known ones (`park.limit_resets`). Windows follow each other every 5 h while
    the seat is in use, so one reset gives the others: a refusal at 01:24 that lifts at 05:10 says the window
    opened at 00:10, and one that lifted at 19:10 says 00:10 comes next, before anything is refused tonight.
    The first reset known after 20:00 counts, else the last before it. None known: `FIX_START`."""
    begin = begins(night, tz)
    known = next((r for r in resets if r >= begin), resets[-1] if resets else None)
    if known is None:
        return _dt.datetime.combine(night + _dt.timedelta(days=1), FIX_START, tzinfo=tz).astimezone(tz)
    return (begin + (known - begin) % park.WINDOW).astimezone(tz)


def turn_ends(turn: _dt.datetime, run: _dt.datetime | None, resets: _t.Sequence[_dt.datetime],
              now: _dt.datetime) -> _dt.datetime:
    """When the turn is over even if the fix isn't: `TURN` after the fix started, or after the next reset when
    that came within half a turn: it started late in a window (the turn's start was worked out, and the seat had
    been idle), so most of what it gets comes after the reset. While no fix has run, `TURN` after the turn or the last limit that held it back: a fix that can't
    start doesn't hold parked work all night."""
    if run is None:
        return max([turn, *(r for r in resets if turn <= r <= now)]) + TURN
    return next((r for r in resets if run < r < run + TURN / 2), run) + TURN


def last_tuesday(night: _dt.date) -> _dt.date:
    """The newest Tuesday on or before the night's evening: the night the weekly pass belongs to."""
    return night - _dt.timedelta(days=(night.weekday() - 1) % 7)


def _judge_script(name: str) -> _t.Any:
    """`scripts/judge/<name>.py`, loaded by path: the judge's scripts are not a package. `record` is the one
    reader of run records (it validates them)."""
    spec = importlib.util.spec_from_file_location(f"judge_{name}", REPO / "scripts" / "judge" / f"{name}.py")
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def weekly_done(tuesday: _dt.date, store: pathlib.Path | None = None) -> bool:
    """A valid pass record dated on or after `tuesday`, read as `record.pass_records` reads them
    (`record.load` validates; failures and files that don't validate don't count). A record is named
    by the UTC date its pass started, which from 20:00 to 06:00 Sydney time is the evening's date."""
    store = store or judge_store()
    record = _judge_script("record")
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

    def start(self, unit: str) -> bool:
        return self._call("start", "--no-block", unit) is not None

    def on_ac(self) -> bool:
        """Mains power, as the units' `ConditionACPower=true` reads it (`systemd-ac-power`); True when it
        can't say. On battery the fix can't start, so its turn doesn't hold parked work."""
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
            else:   # an API error's backoff holds only its own session, which keeps its place among
                running += 1   # the `MAX_PARKED`
            continue
        if park.out_of_resumes(rec, stop, now) is None:   # out of resumes: stalled, the console shows it
            pending += 1
    return Parked(running, pending, max(holds) if holds else None)


def started_by_day(rec: dict, tz: _dt.tzinfo | None = None) -> bool:
    """`tz`: the clock the night is read on (the tick's `now`'s); the machine's when None."""
    started = park.run_started(rec)
    return started is not None and not is_night(started.astimezone(tz))


def runs_since(unit: str, begin: float, folder: pathlib.Path) -> list[float]:
    """The unit's runs from `begin` on (epoch seconds): the stamps `cron_pass.sh` wrote on getting the lock."""
    try:
        lines = (folder / RUN_FILES[unit]).read_text(encoding="utf-8").split()
    except OSError:
        return []
    return [float(x) for x in lines if x.isdigit() and float(x) >= begin]


def _read_night(folder: pathlib.Path, night: _dt.date) -> dict:
    return auto_run.read(folder / f"{night.isoformat()}.json")


def _note(folder: pathlib.Path, night: _dt.date, **fields: _t.Any) -> None:
    folder.mkdir(parents=True, exist_ok=True)
    write_json_atomic(folder / f"{night.isoformat()}.json", {**_read_night(folder, night), **fields})


def _queued() -> int | None:
    """The fix sessions waiting (`review.queue_size`), or None when that can't be read."""
    try:
        return _judge_script("review").queue_size()
    except Exception as e:  # noqa: BLE001 — a summary without the number beats a tick that dies
        print(f"night: can't read the fix queue: {type(e).__name__}: {e}", file=sys.stderr)
        return None


def summarise(night: _dt.date, tz: _dt.tzinfo | None, *, folder: pathlib.Path, store: pathlib.Path | None,
              parked: int) -> dict:
    """What the night of `night` did, for the morning line: its runs, the fix sessions, what still waits,
    and `why`: how the fix run ended, or the last thing the scheduler said when none started."""
    begin = begins(night, tz).timestamp()
    auto = auto_run.read()
    started = auto_run.parse_time(auto.get("started"))
    ours = started is not None and started.timestamp() >= begin
    return {"pass_recorded": weekly_done(last_tuesday(night), store),
            "pass_runs": len(runs_since(WEEKLY_UNIT, begin, folder)),
            "fix_runs": len(runs_since(FIX_UNIT, begin, folder)),
            "fix_sessions": int(auto.get("done") or 0) if ours else 0,
            "queued": _queued(), "parked_waiting": parked,
            "why": (auto.get("end") if ours else None) or _read_night(folder, night).get("last")}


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
    park.stop_copies(parked_folder, run=run)   # before every return below: a copy works beside its session
    records = park.load(parked_folder)
    after_turn = False

    def say(word: str, why: str) -> str:
        print(f"{now:%a %H:%M} night: {why}", file=out)
        # what held the fix, for the summary: what runs after its turn is a result of that, not a cause
        if is_night(now) and not after_turn:
            _note(folder, evening(now), last=why)
        return word

    if not is_night(now):
        last_night = now.date() - _dt.timedelta(days=1)
        state = _read_night(folder, last_night)   # no file: the scheduler never ran, and the console says so
        if state and "summary" not in state and not systemd.running(WEEKLY_UNIT) and not systemd.running(FIX_UNIT):
            _note(folder, last_night, summary=summarise(last_night, now.tzinfo, folder=folder, store=store,
                                                        parked=parked_state(records, agents, now, home).pending))
        went: list[str] = []
        busy = parked_state(records, agents, now, home).running
        park.resume_limited(parked_folder, run=run, out=out, now=now, home=home, limit=max(0, MAX_PARKED - busy),
                            which=lambda r: started_by_day(r, now.tzinfo), went=went)
        return say("day", f"day: resumed {len(went)} session(s) started by day" if went else
                   "day: night work waits for 20:00")

    night = evening(now)
    if not _read_night(folder, night):
        tidy(out, run)
        _note(folder, night, tidied=now.isoformat(timespec="seconds"))
        records = park.load(parked_folder)   # the tidy marks merged ones finished

    begin = night_start(now).timestamp()
    tuesday = last_tuesday(night)
    weekly_running = systemd.running(WEEKLY_UNIT)
    weekly_runs = len(runs_since(WEEKLY_UNIT, begins(tuesday, now.tzinfo).timestamp(), folder))
    weekly_due = not weekly_done(tuesday, store)
    starts = dict(_read_night(folder, night).get("starts") or {})

    def start(unit: str) -> bool:
        if not systemd.start(unit):
            return False
        starts[unit] = starts.get(unit, 0) + 1
        _note(folder, night, starts=starts)
        return True

    weekly_may_start = (weekly_due and not weekly_running and weekly_runs < MAX_WEEKLY_RUNS
                        and not runs_since(WEEKLY_UNIT, begin, folder) and starts.get(WEEKLY_UNIT, 0) < MAX_STARTS)
    state = parked_state(records, agents, now, home)
    on_ac = systemd.on_ac()
    fix_running = systemd.running(FIX_UNIT)
    fix_runs = runs_since(FIX_UNIT, begin, folder)
    fix_ran = fix_running or bool(fix_runs)
    fix_given_up = not fix_ran and starts.get(FIX_UNIT, 0) >= MAX_STARTS
    resets = park.limit_resets(begins(night, now.tzinfo) - RESETS_BACK, home)
    turn = turn_start(night, now.tzinfo, resets)
    fix_run = _dt.datetime.fromtimestamp(fix_runs[0], _dt.timezone.utc) if fix_runs else None
    spent = now >= turn_ends(turn, fix_run, resets, now)
    # on battery the fix can't start, so its turn holds nothing
    in_turn = now >= turn and on_ac and not fix_given_up and not spent and (fix_running or not fix_ran)
    after_turn = now >= turn and not in_turn
    if now >= turn and not fix_ran:   # the tick goes on to parked work without saying these
        if fix_given_up:
            _note(folder, night, last=f"the fix window never got going in {MAX_STARTS} starts")
        elif not on_ac:
            _note(folder, night, last="on battery")
    # the 5-hour limit is the seat's: any session's refusal holds the night. A weekly one holds it only from a
    # released session (`parked_state`): it can be one model's, with a reset days off.
    holds = [until for until in (state.limit_until, *(r + park.RESET_GRACE for r in resets)) if until and until > now]
    if holds:   # anything started now would stop on it (a pass would use up a run)
        return say("limit", f"usage limit until {max(holds).astimezone(now.tzinfo):%H:%M}; nothing starts")
    if in_turn:
        if fix_running:
            return say("done", "the fix window is running")
        if weekly_running:
            return say("wait", "the weekly pass is running")
        if hand_auto_alive():
            return say("wait", "a `judge-review --auto` run started by hand is still going")
        if not lock_free(cron_lock):
            return say("wait", "another cron pass holds the lock")
        if start(FIX_UNIT):
            return say("fix", f"the fix's turn (from {turn:%H:%M}): started the nightly fix window "
                              f"({state.running} parked running, {state.pending} waiting)")
        return say("wait", "couldn't start the nightly fix window (no systemctl?)")
    if after_turn and weekly_due and (weekly_running or on_ac):   # until its last run a week, then the night goes on
        if weekly_running:
            return say("wait-weekly", "the weekly pass is running; nothing else starts")
        if weekly_may_start and not fix_running and _dt.datetime.combine(
                night + _dt.timedelta(days=1), _dt.time(CUTOFF), tzinfo=now.tzinfo) - now >= WEEKLY_TAKES:
            if not lock_free(cron_lock):
                return say("wait-weekly", "the weekly pass waits for the cron lock; nothing else starts")
            if start(WEEKLY_UNIT):
                return say("weekly", f"started the weekly pass (Tuesday {tuesday}, run {weekly_runs + 1})")
    if state.pending and not weekly_running:
        slots = MAX_PARKED - state.running
        if slots <= 0:
            return say("wait-parked", f"{state.running} parked session(s) running, {state.pending} waiting their turn")
        went: list[str] = []
        refused = park.resume_limited(parked_folder, run=run, out=out, now=now, home=home, limit=slots, went=went)
        if not refused and len(went) < slots:   # the service refusing one start refuses them all
            park.release(parked_folder, run=run, out=out, limit=slots - len(went), went=went, home=home)
        if went or state.running:
            return say("parked", f"started {len(went)} parked session(s); {state.running} were running")
    if state.running or state.pending:
        return say("wait-parked", f"{state.running} parked session(s) running, {state.pending} waiting")
    if after_turn:
        return say("done", f"parked work done; the fix window {'already ran' if fix_ran else 'could not start'} tonight")
    return say("wait", f"parked work done; the fix's turn starts at {turn:%H:%M}")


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
