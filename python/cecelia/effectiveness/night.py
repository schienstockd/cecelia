"""`pixi run night` — the night scheduler's tick: what runs next, every 15 minutes (`night.timer`).

One 5-hour usage window is shared by the parked sessions (`park.py`) and the nightly fix window
(`scripts/judge/cron_pass.sh`). Started on their own clocks they raced for it. So one goes first: parked
work on weeknights, the fix at the weekend (docs/todo/NIGHT_SCHEDULER_PLAN.md D10):

- **Every tick**, day or night, limit or not: the fix PRs' GitHub upkeep (`upkeep`: re-run their held
  CI jobs, set green ones to merge on their own). It only calls `gh`, so it spends no usage. And a copy of a
  parked session still listed after its stop is stopped again (`park.stop_copies`). `main` first saves which
  sessions are open (`open_sessions.save`), for after a reboot, and closes those the maintainer is done with
  (`close_done`).

- **Night** (20:00 to the 06:00 cut-off, D4):
  1. the first tick tidies (`park.finish`, then `prune-worktrees --remove`);
  2. while a usage limit holds (any session of this machine was refused by the 5-hour one, or a released
     session by any, and the reset has not passed),
     nothing starts; an API error holds only its own session (`park.ERROR_BACKOFF`);
  3. parked work: up to `MAX_PARKED` sessions run at once (D1); sessions the limit or an API error stopped
     first, then waiting records, oldest parked first (D5, D8);
  4. once none is running or can start, the nightly fix, once a night, not while a hand-started `--auto` run
     is alive (D7). Parked work that turns up while it runs starts beside it.
- **Weekend** (`is_weekend`: Saturday 20:00 to Monday 06:00, Sunday's day included): the fix goes first, and again
  after a run the usage limit or its deadline ended (`goes_again`). While it runs no parked session starts;
  when it has nothing left to do, parked work gets the time.
- **Day**: only sessions whose run started by day (an ask run at once, a release by hand) are
  resumed after a limit, as `park-resume.timer` did all day; night work waits for 20:00 (D5).

The fix is a systemd unit (`nightly-fix.service`), started with `systemctl --user start --no-block`, and only
while the cron lock (`cron/.lock`, held by `cron_pass.sh`) is free. A run is what `cron_pass.sh` stamps once it
has that lock (`night/runs-fix`), not systemd's `InactiveExitTimestamp`: systemd forgets an idle unit and its times. A
start that never becomes a run (the lock was taken, the unit failed first) is tried `MAX_STARTS` times a
night, then the rest of the night goes on without it. On battery it isn't started (`ConditionACPower`
would skip it), so its turn doesn't hold parked work.

The first tick after the cut-off with the fix not running writes the night's `summary` to its file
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

from cecelia.effectiveness import auto_run, open_sessions, park
from cecelia.effectiveness.park import CUTOFF, NIGHT_START, is_weekend
from cecelia.effectiveness.proc_tree import run_tree
from cecelia.effectiveness.state import expired_dir, saved_patch, state_dir, try_lock
from cecelia.utils.atomic_io import write_json_atomic

#: D1: parked sessions running at once.
MAX_PARKED = 4
#: At the weekend, how long after a fix run's start the next one may: one that was cut short with work left (an
#: hour, so a monthly or weekly limit, which no 5-hour reset lifts, isn't met every tick), and any other.
FIX_RETRY, FIX_AGAIN = _dt.timedelta(hours=1), _dt.timedelta(hours=5)
#: How long the fix PRs' upkeep may take before the tick gives up on it (one GraphQL read, a few re-runs).
UPKEEP_TIMEOUT = 300
#: Starts of the fix a night, runs or not: one that never gets the lock must not take every tick.
MAX_STARTS = 3
FIX_UNIT = "nightly-fix.service"
#: The file `cron_pass.sh` appends a run's epoch second to, once it holds the lock.
RUN_FILE = "runs-fix"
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
    return now.hour >= NIGHT_START or now.hour < CUTOFF or is_weekend(now)


def evening(now: _dt.datetime) -> _dt.date:
    """The date the night began: 02:00 on the 19th belongs to the night of the 18th, and the whole weekend is
    Saturday's night."""
    if is_weekend(now):
        return now.date() - _dt.timedelta(days=(now.weekday() - 5) % 7)
    return (now - _dt.timedelta(hours=12)).date()


def last_night(today: _dt.date) -> _dt.date:
    """The evening of the night that ended on the morning of `today`: Monday's is Saturday's."""
    return evening(_dt.datetime.combine(today, _dt.time(CUTOFF - 1)))


def night_start(now: _dt.datetime) -> _dt.datetime:
    return begins(evening(now), now.tzinfo)


def begins(night: _dt.date, tz: _dt.tzinfo | None) -> _dt.datetime:
    """20:00 on the evening `night`, on the clock `tz` (the machine's when None)."""
    return _dt.datetime.combine(night, _dt.time(NIGHT_START), tzinfo=tz).astimezone(tz)


def goes_again(last_run: float, now: _dt.datetime) -> bool:
    """Whether the weekend's fix starts again after the run stamped `last_run` (epoch seconds): `FIX_RETRY` after
    its start when the usage limit or its deadline cut it short, else (nothing left, or too many PRs waiting)
    `FIX_AGAIN` after it."""
    auto = auto_run.read()
    started = auto_run.parse_time(auto.get("started"))
    cut_short = started is not None and started.timestamp() >= last_run and auto.get("end") in (
        auto_run.USAGE_LIMIT, auto_run.PAST_DEADLINE)
    return now.timestamp() - last_run >= (FIX_RETRY if cut_short else FIX_AGAIN).total_seconds()


def judge_script(name: str) -> _t.Any:
    """`scripts/judge/<name>.py`, loaded by path: the judge's scripts are not a package."""
    spec = importlib.util.spec_from_file_location(f"judge_{name}", REPO / "scripts" / "judge" / f"{name}.py")
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def prune_script() -> _t.Any:
    """`scripts/prune_worktrees.py`, loaded by path once: what holds a worktree, and the checked patch kept of one that
    goes."""
    spec = importlib.util.spec_from_file_location("_prune_worktrees", REPO / "scripts" / "prune_worktrees.py")
    prune = sys.modules.setdefault(spec.name, importlib.util.module_from_spec(spec))   # its dataclasses look it up
    if not hasattr(prune, "pids_under"):
        spec.loader.exec_module(prune)
    return prune


@dataclasses.dataclass
class Systemd:
    """`systemctl --user` for the fix's unit; tests stand a fake runner in."""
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
        """Mains power, as the unit's `ConditionACPower=true` reads it (`systemd-ac-power`); True when it
        can't say. On battery the fix can't start, so at the weekend it doesn't hold parked work."""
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
    """Between the cut-off and 20:00, Sunday's too: one started by hand that day doesn't wait for Monday 20:00.
    `tz`: the clock the hours are read on (the tick's `now`'s); the machine's when None."""
    started = park.run_started(rec)
    return started is not None and CUTOFF <= started.astimezone(tz).hour < NIGHT_START


def runs_since(begin: float, folder: pathlib.Path) -> list[float]:
    """The fix's runs from `begin` on (epoch seconds): the stamps `cron_pass.sh` wrote on getting the lock."""
    try:
        lines = (folder / RUN_FILE).read_text(encoding="utf-8").split()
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
        return judge_script("review").queue_size()
    except Exception as e:  # noqa: BLE001 — a summary without the number beats a tick that dies
        print(f"night: can't read the fix queue: {type(e).__name__}: {e}", file=sys.stderr)
        return None


def _sessions(state: dict, runs: _t.Sequence[float], begin: float) -> dict[str, int]:
    """The fix sessions of the night so far, by the run they were in: `state`'s (the night file's), and the latest
    run's from `auto_run.json`, which each run starts over."""
    auto = auto_run.read()
    started = auto_run.parse_time(auto.get("started"))
    counted = dict(state.get("sessions") or {})
    if started is not None and started.timestamp() >= (runs[-1] if runs else begin):
        counted[str(auto["started"])] = int(auto.get("done") or 0)
    return counted


def summarise(night: _dt.date, tz: _dt.tzinfo | None, *, folder: pathlib.Path, parked: int) -> dict:
    """What the night of `night` did, for the morning line: its runs, the fix sessions, what still waits,
    `why`: how the last fix run ended, or the last thing the scheduler said when none started, and `gave_way`:
    whether no fix ran because parked work had the night."""
    begin = begins(night, tz).timestamp()
    state, runs = _read_night(folder, night), runs_since(begin, folder)
    auto = auto_run.read()
    started = auto_run.parse_time(auto.get("started"))
    ours = started is not None and started.timestamp() >= begin
    return {"fix_runs": len(runs),
            "fix_sessions": sum(_sessions(state, runs, begin).values()),
            "queued": _queued(), "parked_waiting": parked,
            "why": (auto.get("end") if ours else None) or state.get("last"),
            "gave_way": not runs and bool(state.get("gave_way")),
            "saved": saved_since(begin)}


def saved_since(begin: float) -> list[str]:
    """The worktrees with old unsaved work removed since `begin` (epoch seconds), each saved as a patch, whose first
    line is the worktree's path (`prune_worktrees.save_patch`)."""
    tail = saved_patch("*", "????-??-??").name
    new = [p for p in expired_dir().glob(tail) if p.stat().st_mtime >= begin]
    gone = [p for p in new if not pathlib.Path(p.read_bytes().split(b"\n", 1)[0].decode("utf-8", "replace")).is_dir()]
    return sorted(p.name[:-len(tail) + 1] for p in gone)   # one whose removal failed is still there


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
         home: pathlib.Path | None = None, cron_lock: pathlib.Path | None = None,
         tidy: _t.Callable[[_t.TextIO, Runner], None] = _tidy) -> str:
    """One tick. Returns what it did, one word (`day`, `limit`, `parked`, `wait-parked`, `fix`, `wait`,
    `done`, `no-agents`), and prints a line saying why."""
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
    fix_settled = False

    def say(word: str, why: str) -> str:
        print(f"{now:%a %H:%M} night: {why}", file=out)
        # what held the fix, for the summary: nothing said once it ran, or can't, is a cause
        if is_night(now) and not fix_settled:
            _note(folder, evening(now), last=why)
        return word

    if not is_night(now):
        ended = last_night(now.date())
        state = _read_night(folder, ended)   # no file: the scheduler never ran, and the console says so
        if state and "summary" not in state and not systemd.running(FIX_UNIT):
            _note(folder, ended, summary=summarise(ended, now.tzinfo, folder=folder,
                                                   parked=parked_state(records, agents, now, home).pending))
        went: list[str] = []
        busy = parked_state(records, agents, now, home).running
        park.resume_limited(parked_folder, run=run, out=out, now=now, home=home, limit=max(0, MAX_PARKED - busy),
                            which=lambda r: started_by_day(r, now.tzinfo), went=went)
        return say("day", f"day: resumed {len(went)} session(s) started by day" if went else
                   f"day: night work waits for {park.release_when(now)}")

    night = evening(now)
    if not _read_night(folder, night):
        tidy(out, run)
        _note(folder, night, tidied=now.isoformat(timespec="seconds"))
        records = park.load(parked_folder)   # the tidy marks merged ones finished

    begin = night_start(now).timestamp()
    starts = dict(_read_night(folder, night).get("starts") or {})

    def start(unit: str) -> bool:
        if not systemd.start(unit):
            return False
        starts[unit] = starts.get(unit, 0) + 1
        _note(folder, night, starts=starts)
        return True

    state = parked_state(records, agents, now, home)
    on_ac = systemd.on_ac()
    fix_running = systemd.running(FIX_UNIT)
    fix_runs = runs_since(begin, folder)
    # each start that got the lock stamped a run
    given_up = not fix_running and starts.get(FIX_UNIT, 0) - len(fix_runs) >= MAX_STARTS
    weekend = is_weekend(now)
    due = (on_ac and not fix_running and not given_up
           and (not fix_runs or (weekend and goes_again(fix_runs[-1], now))))
    fix_settled = not due and not fix_running
    if fix_settled and not fix_runs:   # the tick goes on to parked work without saying these
        _note(folder, night, last=f"the fix window never got going in {MAX_STARTS} starts" if given_up else "on battery")

    def fix_turn() -> str:
        if fix_running:
            return say("done", "the fix window is running")
        _note(folder, night, gave_way=False)
        if hand_auto_alive():
            return say("wait", "a `judge-review --auto` run started by hand is still going")
        if not lock_free(cron_lock):
            return say("wait", "another cron pass holds the lock")
        # the next run starts `auto_run.json` over
        _note(folder, night, sessions=_sessions(_read_night(folder, night), fix_runs, begin))
        if start(FIX_UNIT):
            return say("fix", f"started the nightly fix window ({state.running} parked running, "
                              f"{state.pending} waiting)")
        return say("wait", "couldn't start the nightly fix window (no systemctl?)")

    resets = park.limit_resets(now - park.RESET_GRACE, home)
    # the 5-hour limit is the seat's: any session's refusal holds the night. A weekly one holds it only from a
    # released session (`parked_state`): it can be one model's, with a reset days off.
    holds = [until for until in (state.limit_until, *(r + park.RESET_GRACE for r in resets)) if until and until > now]
    if holds:   # anything started now would stop on it
        return say("limit", f"usage limit until {max(holds).astimezone(now.tzinfo):%H:%M}; nothing starts")
    if weekend and (fix_running or due):
        return fix_turn()
    if due and not weekend and (state.pending or state.running):
        _note(folder, night, gave_way=True)   # until the fix's own turn comes (`fix_turn`)
    if state.pending:
        slots = MAX_PARKED - state.running
        if slots <= 0:
            return say("wait-parked", f"{state.running} parked session(s) running, {state.pending} waiting their turn")
        went: list[str] = []
        refused = park.resume_limited(parked_folder, run=run, out=out, now=now, home=home, limit=slots, went=went)
        if not refused and len(went) < slots:   # the service refusing one start refuses them all
            park.release(parked_folder, run=run, out=out, limit=slots - len(went), went=went, home=home)
        if went or state.running:
            return say("parked", f"started {len(went)} parked session(s); {state.running} were running")
    if state.running:
        return say("wait-parked", f"{state.running} parked session(s) running, {state.pending} waiting")
    if fix_running or due:   # nothing parked is left, or none of it would start
        return fix_turn()
    return say("done", f"parked work done; the fix window {'already ran' if fix_runs else 'could not start'} tonight")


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
    try:   # first, so that a crash or reboot during a slow tick still finds the list
        open_sessions.save()
    except Exception as e:  # noqa: BLE001 — an unreadable session file must not cost the tick
        print(f"night: can't save the open sessions: {type(e).__name__}: {e}")
    upkeep()   # every tick, before the lock: a release by hand doesn't hold the PRs' upkeep
    lock = try_lock(park.parked_dir() / ".lock")   # a release, resume or finish by hand: next tick
    if lock is None:
        print("night: a release, resume or finish is running; next tick")
        return 0
    with lock:
        try:   # before the tick, which skips a parked session whose window is open
            from cecelia.effectiveness.close_done import close_done  # noqa: PLC0415 — it reads the work list, which imports this module
            close_done()
        except Exception as e:  # noqa: BLE001 — as above
            print(f"night: can't close the finished sessions: {type(e).__name__}: {e}")
        tick()
    return 0


if __name__ == "__main__":
    sys.exit(main())
