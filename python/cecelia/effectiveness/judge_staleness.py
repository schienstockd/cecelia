"""Is the weekly judge still running? The warning the recital console shows when it isn't.

The weekly pass writes one run record per pass to `judge-runs/` beside the effectiveness log
(`scripts/judge/record.py`). A stopped timer or a pass that keeps failing is otherwise silent, so
the console says so; so is a pass whose issue mirror or status comment failed on `gh`, and a backlog
that grew two passes in a row: candidates waiting for the judge, with the limit that held most of them
(the sweep's dollar budget or the mutation reruns' time budget).
It warns, never blocks. Design: docs/ai-assist/WEEKLY_JUDGE.md.
"""
from __future__ import annotations

import datetime as _dt
import json
import pathlib

from .log import default_log_path

#: The pass runs weekly; two days' slack covers a late timer or a rerun the next morning.
CADENCE_DAYS = 7
SLACK_DAYS = 2
#: Passes in a row the backlog must grow before the console says so: one can be a busy week.
BACKLOG_GROWTH_PASSES = 2
#: How an `unjudged` bug's `why` opens when a budget held it (`scripts/judge/bugs.py` writes them), and
#: the knob that budget is. Both open with these words, so the warning can name the one that binds,
#: not one fixed knob that may have had money left over.
WAIT_SWEEP = "waiting for the judge"
WAIT_RERUN = "waiting for a mutation rerun"
_KNOBS = ((WAIT_RERUN, "a mutation rerun", "RERUN_BUDGET_S"), (WAIT_SWEEP, "the sweep budget", "SWEEP_USD"))


def judge_store(log_path: pathlib.Path | None = None) -> pathlib.Path:
    """Where run records live: `judge-runs/` beside the effectiveness log. The one definition."""
    return (log_path or default_log_path()).parent / "judge-runs"


def judge_record_warning(store: pathlib.Path | None = None, *, today: _dt.date | None = None,
                        cadence_days: int = CADENCE_DAYS) -> str | None:
    """One line to show, or None when the newest record is recent and passed.

    No store at all is silent: the judge was never set up here, which is not a regression.
    """
    store = store or judge_store()
    dated = []
    for path in store.glob("*.json") if store.is_dir() else []:
        try:
            dated.append((_dt.date.fromisoformat(path.stem), path))
        except ValueError:
            continue
    if not dated:
        return None
    newest, path = max(dated)
    today = today or _dt.datetime.now(_dt.timezone.utc).date()
    age = (today - newest).days
    try:
        record = json.loads(path.read_text(encoding="utf-8"))
    except (OSError, ValueError):
        record = {}
    if age > cadence_days + SLACK_DAYS:
        return f"Weekly judge: no run record for {age} days (newest {newest}); is the timer running?"
    if record.get("kind") == "failure":
        return f"Weekly judge: the {newest} pass failed; see {path}"
    # a pass whose sweep or rules judge failed still records, but its week wasn't judged
    steps = sorted((record.get("run") or {}).get("failed") or {})
    if steps:
        return f"Weekly judge: the {newest} pass ran, but its {' and '.join(steps)} judge failed; see {path}"
    # the issue layout: a gh failure leaves the pass good but GitHub behind it
    gh = [what for what, key in (("issue mirror", "issues"), ("status comment", "status_comment"))
          if isinstance((record.get("run") or {}).get(key), dict) and "error" in record["run"][key]]
    if gh:
        return f"Weekly judge: the {newest} pass ran, but its {' and '.join(gh)} failed; see {path}"
    return backlog_warning([p for _, p in sorted(dated)])


#: By these local hours the night's file, then its summary (a fix run can go on past 06:00), must be there.
FILE_BY, SUMMARY_BY = 7, 12


def night_warning(folder: pathlib.Path, now: _dt.datetime) -> str | None:
    """One line when last night did no work it had, or left no trace (`night.summarise` writes the summary).
    None on a machine whose night scheduler never ran."""
    if not any(folder.glob("????-??-??.json")):
        return None
    night = now.date() - _dt.timedelta(days=1)
    path = folder / f"{night.isoformat()}.json"
    if not path.is_file():
        return "Last night: the night scheduler never ran; is night.timer on?" if now.hour >= FILE_BY else None
    try:
        s = json.loads(path.read_text(encoding="utf-8")).get("summary")
    except (OSError, ValueError, AttributeError):
        s = None
    if not isinstance(s, dict):
        return ("Last night: no summary written; see journalctl --user -u night.service"
                if now.hour >= SUMMARY_BY else None)
    said = []
    if not s.get("pass_recorded"):
        said.append(f"the weekly pass left no record ({s.get('pass_runs') or 0} runs)")
    if not s.get("fix_sessions") and s.get("queued") != 0:
        queued = "an unknown number" if s.get("queued") is None else s["queued"]
        said.append(f"no fix session ran, {queued} queued" + (f" ({s['why']})" if s.get("why") else ""))
    if not said:
        return None
    if s.get("parked_waiting"):
        said.append(f"{s['parked_waiting']} parked waiting")
    return "Last night: " + "; ".join(said)


class JudgeWarning:
    """The warning for a long-running console, last night's line first (`night_warning`): recomputed when a
    run record or a night file is written or the hour changes, so a later good pass clears an old failure without a restart. Checking costs a
    directory listing; the records are only re-read when that changes."""

    def __init__(self, store: pathlib.Path, *, today=None, now=None):
        self._store, self._today = store, today or (lambda: _dt.datetime.now(_dt.timezone.utc).date())
        self._night, self._now = store.parent / "night", now or _dt.datetime.now   # the machine's clock
        self._key: tuple | None = None
        self._text: str | None = None

    def _signature(self) -> tuple:
        try:
            files = tuple(sorted((str(p), p.stat().st_mtime_ns) for d in (self._store, self._night)
                                 for p in d.glob("*.json")))
        except OSError:
            files = ()
        now = self._now()
        return self._today(), now.date(), now.hour, files

    def get(self) -> str | None:
        key = self._signature()
        if key != self._key:
            lines = (night_warning(self._night, self._now()), judge_record_warning(self._store, today=key[0]))
            self._key, self._text = key, " · ".join(x for x in lines if x) or None
        return self._text


def backlog(bugs: list[dict]) -> int:
    """A pass's backlog: candidates waiting for the judge (`unjudged`), what the sweep budget or the
    mutation reruns' time budget didn't reach (`held_by` says which). The one definition;
    `scripts/judge/record.py` reports it."""
    return sum(b.get("status") == "unjudged" for b in bugs)


def _pass_bugs(path: pathlib.Path) -> list[dict] | None:
    """A pass record's bugs; None for a failure record or an unreadable file."""
    try:
        record = json.loads(path.read_text(encoding="utf-8"))
    except (OSError, ValueError):
        return None
    if record.get("kind") != "pass":
        return None
    return record.get("bugs") or []


def _backlog(path: pathlib.Path) -> int | None:
    """A pass record's backlog; None for a failure record or an unreadable file."""
    bugs = _pass_bugs(path)
    return None if bugs is None else backlog(bugs)


def held_by(bugs: list[dict]) -> str:
    """What held a pass's backlog, the biggest first: `104 wait for a mutation rerun (raise
    RERUN_BUDGET_S …)`. Bugs no budget held (a failed judge, no verdict, nothing to mutate) are named
    as such: raising a budget won't move them."""
    whys = [str(b.get("why") or "") for b in bugs if b.get("status") == "unjudged"]
    parts = []
    for prefix, what, knob in _KNOBS:
        n = sum(w.startswith(prefix) for w in whys)
        if n:
            parts.append((n, f"{n} wait for {what} (raise {knob} in scripts/judge/bugs.py)"))
    other = len(whys) - sum(n for n, _ in parts)
    if other:
        parts.append((other, f"{other} no budget holds (judge failed, no verdict or nothing to mutate: see the record)"))
    return "; ".join(text for _, text in sorted(parts, key=lambda p: -p[0]))


def backlog_warning(paths: list[pathlib.Path], *, passes: int = BACKLOG_GROWTH_PASSES) -> str | None:
    """One line when the backlog grew in each of the last `passes` pass records (oldest first), else
    None: a budget no longer covers the inflow, and a person should decide whether to raise it. The
    line names the budget that held the newest pass's backlog (`held_by`), not a fixed one."""
    recent = paths[-4 * (passes + 1):]   # a failure record in between is skipped, not a reset
    records = [b for b in map(_pass_bugs, recent) if b is not None][-(passes + 1):]
    counts = [backlog(b) for b in records]
    if len(counts) <= passes or any(b <= a for a, b in zip(counts, counts[1:])):
        return None
    return (f"Weekly judge: the backlog grew {passes} passes in a row ({' → '.join(map(str, counts))} waiting "
            f"for the judge): {held_by(records[-1])}")
