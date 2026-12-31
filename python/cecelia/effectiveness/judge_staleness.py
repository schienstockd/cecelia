"""What the recital console says above its list: `main` fails CI, last night did no work, or the repo's coherence slipped.

Each reads a file another process wrote beside the effectiveness log: `main`'s newest CI runs (`scripts/judge/main_ci.py`),
the night scheduler's summary (`night.summarise`) and the month's coherence counts (`scripts/judge/coherence.py --monthly`). They warn, never block. Design:
docs/ai-assist/WEEKLY_JUDGE.md.
"""
from __future__ import annotations

import datetime as _dt
import json
import pathlib

from cecelia.effectiveness.night import last_night

#: How long a month's coherence jump stays on the console: once read, it is work or it isn't.
COHERENCE_DAYS = 7


#: By these local hours the night's file, then its summary (a fix run can go on past 06:00), must be there.
FILE_BY, SUMMARY_BY = 7, 12


def night_warning(folder: pathlib.Path, now: _dt.datetime) -> str | None:
    """One line when last night did no work it had, removed old unsaved work, or left no trace (`night.summarise` writes the summary).
    None on a machine whose night scheduler never ran, on a weeknight whose fix gave way to parked work, and on
    Sunday, when Saturday's night is still going (`park.is_weekend`)."""
    if not any(folder.glob("????-??-??.json")):
        return None
    if now.weekday() == 6:
        return None
    night = last_night(now.date())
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
    if not s.get("fix_sessions") and s.get("queued") != 0 and not s.get("gave_way"):
        queued = "an unknown number" if s.get("queued") is None else s["queued"]
        said.append(f"no fix session ran, {queued} queued" + (f" ({s['why']})" if s.get("why") else ""))
    if said and s.get("parked_waiting"):
        said.append(f"{s['parked_waiting']} parked waiting")
    if saved := s.get("saved"):
        said.append(f"old worktrees removed, saved in expired/: {', '.join(saved)}")
    return "Last night: " + "; ".join(said) if said else None


def coherence_warning(path: pathlib.Path, today: _dt.date) -> str | None:
    """One line when this month's counts jumped (`coherence.jumps`), for `COHERENCE_DAYS` after they were taken."""
    try:
        month = json.loads(path.read_text(encoding="utf-8"))
        age = (today - _dt.date.fromisoformat(month["date"])).days
        rose = [f"{name} {was} to {now}" for name, (was, now) in sorted(month["rose"].items())]
    except (OSError, ValueError, KeyError, TypeError, AttributeError):
        return None
    return f"Coherence, up on last month: {', '.join(rose)}" if rose and 0 <= age < COHERENCE_DAYS else None


#: `main_ci.json` older than this says nothing: the night scheduler is off, and `main` has moved on.
MAIN_STALE = _dt.timedelta(hours=3)


def main_warning(path: pathlib.Path, now: _dt.datetime) -> str | None:
    """One line when the newest push or nightly run on `main` failed (`scripts/judge/main_ci.py` reads them every 15 min)."""
    try:
        state = json.loads(path.read_text(encoding="utf-8"))
        if now.astimezone() - _dt.datetime.fromisoformat(state["checked"]) > MAIN_STALE:
            return None
        said = []
        for run in state["runs"].values():
            if not run["red"]:
                continue
            what = run["tests"] or run["jobs"]
            more = f" and {len(what) - 1} more" if len(what) > 1 else ""
            kind = ("nightly macOS run of " if run["event"] == "schedule" else "") + run["sha"][:9]
            said.append(f"{what[0]}{more} ({kind})")
    except (OSError, ValueError, KeyError, TypeError, AttributeError, IndexError):
        return None
    return f"main fails CI: {'; '.join(said)}" if said else None


class JudgeWarning:
    """The warnings for a long-running console, `main`'s first: recomputed when one of the files is written
    or the hour changes, so a console left open for days drops an old line without a restart."""

    def __init__(self, folder: pathlib.Path, *, now=None):
        """`folder`: the one the effectiveness log is in."""
        self._night, self._coherence, self._main = folder / "night", folder / "coherence.json", folder / "main_ci.json"
        self._now = now or _dt.datetime.now   # the machine's clock
        self._key: tuple | None = None
        self._text: str | None = None

    def _signature(self, now: _dt.datetime) -> tuple:
        try:
            files = tuple(sorted((str(p), p.stat().st_mtime_ns, p.stat().st_size)
                                 for p in (*self._night.glob("*.json"), self._coherence, self._main) if p.exists()))
        except OSError:
            files = ()
        return now.date(), now.hour, files

    def get(self) -> str | None:
        now = self._now()
        key = self._signature(now)
        if key != self._key:
            lines = (main_warning(self._main, now), night_warning(self._night, now), coherence_warning(self._coherence, now.date()))
            self._key, self._text = key, " · ".join(x for x in lines if x) or None
        return self._text
