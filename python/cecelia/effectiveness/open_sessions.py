"""`pixi run pause` — which Claude Code sessions are open, saved so that they can be found again after a reboot.

Claude Code forgets its open sessions when the machine stops: `~/.claude/sessions/<pid>.json` belongs to a
process. The conversations stay on disk, so a list of ids is enough to open them again.

- `save` writes the live sessions to `state_dir()/open-sessions/<boot id>.json`: every tick of the night
  scheduler (`night.main`, every 15 min, day and night), and `pixi run pause`. One file per boot, so the
  empty machine after a reboot can't overwrite the list from before it. A save that finds nothing open
  writes nothing.
- `pause` (typed before a reboot) saves now and says what a reboot would interrupt (`interrupts`). For
  `PAUSE_HOLDS` after it a session that closes stays on the list: windows are closed by hand before a reboot.
- `reopen` brings one back as an idle background session, for `claude attach`: `Enter` on its row in the recital
  console (`work_view.py`). `a` there reopens all of them, and sends `go_on` to those the reboot cut off.
- `before_reboot` reads them back: each session open when an earlier boot was last saved, and not seen since. One
  opened again, even if closed after, is dealt with. `pixi run pause -- --list` prints them with the command
  that opens each. Neither sends anything to a session.

A record: `session` (id), `name`, `cwd` (the launch folder, where a resume must start), `model`, `kind`
(`window` / `background`), `last_seen`, `cut` (what a reboot would have interrupted then, "" for nothing). A resume doesn't keep a window's model, so `open_command` passes it.

Needs `/proc`, as `claude_sessions.live_sessions` does; elsewhere nothing is saved.
"""
from __future__ import annotations

import argparse
import datetime as _dt
import pathlib
import shlex
import subprocess
import sys
import typing as _t

from cecelia.effectiveness import auto_run, park
from cecelia.effectiveness.claude_sessions import (Session, calling_session, live_sessions,
                                                   session_file_meta, session_model, session_transcripts)
from cecelia.effectiveness.state import state_dir
from cecelia.utils.atomic_io import write_json_atomic

#: How long after `pause` a closed session stays on the list. Then the reboot didn't happen.
PAUSE_HOLDS = _dt.timedelta(hours=12)
#: How long a session nobody opened again is listed, and its boot's file kept.
KEEP = _dt.timedelta(days=14)
WORKING = "working"
_PROC = pathlib.Path("/proc")


def open_dir() -> pathlib.Path:
    return state_dir() / "open-sessions"


def boot_id(proc: pathlib.Path = _PROC) -> str | None:
    """The kernel's id of this boot; None where there is none (not Linux)."""
    try:
        return (proc / "sys/kernel/random/boot_id").read_text(encoding="utf-8").strip() or None
    except OSError:
        return None


def _read(path: pathlib.Path) -> dict:
    data = auto_run.read(path)
    return data if isinstance(data.get("sessions"), list) else {}


def _record(s: Session, now: str, home: pathlib.Path | None, caller: str | None) -> dict | None:
    """The session's record; None for one that can't be opened again: no transcript yet, the fix run's own
    agent, or a session file that can't be read."""
    if s.auto or not s.readable or not session_transcripts(s.session_id, home):
        return None
    cwd = (session_file_meta(s.session_id, home) or {}).get("cwd") or s.cwd
    return {"session": s.session_id, "name": s.name, "cwd": cwd,
            "model": session_model(s.session_id, home),
            "kind": "background" if s.bg else "window", "last_seen": now, "cut": _cut(s, caller)}


def save(*, pausing: bool = False, now: _dt.datetime | None = None, folder: pathlib.Path | None = None,
         home: pathlib.Path | None = None, proc: pathlib.Path = _PROC) -> list[dict] | None:
    """Save the sessions open now and return them; None where they can't be listed."""
    boot, live = boot_id(proc), live_sessions(home, proc)
    if boot is None or live is None:
        return None
    folder, now = folder or open_dir(), now or _dt.datetime.now().astimezone()
    stamp = now.isoformat(timespec="seconds")
    caller = calling_session(home, proc)
    records = [r for r in (_record(s, stamp, home, caller) for s in live) if r]
    if not records:
        return []
    path = folder / f"{boot}.json"
    old = _read(path)
    paused = stamp if pausing else old.get("paused_at")
    since = auto_run.parse_time(paused)
    ids = {r["session"] for r in records}
    kept = []
    if not pausing and since is not None and now - since < PAUSE_HOLDS:
        kept = [r for r in old["sessions"] if r["session"] not in ids]
    folder.mkdir(parents=True, exist_ok=True)
    write_json_atomic(path, {"saved_at": stamp, "paused_at": paused, "sessions": [*records, *kept],
                             "seen": sorted(ids | set(old.get("seen") or []))}, indent=1)
    for other in folder.glob("*.json"):
        saved = auto_run.parse_time(_read(other).get("saved_at"))
        if saved is not None and now - saved > KEEP:
            other.unlink(missing_ok=True)
    return records


def before_reboot(*, now: _dt.datetime | None = None, folder: pathlib.Path | None = None,
                  home: pathlib.Path | None = None, proc: pathlib.Path = _PROC) -> list[dict]:
    """The sessions open before the last reboot (or an earlier one) and not opened since, newest boot first."""
    boot, live = boot_id(proc), live_sessions(home, proc)
    if boot is None or live is None:
        return []
    folder, now = folder or open_dir(), now or _dt.datetime.now().astimezone()
    dealt = {s.session_id for s in live} | set(_read(folder / f"{boot}.json").get("seen") or [])
    boots = []
    for path in folder.glob("*.json"):
        data = _read(path)
        saved = auto_run.parse_time(data.get("saved_at"))
        if path.stem != boot and saved is not None and now - saved <= KEEP:
            boots.append((saved, data))
    out: list[dict] = []
    for _, data in sorted(boots, key=lambda b: b[0], reverse=True):
        # without its transcript (Claude Code removes old ones) there is nothing to open
        out += [r for r in data["sessions"] if r["session"] not in dealt and session_transcripts(r["session"], home)]
        dealt |= set(data.get("seen") or [])
    return out


def _cut(s: Session, caller: str | None = None) -> str:
    """What the session is doing that a reboot would cut off, "" for nothing. `caller`: the session `pause` was
    typed in, busy only with that."""
    if s.recital:
        return "a recital is running"
    if s.session_id == caller:
        return ""
    return {"busy": WORKING, "shell": "a background command is running"}.get(s.status, "")


def interrupts(live: _t.Iterable[Session], caller: str | None = None) -> list[tuple[str, str]]:
    """(session name, what it is doing) for each session a reboot would cut off."""
    return [(s.name, what) for s in live if (what := _cut(s, caller))]


def cut_off(rec: dict, home: pathlib.Path | None = None) -> str:
    """What the reboot cut off in the session, "" for nothing. The transcript says whether a turn was (`park.mid_turn`):
    the last save is up to 15 min older. Only the save knows of a background command."""
    said, turn = rec.get("cut") or "", park.mid_turn(rec["session"], home)
    return WORKING if turn else "" if turn is False and said == WORKING else said


def go_on(rec: dict, home: pathlib.Path | None = None) -> str:
    """What a session the reboot cut off is told, "" for one that was idle, or that only had a command running
    beside a question (`asks`, from `work.before_reboot`): that one waits for the answer."""
    cut = cut_off(rec, home)
    if not cut or (cut != WORKING and rec.get("asks")):
        return ""
    return (f"The computer was rebooted. When this session last ran: {cut}. Background commands, monitors and "
            "timers it had are gone, and so is what was in /tmp. Check where things stand, then go on where you left off, with the "
            "same instructions as before. This approves nothing you had asked about. If nothing was left to do, say so and stop.")


def open_command(rec: dict) -> str:
    """The shell line that opens the session in a terminal, on the model it had."""
    model = f" --model {shlex.quote(rec['model'])}" if rec.get("model") else ""
    return f"cd {shlex.quote(rec['cwd'])} && claude --resume {rec['session']}{model}"


def reopen(rec: dict, claude: str, message: str = "", *, run: _t.Callable[..., subprocess.CompletedProcess] = subprocess.run,
           home: pathlib.Path | None = None, proc: pathlib.Path = _PROC) -> str | None:
    """Bring the session back in the background, idle, or at work on `message`; None once `claude attach` can open it,
    else why not. One that runs again since the list was read is left alone: a second resume makes a copy."""
    sid = rec["session"]
    live = live_sessions(home, proc)
    if live is None:
        return "can't tell whether it is open already"
    now = next((s for s in live if s.session_id == sid), None)
    if now is not None:
        return None if now.bg else "it is open in a window again"
    argv = [claude, "--bg", "--resume", sid, *park.model_flags(sid, home), *([message] if message else [])]
    try:
        short, why = park.start_background(argv, rec.get("cwd") or None, run=run, home=home)
    except park.ServiceRefused:
        return f"{park.REFUSED_WHY}; restart it: {park.RESTART_SERVICE}"
    if short is None:
        return why or "claude did not start it"
    if not sid.startswith(short):
        gone = park.stop_run(short, claude, run)
        return f"that started a copy ({short}), " + ("which is stopped again" if gone else f"still running: claude stop {short}")
    return None


def pause(out: _t.TextIO | None = None, **where: _t.Any) -> int:
    out = out or sys.stdout
    records = save(pausing=True, **where)
    if records is None:
        print("pause: can't list the open sessions here (needs /proc)", file=out)
        return 1
    background = sum(r["kind"] == "background" for r in records)
    print(f"saved {len(records)} open sessions: {len(records) - background} in windows, {background} in the background",
          file=out)
    paths = {k: v for k, v in where.items() if k in ("home", "proc")}
    cut = interrupts(live_sessions(**paths) or [], calling_session(**paths))
    line = auto_run.status_line(proc=where.get("proc", _PROC))
    if line and line[0] == "running":
        cut.append(("night fix", line[1]))
    if cut:
        print(f"a reboot now would interrupt {len(cut)}:", file=out)
        for name, what in cut:
            print(f"  {name}: {what}", file=out)
    else:
        print("nothing is running: you can reboot", file=out)
    print("afterwards: pixi run pause -- --list", file=out)
    return 0


def show(out: _t.TextIO | None = None, **where: _t.Any) -> int:
    out = out or sys.stdout
    records = before_reboot(**where)
    if not records:
        print("no session from before a reboot is waiting", file=out)
    for r in records:
        seen = auto_run.parse_time(r.get("last_seen"))
        print(f"{r['name']}  ({r['kind']}, last seen {seen:%a %d %b %H:%M})\n  {open_command(r)}" if seen else
              f"{r['name']}  ({r['kind']})\n  {open_command(r)}", file=out)
    return 0


def main(argv: _t.Sequence[str] | None = None) -> int:
    ap = argparse.ArgumentParser(prog="pixi run pause", description=__doc__.splitlines()[0])
    ap.add_argument("--list", action="store_true", help="the sessions from before the reboot, and how to open each")
    return show() if ap.parse_args(argv).list else pause()


if __name__ == "__main__":
    sys.exit(main())
