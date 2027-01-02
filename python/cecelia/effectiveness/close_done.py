"""Close the sessions the maintainer is done with. A session never ends by itself, so finished ones pile up as open windows.

Two things say "done" (`why_done`):

- **"Merge when green"**, typed in the session, or "auto-merge" (`MERGE_WORDS`): over once a PR of the session has merged
  into `main` since anything was last typed there, and none of its PRs is open.
- **`! pixi run park`**: the window is no longer needed, and the release at 20:00 skips a session whose window is open.

It is closed once it has sat idle for `IDLE_FOR`. Not one that works or waits for a command, asks something (a parked one
may: the release tells it to go on), stopped on a usage limit, set itself a timer in the last week, or is on hold in the
work list. After one that `pixi run judge-review` opened, its queue shows the next card and waits for a key.

Closing is SIGTERM to the `claude` process: it ends as on `/exit`, the terminal is back at its shell, and
`claude --resume <id>` opens the conversation again. Text typed but not sent is lost: nothing outside the window shows it.

`end_session` is the same end said by hand, on any session, whatever it is doing: `d` on its row in the work list
(`work_view`). The rules above are what a script may decide alone; the maintainer needs none of them.

Runs in every tick of the night scheduler (`night.main`), day and night. `pixi run close-done` prints what it would close.
"""
from __future__ import annotations

import argparse
import datetime as _dt
import json
import os
import pathlib
import re
import signal
import subprocess
import sys
import time
import typing as _t

from cecelia.effectiveness import park, work
from cecelia.effectiveness.auto_run import parse_time
from cecelia.effectiveness.claude_cli import resolve_claude_bin
from cecelia.effectiveness.claude_sessions import (Session, live_sessions, local_command, proc_start,
                                                   session_file_meta, session_transcripts, typed_by_a_person)
from cecelia.effectiveness.git_context import merged_prs_since, origin_slug, pr_url_state, recent_prs
from cecelia.effectiveness.request_block import split_prompt

#: How long a session that is done stays open: time to read its last reply.
IDLE_FOR = _dt.timedelta(hours=3)
#: What the maintainer types when the merge is the end of the session ("merge when gren" too).
MERGE_WORDS = re.compile(r"\bmerge\b.{0,40}\b(?:when|once|if)\b.{0,20}\bgr\w{0,3}n\b|\bauto-?merge\b", re.I | re.S)
#: The call that makes a session go on later by itself, and how long such a timer lives at most. (`ScheduleWakeup` waits an
#: hour at most, less than `IDLE_FOR`.)
_TIMER, TIMER_LIVES = "CronCreate", _dt.timedelta(days=7)
#: How long a closed window's process may take to end (measured: 1.3 s).
CLOSE_WAIT = 15
_PROC = pathlib.Path("/proc")


class Told(_t.NamedTuple):
    """What a session's transcript says about being done."""
    merge: bool                      # the maintainer typed `MERGE_WORDS`
    typed: _dt.datetime | None       # when anything was last typed there, a release's prompt too
    prs: dict[str, tuple[str, int]]  # the PRs it worked with: URL → (repository, number)
    timer: _dt.datetime | None       # when it last set itself a timer


def read_told(transcript: pathlib.Path, released: _t.AbstractSet[str] = frozenset()) -> Told:
    """Read the whole transcript: the words can be far from its end. Lines are parsed only when they can matter.
    `released` (`park.released_texts`): what a release sent is stored like a typed prompt, and says "merge it when green" too."""
    merge, typed, prs, timer = False, None, {}, None
    with transcript.open(encoding="utf-8", errors="replace") as fh:
        for line in fh:
            if not ('"pr-link"' in line or '"type":"user"' in line or f'"name":"{_TIMER}"' in line):
                continue
            try:
                entry = json.loads(line)
            except ValueError:
                continue
            if not isinstance(entry, dict) or entry.get("isSidechain"):
                continue
            content = (entry.get("message") or {}).get("content")
            if entry.get("type") == "pr-link" and entry.get("prUrl"):
                prs[str(entry["prUrl"])] = (str(entry.get("prRepository") or ""), int(entry.get("prNumber") or 0))
            elif entry.get("type") == "assistant":
                if any(isinstance(c, dict) and c.get("name") == _TIMER for c in content or []):
                    timer = parse_time(entry.get("timestamp")) or timer
            elif typed_by_a_person(entry) and not local_command(entry):
                text = content if isinstance(content, str) else " ".join(
                    str(c.get("text") or "") for c in content if isinstance(c, dict))
                typed = parse_time(entry.get("timestamp")) or typed
                if " ".join(text.split()) not in released:   # `split_prompt` cuts one off the end of an ask, and pastes
                    merge = merge or bool(MERGE_WORDS.search(" ".join(split_prompt(content, released))))
    return Told(merge, typed, prs, timer)


def landed(told: Told, repo: str | None) -> list[int] | None:
    """The session's PRs that reached `main` since anything was last typed there, or None when one of its PRs is
    open or GitHub can't say. Asks GitHub: `prs_on_main` is only as new as the scheduler checkout's last fetch."""
    ours = {n for r, n in told.prs.values() if r == repo}
    opened = recent_prs(limit=200, state="open")
    merged = merged_prs_since(told.typed.date().isoformat(), limit=1000, fields="number,mergedAt,baseRefName")
    if opened is None or merged is None or ours & {p["number"] for p in opened}:
        return None
    if any(pr_url_state(url) not in ("MERGED", "CLOSED") for url, (r, _) in told.prs.items() if r != repo):
        return None
    return sorted(p["number"] for p in merged if p["number"] in ours and p.get("baseRefName") == "main"
                  and (parse_time(p.get("mergedAt")) or told.typed) > told.typed)


def why_done(s: Session, *, now: _dt.datetime, records: _t.Sequence[dict], notes: _t.Mapping[str, dict],
             repo: str | None, home: pathlib.Path | None = None) -> str | None:
    """Why this session can be closed now, or None."""
    meta = session_file_meta(s.session_id, home) or {}
    since = meta.get("statusUpdatedAt")
    if (not s.readable or s.status != "idle" or meta.get("status") != "idle" or s.auto
            or not isinstance(since, (int, float)) or now.timestamp() - since / 1000 < IDLE_FOR.total_seconds()):
        return None
    transcript = next(iter(session_transcripts(s.session_id, home)), None)
    if transcript is None or (notes.get(f"session-{s.session_id}") or {}).get("hold") \
            or park.limit_stop(s.session_id, home) is not None:
        return None
    told = read_told(transcript, park.released_texts(s.session_id))
    if told.typed is None or told.timer and now - told.timer < TIMER_LIVES:
        return None
    parked = next((r for r in records if r["session"] == s.session_id and park.waiting(r)), None)
    if parked is not None and not s.bg and (parse_time(parked.get("parked_at")) or told.typed) > told.typed:
        return "parked"
    if (not told.merge or parked is not None or park.questions(s.session_id, home)
            or any((notes.get(f"pr-{n}") or {}).get("hold") for r, n in told.prs.values() if r == repo)):
        return None
    prs = landed(told, repo)
    return "merged " + ", ".join(f"#{n}" for n in prs) if prs else None


def close_window(s: Session, home: pathlib.Path | None = None, proc: pathlib.Path = _PROC,
                 kill: _t.Callable[[int, int], None] = os.kill, *, busy: bool = False) -> bool:
    """End the window's `claude`: whether it has ended. Its session file is read again first: it may have been typed in,
    or its pid may be another program's by now. `busy` ends one mid-turn too — only for an end the maintainer
    asked for (`end_session`); the pid is still checked, so it can never be another program's."""
    meta = session_file_meta(s.session_id, home) or {}
    started = str(meta.get("procStart"))
    if meta.get("pid") != s.pid or proc_start(s.pid, proc) != started:
        return False
    if not busy and meta.get("status") != "idle":
        return False
    try:
        kill(s.pid, signal.SIGTERM)
    except OSError:
        return False
    deadline = time.monotonic() + CLOSE_WAIT
    while proc_start(s.pid, proc) == started:
        if time.monotonic() >= deadline:
            return False
        time.sleep(0.2)
    return True


class Ended(_t.NamedTuple):
    """What `end_session` did with the session."""
    stopped: bool   # nothing runs it any more
    how: str        # what happened to what ran it, for the line the console shows


def end_session(session_id: str, *, run: park.Runner = subprocess.run, home: pathlib.Path | None = None,
                proc: pathlib.Path = _PROC, kill: _t.Callable[[int, int], None] = os.kill,
                folder: pathlib.Path | None = None, parked: pathlib.Path | None = None) -> Ended:
    """End a session the maintainer is done with, whatever it is doing. Three things hold a session, and each
    would bring its row back on its own, so all three go: what runs it is stopped (a background run, a window
    mid-turn too), its park record is closed so no release or resume starts it again, and its work note says
    `FINISHED`, which no reading of it can undo. The conversation stays: `claude --resume <id>`.

    All of it happens or none of it: the record is closed and the end noted only once nothing runs the session —
    which includes where liveness cannot be read at all (no `/proc`) — so a `d` that could not stop it leaves
    everything as it was and its row on the list. A hidden row whose session can still act is the state this verb
    exists to end. `Ended.stopped` says which it was; `how` says what happened. The end lapses of itself if the
    session is brought back later (`work.follow_ends`)."""
    running = live_sessions(home, proc)
    live = next((s for s in running or () if s.session_id == session_id), None)
    if running is None:
        stopped, how = False, "could not tell what runs it"   # no `/proc` to read: macOS, Windows
    elif live is None:
        stopped, how = True, "nothing was running it"
    elif live.bg:
        claude = resolve_claude_bin()
        short = next((str(a["id"]) for a in park.background_agents(run) or () if a.get("id")
                      and a.get("sessionId") == session_id), None)
        stopped = bool(claude and short and park.stop_run(short, claude, run))
        how = "stopped its background run" if stopped else "its background run did not stop"
    else:
        stopped = close_window(live, home, proc, kill, busy=True)
        how = "closed its window" if stopped else "its window did not close"
    if stopped:
        park.unpark(session_id, parked)
        # to the microsecond: `follow_ends` weighs this against transcript times, which carry fractions of a
        # second, and a whole second rounded down would read the session's last word as said after the end
        work.save_note(f"session-{session_id}",
                       {work.FINISHED: _dt.datetime.now().astimezone().isoformat()}, folder)
    return Ended(stopped, how)


def close_done(*, dry: bool = False, out: _t.TextIO = sys.stdout, now: _dt.datetime | None = None,
               home: pathlib.Path | None = None, proc: pathlib.Path = _PROC,
               kill: _t.Callable[[int, int], None] = os.kill) -> int:
    """Close every session that is done; with `dry` only say which. How many it closed, or would."""
    now = now or _dt.datetime.now(_dt.timezone.utc)
    records, notes, repo, n = park.load(), work.load_notes(), origin_slug(), 0
    for s in live_sessions(home, proc) or []:
        why = why_done(s, now=now, records=records, notes=notes, repo=repo, home=home)
        if why is None:
            continue
        ended = dry or (work.stop_over(s.session_id, home=home) if s.bg else close_window(s, home, proc, kill))
        n += ended
        print(f"close-done: {'would close' if dry else 'closed' if ended else 'could not close'} {s.name} ({why}); "
              f"claude --resume {s.session_id}", file=out)
    return n


def main(argv: _t.Sequence[str] | None = None) -> int:
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("--now", action="store_true", help="close them; without it, only say which")
    args = ap.parse_args(argv)
    if not close_done(dry=not args.now):
        print("close-done: no open session is done")
    return 0


if __name__ == "__main__":
    sys.exit(main())
