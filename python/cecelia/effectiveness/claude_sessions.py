"""Live Claude Code sessions and the folder each one is working in.

Claude Code writes `~/.claude/sessions/<pid>.json` per running session (`sessionId`, `name`,
`status` busy/idle, `procStart`) and a transcript `~/.claude/projects/<slug>/<sessionId>.jsonl`
whose entries each carry the session's `cwd` at that moment. The session file's own `cwd` is the
launch folder and never changes, so a session launched from the workspace root that `cd`s into a
worktree is only found there through the transcript's recent `cwd`s (`Session.recent_cwds`).

Both are undocumented Claude Code formats. A file that exists but can't be read yields a session
with `cwd=None` and `readable=False`, so a format change shows up as a visible row rather than
silently dropping the session. Liveness needs `/proc` (a pid plus `procStart`, field 22 of
`/proc/<pid>/stat`, so a reused pid doesn't count); without it `live_sessions` returns None.

A headless `claude -p` run (the recital's reviewers) writes a session file too — `kind:
"interactive"` like a window, but `entrypoint: "sdk-cli"` where a terminal window has `"cli"` — and
is no one's window, so `sdk*` entrypoints are skipped, but for the fix agent `judge-review --auto`
runs (`from_auto_fix`): it works a worktree unattended, and the pane shows it as `auto-fix`.
Claude Code's daemon also keeps a `spare: true` background session warm for the next background
job (`kind: "bg"`): no transcript, no work, so it is skipped; a real background job is shown,
marked `bg` — it has no window, so closing the terminal that was showing it doesn't end it.

The transcript also carries Claude Code's recap — a `system` entry with `subtype: "away_summary"`,
written while the window sits unattended — which `latest_recap` reads — and the session's last
reply, which `ends_with_question` reads: a turn that ended on a question is waiting for the maintainer,
whatever still runs in the background.

How full a session's context is reaches only its statusline (`context_window.used_percentage` in
the JSON Claude Code pipes to it), so `scripts/statusline_badge.py` saves it per session
(`save_context`) to a cache folder of our own, never `~/.claude`, and the pane reads it back.

Consumers: the agents pane of `pixi run recital-console` and the in-use check of
`pixi run prune-worktrees`. Design: `docs/todo/AGENTS_PANE_PLAN.md`.
"""
from __future__ import annotations

import dataclasses
import json
import os
import pathlib
import re
import typing as _t

from cecelia.utils.atomic_io import write_json_atomic

#: How much of a transcript's end is read for its last `cwd`. A transcript can be hundreds of MB;
#: the newest entries are at the end, and every entry carries `cwd`.
TAIL_BYTES = 64 * 1024

#: How much of a transcript's end is searched for its recap. Wider than `TAIL_BYTES`: turns run
#: from background notifications after the recap can push it back a few hundred KB.
RECAP_TAIL_BYTES = 512 * 1024
#: How much of a transcript's end is searched for the model: one idle for days ends in bookkeeping entries.
MODEL_TAIL_BYTES = 8 * RECAP_TAIL_BYTES

#: The line a session ends on when it needs the maintainer (`park.RULES` and `CLAUDE.md` ask for it).
NEEDS_YOU = re.compile(r"^[\s>*_`-]*NEEDS YOU:[\s*_`]*(.+?)[\s*_`]*$", re.M)

#: Claude Code ends some recaps with this pointer to its own settings; noise in the pane.
RECAP_HINT = "(disable recaps in /config)"


@dataclasses.dataclass(frozen=True)
class Session:
    pid: int
    name: str
    status: str            # "busy" / "idle" as Claude Code writes it; "?" when unreadable
    cwd: str | None        # current working folder; None when unknown
    readable: bool = True
    session_id: str = ""
    recent_cwds: tuple[str, ...] = ()   # newest first, `cwd` included (`recent_cwds()`)
    recap: tuple[str, str] | None = None   # (timestamp, text) — `latest_recap()`
    said_at: str = ""                      # when either side last said something — `last_said_at()`
    context_pct: float | None = None       # % of the context window in use — `read_context()`
    asks: bool = False                     # its last reply ends on a question — `ends_with_question()`
    judge: bool = False                    # opened by `pixi run judge-review` — `from_judge_review()`
    recital: bool = False                  # `pixi run recital` runs under it — `running_recital()`
    auto: bool = False                     # `judge-review --auto`'s headless fix agent — `from_auto_fix()`
    bg: bool = False                       # a background job (`kind: "bg"`): the daemon keeps it, no window


def claude_home() -> pathlib.Path:
    """`$CLAUDE_CONFIG_DIR` when set (Claude Code keeps its state there instead), else `~/.claude`."""
    return pathlib.Path(os.environ.get("CLAUDE_CONFIG_DIR") or pathlib.Path.home() / ".claude")


#: `pixi run judge-review` runs this script, which opens each bug's session as its child `claude`.
JUDGE_REVIEW_SCRIPT = ("judge", "review.py")


def _parents(pid: int, proc: pathlib.Path, depth: int) -> _t.Iterator[int]:
    """The nearest `depth` parent pids, nearest first."""
    for _ in range(depth):
        try:
            stat = (proc / str(pid) / "stat").read_text(encoding="utf-8", errors="replace")
            pid = int(stat.rsplit(")", 1)[-1].split()[1])   # field 4, ppid
        except (OSError, ValueError, IndexError):
            return
        yield pid


def _parent_argvs(pid: int, proc: pathlib.Path, depth: int) -> _t.Iterator[list[str]]:
    """The argv of each of the nearest `depth` parent processes, nearest first."""
    for parent in _parents(pid, proc, depth):
        try:
            argv = (proc / str(parent) / "cmdline").read_bytes().split(b"\0")
        except OSError:
            return
        yield [a.decode("utf-8", "replace") for a in argv if a]


def _runs_judge_review(argv: _t.Sequence[str]) -> bool:
    return any(pathlib.PurePath(a).parts[-2:] == JUDGE_REVIEW_SCRIPT for a in argv)


def from_judge_review(pid: int, proc: pathlib.Path, depth: int = 3) -> bool:
    """Whether one of the session's nearest `depth` parent processes runs `scripts/judge/review.py`
    — a queue that resumes only once the maintainer has dealt with the session and closed it."""
    return any(_runs_judge_review(argv) for argv in _parent_argvs(pid, proc, depth))


def from_auto_fix(pid: int, proc: pathlib.Path, depth: int = 3) -> bool:
    """Whether the session's nearest `review.py`/`recital.py` ancestor (within `depth`) is
    `review.py --auto`: its fix agent. Not a recital reviewer under it, whose nearest one is
    `recital.py`. Looking past the direct parent keeps the fix agent when `claude` is a wrapper
    that forks the CLI rather than exec'ing it."""
    for argv in _parent_argvs(pid, proc, depth):
        if any(pathlib.PurePath(a).parts[-2:] == RECITAL_SCRIPT for a in argv):
            return False
        if _runs_judge_review(argv):
            return "--auto" in argv
    return False


#: `pixi run recital` runs this script; under a session it means the session is mid-commit.
RECITAL_SCRIPT = ("scripts", "recital.py")


def child_pids(proc: pathlib.Path) -> dict[int, list[int]]:
    """Every live pid's children, from field 4 (ppid) of each `/proc/<pid>/stat` — one pass,
    shared by every session's `running_recital`."""
    children: dict[int, list[int]] = {}
    for entry in proc.iterdir():
        if not entry.name.isdigit():
            continue
        try:
            stat = (entry / "stat").read_text(encoding="utf-8", errors="replace")
            children.setdefault(int(stat.rsplit(")", 1)[-1].split()[1]), []).append(int(entry.name))
        except (OSError, ValueError, IndexError):
            continue
    return children


def running_recital(pid: int, proc: pathlib.Path, children: dict[int, list[int]]) -> bool:
    """Whether any process under the session runs `scripts/recital.py` — its reviewers take
    minutes, so the pane says so rather than a bare `busy`."""
    todo = list(children.get(pid, ()))
    while todo:
        child = todo.pop()
        try:
            argv = (proc / str(child) / "cmdline").read_bytes().split(b"\0")
        except OSError:
            continue
        if any(pathlib.PurePath(a.decode("utf-8", "replace")).parts[-2:] == RECITAL_SCRIPT
               for a in argv if a):
            return True
        todo.extend(children.get(child, ()))
    return False


def proc_start(pid: int, proc: pathlib.Path) -> str | None:
    """Field 22 (start time in clock ticks) of `/proc/<pid>/stat`, or None if the pid is gone.

    The command name (field 2) is in parentheses and may contain spaces, so fields are counted
    from the last `)`; field 3 is the first one after it."""
    try:
        stat = (proc / str(pid) / "stat").read_text(encoding="utf-8", errors="replace")
    except OSError:
        return None
    rest = stat.rsplit(")", 1)[-1].split()
    return rest[19] if len(rest) > 19 else None


def _tail_entries(transcript: pathlib.Path, tail_bytes: int) -> _t.Iterator[dict]:
    """The transcript entries in its last `tail_bytes`, newest first."""
    with transcript.open("rb") as fh:
        size = fh.seek(0, 2)
        fh.seek(max(0, size - tail_bytes))
        lines = fh.read().split(b"\n")
    if size > tail_bytes:
        lines = lines[1:]   # the first line is cut mid-entry
    for raw in reversed(lines):
        try:
            entry = json.loads(raw)
        except ValueError:
            continue
        if isinstance(entry, dict):
            yield entry


def recent_cwds(transcript: pathlib.Path, tail_bytes: int = TAIL_BYTES) -> tuple[str, ...]:
    """The distinct `cwd`s of the transcript's last `tail_bytes`, newest first.

    Newest alone isn't enough: the shell can be reset to the launch folder (the workspace root,
    no checkout) between commands while the session is still working in a worktree, so a caller
    that wants the worktree takes the newest one inside a checkout."""
    out: list[str] = []
    for entry in _tail_entries(transcript, tail_bytes):
        cwd = entry.get("cwd")
        if isinstance(cwd, str) and cwd and cwd not in out:
            out.append(cwd)
    return tuple(out)


def session_title(transcript: pathlib.Path, tail_bytes: int = RECAP_TAIL_BYTES) -> str:
    """The title Claude Code last gave the conversation, "" before it has one. It repeats it as the transcript
    grows."""
    return next((str(e["aiTitle"]) for e in _tail_entries(transcript, tail_bytes)
                 if e.get("type") == "ai-title" and e.get("aiTitle")), "")


def transcript_stamp(transcript: pathlib.Path, tail_bytes: int = TAIL_BYTES) -> dict[str, str]:
    """`{model, version}` of the transcript's newest assistant entry (unknown fields left out).
    The live-hook twin is `mcp/cecelia_mcp/caller_hook.py`, which must stay stdlib-standalone."""
    for entry in _tail_entries(transcript, tail_bytes):
        msg = entry.get("message")
        if entry.get("type") == "assistant" and isinstance(msg, dict) and msg.get("model"):
            out = {"model": str(msg["model"]), "version": str(entry.get("version") or "")}
            return {k: v for k, v in out.items() if v}
    return {}


def session_transcripts(session: str, home: pathlib.Path | None = None) -> list[pathlib.Path]:
    """A session's transcript(s): `session` itself when it is an existing file, else every
    `<home>/projects/*/<session>.jsonl` (sorted); `[]` for an id that isn't one (`/`, `..`)."""
    p = pathlib.Path(session).expanduser() if session else None
    if p is not None and p.is_file():
        return [p]
    if not session or not all(c.isalnum() or c == "-" for c in session):
        return []
    return sorted((home or claude_home()).glob(f"projects/*/{session}.jsonl"))


def titled(name: str, session: str, home: pathlib.Path | None = None) -> str:
    """`name`, or the conversation's title where `name` is only the session's short id: Claude Code never
    renames a background session that was started without a message."""
    transcript = next(iter(session_transcripts(session, home)), None) if name and name == session[:8] else None
    try:
        return transcript and session_title(transcript) or name
    except OSError:
        return name


def session_model(session: str, home: pathlib.Path | None = None) -> str:
    """The full id of the model the session last ran on, "" when unknown. The CLI's own turns (a usage limit,
    an API error) name `<synthetic>`, so it looks past those."""
    for transcript in session_transcripts(session, home):
        for entry in _tail_entries(transcript, MODEL_TAIL_BYTES):
            msg = entry.get("message")
            model = str(msg.get("model") or "") if entry.get("type") == "assistant" and isinstance(msg, dict) else ""
            if model and not model.startswith("<"):
                return model
    return ""


def session_stamp(session_id: str, home: pathlib.Path | None = None) -> dict[str, str]:
    """`{model, version, session}` of a finished session found by id under `<home>/projects/*/`
    (a headless `claude -p` run's, for its commit); `{}` when the transcript isn't there."""
    if not session_id or not all(c.isalnum() or c == "-" for c in session_id):
        return {}
    for transcript in session_transcripts(session_id, home):
        try:
            stamp = transcript_stamp(transcript)
        except OSError:
            continue
        if stamp:
            return {**stamp, "session": session_id}
    return {}


def typed_by_a_person(entry: dict) -> bool:
    """A prompt the maintainer typed — not a tool result, an injected meta message, a compaction summary,
    or a message from elsewhere: `origin.kind` is "human" for a typed prompt, and
    "task-notification" / "peer" / "auto-continuation" otherwise (older entries carry no `origin`)."""
    origin = entry.get("origin")
    if entry.get("type") != "user" or entry.get("isMeta") or entry.get("isCompactSummary") \
            or (isinstance(origin, dict) and origin.get("kind") != "human"):
        return False
    content = (entry.get("message") or {}).get("content")
    if isinstance(content, list):
        return not any(isinstance(c, dict) and c.get("type") == "tool_result" for c in content)
    return isinstance(content, str)


def local_command(entry: dict) -> bool:
    """A command Claude Code handled itself (`/exit`, a `!` shell command), or what it printed: nothing was said to the session."""
    content = (entry.get("message") or {}).get("content")
    return entry.get("type") == "user" and isinstance(content, str) and \
        content.lstrip().startswith(("<command-name>", "<local-command-", "<bash-"))


def real_turn(entry: dict) -> bool:
    """A turn of the session's own conversation: an assistant entry, or a prompt sent to it (typed, or
    a release's). Not a sidechain, a command Claude Code handled itself (`/exit`), a tool result, a reminder-only meta entry, or a background task's
    notification, which arrive on their own and so say nothing about whether the session went on."""
    if entry.get("type") not in ("user", "assistant") or entry.get("isSidechain"):
        return False
    if entry["type"] == "assistant":
        return True
    if local_command(entry):
        return False
    content = (entry.get("message") or {}).get("content")
    first = content if isinstance(content, str) else next(
        (c.get("text", "") for c in content or [] if isinstance(c, dict) and c.get("type") == "text"), "")
    return typed_by_a_person(entry) and not str(first).lstrip().startswith("<task-notification>")


def last_said_at(transcript: pathlib.Path, tail_bytes: int = RECAP_TAIL_BYTES) -> str:
    """When something was last said in the conversation, by either side (`real_turn`); "" when nothing was. A recap
    doesn't count: Claude Code writes one minutes after the last reply, and it says nothing new."""
    return next((str(e.get("timestamp") or "") for e in _tail_entries(transcript, tail_bytes) if real_turn(e)), "")


def latest_recap(transcript: pathlib.Path, tail_bytes: int = RECAP_TAIL_BYTES) -> tuple[str, str] | None:
    """(timestamp, text) of the session's newest recap, or None. A recap followed by a prompt
    the maintainer typed is out of date — they have been back since — so it doesn't count."""
    for entry in _tail_entries(transcript, tail_bytes):
        if typed_by_a_person(entry) and not local_command(entry):
            return None
        if entry.get("type") == "system" and entry.get("subtype") == "away_summary":
            text = entry.get("content")
            if not isinstance(text, str):
                return None
            text = text.removesuffix(RECAP_HINT).strip()
            return (str(entry.get("timestamp") or ""), text) if text else None
    return None


def ends_with_question(transcript: pathlib.Path, tail_bytes: int = TAIL_BYTES) -> bool:
    """Whether the newest turn ended with a reply to the maintainer that ends in `?` or has a `NEEDS YOU:` line. The newest message
    decides: a prompt, tool result or notification after the reply means the session has moved on;
    a reply ending in a tool call means it isn't done. Trailing markdown (`**Go?**`) is ignored."""
    for entry in _tail_entries(transcript, tail_bytes):
        if local_command(entry):
            continue
        if entry.get("type") == "user":
            return False
        if entry.get("type") != "assistant":
            continue   # system entries (recaps), attachments, bookkeeping
        content = (entry.get("message") or {}).get("content")
        blocks = content if isinstance(content, list) else [{"type": "text", "text": content}]
        kinds = {b.get("type") for b in blocks if isinstance(b, dict)}
        if kinds <= {"thinking", "redacted_thinking"}:
            continue   # thinking is written as its own entry before the reply
        last = blocks[-1] if isinstance(blocks[-1], dict) else {}
        text = last.get("text") if last.get("type") == "text" else None
        return isinstance(text, str) and (text.rstrip().rstrip("*_`)").endswith("?") or bool(NEEDS_YOU.search(text)))
    return False


def context_dir() -> pathlib.Path:
    """Where each session's context fill is kept: `$XDG_CACHE_HOME/cecelia-agents`, else
    `~/.cache/cecelia-agents`."""
    return pathlib.Path(os.environ.get("XDG_CACHE_HOME") or pathlib.Path.home() / ".cache") / "cecelia-agents"


def _context_file(session_id: str, folder: pathlib.Path | None) -> pathlib.Path | None:
    """The session's file, or None for an id that isn't a plain uuid-like name (it comes from
    piped input and becomes a file name)."""
    if not re.fullmatch(r"[A-Za-z0-9_-]{1,64}", session_id):
        return None
    return (folder or context_dir()) / f"{session_id}.json"


def _as_pct(value: object) -> float | None:
    return float(value) if isinstance(value, (int, float)) and not isinstance(value, bool) else None


def context_used(statusline_input: dict) -> float | None:
    """`context_window.used_percentage` (of the full window) from a statusline input; None when
    absent or null — Claude Code sends null right after `/compact`."""
    window = statusline_input.get("context_window")
    return _as_pct(window.get("used_percentage")) if isinstance(window, dict) else None


def _load_context(path: pathlib.Path) -> tuple[bool, float | None]:
    """(there is a readable record, its value)."""
    try:
        return True, _as_pct(json.loads(path.read_text(encoding="utf-8")).get("used_percentage"))
    except (OSError, ValueError, AttributeError):
        return False, None


def save_context(session_id: str, pct: float | None, folder: pathlib.Path | None = None) -> None:
    """Record the session's context fill; rewrites the file only when the value changed, since
    the statusline runs every second."""
    path = _context_file(session_id, folder)
    if path is None or _load_context(path) == (True, pct):
        return
    path.parent.mkdir(parents=True, exist_ok=True)
    write_json_atomic(path, {"used_percentage": pct})


def read_context(session_id: str, folder: pathlib.Path | None = None) -> float | None:
    """The session's last recorded context fill; None when unknown — no record (its statusline
    doesn't run the wrapper) or a null one."""
    path = _context_file(session_id, folder)
    return _load_context(path)[1] if path else None


def _session(path: pathlib.Path, projects: pathlib.Path, proc: pathlib.Path,
             context: pathlib.Path | None = None,
             children: dict[int, list[int]] | None = None) -> Session | None:
    """One session file → a Session, or None when its process is gone (a stale file)."""
    try:
        pid = int(path.stem)
    except ValueError:
        return None
    try:
        meta = json.loads(path.read_text(encoding="utf-8"))
        started = str(meta["procStart"])
        sid, name, status = meta["sessionId"], meta.get("name") or str(pid), meta.get("status") or "?"
    except (OSError, ValueError, KeyError, TypeError, AttributeError):
        return Session(pid, str(pid), "?", None, readable=False) if proc_start(pid, proc) else None
    if proc_start(pid, proc) != started or meta.get("spare"):
        return None   # gone, or the daemon's warm spare — nobody's work yet
    if str(meta.get("entrypoint") or "").startswith("sdk"):
        if not from_auto_fix(pid, proc):
            return None   # a headless `claude -p` run (a recital reviewer, an eval) — nobody's window
        session = _transcript_session(pid, "auto-fix", status, meta, sid, projects, context)
        return dataclasses.replace(session, auto=True, asks=False)   # it never waits for the maintainer
    session = _transcript_session(pid, name, status, meta, sid, projects, context)
    return dataclasses.replace(session, judge=from_judge_review(pid, proc),
                               recital=running_recital(pid, proc, children or {}),
                               bg=meta.get("kind") == "bg")


def _transcript_session(pid: int, name: str, status: str, meta: dict, sid: str,
                        projects: pathlib.Path, context: pathlib.Path | None) -> Session:
    """The session, filled in from its transcript and saved context fill."""
    ctx = read_context(sid, context)
    transcript = next(iter(session_transcripts(sid, projects.parent)), None)
    if transcript is None:   # nothing written yet: still at the launch folder
        return Session(pid, name, status, meta.get("cwd"), session_id=sid, context_pct=ctx)
    try:
        cwds = recent_cwds(transcript)
        return Session(pid, titled(name, sid, projects.parent), status, cwds[0] if cwds else meta.get("cwd"), session_id=sid,
                       recent_cwds=cwds, recap=latest_recap(transcript), said_at=last_said_at(transcript), context_pct=ctx,
                       asks=ends_with_question(transcript))
    except OSError:
        return Session(pid, name, status, None, readable=False, session_id=sid, context_pct=ctx)


def under(path: str, root: str) -> bool:
    """Whether `path` is `root` or inside it — by text, case-folded where the OS folds it."""
    path, root = os.path.normcase(path), os.path.normcase(root).rstrip(os.sep)
    return path == root or path.startswith(root + os.sep)


def under_resolved(path: str, root: str) -> bool:
    """`under`, by text first and then with symlinks resolved on both sides — for comparing a
    path as recorded (may keep a symlinked prefix) against one that is physical, or vice versa."""
    return under(path, root) or under(os.path.realpath(path), os.path.realpath(root))


def sessions_in(root: str, sessions: _t.Iterable[Session]) -> list[Session]:
    """Every session that worked inside `root` recently — any of its recent folders, not only the
    newest: its shell may have been reset to the workspace root while the work is still in this
    worktree. Over-protecting is the safe failure. Used by `prune-worktrees`' in-use check and the
    `worktree_cd_guard` hook.

    Matched by text and, failing that, with symlinks resolved on both sides: the guard's `root`
    is a physical path, and a recorded folder that kept a symlinked workspace path would
    otherwise slip past it."""
    return [s for s in sessions
            if any(under_resolved(c, root) for c in (s.recent_cwds or ((s.cwd,) if s.cwd else ())))]


def live_sessions(home: pathlib.Path | None = None, proc: pathlib.Path = pathlib.Path("/proc"),
                  context: pathlib.Path | None = None) -> list[Session] | None:
    """Every live Claude Code session, ordered by pid. [] when Claude Code has never run here;
    None where liveness can't be checked (no `/proc`). `context` overrides `context_dir()`."""
    home = home or claude_home()
    sessions_dir = home / "sessions"
    if not sessions_dir.is_dir():
        return []
    if not proc.is_dir():
        return None
    children = child_pids(proc)
    found = (_session(p, home / "projects", proc, context, children) for p in sessions_dir.glob("*.json"))
    return sorted((s for s in found if s is not None), key=lambda s: s.pid)


def calling_session(home: pathlib.Path | None = None, proc: pathlib.Path = pathlib.Path("/proc"),
                    pid: int | None = None, depth: int = 8) -> str | None:
    """The id of the Claude Code session this process runs under (a command Claude ran from its
    window), or None. `$CLAUDE_CODE_SESSION_ID`, which Claude Code sets for the commands it runs on
    every OS; else (an older Claude Code) the nearest parent with a live `sessions/<pid>.json`,
    which needs `/proc`."""
    if os.environ.get("CLAUDE_CODE_SESSION_ID"):
        return os.environ["CLAUDE_CODE_SESSION_ID"]
    sessions_dir = (home or claude_home()) / "sessions"
    for parent in _parents(pid or os.getpid(), proc, depth):
        try:
            meta = json.loads((sessions_dir / f"{parent}.json").read_text(encoding="utf-8"))
        except (OSError, ValueError):
            continue
        if isinstance(meta, dict) and meta.get("sessionId") and proc_start(parent, proc) == str(meta.get("procStart")):
            return meta["sessionId"]
    return None


def session_file_meta(session_id: str, home: pathlib.Path | None = None) -> dict | None:
    """The session file (`sessions/<pid>.json`: `name`, launch `cwd`, `kind`, …) of the session with
    this id, or None. Reads only the session files, no `/proc` or transcript — cheap enough for a
    statusline that runs every second."""
    for path in ((home or claude_home()) / "sessions").glob("*.json"):
        try:
            meta = json.loads(path.read_text(encoding="utf-8"))
        except (OSError, ValueError):
            continue
        if isinstance(meta, dict) and meta.get("sessionId") == session_id:
            return meta
    return None


def job_state(short_id: str, home: pathlib.Path | None = None) -> dict:
    """What Claude Code last wrote about a background session (`jobs/<short id>/state.json`: `state`
    working / blocked / done / stopped / failed, `detail`, `updatedAt`), or {} when it can't be read."""
    try:
        state = json.loads(((home or claude_home()) / "jobs" / short_id / "state.json").read_text(encoding="utf-8"))
    except (OSError, ValueError):
        return {}
    return state if isinstance(state, dict) else {}


def session_name(session_id: str, home: pathlib.Path | None = None) -> str | None:
    """The name Claude Code gave the session with this id (`cecelia-56`), its title for a bare id (`titled`), or None."""
    return titled(str((session_file_meta(session_id, home) or {}).get("name") or ""), session_id, home) or None
