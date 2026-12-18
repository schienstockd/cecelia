"""`pixi run park` / `pixi run release` — hold a cleared Claude Code session until evening, then
resume every parked session in the background so it works and merges overnight (and on, after a
usage limit, at whatever hour it lifts).

- `park` (typed as `! pixi run park ["<message>"]` in the session's window, so no model turn) finds
  its own session (`claude_sessions.calling_session`) and writes `parked/<session-id>.json` under
  `state_dir()`. The maintainer then closes the window.
- `release` (the night scheduler's ticks from 20:00, `night.py`, or by hand) resumes each
  parked session with `claude --bg --resume <id> "<message>"` from the folder it was launched in, and
  appends `{message, at, id}` to the record's `releases`. A session whose window is still open is
  skipped (a resume would start a copy); one left running in the background from an earlier release
  is stopped first (`claude stop`, which keeps the conversation) unless it is busy.
- `resume` (the night scheduler's ticks, `night.py`, or by hand) finds released sessions whose
  last turn is the CLI's usage-limit refusal and, once the limit has lifted, resumes each with
  "continue" (`CONTINUE_MESSAGE`), stopping its idle background run first. A release that lands on a
  spent limit, or a session the limit cuts off at any hour, goes on by itself, at most
  `MAX_LIMIT_RESUMES` times a day.
- `finish` (end of the nightly fix window, start of each release, or by hand) stops every released
  session whose PR merged (`merged`; an earlier merge counts too unless the usage limit stopped it)
  and is no longer working, and marks its record
  `finished`, so the `prune-worktrees --remove` that follows it can take the worktree. Records are
  kept, `releases` and all: a later rescan of the transcript (`request_ledger --backfill`,
  `pixi run request-block`) still needs them. `pixi run parked -- --drop <name>` forgets one parked by
  mistake.

An ask (`pixi run ask`, `ask.py`) is a parked record too, named by its ask id (`ask`) rather
than its session, which it has only once started: `release` starts a never-run ask with
`claude --bg -n ask-<id>` in its own worktree, then looks its session up by that name.

A resumed prompt is stored in the transcript exactly like a typed one (`origin.kind: "human"`), so
the request ledger reads the `releases` lists (`released_texts`) to drop them: they are neither an
ask nor one of the maintainer's approvals.

`claude agents --json` (Claude Code 2.1.335: `kind` "interactive" / "background", `id`, `sessionId`,
`status` busy / idle, `state`) is the one place background short ids come from; it is an undocumented
format, so a list that can't be read skips the night with a message instead of guessing.

Design: docs/todo/PARK_RELEASE_PLAN.md.
"""
from __future__ import annotations

import argparse
import datetime as _dt
import json
import pathlib
import re
import subprocess
import sys
import time
import typing as _t

from cecelia.effectiveness.claude_cli import (RESET_FALLBACK, limit_resets_at, parse_reset, resolve_claude_bin,
                                              synthetic_limit)
from cecelia.effectiveness.claude_sessions import (RECAP_TAIL_BYTES, _tail_entries, calling_session, recent_cwds,
                                                   session_file_meta, session_name, session_transcripts)
from cecelia.effectiveness.git_context import git_output, merged_pr_heads
from cecelia.effectiveness.state import state_dir, try_lock
from cecelia.utils.atomic_io import write_json_atomic

#: What a released session is told. The recital and PR steps it already knows from CLAUDE.md; what
#: it needs is leave to run the whole arc alone (nobody is at the window to answer a check-in), the
#: three permissions CLAUDE.md withholds (commit, PR, merge), and to leave the wait for green to
#: GitHub (`--auto` waits for the required checks) instead of polling CI.
DEFAULT_MESSAGE = ("go ahead and work through the whole arc autonomously, I'm away: "
                   "commit, open the PR, merge it when green with `gh pr merge --auto`, "
                   "fix CI failures and conflicts. no check-ins; stop when merged or when you need me.")

#: What a session the usage limit stopped is told once it lifts: the release's instructions still stand.
CONTINUE_MESSAGE = ("the usage limit has reset: continue where you left off, same instructions as before "
                    "(the whole arc alone, no check-ins; stop when merged or when you need me).")
#: Resumes after a limit for one record within a day. A limit whose reset can't be read looks an hour
#: away every hour (`claude_cli.RESET_FALLBACK`), so without a cap it would be resumed hourly.
MAX_LIMIT_RESUMES = 3
#: After the reset, before resuming: the seat's clock and this machine's can disagree a little.
RESET_GRACE = _dt.timedelta(minutes=2)

#: `releases[].id` for an entry that sent nothing: taken out with `--drop`, or (records before
#: 2026-12-16, when release still skipped a merged branch) merged before release.
UNPARKED, MERGED_FIRST = "unparked", "merged"

#: `ask_kind` of a record `pixi run ask` made: a bug ask, or a plan brief (ASK_QUEUE_PLAN P2). Absent
#: on a session parked from its window. (Not `kind`: `claude agents --json` uses that name.)
ASK_BUG, ASK_BRIEF = "bug", "brief"
#: An ask record's own fields, kept when its session is parked again from a window.
_ASK_FIELDS = ("ask", "ask_kind", "prompt")

_BACKGROUNDED = re.compile(r"backgrounded\s*\S\s*([0-9a-f]{6,})")

Runner = _t.Callable[..., subprocess.CompletedProcess]


def parked_dir() -> pathlib.Path:
    return state_dir() / "parked"


def _now() -> str:
    return _dt.datetime.now().astimezone().isoformat(timespec="seconds")


def load(folder: pathlib.Path | None = None) -> list[dict]:
    """Every readable parked record, oldest parked first."""
    out = []
    for path in sorted((folder or parked_dir()).glob("*.json")):
        try:
            rec = json.loads(path.read_text(encoding="utf-8"))
        except (OSError, ValueError):
            continue
        if isinstance(rec, dict) and (rec.get("session") or rec.get("ask")):
            rec.setdefault("session", "")   # an ask not started yet
            out.append(rec)
    return sorted(out, key=lambda r: str(r.get("parked_at", "")))


def key(rec: dict) -> str:
    """Its file's name: an ask's id for its whole life (it has no session until it starts), else the session."""
    return str(rec.get("ask") or rec["session"])


def save(rec: dict, folder: pathlib.Path | None = None) -> None:
    folder = folder or parked_dir()
    folder.mkdir(parents=True, exist_ok=True)
    write_json_atomic(folder / f"{key(rec)}.json", rec, indent=1)


def mark_finished(rec: dict, folder: pathlib.Path | None = None) -> None:
    """Done with: never released again unless parked again; its `releases` stay for the ledger."""
    rec["finished"] = _now()
    save(rec, folder)


def unpark(name: str, folder: pathlib.Path | None = None) -> bool:
    """Take a waiting record out of the next release (by session id prefix or name); False when none."""
    for rec in load(folder):
        if waiting(rec) and (rec["session"] and rec["session"].startswith(name) or name in (rec.get("name"), rec.get("ask"))):
            rec["releases"] = [*(rec.get("releases") or []), {"message": "", "at": _now(), "id": UNPARKED}]
            mark_finished(rec, folder)
            return True
    return False


def park_record(session: str, *, cwd: str, worktree: str, branch: str, name: str, message: str,
                now: str, folder: pathlib.Path | None = None) -> dict:
    """The record for parking `session` now. Parking again updates its fields and keeps its
    `releases`, which the request ledger matches prompts against, and an ask's fields, so an ask
    parked from its attached window stays one record."""
    old = next((r for r in load(folder) if r["session"] == session
                or not r["session"] and name and r.get("name") == name), {})
    return {**{k: old[k] for k in _ASK_FIELDS if k in old},
            "session": session, "name": name or old.get("name", ""), "cwd": cwd, "worktree": worktree,
            "branch": branch, "message": message, "parked_at": now, "releases": list(old.get("releases") or [])}



def _when(ts: object) -> _dt.datetime:
    try:
        return _dt.datetime.fromisoformat(str(ts))
    except ValueError:
        return _dt.datetime.min.replace(tzinfo=_dt.timezone.utc)


def waiting(rec: dict) -> bool:
    """Parked and not released since (compared as times: a daylight-saving change moves the offset)."""
    rel = rec.get("releases") or []
    return not rel or _when(rel[-1].get("at")) < _when(rec.get("parked_at"))


def released_texts(session: str, folder: pathlib.Path | None = None) -> set[str]:
    """The prompts release sent this session — the ledger drops them, and cuts one off the end of an
    ask's first prompt. Not an answer sent with `ask --answer`: that is his ask, in his words."""
    records = load(folder)
    rec = next((r for r in records if session and r["session"] == session), None)
    if rec is None and session and any(r.get("ask") and not r["session"] for r in records):
        # an ask whose id wasn't listed yet: its live session's name says which (the ledger reads
        # this at the session's own `gh pr create`, while it runs), and the id is kept for a later rescan
        name = session_name(session)
        rec = next((r for r in records if r.get("ask") and not r["session"] and name and r.get("name") == name), None)
        if rec is not None:
            rec["session"] = session
            save(rec, folder)
    if rec is None:
        return set()
    texts = {" ".join(str(r.get("message", "")).split()) for r in rec.get("releases") or [] if not r.get("answer")}
    return texts - {""}   # an unpark or merged-before-release entry sent nothing


def background_agents(run: Runner = subprocess.run) -> list[dict] | None:
    """`claude agents --json`, or None when it can't be read."""
    claude = resolve_claude_bin()
    if claude is None:
        return None
    try:
        proc = run([claude, "agents", "--json"], capture_output=True, text=True, encoding="utf-8",
                   timeout=60, check=False)
        agents = json.loads(proc.stdout or "")
    except (OSError, subprocess.TimeoutExpired, ValueError):
        return None
    return [a for a in agents if isinstance(a, dict)] if isinstance(agents, list) else None


def fill_session(rec: dict, agents: _t.Sequence[dict], folder: pathlib.Path | None = None) -> None:
    """An ask started but saved without its session id (`claude agents --json` hadn't listed it yet):
    take it from the list by the ask's session name, and save it."""
    if rec["session"] or not rec.get("ask") or not rec.get("releases"):
        return
    live = next((a for a in agents if a.get("name") == rec.get("name") and a.get("sessionId")), None)
    if live is not None:
        rec["session"] = str(live["sessionId"])
        save(rec, folder)


def run_started(rec: dict) -> _dt.datetime | None:
    """When the record's current run began: its first release since it was last parked, else None."""
    parked = _when(rec.get("parked_at"))
    starts = [_when(r.get("at")) for r in rec.get("releases") or [] if _when(r.get("at")) >= parked]
    return min(starts) if starts else None


def merged(rec: dict, *, before_run: bool = False) -> bool:
    """The session's checkout has a PR that merged at its head (or at all, once the checkout is gone)
    since the record's current run began. A session is often parked right after its PR merged with
    more work queued for the release, so a never-released record is never merged, and the checkout is
    the one the session works in now (`session_checkout`): the queued work goes on a fresh branch.
    `before_run`: a PR merged before the run counts too, while the head is still that PR's: `finish`
    on an idle session that committed nothing since (not one the usage limit stopped: `finish`
    leaves that to `resume_limited`)."""
    started = run_started(rec)
    if started is None:
        return False
    checkout = (session_checkout(rec["session"]) if rec.get("session") else None) or rec.get("worktree") or ""
    here = pathlib.Path(checkout or "/nonexistent").is_dir()
    branch = git_output("branch", "--show-current", cwd=checkout) if here else None   # as `park` records it
    branch = branch or rec.get("branch")   # a detached head or a gone checkout: the recorded one
    if not branch:
        return False
    prs = merged_pr_heads(branch, cwd=checkout or None) or []
    head = git_output("rev-parse", "HEAD", cwd=checkout) if here else None
    return any(p.get("mergedAt") and (before_run or _when(p["mergedAt"].replace("Z", "+00:00")) >= started)
               and (head is None or p.get("headRefOid") == head) for p in prs)


def plan(records: _t.Iterable[dict], agents: _t.Sequence[dict]) -> list[tuple[dict, str, dict | None]]:
    """(record, action, its live agent entry) for each waiting record: `start` (an ask never run),
    `release`, `restart` (a background run is left from before and idle: stop it, then release),
    `open` (its window is open: skip) or `busy` (its background run is still working: skip)."""
    by_session = {a.get("sessionId"): a for a in agents}
    out = []
    for rec in records:
        if not waiting(rec):
            continue
        live = by_session.get(rec["session"]) if rec["session"] else None
        if not rec["session"]:
            out.append((rec, "start", None))
        elif live is None:
            out.append((rec, "release", None))
        elif live.get("kind") != "background":
            out.append((rec, "open", live))
        else:
            out.append((rec, "busy" if live.get("status") == "busy" else "restart", live))
    return out


def release(folder: pathlib.Path | None = None, *, run: Runner = subprocess.run,
            out: _t.TextIO = sys.stdout, only: str | None = None, limit: int | None = None,
            went: list[str] | None = None) -> int:
    """Resume every waiting parked session in the background, and start every waiting ask; `only`:
    just the record of that `key`; `limit`: at most that many, oldest parked first (the night
    scheduler's cap, `night.MAX_PARKED`), each one's key appended to `went`. 0, or 1 when the list
    can't be read."""
    claude, agents = resolve_claude_bin(), background_agents(run)
    if claude is None or agents is None:
        print("release: can't read `claude agents --json`; nothing released", file=out)
        return 1
    records = [r for r in load(folder) if only is None or key(r) == only]
    for r in records:
        fill_session(r, agents, folder)
    went = [] if went is None else went
    first = len(went)
    for rec, action, live in plan(records, agents):
        label = rec.get("name") or rec["session"][:8]
        if limit is not None and len(went) - first >= limit and action in ("start", "release", "restart"):
            print(f"  queue {label}: {limit} started this pass, the rest wait their turn", file=out)
            continue
        if action == "start":
            if _start(rec, claude, folder, run=run, out=out):
                went.append(key(rec))
            continue
        if action in ("open", "busy"):
            print(f"  skip  {label}: {'its window is still open' if action == 'open' else 'still working'}", file=out)
            continue
        if action == "restart":
            run([claude, "stop", str(live.get("id"))], capture_output=True, text=True, encoding="utf-8",
                timeout=60, check=False)
        message = rec.get("message") or DEFAULT_MESSAGE
        short = _resume(rec, claude, message, run=run, out=out)
        if short is None:
            continue
        entry = {"message": message, "at": _now(), "id": short, **({"answer": True} if rec.pop("answering", False) else {})}
        rec["releases"] = [*(rec.get("releases") or []), entry]
        save(rec, folder)
        went.append(key(rec))
        print(f"  went  {label} → claude attach {short}", file=out)
    return 0


def _resume(rec: dict, claude: str, message: str, *, run: Runner, out: _t.TextIO) -> str | None:
    """`claude --bg --resume` the record's session from the folder it was launched in: its new short
    id, or None (and a `fail` line) when it didn't go."""
    label = rec.get("name") or rec["session"][:8]
    try:
        proc = run([claude, "--bg", "--resume", rec["session"], message], cwd=rec.get("cwd") or None,
                   capture_output=True, text=True, encoding="utf-8", timeout=120, check=False)
    except (OSError, subprocess.TimeoutExpired) as e:
        print(f"  fail  {label}: {e}", file=out)
        return None
    m = _BACKGROUNDED.search(proc.stdout or "")
    if proc.returncode != 0 or not m:
        print(f"  fail  {label}: {(proc.stderr or proc.stdout or '').strip()[:200]}", file=out)
        return None
    return m[1]


def limit_stop(session: str, home: pathlib.Path | None = None) -> tuple[str, _dt.datetime] | None:
    """(the CLI's limit message, when the limit lifts) when the session's last turn is the CLI's own
    usage-limit refusal (`synthetic_limit`), else None: a turn after it means it went on. The lift is
    the refusal's `resetsAt` when the row carries it, else the message's clock time read as of when it
    was written (not now: "resets 8:50pm" read the next morning is last night's)."""
    for transcript in session_transcripts(session, home)[:1]:
        try:   # newest first; turns from background notifications can follow, hence the recap's width
            last = next((r for r in _tail_entries(transcript, RECAP_TAIL_BYTES)
                         if r.get("type") in ("user", "assistant") and not r.get("isSidechain")), None)
        except OSError:
            return None
        message = synthetic_limit(last) if last else None
        if not message:
            return None
        written = _when(str(last.get("timestamp") or "").replace("Z", "+00:00"))
        epoch = limit_resets_at(last)
        lifts = (_dt.datetime.fromtimestamp(epoch, _dt.timezone.utc) if epoch
                 else parse_reset(message, written) or written + RESET_FALLBACK)
        return message, lifts
    return None


def resume_limited(folder: pathlib.Path | None = None, *, run: Runner = subprocess.run, out: _t.TextIO = sys.stdout,
                   now: _dt.datetime | None = None, home: pathlib.Path | None = None, limit: int | None = None,
                   which: _t.Callable[[dict], bool] | None = None, went: list[str] | None = None) -> int:
    """Resume, with `CONTINUE_MESSAGE`, each released session the usage limit stopped, once it has
    lifted; one whose limit still holds waits for the next pass. `which`: only records it accepts (the
    night scheduler's day ticks take only runs started by day); `limit` / `went`: as `release`. 0, or
    1 when the list can't be read."""
    claude, agents = resolve_claude_bin(), background_agents(run)
    if claude is None or agents is None:
        print("resume: can't read `claude agents --json`; nothing resumed", file=out)
        return 1
    now = now or _dt.datetime.now(_dt.timezone.utc)
    by_session = {a.get("sessionId"): a for a in agents}
    went = [] if went is None else went
    first = len(went)
    for rec in load(folder):
        fill_session(rec, agents, folder)   # a started ask saved before its id was listed
        if waiting(rec) or rec.get("finished") or not rec["session"] or not rec.get("releases"):
            continue
        if which is not None and not which(rec):
            continue
        stop = limit_stop(rec["session"], home)
        if stop is None:
            continue
        label, (_, lifts) = rec.get("name") or rec["session"][:8], stop
        live = by_session.get(rec["session"])
        if live is not None and (live.get("kind") != "background" or live.get("status") == "busy"):
            continue   # a window someone opened on it, or a turn still running
        if now < lifts + RESET_GRACE:
            print(f"  wait  {label}: limit lifts {lifts.astimezone():%a %H:%M}", file=out)
            continue
        day = [r for r in rec["releases"] if r.get("resume") and now - _when(r.get("at")) < _dt.timedelta(days=1)]
        if len(day) >= MAX_LIMIT_RESUMES:
            print(f"  hold  {label}: resumed {len(day)} times after the limit today; left for you", file=out)
            continue
        if merged(rec):
            continue   # merged in this run: `finish` stops and marks it
        if limit is not None and len(went) - first >= limit:
            print(f"  queue {label}: {limit} resumed this pass, the rest wait their turn", file=out)
            continue
        if live is not None:
            run([claude, "stop", str(live.get("id"))], capture_output=True, text=True, encoding="utf-8",
                timeout=60, check=False)
        short = _resume(rec, claude, CONTINUE_MESSAGE, run=run, out=out)
        if short is None:
            continue
        rec["releases"] = [*rec["releases"], {"message": CONTINUE_MESSAGE, "at": _now(), "id": short, "resume": True}]
        save(rec, folder)
        went.append(key(rec))
        print(f"  went  {label}: limit lifted → claude attach {short}", file=out)
    return 0


def _start(rec: dict, claude: str, folder: pathlib.Path | None, *, run: Runner, out: _t.TextIO) -> bool:
    """Start a never-run ask: a new background session named for it, in its worktree, told its ask
    with the instruction text last (the ledger cuts it off there). The start is its first `releases`
    entry, so release never sends it again, and the session id comes from `claude agents --json`."""
    label, message = rec.get("name") or rec["ask"], rec.get("message") or DEFAULT_MESSAGE
    try:
        proc = run([claude, "--bg", "-n", label, f"{rec.get('prompt', '').rstrip()}\n\n{message}"],
                   cwd=rec.get("worktree") or rec.get("cwd") or None,
                   capture_output=True, text=True, encoding="utf-8", timeout=120, check=False)
    except (OSError, subprocess.TimeoutExpired) as e:
        print(f"  fail  {label}: {e}", file=out)
        return False
    m = _BACKGROUNDED.search(proc.stdout or "")
    if proc.returncode != 0 or not m:
        print(f"  fail  {label}: {(proc.stderr or proc.stdout or '').strip()[:200]}", file=out)
        return False
    for attempt in range(3):   # listed at once on 2.1.336; a slow daemon gets two more looks
        live = next((a for a in background_agents(run) or [] if a.get("id") == m[1]), {})
        if live.get("sessionId") or attempt == 2:
            break
        time.sleep(2)
    rec["session"] = str(live.get("sessionId") or "")
    rec["releases"] = [*(rec.get("releases") or []), {"message": message, "at": _now(), "id": m[1]}]
    save(rec, folder)
    print(f"  went  {label} → claude attach {m[1]}" + ("" if rec["session"] else
          " (its session id wasn't listed: the ledger can't tell its first prompt from the ask)"), file=out)
    return True


def finish(folder: pathlib.Path | None = None, *, run: Runner = subprocess.run,
           out: _t.TextIO = sys.stdout) -> int:
    """Stop each released session whose PR merged and that isn't working; mark its record finished."""
    claude, agents = resolve_claude_bin(), background_agents(run)
    if claude is None or agents is None:
        print("finish: can't read `claude agents --json`; nothing stopped", file=out)
        return 1
    by_session = {a.get("sessionId"): a for a in agents}
    for rec in load(folder):
        fill_session(rec, agents, folder)
        if waiting(rec) or rec.get("finished") or not merged(rec, before_run=limit_stop(rec["session"]) is None):
            continue
        live = by_session.get(rec["session"]) if rec["session"] else None
        if live is not None and (live.get("kind") != "background" or live.get("status") == "busy"):
            continue   # a window someone opened on it, or still finishing a turn
        if live is not None:
            run([claude, "stop", str(live.get("id"))], capture_output=True, text=True, encoding="utf-8",
                timeout=60, check=False)
        mark_finished(rec, folder)
        print(f"  done  {rec.get('name') or rec['session'][:8]}: merged, stopped", file=out)
    return 0


def session_checkout(session: str, home: pathlib.Path | None = None) -> str | None:
    """The checkout the session works in: the newest of its transcript's recent folders inside a git
    checkout. Not where `pixi run park` runs: pixi runs a task in its manifest's folder, and a session
    may edit one worktree while its shell sits in another (or at the workspace root)."""
    for transcript in session_transcripts(session, home)[:1]:
        try:
            cwds = recent_cwds(transcript)
        except OSError:
            return None
        for cwd in cwds:
            top = git_output("rev-parse", "--show-toplevel", cwd=cwd) if pathlib.Path(cwd).is_dir() else None
            if top:
                return top
    return None


def park(message: str | None, *, out: _t.TextIO = sys.stdout) -> int:
    session = calling_session()
    if not session:
        print("park: run it from the session's own window: `! pixi run park`", file=out)
        return 2
    meta = session_file_meta(session) or {}
    worktree = session_checkout(session) or git_output("rev-parse", "--show-toplevel") or ""
    rec = park_record(session, cwd=str(meta.get("cwd") or ""), worktree=worktree,
                      branch=git_output("branch", "--show-current", cwd=worktree or None) or "",
                      name=str(meta.get("name") or ""), message=message or DEFAULT_MESSAGE, now=_now())
    save(rec)
    print(f"parked {rec['name'] or session[:8]} ({rec['branch'] or 'no branch'}): released at 20:00"
          " or `pixi run release`. Close this window now.", file=out)
    return 0


def main(argv: _t.Sequence[str] | None = None) -> int:
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    sub = ap.add_subparsers(dest="cmd", required=True)
    p = sub.add_parser("park", help="park the session this runs in")
    p.add_argument("message", nargs="?", help=f"what it is told at release (default: {DEFAULT_MESSAGE!r})")
    sub.add_parser("release", help="finish merged sessions, then resume every parked one in the background")
    sub.add_parser("finish", help="stop released sessions whose PR merged")
    sub.add_parser("resume", help="resume released sessions the usage limit stopped, once it has lifted")
    ls = sub.add_parser("list", help="show parked and released sessions")
    ls.add_argument("--drop", metavar="NAME", help="take a parked session (name or id prefix) out of the release")
    args = ap.parse_args(argv)
    if args.cmd == "park":
        return park(args.message)
    if args.cmd == "list":
        if args.drop:
            ok = unpark(args.drop)
            print(f"{args.drop}: {'not released tonight' if ok else 'no parked session by that name'}")
            return 0 if ok else 1
        for rec in load():
            state = (("parked" if rec["session"] else "starts at 20:00") if waiting(rec) else "finished" if rec.get("finished")
                     else f"released → claude attach {rec['releases'][-1].get('id')}")
            print(f"  {rec.get('name') or rec['session'][:8]:<16} {rec.get('branch') or '—':<40} {state}")
        return 0
    # A release or finish waits its turn: losing the lock would skip the night's release or tidy (the
    # nightly fixer's `park-finish` can land inside a resume pass). A resume gives way: it runs again
    # in 15 minutes.
    lock = try_lock(parked_dir() / ".lock", wait=args.cmd != "resume")
    if lock is None:
        print(f"{args.cmd}: another release or finish is running", file=sys.stdout)
        return 0
    with lock:
        if args.cmd == "finish":
            return finish()
        if args.cmd == "resume":
            return resume_limited()
        finish()
        return release()


if __name__ == "__main__":
    sys.exit(main())
