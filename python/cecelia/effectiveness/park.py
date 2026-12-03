"""`pixi run park` / `pixi run release` — hold a cleared Claude Code session until evening, then
resume every parked session in the background so it works and merges overnight.

- `park` (typed as `! pixi run park ["<message>"]` in the session's window, so no model turn) finds
  its own session (`claude_sessions.calling_session`) and writes `parked/<session-id>.json` under
  `state_dir()`. The maintainer then closes the window.
- `release` (the 20:00 timer, `scripts/judge/systemd/park-release.timer`, or by hand) resumes each
  parked session with `claude --bg --resume <id> "<message>"` from the folder it was launched in, and
  appends `{message, at, id}` to the record's `releases`. A session whose window is still open is
  skipped (a resume would start a copy); one left running in the background from an earlier release
  is stopped first (`claude stop`, which keeps the conversation) unless it is busy.
- `finish` (end of the nightly fix window, start of each release, or by hand) stops every released
  session whose PR merged at its worktree's head and is no longer working, and marks its record
  `finished`, so the `prune-worktrees --remove` that follows it can take the worktree. Records are
  kept, `releases` and all: a later rescan of the transcript (`request_ledger --backfill`,
  `pixi run request-block`) still needs them. `pixi run parked -- --drop <name>` forgets one parked by
  mistake.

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
import typing as _t

from cecelia.effectiveness.claude_cli import resolve_claude_bin
from cecelia.effectiveness.claude_sessions import calling_session, recent_cwds, session_file_meta, session_transcripts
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

#: `releases[].id` for an entry that sent nothing: taken out with `--drop`, or merged before release.
UNPARKED, MERGED_FIRST = "unparked", "merged"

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
        if isinstance(rec, dict) and rec.get("session"):
            out.append(rec)
    return sorted(out, key=lambda r: str(r.get("parked_at", "")))


def save(rec: dict, folder: pathlib.Path | None = None) -> None:
    folder = folder or parked_dir()
    folder.mkdir(parents=True, exist_ok=True)
    write_json_atomic(folder / f"{rec['session']}.json", rec, indent=1)


def mark_finished(rec: dict, folder: pathlib.Path | None = None) -> None:
    """Done with: never released again unless parked again; its `releases` stay for the ledger."""
    rec["finished"] = _now()
    save(rec, folder)


def unpark(name: str, folder: pathlib.Path | None = None) -> bool:
    """Take a waiting record out of the next release (by session id prefix or name); False when none."""
    for rec in load(folder):
        if waiting(rec) and (rec["session"].startswith(name) or rec.get("name") == name):
            rec["releases"] = [*(rec.get("releases") or []), {"message": "", "at": _now(), "id": UNPARKED}]
            mark_finished(rec, folder)
            return True
    return False


def park_record(session: str, *, cwd: str, worktree: str, branch: str, name: str, message: str,
                now: str, folder: pathlib.Path | None = None) -> dict:
    """The record for parking `session` now. Parking again updates its fields and keeps its
    `releases`, which the request ledger matches prompts against."""
    old = next((r for r in load(folder) if r["session"] == session), {})
    return {"session": session, "name": name, "cwd": cwd, "worktree": worktree, "branch": branch,
            "message": message, "parked_at": now, "releases": list(old.get("releases") or [])}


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
    """The prompts release sent this session — the ledger drops them."""
    for rec in load(folder):
        if rec["session"] == session:
            texts = {" ".join(str(r.get("message", "")).split()) for r in rec.get("releases") or []}
            return texts - {""}   # an unpark or merged-before-release entry sent nothing
    return set()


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


def merged(rec: dict) -> bool:
    """Its branch has a PR that merged at the worktree's head (or at all, once the worktree is gone)."""
    if not rec.get("branch"):
        return False
    prs = merged_pr_heads(rec["branch"], cwd=rec.get("worktree") or None) or []
    head = git_output("rev-parse", "HEAD", cwd=rec["worktree"]) if pathlib.Path(rec.get("worktree") or "/nonexistent").is_dir() else None
    return any(p.get("mergedAt") and (head is None or p.get("headRefOid") == head) for p in prs)


def plan(records: _t.Iterable[dict], agents: _t.Sequence[dict]) -> list[tuple[dict, str, dict | None]]:
    """(record, action, its live agent entry) for each waiting record: `release`, `restart` (a
    background run is left from before and idle: stop it, then release), `open` (its window is
    open: skip) or `busy` (its background run is still working: skip)."""
    by_session = {a.get("sessionId"): a for a in agents}
    out = []
    for rec in records:
        if not waiting(rec):
            continue
        live = by_session.get(rec["session"])
        if live is None:
            out.append((rec, "release", None))
        elif live.get("kind") != "background":
            out.append((rec, "open", live))
        else:
            out.append((rec, "busy" if live.get("status") == "busy" else "restart", live))
    return out


def release(folder: pathlib.Path | None = None, *, run: Runner = subprocess.run,
            out: _t.TextIO = sys.stdout) -> int:
    """Resume every waiting parked session in the background; 0, or 1 when the list can't be read."""
    claude, agents = resolve_claude_bin(), background_agents(run)
    if claude is None or agents is None:
        print("release: can't read `claude agents --json`; nothing released", file=out)
        return 1
    for rec, action, live in plan(load(folder), agents):
        label = rec.get("name") or rec["session"][:8]
        if merged(rec):   # merged by hand since it was parked
            rec["releases"] = [*(rec.get("releases") or []), {"message": "", "at": _now(), "id": MERGED_FIRST}]
            mark_finished(rec, folder)
            print(f"  skip  {label}: already merged", file=out)
            continue
        if action in ("open", "busy"):
            print(f"  skip  {label}: {'its window is still open' if action == 'open' else 'still working'}", file=out)
            continue
        if action == "restart":
            run([claude, "stop", str(live.get("id"))], capture_output=True, text=True, encoding="utf-8",
                timeout=60, check=False)
        message = rec.get("message") or DEFAULT_MESSAGE
        try:
            proc = run([claude, "--bg", "--resume", rec["session"], message], cwd=rec.get("cwd") or None,
                       capture_output=True, text=True, encoding="utf-8", timeout=120, check=False)
        except (OSError, subprocess.TimeoutExpired) as e:
            print(f"  fail  {label}: {e}", file=out)
            continue
        m = _BACKGROUNDED.search(proc.stdout or "")
        if proc.returncode != 0 or not m:
            print(f"  fail  {label}: {(proc.stderr or proc.stdout or '').strip()[:200]}", file=out)
            continue
        rec["releases"] = [*(rec.get("releases") or []), {"message": message, "at": _now(), "id": m[1]}]
        save(rec, folder)
        print(f"  went  {label} → claude attach {m[1]}", file=out)
    return 0


def finish(folder: pathlib.Path | None = None, *, run: Runner = subprocess.run,
           out: _t.TextIO = sys.stdout) -> int:
    """Stop each released session whose PR merged and that isn't working; mark its record finished."""
    claude, agents = resolve_claude_bin(), background_agents(run)
    if claude is None or agents is None:
        print("finish: can't read `claude agents --json`; nothing stopped", file=out)
        return 1
    by_session = {a.get("sessionId"): a for a in agents}
    for rec in load(folder):
        if waiting(rec) or rec.get("finished") or not merged(rec):
            continue
        live = by_session.get(rec["session"])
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
            state = ("parked" if waiting(rec) else "finished" if rec.get("finished")
                     else f"released → claude attach {rec['releases'][-1].get('id')}")
            print(f"  {rec.get('name') or rec['session'][:8]:<14} {rec.get('branch') or '—':<40} {state}")
        return 0
    lock = try_lock(parked_dir() / ".lock")
    if lock is None:
        print(f"{args.cmd}: another release or finish is running", file=sys.stdout)
        return 0
    with lock:
        if args.cmd == "finish":
            return finish()
        finish()
        return release()


if __name__ == "__main__":
    sys.exit(main())
