"""`pixi run park` / `pixi run release` — hold a cleared Claude Code session until evening, then
resume every parked session in the background so it works and merges overnight (and on, after a
usage limit, at whatever hour it lifts).

- `park` (typed as `! pixi run park ["<message>"]` in the session's window, so no model turn) finds
  its own session (`claude_sessions.calling_session`) and writes `parked/<session-id>.json` under
  `state_dir()`. The maintainer then closes the window, or `close_done` does.
- `release` (the night scheduler's ticks from 20:00, `night.py`, or by hand) resumes each
  parked session with `claude --bg --resume <id> "<message>"` from the folder it was launched in, on
  the model it had (`model_flags`), and
  appends `{message, at, id}` to the record's `releases`. A session whose window is still open is
  skipped (a resume would start a copy); one left running in the background from an earlier release
  is stopped first (`claude stop`, which keeps the conversation) unless it is busy.
- `resume` (the night scheduler's ticks, `night.py`, or by hand) finds released sessions whose
  last real turn (not a background task's notification) is the CLI's usage-limit refusal or an API
  error (`limit_stop`) and, once the limit has lifted (an error: `ERROR_BACKOFF` after it), resumes
  each with "continue" (`CONTINUE_MESSAGE`, `ERROR_MESSAGE`), stopping its idle background run first.
  A release that lands on a spent limit, or a session the limit cuts off at any hour, goes on by
  itself, at most `MAX_LIMIT_RESUMES` times a day (an API error: `MAX_ERROR_RESUMES` times a run);
  then it is `stalled`, which the console shows.
- `finish` (end of the nightly fix window, start of each release, or by hand) stops every released
  session whose PR merged (`merged`, an earlier merge too), or that is done with none of its PRs open
  (`settled`), and is no longer working, unless the CLI stopped its last turn, and marks its record
  `finished`, so the `prune-worktrees --remove` that follows it can take the worktree. Records are
  kept, `releases` and all: a later rescan of the transcript (`request_ledger --backfill`,
  `pixi run request-block`) still needs them. `pixi run parked -- --drop <name>` forgets one parked by
  mistake, or closes a released one. A session that ended on something only the maintainer can do
  stays open, and the console and `pixi run parked` say what (`needs_you`).

`claude --bg` prints a short id and exits 0 even when the session then crashes on start, so every
start is watched for `START_WATCH` (`start_background`): a crashed one adds no `releases` entry, so it stays
parked (a resume: stalled), and the reason is kept as `start_failed`, which the console shows. When
Claude Code's background service itself refuses new sessions (`ServiceRefused`), the pass ends there:
the rest of the queue would fail the same way.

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

from cecelia.effectiveness.claude_cli import (RESET_FALLBACK, api_error, limit_resets_at, parse_reset,
                                              resolve_claude_bin, synthetic_limit)
from cecelia.effectiveness.claude_sessions import (NEEDS_YOU, RECAP_TAIL_BYTES, _tail_entries, calling_session, claude_home, job_state,
                                                   proc_start, recent_cwds, session_file_meta, session_model, session_name, session_transcripts,
                                                   typed_by_a_person, local_command)
from cecelia.effectiveness.git_context import git_output, merged_pr_heads, pr_url_state, prs_on_main
from cecelia.effectiveness.state import state_dir, try_lock
from cecelia.utils.atomic_io import write_json_atomic

#: What a released session is told. The recital and PR steps it already knows from CLAUDE.md; what
#: it needs is leave to run the whole arc alone (nobody is at the window to answer a check-in), the
#: three permissions CLAUDE.md withholds (commit, PR, merge), and to leave the wait for green to
#: GitHub (`--auto` waits for the required checks) instead of polling CI.
DEFAULT_MESSAGE = ("go ahead and work through the whole arc autonomously, I'm away: "
                   "commit, open the PR, merge it when green with `gh pr merge --auto --squash`, "
                   "fix CI failures and conflicts. no check-ins; stop when merged or when you need me.")

#: What a session the usage limit stopped is told once it lifts: the release's instructions still stand.
CONTINUE_MESSAGE = ("the usage limit has reset: continue where you left off, same instructions as before "
                    "(the whole arc alone, no check-ins; stop when merged or when you need me).")
#: Sent with every release and resume (`told`), not stored in the record: the rules can change while a
#: session is parked, and what it read of them is old. The recital wants an answer to every finding, and
#: one answer, a wrong result only the maintainer can decide on, isn't the session's to give.
RULES = ("The recital rules may have changed since you last read them: before you commit, bring your branch up to "
         "origin/main, re-read *Per-finding outcome tag* in CLAUDE.md, run the recital again and answer every finding, "
         "ones you had left for later included. If a wrong result in a file you changed needs the maintainer's "
         "decision, don't commit it and don't tag it as kept by them: take it out of the change (tag its finding "
         "`dropped_no_action: left out of this commit, waits for the maintainer`), finish what doesn't depend on it, then "
         "end your last message with a line `NEEDS YOU: <the decision>`.")
#: Resumes after a limit for one record within a day. A limit whose reset can't be read looks an hour
#: away every hour (`claude_cli.RESET_FALLBACK`), so without a cap it would be resumed hourly.
MAX_LIMIT_RESUMES = 3
#: After the reset, before resuming: the seat's clock and this machine's can disagree a little.
RESET_GRACE = _dt.timedelta(minutes=2)
#: The usage limit's window: it opens at the first request after the last one closed.
WINDOW = _dt.timedelta(hours=5)
#: The night scheduler's night, local hours (D4 of docs/todo/NIGHT_SCHEDULER_PLAN.md).
NIGHT_START, CUTOFF = 20, 6
#: What a session an API error stopped (a server error, a dropped stream) is told: it has no reset to
#: wait for, so it goes on `ERROR_BACKOFF` after the error, at most `MAX_ERROR_RESUMES` times a run (the
#: day cap counts them too). Per run, not "in a row": no transcript entry tells a resumed turn that got
#: work done from one that fails again later, so a reset on progress could let one retry forever.
ERROR_MESSAGE = ("an API error stopped your last turn: continue where you left off, same instructions as "
                 "before (the whole arc alone, no check-ins; stop when merged or when you need me).")
ERROR_BACKOFF = _dt.timedelta(minutes=10)
MAX_ERROR_RESUMES = 5

#: `releases[].id` for an entry that sent nothing: taken out with `--drop`, or (records before
#: 2026-12-16, when release still skipped a merged branch) merged before release.
UNPARKED, MERGED_FIRST = "unparked", "merged"

#: `ask_kind` of a record `pixi run ask` made: a bug ask, or a plan brief (ASK_QUEUE_PLAN P2). Absent
#: on a session parked from its window. (Not `kind`: `claude agents --json` uses that name.)
ASK_BUG, ASK_BRIEF = "bug", "brief"
#: An ask record's own fields, kept when its session is parked again from a window.
_ASK_FIELDS = ("ask", "ask_kind", "prompt")

_BACKGROUNDED = re.compile(r"backgrounded\s*\S\s*([0-9a-f]{6,})")

#: Seconds a new background session is watched for a crash on start, and between looks. The service
#: writes a refused start's `failed` within milliseconds; a session that gets past it is running.
START_WATCH, START_POLL = 3.0, 0.25
#: Seconds to wait for a stopped background run to end (`stop_run`): a resume before that can start a copy of
#: the session. And the copies one record may start before it is left alone.
STOP_WAIT, MAX_COPIES = 15.0, 3
_PROC = pathlib.Path("/proc")
#: `detail` of a start the background service refused because its own program file was replaced under
#: it by an update. It refuses every start until it is restarted.
_SERVICE_REFUSED = re.compile(r"Claude Code is updating")
REFUSED_WHY = "Claude's background service refuses new sessions"
#: Shown on its own line, never clipped: cut short of --keep-workers it would end every background session.
RESTART_SERVICE = "claude daemon stop --any --keep-workers"

Runner = _t.Callable[..., subprocess.CompletedProcess]


class ServiceRefused(Exception):
    """Claude Code's background service starts no session until it is restarted (`RESTART_SERVICE`)."""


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
    """Take a waiting record out of the next release, or close a released one that is still open (by session
    id prefix or name; a waiting one first); False when none."""
    named = [r for r in load(folder) if not r.get("finished") or waiting(r)]
    named = [r for r in named if r["session"] and r["session"].startswith(name) or name in (r.get("name"), r.get("ask"))]
    for rec in sorted(named, key=lambda r: not waiting(r))[:1]:
        if waiting(rec):
            rec["releases"] = [*(rec.get("releases") or []), {"message": "", "at": _now(), "id": UNPARKED}]
        mark_finished(rec, folder)
        return True
    return False


def park_record(session: str, *, cwd: str, worktree: str, branch: str, name: str, message: str,
                now: str, folder: pathlib.Path | None = None) -> dict:
    """The record for parking `session` now. Parking again updates its fields and keeps its
    `releases`, which the request ledger matches prompts against, its `copied` (`_resume`), and an ask's fields, so an ask
    parked from its attached window stays one record."""
    old = next((r for r in load(folder) if r["session"] == session
                or not r["session"] and name and r.get("name") == name), {})
    return {**{k: old[k] for k in (*_ASK_FIELDS, "copied") if k in old},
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


def told(message: str) -> str:
    """What a release or resume sends: its message, then `RULES`."""
    return f"{message}\n\n{RULES}"


def _job(rec: dict, home: pathlib.Path | None) -> dict:
    """Claude Code's own state of the record's background run since its last release, else {}: a
    resumed session keeps its id, whose first 8 characters are the short one."""
    state = job_state(rec["session"][:8], home) if rec.get("session") and rec.get("releases") else {}
    at = _when(str(state.get("updatedAt")).replace("Z", "+00:00"))
    return state if state and at >= _when(rec["releases"][-1].get("at")) else {}


def _job_prs(job: dict) -> list[str]:
    """The URLs of the PRs the session opened, as Claude Code lists them."""
    return [str(c["href"]) for c in job.get("children") or []
            if isinstance(c, dict) and c.get("kind") == "pr" and c.get("href")]


def settled(rec: dict, home: pathlib.Path | None = None) -> bool:
    """The session said it was done, asks for nothing, and none of the PRs it opened is open. `merged` can't
    tell once its worktree is gone, or when it was parked from the workspace folder: the record then
    names no branch of its own. One that opened no PR isn't settled: `needs_you` looks at it."""
    job = _job(rec, home)
    prs = _job_prs(job)
    return (job.get("state") == "done" and bool(prs) and asks_you(rec, home) is None
            and all(pr_url_state(url) in ("MERGED", "CLOSED") for url in prs))


def needs_line(session: str, home: pathlib.Path | None = None) -> str | None:
    """The `NEEDS YOU:` line of the session's last turn, or None."""
    last = _last_turn(session, home) or {}
    if last.get("type") == "assistant":
        for part in (last.get("message") or {}).get("content") or []:
            asked = NEEDS_YOU.findall(part.get("text") or "") if isinstance(part, dict) else []
            if asked:
                return asked[-1]
    return None


def asks_you(rec: dict, home: pathlib.Path | None = None) -> str | None:
    """What a released session that ended asks the maintainer, or None: the `NEEDS YOU:` line of its last turn,
    or what Claude Code says it is blocked on. Not one the CLI stopped (`limit_stop`): that one goes on by
    itself."""
    if waiting(rec) or rec.get("finished") or not rec.get("session") or limit_stop(rec["session"], home) is not None:
        return None
    if asked := needs_line(rec["session"], home):
        return asked
    job = _job(rec, home)
    return str(job.get("needs") or job.get("detail") or "blocked, no reason given") if job.get("state") == "blocked" else None


def last_reply(session_id: str, home: pathlib.Path | None = None) -> list[str]:
    """The lines of the session's last reply, without markup. [] once anything was typed after it."""
    turn = _last_turn(session_id, home) or {}
    if turn.get("type") != "assistant":
        return []
    text = "\n".join(str(b.get("text") or "") for b in (turn.get("message") or {}).get("content") or []
                     if isinstance(b, dict) and b.get("type") == "text")
    lines = (re.sub(r"[*`]", "", line.strip().strip("*_`> ")) for line in text.splitlines())
    return [line for line in lines if line]


def questions(session_id: str, home: pathlib.Path | None = None) -> list[str]:
    """The lines of the session's last reply that end in `?`: what it asks, also when it goes on after
    the question. And its `NEEDS YOU:` line, which need not end in one."""
    asked = [line for line in last_reply(session_id, home) if line.rstrip(")").endswith("?")]
    need = needs_line(session_id, home)
    return asked if not need or any(need in line for line in asked) else [*asked, need]


def delivered(rec: dict, home: pathlib.Path | None = None) -> _dt.datetime | None:
    """When a session that opened no PR of its own was over with others', else None: every PR its final result names
    is on `main`, and its last reply asks nothing. It may only have looked into one, so the work list still
    shows it for a while."""
    job = _job(rec, home)
    output = job.get("output")
    result = (output.get("result") if isinstance(output, dict) else None) or job.get("detail") or ""
    named = {int(n) for n in re.findall(r"#(\d+)", str(result))}
    landed = prs_on_main()
    if not named or not named <= landed.keys() or questions(rec["session"], home):
        return None
    return max(_when(str(at).replace("Z", "+00:00")) for at in (job.get("updatedAt"), *(landed[n] for n in named)))


#: What `needs_you` says of a session that asks nothing.
NO_PR = "ended without a PR"
#: And of one that finished others' (`delivered`).
DELIVERED = "finished, the PRs it names are merged"


def needs_you(rec: dict, home: pathlib.Path | None = None) -> str | None:
    """Why a released session that ended needs the maintainer, or None: what it asks (`asks_you`), or that it
    ended without opening a PR (`NO_PR`, `DELIVERED`)."""
    asked = asks_you(rec, home)
    if asked or waiting(rec) or rec.get("finished") or not rec.get("session") or limit_stop(rec["session"], home) is not None:
        return asked
    job = _job(rec, home)
    if job.get("state") != "done" or _job_prs(job):
        return None
    return DELIVERED if delivered(rec, home) else NO_PR


def waiting_on_you(records: _t.Iterable[dict], busy: _t.Container[str] = (),
                   home: pathlib.Path | None = None, *, over: bool = False) -> list[tuple[dict, str]]:
    """(record, what it waits for) for each released session that needs the maintainer (`needs_you`) and
    isn't working (`busy`: session ids with a turn running); with `over` also those that need nothing (`DELIVERED`)."""
    return [(r, why) for r in records
            if r["session"] not in busy and (why := needs_you(r, home)) and (over or why != DELIVERED)]


def stop_run(short: str, claude: str, run: Runner) -> bool:
    """`claude stop` a background run by its short id and wait (`STOP_WAIT`) until it has ended: whether it has.
    It leaves the list up to a second before its process exits, and a resume in between can still start a
    copy, so both are waited for. A stop that hangs or can't run is one that didn't work, not the end of
    the caller's tick."""
    pid = next((a.get("pid") for a in background_agents(run) or [] if a.get("id") == short), None)
    try:
        run([claude, "stop", short], capture_output=True, text=True, encoding="utf-8", timeout=60, check=False)
    except (OSError, subprocess.TimeoutExpired):
        return False
    deadline = time.monotonic() + STOP_WAIT
    while True:
        agents = background_agents(run)
        if agents is not None and all(a.get("id") != short for a in agents) and not (pid and proc_start(pid, _PROC)):
            return True
        if time.monotonic() >= deadline:
            return False
        time.sleep(START_POLL)


def plan(records: _t.Iterable[dict], agents: _t.Sequence[dict]) -> list[tuple[dict, str, dict | None]]:
    """(record, action, its live agent entry) for each waiting record: `start` (an ask never run),
    `release`, `restart` (a background run is left from before and idle: stop it, then release),
    `open` (its window is open: skip), `busy` (its background run is still working: skip) or `hold`
    (`copied_out`: skip)."""
    by_session = {a.get("sessionId"): a for a in agents}
    out = []
    for rec in records:
        if not waiting(rec):
            continue
        live = by_session.get(rec["session"]) if rec["session"] else None
        if not rec["session"]:
            out.append((rec, "start", None))
        elif copied_out(rec):
            out.append((rec, "hold", live))
        elif live is None:
            out.append((rec, "release", None))
        elif live.get("kind") != "background":
            out.append((rec, "open", live))
        else:
            out.append((rec, "busy" if live.get("status") == "busy" else "restart", live))
    return out


def release(folder: pathlib.Path | None = None, *, run: Runner = subprocess.run,
            out: _t.TextIO = sys.stdout, only: str | None = None, limit: int | None = None,
            went: list[str] | None = None, home: pathlib.Path | None = None) -> int:
    """Resume every waiting parked session in the background, and start every waiting ask; `only`:
    just the record of that `key`; `limit`: at most that many, oldest parked first (the night
    scheduler's cap, `night.MAX_PARKED`), each one's key appended to `went`. 0, or 1 when the list
    can't be read or the background service refuses new sessions (`ServiceRefused`: the rest stay
    parked)."""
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
            try:
                if _start(rec, claude, folder, run=run, out=out, home=home):
                    went.append(key(rec))
            except ServiceRefused:
                return 1
            continue
        if action in ("open", "busy"):
            print(f"  skip  {label}: {'its window is still open' if action == 'open' else 'still working'}", file=out)
            continue
        if action == "hold":
            print(f"  hold  {label}: {copied_out(rec)}", file=out)
            continue
        message = rec.get("message") or DEFAULT_MESSAGE
        if not rec.get("answering"):   # an answer is the maintainer's words, which the ledger keeps as they are
            message = told(message)
        try:
            short = _resume(rec, live, claude, message, folder, run=run, out=out, home=home)
        except ServiceRefused:
            return 1
        if short is None:
            continue
        entry = {"message": message, "at": _now(), "id": short, **({"answer": True} if rec.pop("answering", False) else {})}
        rec["releases"] = [*(rec.get("releases") or []), entry]
        save(rec, folder)
        went.append(key(rec))
        print(f"  went  {label} → claude attach {short}", file=out)
    return 0


def _start_crash(short: str, since: _dt.datetime, home: pathlib.Path | None) -> str | None:
    """Why the background session `short`, launched at `since`, crashed on start, or None when it
    hasn't within `START_WATCH`. A `failed` older than `since` is an earlier run's. A state that can't
    be read counts as started: the file is undocumented."""
    deadline = time.monotonic() + START_WATCH
    while True:
        state = job_state(short, home)
        if state.get("state") == "failed" and _when(str(state.get("updatedAt")).replace("Z", "+00:00")) >= since:
            return str(state.get("detail") or "no reason given")
        if time.monotonic() >= deadline:
            return None
        time.sleep(START_POLL)


def _failed(rec: dict, why: str, folder: pathlib.Path | None, out: _t.TextIO) -> None:
    """A start or resume that didn't go: a `fail` line, and the reason saved as `start_failed`."""
    print(f"  fail  {rec.get('name') or rec['session'][:8]}: {why}", file=out)
    rec["start_failed"] = why
    save(rec, folder)


def _copies_gone(rec: dict, claude: str, folder: pathlib.Path | None, run: Runner) -> bool:
    """Stop again each copy of the session still listed after its last stop (`_resume`): whether all are gone."""
    left = [c for c in rec.get("copied") or [] if not c["stopped"]]
    for copy in left:
        copy["stopped"] = _now() if stop_run(copy["id"], claude, run) else None
    if left:
        save(rec, folder)
    return all(c["stopped"] for c in left)


def stop_copies(folder: pathlib.Path | None = None, *, run: Runner = subprocess.run) -> None:
    """`_copies_gone` for every record, held and closed ones too: the night scheduler calls it each tick."""
    claude = resolve_claude_bin()
    for rec in load(folder) if claude else []:
        _copies_gone(rec, claude, folder, run)


def start_background(argv: _t.Sequence[str], cwd: str | None, *, run: Runner = subprocess.run,
                     home: pathlib.Path | None = None) -> tuple[str | None, str]:
    """Run a `claude --bg …` and watch its start: (the session's short id, "") once it is past it, or (None, why
    it didn't go). Raises `ServiceRefused` when no other would go either."""
    since = _dt.datetime.now(_dt.timezone.utc)
    since = since.replace(microsecond=since.microsecond // 1000 * 1000)   # `updatedAt` is cut to milliseconds
    try:
        proc = run(argv, cwd=cwd, capture_output=True, text=True, encoding="utf-8", timeout=120, check=False)
    except (OSError, subprocess.TimeoutExpired) as e:
        return None, str(e)
    m = _BACKGROUNDED.search(proc.stdout or "")
    if proc.returncode != 0 or not m:
        return None, (proc.stderr or proc.stdout or "").strip()[:200]
    crash = _start_crash(m[1], since, home)
    if crash is None:
        return m[1], ""
    if _SERVICE_REFUSED.search(crash):
        raise ServiceRefused(crash)
    return None, f"crashed on start: {crash[:200]}"


def _launch(rec: dict, argv: list[str], cwd: str | None, folder: pathlib.Path | None, *, run: Runner,
            out: _t.TextIO, home: pathlib.Path | None) -> str | None:
    """`start_background` for the record: the new session's short id, or None when it didn't go (a `fail` line,
    and the reason saved as `start_failed`; the caller's save of a start that went drops an older one)."""
    try:
        short, why = start_background(argv, cwd, run=run, home=home)
    except ServiceRefused:
        _failed(rec, REFUSED_WHY, folder, out)
        print(f"  restart it: {RESTART_SERVICE}", file=out)
        raise
    if short is None:
        _failed(rec, why, folder, out)
        return None
    rec.pop("start_failed", None)
    return short


def model_flags(session: str, home: pathlib.Path | None = None) -> list[str]:
    """`--model <id>` for `claude --bg --resume`, which otherwise takes a window's session to the default model. []
    for one that was in the background before (it has a job folder): it keeps its options, and any flag starts a copy."""
    if ((home or claude_home()) / "jobs" / session[:8]).exists():
        return []
    model = session_model(session, home)
    return ["--model", model] if model else []


def _resume(rec: dict, live: dict | None, claude: str, message: str, folder: pathlib.Path | None, *, run: Runner,
            out: _t.TextIO, home: pathlib.Path | None) -> str | None:
    """`claude --bg --resume` the record's session from the folder it was launched in (`_launch`), once its idle
    run (`live`) and any copy left from before are stopped; not while one is still listed. A short id that
    isn't the session's own is a copy Claude Code started, because the session was still running: two of them
    would do the same work, and the record would watch the wrong one. It is stopped, and the record goes again
    at the next pass. `copied` keeps each copy and when it was seen gone (`stopped`, else
    None), for the plan's kill criterion."""
    if not _copies_gone(rec, claude, folder, run):
        _failed(rec, "a copy of it is still running", folder, out)
        return None
    if live is not None and not stop_run(str(live.get("id")), claude, run):
        _failed(rec, "its last run is still listed after a stop", folder, out)
        return None
    short = _launch(rec, [claude, "--bg", "--resume", rec["session"], *model_flags(rec["session"], home), message], rec.get("cwd") or None, folder,
                    run=run, out=out, home=home)
    if short is None or rec["session"].startswith(short):
        rec.pop("copies", None)
        return short
    stopped = _now() if stop_run(short, claude, run) else None
    rec["copies"] = int(rec.get("copies") or 0) + 1
    rec.setdefault("copied", []).append({"at": _now(), "id": short, "stopped": stopped})
    _failed(rec, f"resuming it started a copy ({short}, {'stopped' if stopped else f'still listed: claude stop {short}'})", folder, out)
    return None


def copied_out(rec: dict) -> str | None:
    """Why the record isn't resumed any more, or None: resuming it started `MAX_COPIES` copies in a row. Each
    reads the whole conversation again, so it is left for the maintainer (parking it again starts over)."""
    copies = int(rec.get("copies") or 0)
    return f"resuming it started {copies} copies in a row: park it again" if copies >= MAX_COPIES else None


def failed_starts(records: _t.Iterable[dict]) -> list[tuple[dict, str]]:
    """(record, why) for each parked record whose last start failed. A resume's is in `stalled`."""
    return [(r, r["start_failed"]) for r in records if waiting(r) and r.get("start_failed")]


class Stop(_t.NamedTuple):
    """How a session's last real turn ended when the CLI, not the agent, ended it (`limit_stop`)."""
    message: str
    lifts: _dt.datetime   # when a resume may go: the limit's reset, or the error turn + `ERROR_BACKOFF`
    limit: bool           # the usage/spend limit (everything waits for it); False: an API error


def _real_turn(entry: dict) -> bool:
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


def _last_turn(session: str, home: pathlib.Path | None = None) -> dict | None:
    """The session's last real turn (`_real_turn`), or None when there is none or it can't be read."""
    for transcript in session_transcripts(session, home)[:1]:
        try:   # newest first; notifications and reminders can follow, hence the recap's width
            return next((r for r in _tail_entries(transcript, RECAP_TAIL_BYTES) if _real_turn(r)), None)
        except OSError:
            return None
    return None


def mid_turn(session: str, home: pathlib.Path | None = None) -> bool | None:
    """Whether the session's transcript ends in the middle of a turn: on a prompt, a tool call or a tool's result
    with no closing reply, but not on a question dialog, which waits for an answer. Once its process is gone, that turn was cut off. None when it can't be told, as
    right after a compaction: Claude Code compacts idle sessions too."""
    for transcript in session_transcripts(session, home)[:1]:
        try:
            entries = list(_tail_entries(transcript, RECAP_TAIL_BYTES))
        except OSError:
            return None
        for e in entries:
            message = e.get("message") or {}
            if e.get("type") not in ("user", "assistant") or e.get("isSidechain") or e.get("isMeta") \
                    or local_command(e):
                continue
            if e["type"] == "assistant":
                stop = message.get("stop_reason")
                asks = any(c.get("name") in ("AskUserQuestion", "ExitPlanMode") for c in message.get("content") or []
                           if isinstance(c, dict))
                return None if stop is None else stop == "tool_use" and not asks
            if e.get("isCompactSummary"):
                return None
            content = message.get("content")
            text = content if isinstance(content, str) else " ".join(
                str(c.get("text") or "") for c in content or [] if isinstance(c, dict))
            if "[Request interrupted by user" in text:
                return False
            return True
    return None


def limit_stop(session: str, home: pathlib.Path | None = None) -> Stop | None:
    """A `Stop` when the session's last real turn (`_real_turn`) is the CLI's own refusal or error turn
    (`synthetic_limit`, `api_error`), else None: a turn after it means it went on. A limit lifts at the
    refusal's `resetsAt` when the row carries it, else at the message's clock time read as of when it
    was written (not now: "resets 8:50pm" read the next morning is last night's); an API error has no
    reset, so it may be resumed `ERROR_BACKOFF` after it."""
    last = _last_turn(session, home)
    if last is None:
        return None
    limit = synthetic_limit(last)
    epoch = limit_resets_at(last)
    message = limit or api_error(last)
    if not message:
        return None
    written = _when(str(last.get("timestamp") or "").replace("Z", "+00:00"))
    if not (limit or epoch or last.get("apiErrorStatus") == 429):
        return Stop(message, written + ERROR_BACKOFF, False)
    lifts = (_dt.datetime.fromtimestamp(epoch, _dt.timezone.utc) if epoch
             else parse_reset(message, written) or written + RESET_FALLBACK)
    return Stop(message, lifts, True)


def limit_resets(since: _dt.datetime, home: pathlib.Path | None = None) -> list[_dt.datetime]:
    """When each 5-hour limit that refused any session of this machine lifts or lifted, from `since` on,
    sorted: read from the refusals in the transcripts (a subagent's and a headless run's too). A weekly
    limit's reset, or a refusal that carries none, says nothing about the window and is left out."""
    out: set[_dt.datetime] = set()
    for path in ((home or claude_home()) / "projects").rglob("*.jsonl"):
        try:
            if path.stat().st_mtime < (since - WINDOW).timestamp():
                continue   # last written before a window that could lift after `since` opened
            with path.open("rb") as fh:
                rows = [json.loads(line) for line in fh if b'"<synthetic>"' in line and b'"five_hour"' in line]
        except (OSError, ValueError):
            continue
        for row in rows:
            epoch = limit_resets_at(row) if synthetic_limit(row) or api_error(row) else None
            if epoch and row["quotaLimits"].get("rateLimitType") == "five_hour" and epoch >= since.timestamp():
                out.add(_dt.datetime.fromtimestamp(epoch, _dt.timezone.utc))
    return sorted(out)


def out_of_resumes(rec: dict, stop: Stop, now: _dt.datetime) -> str | None:
    """Why a stopped session isn't resumed now, or None while it may be: after an API error, resumed
    `MAX_ERROR_RESUMES` times in this run (since it was last parked: left for the maintainer), or
    `MAX_LIMIT_RESUMES` times within a day (it goes on once a day has passed), or it only copies (`copied_out`)."""
    if copied_out(rec):
        return copied_out(rec)
    rel = rec.get("releases") or []
    started = run_started(rec)
    errors = [r for r in rel if r.get("stop") == "error" and started is not None and _when(r.get("at")) >= started]
    if not stop.limit and len(errors) >= MAX_ERROR_RESUMES:
        return f"resumed {len(errors)} times after an API error this run: left for you"
    day = [r for r in rel if r.get("resume") and now - _when(r.get("at")) < _dt.timedelta(days=1)]
    if len(day) >= MAX_LIMIT_RESUMES:
        return f"resumed {len(day)} times today, again once a day has passed"
    return None


def stalled(records: _t.Iterable[dict], busy: _t.Container[str] = (), home: pathlib.Path | None = None,
            now: _dt.datetime | None = None) -> list[tuple[dict, str]]:
    """(record, why) for each released, unfinished session whose last real turn the CLI stopped and
    that isn't working (`busy`: session ids with a turn running): out of resumes, or waiting for one."""
    now = now or _dt.datetime.now(_dt.timezone.utc)
    out = []
    for rec in records:
        if waiting(rec) or rec.get("finished") or not rec["session"] or rec["session"] in busy:
            continue
        stop = limit_stop(rec["session"], home)
        if stop is None:
            continue
        held = out_of_resumes(rec, stop, now)
        kind = "limit" if stop.limit else "API error"
        why = (f"{kind}, {held}" if held else
               f"{kind}, resumable {'from' if now < stop.lifts else 'since'} {stop.lifts.astimezone():%a %H:%M}")
        out.append((rec, f"{why}; {rec['start_failed']}" if rec.get("start_failed") else why))
    return out


def resume_limited(folder: pathlib.Path | None = None, *, run: Runner = subprocess.run, out: _t.TextIO = sys.stdout,
                   now: _dt.datetime | None = None, home: pathlib.Path | None = None, limit: int | None = None,
                   which: _t.Callable[[dict], bool] | None = None, went: list[str] | None = None) -> int:
    """Resume, with `CONTINUE_MESSAGE`, each released session the usage limit stopped, once it has
    lifted; one whose limit still holds waits for the next pass. `which`: only records it accepts (the
    night scheduler's day ticks take only runs started by day); `limit` / `went`, and the return: as
    `release`."""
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
        label, lifts = rec.get("name") or rec["session"][:8], stop.lifts
        live = by_session.get(rec["session"])
        if live is not None and (live.get("kind") != "background" or live.get("status") == "busy"):
            continue   # a window someone opened on it, or a turn still running
        if now < lifts + RESET_GRACE:
            print(f"  wait  {label}: {'limit lifts' if stop.limit else 'API error, retry from'} {lifts.astimezone():%a %H:%M}",
                  file=out)
            continue
        held = out_of_resumes(rec, stop, now)
        if held:
            print(f"  hold  {label}: {held}", file=out)
            continue
        # a PR merged in this run doesn't end it: the stop may have cut off work after it (`finish`)
        if limit is not None and len(went) - first >= limit:
            print(f"  queue {label}: {limit} resumed this pass, the rest wait their turn", file=out)
            continue
        message = told(CONTINUE_MESSAGE if stop.limit else ERROR_MESSAGE)
        try:
            short = _resume(rec, live, claude, message, folder, run=run, out=out, home=home)
        except ServiceRefused:
            return 1
        if short is None:
            continue
        rec["releases"] = [*rec["releases"], {"message": message, "at": _now(), "id": short, "resume": True,
                                              "stop": "limit" if stop.limit else "error"}]
        save(rec, folder)
        went.append(key(rec))
        print(f"  went  {label}: {'limit lifted' if stop.limit else 'after an API error'} → claude attach {short}", file=out)
    return 0


def _start(rec: dict, claude: str, folder: pathlib.Path | None, *, run: Runner, out: _t.TextIO,
           home: pathlib.Path | None) -> bool:
    """Start a never-run ask: a new background session named for it, in its worktree, told its ask
    with the instruction text last (the ledger cuts it off there). The start is its first `releases`
    entry, so release never sends it again, and the session id comes from `claude agents --json`."""
    label, message = rec.get("name") or rec["ask"], told(rec.get("message") or DEFAULT_MESSAGE)
    short = _launch(rec, [claude, "--bg", "-n", label, f"{rec.get('prompt', '').rstrip()}\n\n{message}"],
                    rec.get("worktree") or rec.get("cwd") or None, folder, run=run, out=out, home=home)
    if short is None:
        return False
    for attempt in range(3):   # listed at once on 2.1.336; a slow daemon gets two more looks
        live = next((a for a in background_agents(run) or [] if a.get("id") == short), {})
        if live.get("sessionId") or attempt == 2:
            break
        time.sleep(2)
    rec["session"] = str(live.get("sessionId") or "")
    rec["releases"] = [*(rec.get("releases") or []), {"message": message, "at": _now(), "id": short}]
    save(rec, folder)
    print(f"  went  {label} → claude attach {short}" + ("" if rec["session"] else
          " (its session id wasn't listed: the ledger can't tell its first prompt from the ask)"), file=out)
    return True


def finish(folder: pathlib.Path | None = None, *, run: Runner = subprocess.run,
           out: _t.TextIO = sys.stdout, home: pathlib.Path | None = None) -> int:
    """Stop each released session whose PR merged, or that is done with no PR open (`settled`), and that
    isn't working; mark its record finished.
    Not one whose last real turn the CLI stopped (`limit_stop`): the stop may have cut off work after
    the merge (a subagent's, in another worktree), so `resume_limited` resumes it, and it shows as
    stalled (`stalled`) once out of resumes. Nor one that asks the maintainer something (`asks_you`): what it
    could do without them may have merged, and closing it would drop the question."""
    claude, agents = resolve_claude_bin(), background_agents(run)
    if claude is None or agents is None:
        print("finish: can't read `claude agents --json`; nothing stopped", file=out)
        return 1
    by_session = {a.get("sessionId"): a for a in agents}
    for rec in load(folder):
        fill_session(rec, agents, folder)
        if waiting(rec) or rec.get("finished") or rec["session"] and limit_stop(rec["session"], home) is not None \
                or asks_you(rec, home) is not None or not (merged(rec, before_run=True) or settled(rec, home)):
            continue
        live = by_session.get(rec["session"]) if rec["session"] else None
        if live is not None and (live.get("kind") != "background" or live.get("status") == "busy"):
            continue   # a window someone opened on it, or still finishing a turn
        if not _copies_gone(rec, claude, folder, run) or live is not None and not stop_run(str(live.get("id")), claude, run):
            print(f"  wait  {rec.get('name') or rec['session'][:8]}: done, but it or a copy is still listed after a stop", file=out)
            continue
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


def is_weekend(now: _dt.datetime) -> bool:
    """Saturday 20:00 to Monday 06:00: the nightly fix goes before parked work, by day too (`night.py`)."""
    day = now.weekday()
    return day == 6 or (day == 5 and now.hour >= NIGHT_START) or (day == 0 and now.hour < CUTOFF)


def release_when(now: _dt.datetime | None = None) -> str:
    """When the night scheduler releases a session parked `now`, for the line that says so."""
    now = now or _dt.datetime.now()
    if is_weekend(now) or is_weekend(now + _dt.timedelta(hours=NIGHT_START - CUTOFF)):   # from Saturday 06:00
        return "Monday 20:00, or sooner if the weekend's fixes run out"
    return "20:00"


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
    print(f"parked {rec['name'] or session[:8]} ({rec['branch'] or 'no branch'}): released {release_when()};"
          " now with `pixi run release`. Close this window, or leave it: it closes after 3 idle hours.", file=out)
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
    ls.add_argument("--drop", metavar="NAME", help="take a parked session (name or id prefix) out of the release, or close a released one")
    args = ap.parse_args(argv)
    if args.cmd == "park":
        return park(args.message)
    if args.cmd == "list":
        if args.drop:
            ok = unpark(args.drop)
            print(f"{args.drop}: {'closed, not released again' if ok else 'no parked session by that name'}")
            return 0 if ok else 1
        records = load()
        failed = {key(r): why for r, why in failed_starts(records)}
        asks = {key(r): why for r, why in waiting_on_you(records)}
        for rec in records:
            state = (("parked" if rec["session"] else f"starts {release_when()}") if waiting(rec) else "finished" if rec.get("finished")
                     else f"released → claude attach {rec['releases'][-1].get('id')}")
            why = f" (last start failed: {failed[key(rec)]})" if key(rec) in failed else ""
            why += f" (needs you: {asks[key(rec)]})" if key(rec) in asks else ""
            print(f"  {rec.get('name') or rec['session'][:8]:<16} {rec.get('branch') or '—':<40} {state}{why}")
        if REFUSED_WHY in failed.values():
            print(f"  restart it: {RESTART_SERVICE}")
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
