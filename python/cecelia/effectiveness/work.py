"""The work list `pixi run recital-console` opens with: one row per piece of work, not per session.

A piece of work is a PR, or a session's branch before its PR, or else the session itself; the sessions
on it are details of its row. `gather` reads GitHub, git, Claude Code's session files and the parked
records (seconds, so the console runs it in a thread); `build` is the pure join, so tests drive it with
made-up rows. All that is stored is what the maintainer says with a key: a hold, or "done"
(`<state dir>/work/`). Design: `docs/todo/WORK_LIST_PLAN.md`.
"""
from __future__ import annotations

import dataclasses
import datetime as _dt
import itertools
import json
import pathlib
import re
import subprocess
import typing as _t

from cecelia.utils.atomic_io import write_atomic, write_json_atomic

from . import open_sessions, park
from .agents import AgentRow, agent_rows, ci_state, pr_by_branch
from .auto_run import parse_time
from .claude_cli import resolve_claude_bin
from .claude_sessions import (claude_home, job_state, last_said_at, latest_recap, live_sessions,
                              session_transcripts, titled)
from .git_context import branch_worktrees, git_output, merge_conflicts, merged_prs_since, pr_url_state, recent_prs
from .park import last_reply, questions   # noqa: F401  the view reads `last_reply` here
from .state import state_dir
from .stranded import Stray

#: The sections, in the order they are drawn.
NEEDS_YOU, STUCK, RUNNING, PARKED, REBOOT, HOLD, MERGED, ENDED, IDLE, NOBODY = (
    "waiting for you", "stuck", "running", "parked", "open before the reboot", "on hold", "merged",
    "ended, not finished", "idle", "nobody on it")
PARKED_WHY = "waits for the night run"
SECTIONS = (NEEDS_YOU, STUCK, RUNNING, PARKED, REBOOT, NOBODY, IDLE, HOLD, MERGED, ENDED)
#: Those over with, which the list folds into one line.
TO_LOOK_OVER = (MERGED, ENDED)

#: How long a merged PR stays listed when nobody marks it done.
MERGED_STAYS = _dt.timedelta(days=1)

#: The PR states nothing more happens to.
_OVER = ("MERGED", "CLOSED")


@dataclasses.dataclass(frozen=True)
class Job:
    """A background session as Claude Code last wrote it (`jobs/<id>/state.json`), running or ended."""
    session_id: str
    name: str
    prs: frozenset[int] = frozenset()
    blocked: str | None = None   # what it says it needs, while it is blocked on the maintainer


@dataclasses.dataclass(frozen=True)
class Work:
    key: str                  # names its note file: `pr-3536`, `session-<id>`
    section: str
    title: str
    why: str = ""             # where it stands, in a few words
    pr: int | None = None
    notes: tuple[str, ...] = ()
    session_id: str = ""      # the conversation `Enter` opens
    session_name: str = ""
    bg: bool = False          # that conversation has no window, so it can be opened here
    branch: str = ""
    worktree: str = ""        # the folder of the checkout it is in
    asks: tuple[str, ...] = ()   # every question of that conversation's last reply
    stamp: str = ""           # what a "done" was given for: it counts only while this is the same
    stray: Stray | None = None   # a worktree nobody is on: `Enter` starts a session that finishes it
    over: tuple[str, ...] = ()   # the background sessions of merged work with nothing left to do: "done" stops them
    reopen: dict | None = None   # its `open_sessions` record: it runs nowhere, and `Enter` brings it back first
    ended: bool = False       # its background session runs no more; `Enter` still opens the conversation
    merged_at: _dt.datetime | None = None   # or when a session that finished others' PRs was over with them
    auto: bool = False        # that session is `judge-review --auto`'s fix agent: no window, nothing to open


# ── What the maintainer said ────────────────────────────────────────────────────────────────

#: A note's field for a session the maintainer ended (`close_done.end_session`): when they did. A fact, not a
#: stamp like "done" — the session is over, so no reading of what it left can bring its row back. It lasts until
#: the session does something again: `claude --resume` brings one back, and from then on it is work like any
#: other, so `follow_ends` forgets the end. A session silent since is the one that was stopped, on its way out.
FINISHED = "finished"


def session_of(key: str) -> str:
    """The session a row's own key names, or "" for a PR's or a worktree's row. Not `Work.session_id`, which is
    the conversation `Enter` opens and is empty on a parked row: that session may never have run in the
    background, so there is nothing to open, but the row is still its own and `d` there still ends it."""
    return key[len("session-"):] if key.startswith("session-") else ""


def notes_dir() -> pathlib.Path:
    return state_dir() / "work"


def load_notes(folder: pathlib.Path | None = None) -> dict[str, dict]:
    """Every saved note by row key; an unreadable file is skipped."""
    out = {}
    for path in (folder or notes_dir()).glob("*.json"):
        try:
            note = json.loads(path.read_text(encoding="utf-8"))
        except (OSError, ValueError):
            continue
        if isinstance(note, dict):
            out[path.stem] = note
    return out


def save_note(key: str, note: dict | None, folder: pathlib.Path | None = None) -> None:
    """Save the row's note; None removes it."""
    folder = folder or notes_dir()
    if note is None:
        (folder / f"{key}.json").unlink(missing_ok=True)
        return
    folder.mkdir(parents=True, exist_ok=True)
    write_json_atomic(folder / f"{key}.json", note)


def hold_note(reason: str) -> dict:
    """A hold; `until #3511` in the reason ends it when that PR is merged."""
    until = re.search(r"\buntil #(\d+)", reason)
    return {"hold": reason.strip() or "no reason given", "until": int(until[1]) if until else None}


def end_hold(key: str, folder: pathlib.Path | None = None) -> None:
    """End the row's hold and keep when: merged in the meantime, it is listed for `MERGED_STAYS` from here on."""
    save_note(key, {"hold_ended": _dt.datetime.now(_dt.timezone.utc).isoformat()}, folder)


def started(folder: pathlib.Path | None = None) -> _dt.datetime:
    """When the list was first opened here. Work that ended before is not loaded as a backlog."""
    folder = folder or notes_dir()
    path = folder / "started"
    try:
        return _dt.datetime.fromisoformat(path.read_text(encoding="utf-8").strip())
    except (OSError, ValueError):
        now = _dt.datetime.now(_dt.timezone.utc)
        folder.mkdir(parents=True, exist_ok=True)
        with write_atomic(path) as f:
            f.write(now.isoformat())
        return now


def follow_holds(works: _t.Iterable[Work], folder: pathlib.Path | None = None) -> None:
    """Move a session's hold to the PR it has opened since: the work is the same, its row's key is not."""
    works = list(works)
    notes, rows = load_notes(folder), {w.key for w in works}
    for w in works:
        old = f"session-{w.session_id}"
        if w.pr and w.stamp == "OPEN" and old not in rows and (notes.get(old) or {}).get("hold"):
            if not (notes.get(w.key) or {}).get("hold"):
                save_note(w.key, notes[old], folder)
            save_note(old, None, folder)


def said_at(session: str, home: pathlib.Path | None = None) -> str:
    """When anything was last said in `session`, over its transcripts; "" if nothing was, or none can be read:
    a reading of the list is worth more than one unreadable transcript, as in `before_reboot`."""
    try:
        return max((last_said_at(t) for t in session_transcripts(session, home)), default="")
    except OSError:
        return ""


def follow_ends(folder: pathlib.Path | None = None, records: _t.Sequence[dict] = (),
                reboot: _t.Sequence[dict] = (), home: pathlib.Path | None = None) -> None:
    """Forget the end of a session that has done something since: `claude --resume` brings a conversation back,
    and work done in it is work like any other. Each `FINISHED` note is weighed against the session itself —
    its last reply, a park record made since, the moment a reboot closed it — and not against a row of its own,
    which it has none of while it is on an open PR's row, and none at all while the console is closed. That
    costs one transcript tail per ended session a reading, beside the `gh` calls `gather` already makes."""
    notes = load_notes(folder)
    parked = {r["session"]: r.get("parked_at") for r in records if r.get("session")}
    closed = {r["session"]: r.get("last_seen") for r in reboot if r.get("session")}
    for key, note in notes.items():
        if not (end := note.get(FINISHED)) or not (session := session_of(key)):
            continue
        since = max(_when(x) for x in (said_at(session, home), parked.get(session), closed.get(session)))
        if since > _when(end):
            save_note(key, {k: v for k, v in note.items() if k != FINISHED} or None, folder)


def settle(folder: pathlib.Path | None = None, off_main: _t.Container[int] = (),
           state_of: _t.Callable[[str], str | None] = pr_url_state) -> None:
    """End each hold whose PR has merged, but not while that PR is only in another PR's branch
    (`off_main`). The PR itself is asked, however old: the hold would come back once that PR has left the
    newest ones."""
    for key, note in load_notes(folder).items():
        if note.get("until") and note["until"] not in off_main and state_of(str(note["until"])) == "MERGED":
            end_hold(key, folder)


# ── Reading ─────────────────────────────────────────────────────────────────────────────────

def _when(ts: object) -> _dt.datetime:
    return parse_time(ts) or _dt.datetime.min.replace(tzinfo=_dt.timezone.utc)


def read_jobs(since: _dt.datetime, home: pathlib.Path | None = None) -> list[Job]:
    """The background sessions, with the PRs each opened. One that asks for something counts only if it
    has written since `since`; one that opened a PR always does, so an old PR still finds its session."""
    out = []
    for path in ((home or claude_home()) / "jobs").glob("*/state.json"):
        state = job_state(path.parent.name, home)
        try:
            prs = frozenset(int(c["id"]) for c in state.get("children") or ()
                            if c.get("kind") == "pr" and str(c.get("id")).isdigit())
            # `blocked` alone is also a session resumed with no message: idle, nothing asked
            blocked = state.get("state") == "blocked" and state.get("needs") and _when(state.get("updatedAt")) >= since
            job = Job(str(state["sessionId"]), titled(str(state.get("name") or path.parent.name), str(state["sessionId"]), home), prs,
                      str(state["needs"]) if blocked else None)
        except (KeyError, TypeError, AttributeError):   # unreadable, or not the shape we know
            continue
        if job.prs or job.blocked:
            out.append(job)
    return out


class Conflicts:
    """Which pairs of open PRs conflict with each other, though each merges with `main`: GitHub tests
    a PR only against its base. A pair is tested once per pair of heads."""

    def __init__(self, test: _t.Callable[[str, str], list[str] | None] = merge_conflicts):
        self._test = test
        self._seen: dict[tuple[str, str], list[str] | None] = {}

    def pairs(self, prs: _t.Iterable[dict]) -> dict[int, list[tuple[int, list[str]]]]:
        """`{PR: [(the other PR, conflicting files)]}`. A PR that conflicts with its base is left out
        (its row says so already); a pair whose commits aren't in this clone is unknown, not clean."""
        heads = [(p["number"], p["headRefOid"]) for p in prs
                 if p.get("state") == "OPEN" and p.get("headRefOid") and p.get("mergeable") != "CONFLICTING"]
        out: dict[int, list[tuple[int, list[str]]]] = {}
        seen = {}
        for (a, sha_a), (b, sha_b) in itertools.combinations(sorted(heads), 2):
            pair = (sha_a, sha_b)
            files = self._seen.get(pair)
            seen[pair] = files = files if files is not None else self._test(*pair)
            if files:
                out.setdefault(a, []).append((b, files))
                out.setdefault(b, []).append((a, files))
        self._seen = seen
        return out


def stop_over(session_id: str, run: park.Runner = subprocess.run, home: pathlib.Path | None = None) -> bool:
    """Stop a background session of a merged PR (`Work.over`): whether it has ended. The row can be older than the
    session's last turn, so it is asked again first: one that works, asks something, hit a limit or
    has a wake-up or a task pending stays."""
    claude, agents = resolve_claude_bin(), park.background_agents(run)
    live = next((a for a in agents or () if a.get("sessionId") == session_id and a.get("pid")), None)
    if claude is None or live is None:
        return agents is not None and live is None
    job = job_state(str(live.get("id")), home)
    pending = job.get("inFlight") or {}
    if (live.get("kind") != "background" or live.get("status") != "idle" or questions(session_id, home)
            or job.get("needs") or job.get("selfWake") or pending.get("tasks") or pending.get("queued") or park.limit_stop(session_id, home) is not None):
        return False
    return park.stop_run(str(live["id"]), claude, run)


def before_reboot() -> list[dict]:
    """`open_sessions.before_reboot`, each with what a name doesn't say: the questions nobody answered (`asks`), its
    `recap`, and the `branch` and `worktree` it worked in, while that is there."""
    out = []
    for rec in open_sessions.before_reboot():
        recap = None
        for transcript in session_transcripts(rec["session"])[:1]:
            try:
                recap = latest_recap(transcript)
            except OSError:
                pass
        top = park.session_checkout(rec["session"])
        out.append({**rec, "asks": questions(rec["session"]), "recap": recap[1] if recap else "",
                    "worktree": pathlib.Path(top).name if top else "",
                    "branch": (git_output("branch", "--show-current", cwd=top) or "") if top else ""})
    return out


class Snapshot(_t.NamedTuple):
    """One reading: the rows before the maintainer's notes."""
    works: list[Work]
    at: _dt.datetime | None = None   # when it was read
    main_kept: str = ""              # why the main checkout is behind (`stranded.main_kept`)
    reboot: _t.Sequence[dict] = ()   # the sessions a reboot closed, but those the night run or a park record has


def gather(conflicts: Conflicts, folder: pathlib.Path | None = None, strays: _t.Sequence[Stray] = (),
           main_kept: str = "") -> Snapshot | None:
    """The list as it stands now, or None when GitHub can't be asked (the console keeps the last one).
    `strays`: `stranded.read`, which is slower and so read less often."""
    newest = recent_prs()
    opened = recent_prs(limit=200, state="open")   # every open one, however old
    since = started(folder)
    # Every one merged since, however many: only `d` and `MERGED_STAYS` take one off the list.
    landed = merged_prs_since(since.date().isoformat(), limit=1000,
                              fields="number,title,headRefName,baseRefName,state,mergedAt")
    if newest is None or opened is None or landed is None:
        return None
    prs = list({p["number"]: p for p in (*landed, *newest, *opened)}.values())
    prs.sort(key=lambda p: -p["number"])
    by_branch = pr_by_branch(prs)
    settle(folder, {p["number"] for p in prs if p.get("state") == "MERGED" and not _reached_main(p, by_branch)})
    records = park.load()
    sessions = live_sessions() or []
    busy = {s.session_id for s in sessions if s.status == "busy"}
    stops = {s.session_id: stop.message for s in sessions
             if s.session_id not in busy and not s.auto and (stop := park.limit_stop(s.session_id)) and stop.limit}
    waiting = park.waiting_on_you(records, busy, over=True)
    # One released before the list began that asks nothing isn't news: folded, not dropped.
    left = [(r, why) for r, why in waiting if why == park.DELIVERED or why == park.NO_PR
            and not any(_when(x.get("at")) >= since for x in r.get("releases") or ())]
    asked = [x for x in waiting if x not in left]
    left = [({**r, "over_at": park.delivered(r)} if why == park.DELIVERED else r, why) for r, why in left]
    stalled, reboot = park.stalled(records, busy), before_reboot()
    theirs = {r["session"] for r in records if park.waiting(r)} | {r["session"] for r, _ in (*stalled, *waiting)}
    works = build(prs, agent_rows(sessions, [], prs), jobs=read_jobs(since), conflicts=conflicts.pairs(prs),
                  parked=[r for r in records if park.waiting(r)], stalled=stalled, asked=asked,
                  limit_stops=stops, since=since, left=left, strays=strays, worktrees=branch_worktrees(),
                  reboot=reboot,
                  asks={s.session_id: q for s in sessions   # the fix agent (`auto`) never waits for anyone
                        if s.session_id not in busy and not s.auto and (q := questions(s.session_id))})
    follow_holds(works, folder)
    follow_ends(folder, records, reboot)
    return Snapshot(works, _dt.datetime.now(_dt.timezone.utc), main_kept,
                    [r for r in reboot if r["session"] not in theirs])


# ── The join ────────────────────────────────────────────────────────────────────────────────

def _asking(asks: _t.Sequence[str]) -> str:
    return (f"({len(asks)} questions) " if len(asks) > 1 else "") + asks[0]


def _session_state(rows: _t.Sequence[AgentRow], jobs: _t.Sequence[Job], limit_stops: _t.Mapping[str, str],
                   stalled: _t.Mapping[str, str], asked: _t.Mapping[str, str],
                   asks: _t.Mapping[str, _t.Sequence[str]]) -> tuple[str, str, str] | None:
    """(section, why, session id) from the sessions on one piece of work, most urgent first, or None
    when they say nothing: all ended or idle."""
    ended = [j for j in jobs if all(j.session_id != r.session_id for r in rows)]
    for sid in [r.session_id for r in rows] + [j.session_id for j in ended]:
        if asks.get(sid):
            return NEEDS_YOU, _asking(asks[sid]), sid
    for sid in [r.session_id for r in rows] + [j.session_id for j in ended]:
        if sid in asked:
            return NEEDS_YOU, asked[sid], sid
    for j in ended:
        if j.blocked:
            return NEEDS_YOU, j.blocked, j.session_id
    for r in rows:
        if r.session_id in limit_stops and not r.bg:   # only typing in its window makes it go on
            return NEEDS_YOU, "usage limit: continue it in its window", r.session_id
    for sid in [r.session_id for r in rows] + [j.session_id for j in ended]:
        if sid in stalled:   # it resumes by itself, unless it is out of resumes
            return RUNNING if "resumable" in stalled[sid] else STUCK, stalled[sid], sid
    for r in rows:
        if r.status != "idle":
            return RUNNING, "working" if r.status == "busy" else "waits for a command it runs", r.session_id
    return None


def _failed_checks(pr: dict) -> int:
    return sum(ci_state([c]) == "fail" for c in pr.get("statusCheckRollup") or ())


def _pr_state(pr: dict, by_branch: _t.Mapping[str, dict]) -> tuple[str, str]:
    """(section, why) from GitHub alone. Only what is known to run reads as running."""
    ci = ci_state(pr.get("statusCheckRollup") or ())
    if pr.get("mergeable") == "CONFLICTING":
        return STUCK, f"conflicts with {pr.get('baseRefName') or 'main'}"
    if ci == "fail":
        n = _failed_checks(pr)
        return STUCK, f"{n} check{'s' if n != 1 else ''} red"
    if ci == "running":
        return RUNNING, "checks running"
    if pr.get("isDraft"):
        return STUCK, "a draft"
    if pr.get("autoMergeRequest"):
        return RUNNING, "merges by itself"
    base = pr.get("baseRefName") or "main"
    if base != "main":
        under = by_branch.get(base)
        return STUCK, f"merge #{under['number']} first" if under and under.get("state") == "OPEN" else f"goes into {base}, not main"
    if ci is None:
        return STUCK, "no checks ran"
    if pr.get("mergeable") != "MERGEABLE":
        return RUNNING, "GitHub is still checking for conflicts"
    return NEEDS_YOU, "green, not set to merge"


def _reached_main(pr: dict, by_branch: _t.Mapping[str, dict]) -> bool:
    """Whether a merged PR's work is on `main`: a stacked one is only once the PR it went into has
    merged, and only if that happened after it."""
    seen = set()
    while (base := pr.get("baseRefName") or "main") != "main":
        under = by_branch.get(base)
        if (base in seen or under is None or under.get("state") != "MERGED"
                or _when(under.get("mergedAt")) < _when(pr.get("mergedAt"))):
            return False
        seen.add(base)
        pr = under
    return True


def apply_notes(snap: Snapshot, notes: _t.Mapping[str, dict]) -> list[Work]:
    """The rows in the order of `SECTIONS`, with the maintainer's holds on them and without what they
    marked done or ended, or what merged, or was let go from a hold since, more than `MERGED_STAYS` ago. A "done" ends when the row has changed;
    a session they ended (`FINISHED`) stays gone whichever reading of what it left builds the row, until
    `follow_ends` sees it act again; `settle` ends a hold."""
    out = []
    for work in snap.works:
        note = notes.get(work.key) or {}
        if note.get(FINISHED):
            continue
        if note.get("done") is not None and note["done"] == work.stamp:
            continue
        if note.get("hold"):
            work = dataclasses.replace(work, section=HOLD, why=note["hold"])
        if (work.section == MERGED and snap.at and work.merged_at
                and snap.at - max(work.merged_at, _when(note.get("hold_ended"))) > MERGED_STAYS):
            continue   # a session of it that still runs has its own row
        out.append(work)
    closed = {w.worktree for w in out if w.reopen}   # the worktree shows on the row of the session a reboot closed there
    out = [w for w in out if not (w.stray and w.worktree in closed)]
    order = {s: i for i, s in enumerate(SECTIONS)}
    return sorted(out, key=lambda w: (order[w.section], -(w.pr or 0), w.title))


def build(prs: _t.Sequence[dict], rows: _t.Sequence[AgentRow], *, since: _dt.datetime,
          jobs: _t.Sequence[Job] = (),
          conflicts: _t.Mapping[int, _t.Sequence[tuple[int, _t.Sequence[str]]]] | None = None,
          parked: _t.Sequence[dict] = (), stalled: _t.Sequence[tuple[dict, str]] = (),
          asked: _t.Sequence[tuple[dict, str]] = (), limit_stops: _t.Mapping[str, str] | None = None,
          asks: _t.Mapping[str, _t.Sequence[str]] | None = None, left: _t.Sequence[tuple[dict, str]] = (),
          worktrees: _t.Mapping[str, str] | None = None, strays: _t.Sequence[Stray] = (),
          reboot: _t.Sequence[dict] = ()) -> list[Work]:
    """Every piece of work once. `prs` is newest first."""
    conflicts, worktrees = conflicts or {}, worktrees or {}
    asks = {**{r["session"]: r["asks"] for r in reboot if r.get("asks")}, **(asks or {})}
    stalled_by = {r["session"]: why for r, why in stalled}
    asked_by = {r["session"]: why for r, why in asked}
    by_branch = pr_by_branch(prs)
    live = {r.session_id for r in rows}
    out: list[Work] = []
    placed: set[str] = set()   # sessions that have a row
    # what a park record or Claude Code says of a session outranks that a reboot closed it
    told_of = {r["session"] for r in (*parked, *(r for r, _ in (*stalled, *asked, *left)))} | {j.session_id for j in jobs if j.blocked}
    closed_ones = [r for r in reboot if r["session"] not in live | told_of]

    def told(row_sessions: _t.Sequence[AgentRow], row_jobs: _t.Sequence[Job]) -> tuple[str, str, str] | None:
        return _session_state(row_sessions, row_jobs, limit_stops or {}, stalled_by, asked_by, asks)

    for pr in prs:
        n, branch = pr["number"], pr.get("headRefName") or ""
        on = [r for r in rows if r.branch == branch and r.pr == n]
        opened = [j for j in jobs if n in j.prs]
        owners = [j for j in opened if j.session_id not in live or any(j.session_id == r.session_id for r in on)]
        away = len(opened) > len(owners)   # it is live on other work, where it has a row of its own
        open_ = pr.get("state") == "OPEN"
        if not open_ and (pr.get("state") != "MERGED" or _when(pr.get("mergedAt")) < since):
            continue
        here = {x.session_id for x in (*on, *owners)}
        waits = next((r for r in parked if r["session"] in here   # by branch only if it isn't live elsewhere
                      or (r.get("branch") == branch and r["session"] not in live)), None) if open_ else None
        said = told(on, owners) if open_ else None
        closed = None   # the session a reboot closed on this branch, when no other is on the PR
        if open_ and not here and waits is None:
            closed = next((r for r in closed_ones if r.get("branch") == branch and r["session"] not in placed), None)
        if closed and asks.get(closed["session"]):
            said = NEEDS_YOU, _asking(asks[closed["session"]]), closed["session"]
        notes_: list[str] = []
        if open_:
            section, why = _pr_state(pr, by_branch)
            if said and (said[0] == NEEDS_YOU or section == STUCK or said[0] == STUCK):
                # A question outranks everything; a session at work on a red PR is what moves it.
                section, why = said[0], f"{why}, {said[1]}" if section == STUCK else said[1]
            elif said and section == NEEDS_YOU:
                section, why = RUNNING, f"green, {said[1]}"
            if waits is not None:
                placed.add(waits["session"])
                if section != NEEDS_YOU:
                    section, why = PARKED, why
            if section == STUCK and not said:
                why += (", its session is idle" if on else ", its session ended" if owners else
                        ", its session is on other work" if away else ", the reboot closed its session" if closed else ", no session on it")
            notes_ += [f"conflicts with #{m} in {files[0]}" + (f" and {len(files) - 1} more" if len(files) > 1 else "")
                       for m, files in conflicts.get(n, ())]
            notes_ += [f"also holds #{p['number']}" for p in prs if p.get("state") == "MERGED"
                       and p.get("baseRefName") == branch and not _reached_main(p, by_branch)]
        elif _reached_main(pr, by_branch):
            section, why = MERGED, "merged"
        else:
            base = pr.get("baseRefName") or ""
            if (by_branch.get(base) or {}).get("state") == "OPEN":
                continue   # the PR it went into names it
            section, why = STUCK, f"merged into {base}, not main"
        owner = (said[2] if said else on[0].session_id if on else owners[0].session_id if owners
                 else closed["session"] if closed else "")
        window = next((r for r in on if r.session_id == owner), None)
        job = next((j for j in owners if j.session_id == owner), None)
        out.append(Work(f"pr-{n}", section, pr.get("title") or branch, why, n, tuple(notes_), owner,
                 window.name if window else job.name if job else closed.get("name", "") if closed else "",
                 bool(window.bg if window else job),
                 branch,
                 next((r.worktree for r in on if r.worktree), None) or worktrees.get(branch, ""),
                 tuple(asks.get(owner, ())), pr.get("state") or "",
                 merged_at=parse_time(pr.get("mergedAt")), auto=bool(window and window.auto),
                 reopen=closed))
        if closed:
            placed.add(closed["session"])
        if open_:   # a merged PR's session keeps its own row: it may ask something, or be on the next task
            placed |= {r.session_id for r in on} | {j.session_id for j in owners}

    for r in rows:
        if r.session_id in placed or r.auto or not r.readable:
            continue
        own = [j for j in jobs if j.session_id == r.session_id]
        waits = next((x for x in parked if x["session"] == r.session_id), None)
        said = told([r], own)
        recap = " ".join((r.recap[1] if r.recap else "").split())
        over = r.pr is not None and r.pr_state in _OVER
        section, why = (said[0], said[1]) if said else (
            IDLE, (f"{r.pr_state.lower()} · " if over else "") + (recap or "nothing asked"))
        if waits is not None and section != NEEDS_YOU:
            section, why = PARKED, PARKED_WHY
        out.append(Work(f"session-{r.session_id}", section, r.name, why, r.pr if over else None, (),
                 r.session_id, r.name, r.bg, r.branch or "", r.worktree or "", tuple(asks.get(r.session_id, ())),
                 r.said_at))
        placed.add(r.session_id)

    # Idle in the background, with no open PR and not on a branch that has yet to get one.
    idle = {w.session_id for w in out if w.section == IDLE and w.bg}
    merged = {p["number"] for p in prs if p.get("state") == "MERGED" and _reached_main(p, by_branch)}
    unlanded = {p["number"] for p in prs if p.get("state") in ("OPEN", "MERGED")} - merged
    stays = {j.session_id for j in jobs if j.blocked or j.prs & unlanded} | set(limit_stops or ())
    over = {r.session_id for r in rows if r.session_id in idle - stays
            and (r.pr in merged or r.branch in (None, "main"))}
    merged_one = {r.session_id for r in rows if r.pr in merged} | {j.session_id for j in jobs if j.prs & merged}
    for i, w in enumerate(out):
        if w.section == MERGED:
            ends = {r.session_id for r in rows if r.pr == w.pr} | {j.session_id for j in jobs if w.pr in j.prs}
            out[i] = dataclasses.replace(w, over=tuple(sorted(ends & over)))
        elif w.session_id in over & merged_one:
            out[i] = dataclasses.replace(w, over=(w.session_id,))

    # Sessions that run nowhere now: what they left must not vanish with them.
    ended = [(r["session"], r.get("name"), PARKED, PARKED_WHY) for r in parked]
    ended += [(r["session"], r.get("name"), NEEDS_YOU, why) for r, why in asked]
    ended += [(r["session"], r.get("name"), MERGED if why == park.DELIVERED else ENDED, why) for r, why in left]
    ended += [(r["session"], r.get("name"), RUNNING if "resumable" in why else STUCK, why) for r, why in stalled]
    ended += [(j.session_id, j.name, NEEDS_YOU, j.blocked) for j in jobs if j.blocked]
    branch_of = {r["session"]: r.get("branch") or "" for r in (*parked, *(r for r, _ in (*asked, *left, *stalled)))}
    over_at = {r["session"]: r.get("over_at") for r, _ in left}
    for sid, name, section, why in ended:
        if sid and sid in placed:
            continue
        placed.add(sid)
        name = name or sid[:8] or "a parked ask"
        opens = "" if section == PARKED else sid   # a parked one may never have run in the background
        out.append(Work(f"session-{sid or name}", section, name, why or "", None, (), opens, name, bool(opens),
                        branch := branch_of.get(sid, ""), worktrees.get(branch, ""), (),
                        # the same work once its last PR has landed: a "done" lasts
                        park.NO_PR if why == park.DELIVERED else why or "", merged_at=over_at.get(sid)))
    for rec in reboot:
        sid = rec["session"]
        if sid in placed or sid in live:
            continue
        placed.add(sid)
        name, branch, questions_ = rec.get("name") or sid[:8], rec.get("branch") or "", tuple(rec.get("asks") or ())
        seen, pr = parse_time(rec.get("last_seen")), by_branch.get(branch) if branch else None
        over = pr is not None and pr.get("state") in _OVER
        why = [f"open until {seen.astimezone():%a %H:%M}" if seen else "", pr["state"].lower() if over else "",
               _asking(questions_) if questions_ else " ".join((rec.get("recap") or "").split())]
        out.append(Work(f"session-{sid}", REBOOT, name, " · ".join(x for x in why if x), pr["number"] if over else None,
                        session_id=sid, session_name=name, branch=branch, worktree=rec.get("worktree") or "",
                        asks=questions_, stamp=str(rec.get("last_seen") or ""), reopen=rec))

    # beside a REBOOT row too: `apply_notes` shows it once that row is done
    named = {w.worktree for w in out if w.section not in (MERGED, REBOOT)} | {r.worktree for r in rows}
    out += [Work(f"tree-{s.name}", HOLD if s.held else NOBODY, s.title, s.held or s.why, branch=s.branch,
                 worktree=s.name, stray=s, stamp=s.stamp)
            for s in strays if s.name not in named and (by_branch.get(s.branch) or {}).get("state") != "OPEN"]
    return [dataclasses.replace(w, ended=w.bg and w.session_id not in live) for w in out]
