"""Work nobody is on, for the work list (`work.py`): the worktrees `prune-worktrees` keeps because they hold unsaved
or unmerged work, though no session, parked record or open PR has them. The survey is that tool's own
(`scripts/prune_worktrees.py`), so the list and the cleanup can't disagree. It takes about 15 s."""
from __future__ import annotations

import dataclasses
import os
import pathlib
import time
import typing as _t

from .claude_sessions import live_sessions
from .git_context import git_output, main_checkout, parse_worktree_list
from .night import judge_script, prune_script


@dataclasses.dataclass(frozen=True)
class Stray:
    path: str
    branch: str
    title: str
    why: str
    held: str = ""     # the reason of its `git worktree lock`: someone keeps it on purpose
    stamp: str = ""    # its commit and how much is unsaved
    refs: tuple[str, ...] = ()   # the issues a stopped night fix was for

    @property
    def name(self) -> str:
        return pathlib.Path(self.path).name


def pick(survey: _t.Iterable[tuple[_t.Any, str, str]], prune: _t.Any, *, locks: _t.Mapping[str, str],
         stopped: _t.Mapping[str, _t.Sequence[dict]], goes_on: _t.Callable[[_t.Sequence[dict]], bool]) -> list[Stray]:
    """The survey's rows that hold work nobody is on. One created today is judged as if it were older:
    `FRESH` only keeps the cleanup away from it."""
    out = []
    for f, bucket, why in survey:
        if bucket == prune.FRESH:
            bucket, why = prune.classify(dataclasses.replace(f, age_seconds=prune.FRESH_SECONDS))
        if f.merged_heads is None and not f.status:
            continue   # GitHub didn't say whether it merged
        if f.open_pr or bucket not in (prune.DIRTY, prune.STASHED, prune.UNMERGED, prune.STALE, prune.LOCKED):
            continue
        rows = stopped.get(f.path) or () if f.status else ()   # its changes gone, the fix went on elsewhere
        refs = tuple(dict.fromkeys(str(r["ref"]) for r in rows if str(r.get("ref") or "").startswith("#")))
        title = f.branch or pathlib.Path(f.path).name
        if rows:
            title = f"night fix {', '.join(refs) or title}"
            # "Stopped before the PR: <why>. The agent had fixed it: <what>"
            reason = str(rows[0].get("reason") or "").partition(" The agent had ")[0].rstrip(".")
            why = f"{why}, {reason[:1].lower()}{reason[1:]}" if reason else why
            if goes_on(rows):
                why += ", the next night run may go on with it"
        out.append(Stray(f.path, f.branch or "", title, why, locks.get(f.path, "") or "locked"
                         if bucket == prune.LOCKED else "", f"{f.head}:{len(f.status)}", refs))
    return out


def read() -> list[Stray] | None:
    """Every worktree of this repository with work nobody is on, or None when it can't be told."""
    primary, sessions = main_checkout(), live_sessions()
    if primary is None or sessions is None:
        return None
    prune, backlog, review = prune_script(), judge_script("backlog"), judge_script("review")
    entries = parse_worktree_list(git_output("worktree", "list", "--porcelain", cwd=str(primary)) or "")
    return pick(prune.survey(str(primary), sessions), prune,
                locks={e["worktree"]: e["locked"] for e in entries if "locked" in e},
                stopped={os.path.normpath(k): v for k, v in backlog.stopped_trees(backlog.read_auto()).items()},
                goes_on=lambda rows: any(r.get("stage") == "recital" for r in rows)
                and all(r.get("resumes", 0) < review.MAX_RESUMES for r in rows))


def main_kept() -> str:
    """Why the main checkout is still behind after a night, as `prune-worktrees` says it; "" when it isn't."""
    primary, sessions = main_checkout(), live_sessions()
    if primary is None or sessions is None:
        return ""
    return prune_script().main_kept(str(primary), sessions, time.time())


def wrap_up_prompt(stray_path: str, refs: _t.Sequence[str] = ()) -> str:
    """What the session that finishes one is told."""
    night = (f" An unattended night run made it for {', '.join(refs)} and stopped before the PR; what it said is in "
             "`~/.cecelia-effectiveness/auto_fix.jsonl`, in the rows with this worktree as `tree`. Confirm each bug on origin/main first. The PR's description starts with "
             "one line per issue: `- Fixes #N: **fixed** — <what now works>`." if refs else "")
    return (f"Finish the work left in this worktree ({stray_path}); no session is on it.{night} Read CLAUDE.md first. "
            "Before you change anything, save its uncommitted changes as a patch in your scratchpad. Check what is really left and "
            "whether it is still wanted: main may have it already. Then bring the branch up to origin/main, finish the work "
            "without widening it, run the matching tests and `pixi run recital`; or recommend dropping it. Do NOT commit, "
            "push, open a PR, close an issue or delete a worktree: ask the maintainer first, in plain words, with a short verdict, your "
            "reservations, and the question on its own last line ending in a question mark.")
