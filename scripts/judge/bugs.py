#!/usr/bin/env python3
"""What the judge reads off the reviewers' log and git: how each finding was answered, and stranded commits.

A finding is answered at its commit (`docs/ai-assist/FANOUT_AUDIT.md`); what is left over is an issue
(`agent_found.py`), and `backlog.py` is the list of those. Here: the reviewer-row readers the rules step uses, the
issues a reproduced finding was filed as, and the commits made on a PR's branch after it merged, which the merge
never took (`stranded_commits`).
"""
from __future__ import annotations

import pathlib
import re
import sys
import typing as _t

_REPO = pathlib.Path(__file__).resolve().parents[2]

sys.path.insert(0, str(_REPO / "python"))
from cecelia.effectiveness.log import HANDLED_OUTCOMES  # noqa: E402
from cecelia.effectiveness.log import branch_resolutions as _branch_resolutions  # noqa: E402
from cecelia.effectiveness.git_context import git_output, merged_prs_since  # noqa: E402
from cecelia.effectiveness.recital import _slug  # noqa: E402


_HANDLED = HANDLED_OUTCOMES
_PR_IN_SUBJECT = re.compile(r"\(#(\d+)\)\s*$")
_MERGE_PR = re.compile(r"^Merge pull request #(\d+)\b")
#: Result review: a `reproduced` finding.
_RESULT_FINDING = "result_review_finding"


def _key(row: dict) -> str:
    p = row.get("payload") or {}
    return p.get("slug") or _slug("fanout", p.get("file") or "", int(p.get("line") or 0),
                                  p.get("marker") or "", p.get("desc") or "")


def branch_resolutions(events: _t.Iterable[dict]) -> dict[str | None, dict[str, dict]]:
    """branch → slug → its newest resolution row on that branch: what `tag` reads."""
    return _branch_resolutions(events)


def tag(resolved: dict[str | None, dict[str, dict]], row: dict) -> dict:
    """The payload of reviewer `row`'s tag on its own branch (`resolved`: `branch_resolutions`), or {}.
    Slugs carry no branch, so one worktree's `fixed_pre_commit` mustn't hide what another shipped."""
    return ((resolved.get(row.get("branch")) or {}).get(_key(row)) or {}).get("payload") or {}


def reproduced_issues(events: _t.Iterable[dict]) -> set[int]:
    """The issues a result review's `reproduced` finding was tagged `filed` with: only the owner dismisses
    one (`backlog.bug_of`)."""
    events = list(events)
    resolved = branch_resolutions(events)
    tags = [tag(resolved, r) for r in events if r.get("event") == _RESULT_FINDING]
    return {int(m[1]) for t in tags if t.get("outcome") == "filed" and (m := re.match(r"#(\d+)", t.get("reason") or ""))}


def _is_ancestor(a: str | None, b: str | None, repo: pathlib.Path) -> bool:
    return bool(a and b) and git_output("merge-base", "--is-ancestor", a, b, cwd=str(repo)) is not None


def stranded_commits(head: str | None, head_oid: str | None, sha: str, repo: pathlib.Path,
                     local: bool = False) -> list[str]:
    """Commits on `origin/<head>` after `head_oid` (the head the PR merged at) that `sha` lacks.
    `local`: on the local branch `<head>` instead, and not on `origin/<head>` either (never pushed).

    A commit already on `sha` as a cherry-pick (same patch) doesn't count. A deleted branch, or a
    head commit this clone doesn't have, gives nothing: there's nothing left to land.
    """
    cwd = str(repo)
    ref = f"refs/heads/{head}" if local else f"refs/remotes/origin/{head}"
    tip = git_output("rev-parse", "-q", "--verify", f"{ref}^{{commit}}", cwd=cwd) if head else None
    if not tip or not head_oid or git_output("cat-file", "-e", f"{head_oid}^{{commit}}", cwd=cwd) is None:
        return []
    pushed = git_output("rev-parse", "-q", "--verify", f"refs/remotes/origin/{head}^{{commit}}", cwd=cwd) if local else None
    after = (git_output("rev-list", "--reverse", "--no-merges", tip, f"^{head_oid}", f"^{sha}",
                        *([f"^{pushed}"] if pushed else []), cwd=cwd) or "").split()
    if not after:
        return []
    unlanded = {ln[2:].strip() for ln in (git_output("cherry", sha, tip, cwd=cwd) or "").splitlines()
                if ln.startswith("+ ")}
    return [c for c in after if c in unlanded]


def default_merged_prs(since: str, repo: pathlib.Path = _REPO) -> list[dict]:
    """PRs merged on or after `since` (a date); [] when `gh` can't answer, said once on stderr."""
    git_output("fetch", "-q", "--prune", "origin", cwd=str(repo))   # head branches as they are now
    prs = merged_prs_since(since, cwd=str(repo))
    if prs is None:
        print("judge: stranded-commit scan skipped (gh couldn't list merged PRs)", file=sys.stderr)
    return prs or []
