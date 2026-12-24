#!/usr/bin/env python3
"""The judge's bugs: what a pass carries over, the issues agents filed, and stranded commits.

A finding is answered at its commit (`docs/ai-assist/FANOUT_AUDIT.md`): nothing sweeps the log for the ones
left over. A bug comes from an issue (`agent_found.py`), or from the one check no reviewer makes: commits made
on a PR's branch after it merged, which the merge never took (`stranded`).

`carry` is a pass's list: the previous record's open bugs, the issues taken in since, and the stranded
commits found now. A carried bug a commit since the last pass names (`previous sha..sha`) gets `fix_landed`:
the commits, and their PR where git shows one. That is evidence, not a verdict: verify looks again.

The reviewer-row readers (`checks_code`, `tag`, `branch_resolutions`) serve the findings-flow figure and the rules
step, which still read the log.
"""
from __future__ import annotations

import datetime as _dt
import importlib.util as _importlib_util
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


def _load_sibling(name: str):
    spec = _importlib_util.spec_from_file_location(f"_judge_{name}", pathlib.Path(__file__).parent / f"{name}.py")
    mod = _importlib_util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


_record = _load_sibling("record")

#: An issue an agent filed (`agent_found.py`), taken in by the nightly intake or a pass: `agent_found.EVENT`.
AGENT_FOUND_EVENT = "agent_found_issue"
#: An error agent runs hit, or a person's review of one (`run_reviews.EVENT`).
AGENT_RUN_EVENT = "agent_run_finding"
_HANDLED = HANDLED_OUTCOMES
_PR_IN_SUBJECT = re.compile(r"\(#(\d+)\)\s*$")
_MERGE_PR = re.compile(r"^Merge pull request #(\d+)\b")
_FANOUT_EVENTS = ("fanout_audit_finding", "fanout_audit_advisory")
#: Result review: every `reproduced` finding, and the `inferred` advisories (`display` is listed only).
_RESULT_FINDING, _RESULT_ADVISORY = "result_review_finding", "result_review_advisory"
_RESULT_CHECKED_ADVISORY = "inferred"
_CONVENTION_EVENT = "convention_check_finding"
_TEST_VALUE_EVENT, UNTESTED_MARKER = "test_value_finding", "untested"
#: The convention marker that is a duplicate; the rest are `rules.py`'s input only.
DUPLICATE_MARKER = "should reuse"
#: A first pass looks this far back for merged PRs.
WINDOW_DAYS = 7


def _key(row: dict) -> str:
    p = row.get("payload") or {}
    return p.get("slug") or _slug("fanout", p.get("file") or "", int(p.get("line") or 0),
                                  p.get("marker") or "", p.get("desc") or "")


def checks_code(row: dict) -> bool:
    """Whether a reviewer row is a finding about code: every fan-out one, a convention one only marked
    `should reuse` (the other markers are `rules.py`'s input only), an `untested` one, and a result-review
    one unless it is `display`."""
    marker = (row.get("payload") or {}).get("marker")
    wanted = {_CONVENTION_EVENT: DUPLICATE_MARKER, _TEST_VALUE_EVENT: UNTESTED_MARKER,
              _RESULT_ADVISORY: _RESULT_CHECKED_ADVISORY}.get(row.get("event"))
    return marker == wanted if wanted else row.get("event") in (*_FANOUT_EVENTS, _RESULT_FINDING)


def branch_resolutions(events: _t.Iterable[dict]) -> dict[str | None, dict[str, dict]]:
    """branch → slug → its newest resolution row on that branch: what `tag` reads."""
    return _branch_resolutions(events)


def tag(resolved: dict[str | None, dict[str, dict]], row: dict) -> dict:
    """The payload of reviewer `row`'s tag on its own branch (`resolved`: `branch_resolutions`), or {}.
    Slugs carry no branch, so one worktree's `fixed_pre_commit` mustn't hide what another shipped."""
    return ((resolved.get(row.get("branch")) or {}).get(_key(row)) or {}).get("payload") or {}


def reproduced_issues(events: _t.Iterable[dict]) -> set[int]:
    """The issues a result review's `reproduced` finding was tagged `filed` with. Its issue's
    bug carries the rule that only the owner closes it (`mark_reproduced`)."""
    events = list(events)
    resolved = branch_resolutions(events)
    tags = [tag(resolved, r) for r in events if r.get("event") == _RESULT_FINDING]
    return {int(m[1]) for t in tags if t.get("outcome") == "filed" and (m := re.match(r"#(\d+)", t.get("reason") or ""))}


def mark_reproduced(bugs: _t.Iterable[dict], events: _t.Iterable[dict]) -> None:
    """Set `owner_only` (`record.shipped_reproduced`) on the bugs whose issue is a reproduced finding's. Every
    intake and pass marks the bugs it already had too: the issue is there before the commit logs the tag."""
    numbers = reproduced_issues(events)
    for b in bugs:
        if b.get("kind") == "agent_found" and (b.get("issue") or {}).get("number") in numbers:
            b["owner_only"] = True


def recount(bugs: _t.Iterable[dict], events: _t.Iterable[dict]) -> None:
    """A repeated agent error's newest run count, on the bug its issue became."""
    runs = {p["key"]: int(p.get("runs") or 1) for r in events if r.get("event") == AGENT_RUN_EVENT
            and (p := r.get("payload") or {}).get("key")}
    for b in bugs:
        if b.get("repeat") and b.get("log_key") in runs:
            b["runs"] = max(b.get("runs") or 1, runs[b["log_key"]])


def agent_found_bug(r: dict) -> dict:
    """The bug an `AGENT_FOUND_EVENT` row stands for (no status yet): what a pass and the nightly intake
    (`agent_found.take_in`) add. One filed from the local log carries that row's fields too (`origin`), so
    verify judges a repeated error and a run review by their own rules."""
    p = r["payload"]
    origin = p.get("origin") or {}
    return {"key": p["key"], "kind": "agent_found", "marker": "agent found",
            "file": p.get("file") or (None if origin else _record.NO_FILE), "line": p.get("line") or 0,
            "desc": p.get("desc") or p.get("title") or "", "branch": None, "commit": None,
            "logged": r.get("ts"),
            "issue": {"number": p["number"], "state": "open", "labels": ["agent-found"]},
            **({"owner_only": True} if p.get("owner_only") else {}), **origin}


def _is_ancestor(a: str | None, b: str | None, repo: pathlib.Path) -> bool:
    return bool(a and b) and git_output("merge-base", "--is-ancestor", a, b, cwd=str(repo)) is not None


def _merged_by(commit: str, sha: str, repo: pathlib.Path) -> int | None:
    """The PR whose merge brought `commit` into `sha`: the first `Merge pull request #N` after it on
    the ancestry path. Best effort; None for a squash or a direct push."""
    subjects = git_output("log", "--ancestry-path", "--merges", "--reverse", "--format=%s", f"{commit}..{sha}",
                          cwd=str(repo)) or ""
    return next((int(m[1]) for m in map(_MERGE_PR.match, subjects.splitlines()) if m), None)


def landed_fixes(keys: _t.Iterable[str], since: str | None, sha: str, repo: pathlib.Path) -> dict[str, list[dict]]:
    """Commits in `since..sha` whose message names a key, per key: `{commit, subject, pr?}`.

    The PR is `(#N)` at the end of the subject (a squash), else the merge that brought the commit
    in. A matching PR merge commit (its branch is `fix-<key>`) only supplies that number, unless
    nothing else names the key. No `since` (no previous pass): nothing to compare, so {}.
    """
    keys = set(keys)
    if not keys or not since:
        return {}
    log = git_output("log", "--format=%H%x1f%s%x1f%b%x1e", f"{since}..{sha}", cwd=str(repo))
    if not log:
        return {}
    # a key is hex after its prefix: no letter or digit may continue it (a branch's `fix-` may lead it)
    pats = {k: re.compile(rf"(?<![A-Za-z0-9]){re.escape(k)}(?![A-Za-z0-9])") for k in keys}
    found: dict[str, list[dict]] = {}
    merges: dict[str, dict] = {}
    for rec in log.split("\x1e"):
        parts = rec.strip("\n").split("\x1f")
        if len(parts) < 2:
            continue
        commit, subject, body = parts[0], parts[1], parts[2] if len(parts) > 2 else ""
        merge, squash = _MERGE_PR.match(subject), _PR_IN_SUBJECT.search(subject)
        for k, pat in pats.items():
            if not pat.search(f"{subject}\n{body}"):
                continue
            if merge:
                merges.setdefault(k, {"commit": commit, "subject": subject, "pr": int(merge[1])})
            else:
                found.setdefault(k, []).append({"commit": commit, "subject": subject,
                                                **({"pr": int(squash[1])} if squash else {})})
    for k, items in found.items():
        for it in items:
            pr = it.get("pr") or (merges.get(k) or {}).get("pr") or _merged_by(it["commit"], sha, repo)
            if pr:
                it["pr"] = pr
    for k, m in merges.items():
        found.setdefault(k, [m])
    return found


def landed_by_lead(bugs: _t.Mapping[str, dict], since: str | None, sha: str,
                   repo: pathlib.Path) -> dict[str, list[dict]]:
    """`landed_fixes` for bugs keyed by their own key, looked up over every key each stands for (a merged
    bug's `sources`, as `review.bug_keys`): a commit naming a member reaches its lead, once per commit."""
    lead_of = {k: lead for lead, b in bugs.items() for k in ((b or {}).get("sources") or [lead])}
    out: dict[str, list[dict]] = {}
    for k, commits in landed_fixes(lead_of, since, sha, repo).items():
        have = out.setdefault(lead_of[k], [])
        have += [c for c in commits if c["commit"] not in {h["commit"] for h in have}]
    return out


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


def _stranded_bug(pr: dict, commits: list[str], date: str, repo: pathlib.Path, local: bool = False) -> dict:
    """A `stranded` bug for commits after the head PR `pr` merged at. `local`: commits only on the
    local branch, never pushed (key `stranded-local-<branch>`): no issue is filed for one, since
    GitHub has nothing to link, and its card says to push them or delete the branch."""
    n, head = pr.get("number"), pr.get("headRefName")
    subjects = "; ".join(f"`{c[:8]}` {git_output('log', '-1', '--format=%s (%as)', c, cwd=str(repo)) or ''}".rstrip()
                         for c in commits)
    key = f"stranded-local-{re.sub(r'[^A-Za-z0-9_-]+', '-', head or '?')}" if local else f"stranded-pr{n}"
    desc = (f"{len(commits)} commit(s) on the local branch `{head}` after #{n} merged were never pushed: {subjects}. "
            f"Push them on a new branch and open a PR, or delete the branch (`git branch -D {head}`) if they were "
            "abandoned." if local else
            f"{len(commits)} commit(s) pushed to `{head}` after #{n} merged never reached main: {subjects}. "
            "Land them in a new PR from that branch, or answer wont_fix if they were dropped on purpose.")
    return {"key": key, "kind": "stranded", "marker": "stranded", "file": "", "line": 0,
            "branch": head, "pr": n, "head_oid": pr.get("headRefOid"), "commits": commits, "desc": desc,
            **({"local": True} if local else {}), "first_seen": date}


def default_merged_prs(since: str, repo: pathlib.Path = _REPO) -> list[dict]:
    """PRs merged on or after `since` (a date); [] when `gh` can't answer, said once on stderr."""
    git_output("fetch", "-q", "--prune", "origin", cwd=str(repo))   # head branches as they are now
    prs = merged_prs_since(since, cwd=str(repo))
    if prs is None:
        print("judge: stranded-commit scan skipped (gh couldn't list merged PRs)", file=sys.stderr)
    return prs or []


def _reverify(b: dict) -> dict:
    """An open bug verify judged before a commit naming its key landed (`fix_landed`, less the commits
    verify answered for: `verify.landed`): verify looks again this pass. The old verdict stays until a new
    one replaces it, so a verify that doesn't reach it leaves the bug as it was."""
    return {**b, "reverify": True} if b["status"] == "open" and b.get("verify") and _record.unchecked_landed(b) else b


def _carried(b: dict, last_ts: str) -> dict:
    """A bug of the previous record as this pass starts with it. `fix_landed` is found afresh, except for one
    verify didn't reach (`reverify`): its fix landed before the previous sha, so only the record knows it. A
    fix session started before the previous pass had that whole pass to land its fix: it's dropped, so the
    issue's `in-progress` label lasts one pass."""
    return {k: v for k, v in b.items() if k not in ("id", "reverify", "recheck")
            and (k != "fix_landed" or b.get("reverify")) and (k != "fix_session" or v >= last_ts)}


def carry(events: _t.Iterable[dict], *, date: str, sha: str, previous: dict | None,
          taken: _t.Sequence[dict] = (), merged_prs: _t.Callable[[str], list[dict]] | None = None,
          repo: pathlib.Path = _REPO) -> list[dict]:
    """This pass's `bugs` list: the previous record's open bugs, the issues taken in (`taken`: this pass's
    rows; and any row since the previous pass whose issue the record never got), and the stranded commits of
    the PRs merged since. A stranded bug whose commits landed, or whose branch was deleted, is `gone`, once."""
    events = list(events)
    run, had = (previous or {}).get("run") or {}, (previous or {}).get("bugs") or []
    last_ts = run.get("ts") or ""
    since = last_ts or (_dt.date.fromisoformat(date) - _dt.timedelta(days=WINDOW_DAYS)).isoformat()
    bugs = {b["key"]: _carried(b, last_ts) for b in had if b.get("status") == "open"}
    for k, commits in landed_by_lead(bugs, run.get("sha"), sha, repo).items():
        have = bugs[k].setdefault("fix_landed", [])
        have += [c for c in commits if c["commit"] not in {h["commit"] for h in have}]
    seen = {b["key"] for b in had}
    missed = [r for r in events if r.get("event") == AGENT_FOUND_EVENT and r.get("ts", "") >= since
              and (r.get("payload") or {}).get("key") not in seen]
    for r in [*missed, *taken]:
        b = agent_found_bug(r)
        bugs.setdefault(b["key"], {**b, "first_seen": date, "status": "open", "opened": date,
                                   "why": f"issue #{b['issue']['number']}; verify traces it"})
    mark_reproduced(bugs.values(), events)
    recount(bugs.values(), events)
    for k, b in bugs.items():
        if b.get("kind") == "stranded":
            left = stranded_commits(b.get("branch"), b.get("head_oid"), sha, repo, local=bool(b.get("local")))
            bugs[k] = {**{x: v for x, v in b.items() if x != "waiting"}, "commits": left or b.get("commits", []),
                       "status": "open" if left else "gone",
                       "why": "still not on main" if left else "landed, or the branch was deleted"}
    for pr in (merged_prs or (lambda d: default_merged_prs(d, repo)))(since[:10]):
        merge = (pr.get("mergeCommit") or {}).get("oid")
        if f"stranded-pr{pr.get('number')}" in bugs or merge and not _is_ancestor(merge, sha, repo):
            continue   # carried already, or merged after `sha`: none of its commits are in this pass's code
        for local in (False, True):
            if commits := stranded_commits(pr.get("headRefName"), pr.get("headRefOid"), sha, repo, local=local):
                new = _stranded_bug(pr, commits, date, repo, local=local)
                bugs.setdefault(new["key"], {**new, "status": "open", "opened": date, "why":
                                f"{'committed' if local else 'pushed'} after the merge, so the merge never took them"})
    order = {s: i for i, s in enumerate(_record.BUG_STATUSES)}
    out = sorted(map(_reverify, bugs.values()), key=lambda b: (order[b["status"]], b.get("first_seen") or "", b["key"]))
    return [{**b, "id": f"B{i}"} for i, b in enumerate(out, 1)]
