"""Git-context helpers shared between recital and the commit hook — PR / branch / SHA discovery,
and the one unified-diff parser (`parse_diff`) the mechanical recital checks build on.

Kept together so a fresh subagent looking for "how does this code discover the current PR"
finds ONE canonical answer, rather than two copies that could drift on the next change (e.g.
adding a fallback to `GITHUB_PR_NUMBER` env for CI). Convention-check reviewer previously
would catch a duplicate — this module is the pre-emptive extraction.
"""
from __future__ import annotations

import functools
import json
import os
import re
import shutil
import subprocess
from dataclasses import dataclass, field
from pathlib import Path

_SHA_RE = re.compile(r"^[0-9a-f]{40}$")
#: A PR's commit on main: a squash merge's subject ends in `(#N)`, a merge commit's starts with it.
PR_SUBJECT = re.compile(r"^Merge pull request #(\d+)\b|\(#(\d+)\)\s*$")


def current_pr() -> str | None:
    """Best-effort PR-number capture via `gh pr view --json number`.

    Returns `"#N"` on success, `None` on any failure — no `gh`, not in a PR branch, offline,
    `gh` not authenticated, timeout. Callers treat None as "no PR context available" and log
    the row with `pr: null`; the presence of a PR is a nice-to-have, not required.
    """
    gh = shutil.which("gh")
    if gh is None:
        return None
    try:
        result = subprocess.run(
            [gh, "pr", "view", "--json", "number", "-q", ".number"],
            capture_output=True, text=True, timeout=10.0, check=False, encoding="utf-8",
        )
    except (subprocess.TimeoutExpired, OSError):
        return None
    if result.returncode != 0:
        return None
    n = (result.stdout or "").strip()
    return f"#{n}" if n.isdigit() else None


def pr_for_branch(branch: str) -> str | None:
    """Best-effort PR-number lookup for a specific branch via `gh pr list --head <branch>`.

    Returns `"#N"` on success (the first PR opened for that branch, any state — merged,
    closed, open); `None` on any failure (no `gh`, no PR ever opened for the branch, offline,
    `gh` not authenticated, timeout).

    Companion to `current_pr()`: same shape (same fallback ladder, same 10s timeout, same
    encoding, same None-on-any-failure contract), different key. `current_pr()` answers
    "what PR am I on right now"; `pr_for_branch()` answers "what PR was ever opened for
    this branch name" — the latter's value is the rollup's cross-time join key when a row
    was written before its PR opened.
    """
    gh = shutil.which("gh")
    if gh is None:
        return None
    try:
        result = subprocess.run(
            [gh, "pr", "list", "--head", branch, "--state", "all", "--json", "number",
             "-q", ".[0].number"],
            capture_output=True, text=True, timeout=10.0, check=False, encoding="utf-8",
        )
    except (subprocess.TimeoutExpired, OSError):
        return None
    if result.returncode != 0:
        return None
    n = (result.stdout or "").strip()
    return f"#{n}" if n.isdigit() else None


def current_branch() -> str | None:
    """Best-effort branch name capture via `git rev-parse --abbrev-ref HEAD`.

    Returns the branch name on success, `None` on any failure — not a repo, detached HEAD
    (returns literal `"HEAD"` from git, which we treat as no-branch), `git` not installed,
    timeout.

    Recorded on every row so the rollup can join to a PR after the fact via
    `gh pr list --head <branch> --state all`. The rollup's PR resolution needs this because
    findings land pre-commit (before `pr` is knowable from `gh pr view`), and until the
    branch has a PR opened the row is `pr: null`. Branch-name → PR is a stable, one-shot
    lookup at rollup time — see `docs/todo/EFFECTIVENESS_LOG_PLAN.md`.
    """
    git = shutil.which("git")
    if git is None:
        return None
    try:
        result = subprocess.run(
            [git, "rev-parse", "--abbrev-ref", "HEAD"],
            capture_output=True, text=True, timeout=10.0, check=False, encoding="utf-8",
        )
    except (subprocess.TimeoutExpired, OSError):
        return None
    if result.returncode != 0:
        return None
    branch = (result.stdout or "").strip()
    if not branch or branch == "HEAD":
        return None  # detached HEAD → no branch to join on later
    return branch


def current_head_sha() -> str | None:
    """Best-effort HEAD commit SHA capture via `git rev-parse HEAD`.

    Returns the full 40-char SHA on success, `None` on any failure — not a repo, empty repo,
    `git` not installed, timeout. Used to anchor recital `_run` rows to the tree the review
    ran against; the commit hook enforces that findings-carrying commits have a matching
    `_run` row with `commit == HEAD-at-hook-time` (i.e. the parent SHA of the commit being
    made) AND the same branch — parallel worktrees share a base SHA, so SHA alone isn't an
    identity (see the hook's `_same_change`).
    """
    git = shutil.which("git")
    if git is None:
        return None
    try:
        result = subprocess.run(
            [git, "rev-parse", "HEAD"],
            capture_output=True, text=True, timeout=10.0, check=False, encoding="utf-8",
        )
    except (subprocess.TimeoutExpired, OSError):
        return None
    if result.returncode != 0:
        return None
    sha = (result.stdout or "").strip()
    return sha if _SHA_RE.match(sha) else None


def branch_changed_files(cwd: str | None = None) -> set[str] | None:
    """Every path this branch changes against `origin/main`, the staged change included (from the merge base,
    so main's own later commits don't count); a rename counts both paths. None when git can't say."""
    base = git_output("merge-base", "origin/main", "HEAD", cwd=cwd)
    out = git_output("diff", "--cached", "--name-only", "--no-renames", "-z", base.strip(), cwd=cwd) if base else None
    return None if out is None else {p for p in out.split("\0") if p}


def is_changed_file(path: str, changed: set[str]) -> bool:
    """Whether a reviewer's `path` is one of `changed`: a bare file name or a partial path matches the end of
    a changed one, since reviewers don't always write the whole path."""
    path = path.removeprefix("./")
    return any(c == path or c.endswith("/" + path) for c in changed)


def checkout_root(path: Path) -> Path | None:
    """The nearest folder at or above `path` holding `.git` (a dir, or a worktree's file)."""
    for p in (path, *path.parents):
        if (p / ".git").exists():
            return p
    return None


def repo_root() -> Path:
    """`git rev-parse --show-toplevel`, or cwd as a last resort (not a repo, `git` missing)."""
    git = shutil.which("git")
    if git is not None:
        try:
            result = subprocess.run(
                [git, "rev-parse", "--show-toplevel"],
                capture_output=True, text=True, timeout=10.0, check=False, encoding="utf-8",
            )
        except (subprocess.TimeoutExpired, OSError):
            result = None
        if result is not None and result.returncode == 0 and result.stdout.strip():
            return Path(result.stdout.strip())
    return Path.cwd()


def git_dir(cwd: str | None = None) -> Path | None:
    """This worktree's own git dir (`.git/worktrees/<name>` in a linked worktree), or None outside a
    repo. Per-worktree scratch files (attribution stamp, recital body) live here."""
    out = git_output("rev-parse", "--absolute-git-dir", cwd=cwd)
    return Path(out) if out else None


def main_checkout(cwd: str | None = None) -> Path | None:
    """The main checkout every worktree of this repo belongs to (the parent of git's common dir),
    whichever worktree `cwd` is in. None when `cwd` is not in a repo."""
    common = git_output("rev-parse", "--path-format=absolute", "--git-common-dir", cwd=cwd)
    return Path(common).parent if common else None


def merged_prs_since(since: str | None, cwd: str | None = None, *,
                     fields: str = "number,headRefName,headRefOid,mergeCommit", limit: int = 200) -> list[dict] | None:
    """PRs merged on or after `since` (a date) via `gh pr list --search merged:>=…`, each with
    `fields`: by default `number`, `headRefName`, `headRefOid` (the head it merged at) and
    `mergeCommit`; the weekly chart also asks for `title`, `mergedAt` and `files`. `since=None` lists
    every merged PR (no search, so not capped at the search API's 1000 results).

    None on any failure (no `gh`, offline, not authenticated, timeout), so a caller can tell "no
    PRs" from "couldn't ask". Same ladder as `pr_for_branch`, with a longer timeout for the list.
    """
    gh = shutil.which("gh")
    if gh is None:
        return None
    try:
        result = subprocess.run(
            [gh, "pr", "list", "--state", "merged", *(["--search", f"merged:>={since}"] if since else []),
             "--json", fields, "--limit", str(limit)],
            capture_output=True, text=True, timeout=60.0, check=False, encoding="utf-8", cwd=cwd,
        )
    except (subprocess.TimeoutExpired, OSError):
        return None
    if result.returncode != 0:
        return None
    try:
        return json.loads(result.stdout or "[]")
    except ValueError:
        return None


def parse_worktree_list(text: str) -> list[dict]:
    """`git worktree list --porcelain` → one dict per entry (`worktree`, `HEAD`, `branch`, flags).

    `worktree` is normalised to OS-native separators: git prints `D:/a/x` on Windows, which would
    otherwise never compare equal to a `pathlib` path."""
    out = []
    for block in text.split("\n\n"):
        entry: dict = {}
        for line in block.splitlines():
            key, _, val = line.partition(" ")
            entry[key] = val
        if "worktree" in entry:
            entry["worktree"] = os.path.normpath(entry["worktree"])
            out.append(entry)
    return out


def branch_worktrees(cwd: str | None = None) -> dict[str, str]:
    """`{branch: folder name}` for every checkout of this repository that is on a branch."""
    entries = parse_worktree_list(git_output("worktree", "list", "--porcelain", cwd=cwd) or "")
    return {e["branch"].removeprefix("refs/heads/"): Path(e["worktree"]).name for e in entries if "branch" in e}


def recent_prs(limit: int = 100, cwd: str | None = None, state: str = "all") -> list[dict] | None:
    """The repo's newest `limit` PRs in `state` (any by default), newest first, each with `number`,
    `title`, `headRefName`, `headRefOid`, `baseRefName`, `state`, `mergedAt`, `isDraft`,
    `autoMergeRequest` (null unless set to merge), `statusCheckRollup` (its CI checks) and `mergeable`
    (`MERGEABLE` / `CONFLICTING` / `UNKNOWN` — GitHub works it out only once asked, so a PR reads UNKNOWN
    until a later call). One call answers "which PR, what CI, does it conflict" for every live branch at
    once — the agents pane's PR/CI columns and the work list. ~3 s, so callers cache it. None on any
    failure. Same ladder as `pr_for_branch`."""
    gh = shutil.which("gh")
    if gh is None:
        return None
    try:
        result = subprocess.run(
            [gh, "pr", "list", "--state", state, "--limit", str(limit),
             "--json", "number,title,headRefName,headRefOid,baseRefName,state,mergedAt,isDraft,"
                       "autoMergeRequest,statusCheckRollup,mergeable"],
            capture_output=True, text=True, timeout=30.0, check=False, encoding="utf-8", cwd=cwd,
        )
    except (subprocess.TimeoutExpired, OSError):
        return None
    if result.returncode != 0:
        return None
    try:
        return json.loads(result.stdout or "[]")
    except ValueError:
        return None


def merged_pr_heads(branch: str, cwd: str | None = None, state: str = "merged", *,
                    prefix: str | None = None) -> list[dict] | None:
    """Merged PRs opened from `branch`, each with `number`, `state`, `headRefOid` (the head it merged
    at), `mergeCommit` (`{"oid": …}`: the commit the merge put on the base branch), `headRefName`,
    `title`, `createdAt` and `mergedAt` (ISO times; `mergedAt` null when unmerged). `state="all"`
    returns every PR from the branch instead (open, closed, merged; `headRefOid` = its last head) —
    `prune-worktrees`' GitHub-branch check. `prefix` instead of a branch: every PR in `state` whose
    branch starts with it (`--search head:<prefix>`, filtered again here) — the request ledger's
    "is one still open" check (`request_ledger.open_ledger_prs`).

    A squash merge leaves no ancestry link to main, so "is this branch's work merged?" is answered
    by comparing a local commit against these heads. None on any failure, so a caller can tell "no
    merged PR" (`[]`) from "couldn't ask". Same ladder as `pr_for_branch`.
    """
    gh = shutil.which("gh")
    if gh is None:
        return None
    try:
        result = subprocess.run(
            [gh, "pr", "list", *(["--search", f"head:{prefix}"] if prefix is not None else ["--head", branch]),
             "--state", state, "--json", "number,state,headRefOid,mergeCommit,headRefName,title,createdAt,mergedAt"],
            capture_output=True, text=True, timeout=10.0, check=False, encoding="utf-8", cwd=cwd,
        )
    except (subprocess.TimeoutExpired, OSError):
        return None
    if result.returncode != 0:
        return None
    try:
        prs = json.loads(result.stdout or "[]")
    except ValueError:
        return None
    if prefix is not None and isinstance(prs, list):   # `head:` is a word-prefix search
        prs = [p for p in prs if isinstance(p, dict) and str(p.get("headRefName", "")).startswith(prefix)]
    return prs


def pr_url_state(url: str) -> str | None:
    """A PR's state by its URL (OPEN / MERGED / CLOSED), or None when `gh` can't say."""
    gh = shutil.which("gh")
    if gh is None:
        return None
    try:
        result = subprocess.run([gh, "pr", "view", url, "--json", "state", "--jq", ".state"],
                                capture_output=True, text=True, timeout=10.0, check=False, encoding="utf-8")
    except (subprocess.TimeoutExpired, OSError):
        return None
    return result.stdout.strip() or None if result.returncode == 0 else None


def prs_on_main() -> dict[int, str]:
    """The PRs whose commit is on `origin/main` as last fetched (`PR_SUBJECT`), each with that commit's time, from the
    process's own checkout; empty when git can't say."""
    tip = git_output("rev-parse", "origin/main")
    return _prs_in(tip) if tip else {}


@functools.lru_cache(maxsize=2)
def _prs_in(tip: str) -> dict[int, str]:
    rows = (line.partition(" ") for line in (git_output("log", "--format=%cI %s", tip, errors="replace") or "").splitlines())
    return {int(m[1] or m[2]): at for at, _, subject in rows if (m := PR_SUBJECT.search(subject))}


def origin_slug(cwd: str | None = None) -> str | None:
    """`owner/name` of the `origin` remote when it is on GitHub, else None (no `gh` call spent)."""
    url = git_output("remote", "get-url", "origin", cwd=cwd) or ""
    m = re.search(r"github\.com[:/]([^/]+/[^/]+?)(?:\.git)?/?$", url.strip())
    return m[1] if m else None


def merge_conflicts(a: str, b: str, cwd: str | None = None) -> list[str] | None:
    """The files that conflict when commits `a` and `b` are merged, [] when they merge cleanly, None when
    that can't be said (a commit this clone doesn't have, a git before 2.38). Writes no ref and no file."""
    git = shutil.which("git")
    if git is None:
        return None
    try:
        result = subprocess.run([git, "merge-tree", "--write-tree", "--name-only", "--no-messages", a, b],
                                capture_output=True, text=True, timeout=20.0, check=False, encoding="utf-8",
                                errors="replace", cwd=cwd)
    except (subprocess.TimeoutExpired, OSError):
        return None
    tree, *files = result.stdout.splitlines() or [""]
    if result.returncode not in (0, 1) or not tree:   # exit 1 without a tree: it lacks one of the commits
        return None
    return files if result.returncode else []


def git_output(*args: str, cwd: str | None = None, errors: str = "strict", timeout: float = 10.0) -> str | None:
    """`git <args>` stdout (stripped), or None on any failure — not a repo, `git` missing, non-zero
    exit, timeout, output that is not UTF-8 text (`git show` of a binary blob). `errors="replace"`
    decodes non-UTF-8 output with U+FFFD instead: a diff a reviewer reads, which must match how
    `scripts/recital.py` reads the staged diff rather than drop the file. For one-off
    git-state questions (the commit hook's `core.hooksPath` / in-progress-merge checks) so they
    don't grow a second subprocess wrapper. `cwd` defaults to
    the process cwd."""
    git = shutil.which("git")
    if git is None:
        return None
    try:
        result = subprocess.run([git, *args], capture_output=True, timeout=timeout, check=False, cwd=cwd)
    except (subprocess.TimeoutExpired, OSError):
        return None
    if result.returncode != 0:
        return None
    # Decoded here, not by subprocess: on Windows its reader thread swallows a decode error and
    # leaves stdout None. Newlines as text mode gives them.
    try:
        out = result.stdout.decode("utf-8", errors=errors)
    except UnicodeDecodeError:
        return None
    return out.replace("\r\n", "\n").replace("\r", "\n").strip()

#: Git state refs present while git itself is making a commit (a merge, cherry-pick, revert).
#: A clean cherry-pick / revert never runs `commit-msg` (git passes `--no-verify`), so these only
#: matter for a conflicted or `--no-commit` one — the refs are written exactly then.
SEQUENCER_STATE = ("MERGE_HEAD", "CHERRY_PICK_HEAD", "REVERT_HEAD")


def in_sequencer_commit(cwd: str | None = None) -> bool:
    """Is a merge, cherry-pick or revert in progress, or is `rebase -i` rewording a commit? Its
    staged diff is other commits' already-reviewed changes: the commit hook doesn't ask for a
    recital, and recital doesn't run one.

    A reword runs `commit-msg` with none of `SEQUENCER_STATE` set, and `REBASE_HEAD` outlives the
    rebase; git marks it in the hook's environment instead. A commit the agent makes itself at an
    `edit` stop has no such mark, so it stays gated."""
    if os.environ.get("GIT_REFLOG_ACTION", "").startswith("rebase"):
        return True
    return any(git_output("rev-parse", "-q", "--verify", ref, cwd=cwd) for ref in SEQUENCER_STATE)


def full_sha(sha: str | None, cwd: str | None = None) -> str | None:
    """`sha` (short, full, or any ref) as the full 40-hex commit SHA; unchanged when git cannot
    resolve it in `cwd`. Every `commit` the effectiveness log carries is full: the commit hook's
    `_same_change` and the judge's dedup compare it by string."""
    if not sha:
        return sha
    return git_output("rev-parse", "--verify", "--quiet", f"{sha}^{{commit}}", cwd=cwd) or sha

#: `@@ -a,b +c,d @@`; `,b` / `,d` are absent for one-line hunks. `b == 0` (a pure insertion) puts it after old line `a`.
_HUNK_HEADER = re.compile(r"^@@ -(\d+)(?:,(\d+))? \+(\d+)(?:,\d+)? @@")
_FILE_HEADER = re.compile(r"^diff --git a/(\S+) b/(\S+)$")


@dataclass(frozen=True)
class DiffLine:
    """One body line of a hunk. `kind` is `+` / `-` / ` `; `lineno` is the new-side line number
    (None for a removed line); `old_lineno` the old-side one, and for an added line the old line
    it is inserted before."""
    kind: str
    text: str
    lineno: int | None
    old_lineno: int | None = None


@dataclass
class FileDiff:
    """One file's slice of a unified diff: its path (new side), whether the diff creates or
    deletes it, and its hunks as ordered line lists."""
    path: str
    is_new: bool = False
    is_deleted: bool = False
    hunks: list[list[DiffLine]] = field(default_factory=list)

    @property
    def added(self) -> list[DiffLine]:
        return [ln for h in self.hunks for ln in h if ln.kind == "+"]

    @property
    def removed(self) -> list[DiffLine]:
        return [ln for h in self.hunks for ln in h if ln.kind == "-"]


def parse_diff(diff: str) -> list[FileDiff]:
    """Split a `git diff` into per-file hunks. The one line-level diff parser in the package —
    recital's mechanical checks build on it rather than regexing the raw text."""
    files: list[FileDiff] = []
    cur: FileDiff | None = None
    new_no = old_no = 0
    in_hunk = False
    for raw in diff.splitlines():
        if m := _FILE_HEADER.match(raw):
            cur = FileDiff(path=m.group(2))
            files.append(cur)
            in_hunk = False
            continue
        if cur is None:
            continue
        if m := _HUNK_HEADER.match(raw):
            cur.hunks.append([])
            old_no = int(m.group(1)) + (m.group(2) == "0")
            new_no = int(m.group(3))
            in_hunk = True
            continue
        if not in_hunk:
            if raw.startswith("new file mode"):
                cur.is_new = True
            elif raw.startswith("deleted file mode"):
                cur.is_deleted = True
            continue
        kind, text = raw[:1], raw[1:]
        if kind == "+" or kind == " ":
            cur.hunks[-1].append(DiffLine(kind, text, new_no, old_no))
            new_no += 1
            old_no += kind == " "
        elif kind == "-":
            cur.hunks[-1].append(DiffLine(kind, text, None, old_no))
            old_no += 1
        # `\ No newline at end of file` and anything else: not a body line.
    return files
