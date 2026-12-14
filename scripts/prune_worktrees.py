"""`pixi run prune-worktrees` — say which sibling worktrees and GitHub branches can go; with `--remove`, remove only those.

Every worktree lands in ONE bucket. Only SAFE (merged, clean, unused, no stash) and DEAD (the
folder is gone) are ever acted on, and only with `git worktree remove` / `git worktree prune` /
a SAFE worktree's branch deleted at the commit judged SAFE (`delete_branch`) — never `--force`,
`branch -D` or `kill`. Anything that needs one of those is printed as a command for a person to run. Design and the reasons behind each rule:
docs/todo/WORKTREE_CLEANUP_PLAN.md.

A worktree is in use when a process runs from it (`/proc`) or a live Claude Code session is working
in it: sessions are launched from the workspace root and `cd` into a worktree, so their own process
cwd never points there — `claude_sessions` reads the session's current folder from its transcript.

Branches on GitHub get the same treatment, in two buckets. GONE — the tip is in origin/main, or a
PR merged or closed at exactly this commit (GitHub keeps every PR's commits under `refs/pull/`, so
nothing is lost) — is deleted by `--remove`, only if the branch hasn't moved since the survey.
STRAY — no PR after two weeks, or commits pushed after its PR — is printed with the delete command
for a person. Open PRs, `main` and `judge-assets` are never listed.

`--remove` also fast-forwards the main checkout's `main` to origin/main (`--keep-main` skips it) —
only when it is on `main` with no tracked change, no stash on `main`, no commit of its own and no
Claude session working in it; otherwise it says why it was kept. Running processes don't stop it:
they keep the code they loaded until they restart.

Fact gathering (git, gh, /proc, Claude Code's session files) is kept apart from `classify`, which is pure, so the tests drive
the bucket rules with made-up facts and never touch a real repo.
"""
from __future__ import annotations

import argparse
import dataclasses
import os
import pathlib
import shutil
import sys
import time

_REPO = pathlib.Path(__file__).resolve().parents[1]

sys.path.insert(0, str(_REPO / "python"))
from cecelia.effectiveness.claude_sessions import Session, live_sessions, sessions_in, under, under_resolved  # noqa: E402
from cecelia.effectiveness.git_context import git_output, main_checkout, merged_pr_heads  # noqa: E402

#: A worktree created this recently is never SAFE: an agent that has just bootstrapped one has no
#: commits or edits yet, so it reads as merged + clean until its first change.
FRESH_SECONDS = 24 * 3600

PRIMARY, DEAD, LOCKED, OTHER, FRESH, IN_USE, UNMERGED, STASHED, JUNK, DIRTY, SAFE = (
    "primary", "dead", "locked", "other", "fresh", "in use", "unmerged", "stashed", "junk",
    "dirty", "safe")
#: Report order: what needs a person first, what the tool handles last.
BUCKET_ORDER = (IN_USE, DIRTY, JUNK, STASHED, UNMERGED, FRESH, LOCKED, OTHER, PRIMARY, DEAD, SAFE)


@dataclasses.dataclass
class Facts:
    """Everything `classify` needs about one worktree. `pids is None` = couldn't look (no /proc)."""
    path: str
    branch: str | None = None
    head: str | None = None
    primary: bool = False
    exists: bool = True
    locked: bool = False
    managed: bool = True             # lives under the primary checkout's parent directory
    age_seconds: float = 1e9
    in_main: bool = False            # HEAD is an ancestor of origin/main
    merged_heads: list[str] | None = dataclasses.field(default_factory=list)  # None = gh failed
    status: list[str] = dataclasses.field(default_factory=list)              # porcelain lines
    tracked_ts: set[str] = dataclasses.field(default_factory=set)            # for the junk rule
    pids: list[tuple[int, str]] | None = dataclasses.field(default_factory=list)
    sessions: list[tuple[str, str]] = dataclasses.field(default_factory=list)  # (name, status)
    stashes: int = 0


def is_junk(rel: str, tracked_ts: set[str]) -> bool:
    """Compile output under `frontend/` that a stray `vue-tsc`/`tsc` emit leaves next to its source."""
    if not rel.startswith("frontend/"):
        return False
    if rel.endswith((".vue.js", ".vue.d.ts")):
        return True
    for ext in (".d.ts", ".js"):
        if rel.endswith(ext):
            return rel[: -len(ext)] + ".ts" in tracked_ts
    return False


def _short(cmd: str) -> str:
    """`/long/path/to/julia --project app.jl` → `julia --project app.jl`, cut to 40 characters."""
    exe, _, rest = cmd.partition(" ")
    return f"{os.path.basename(exe)} {rest}".strip()[:40]


def classify(f: Facts) -> tuple[str, str]:
    """(bucket, one-line reason). First match wins; SAFE only when nothing else applies."""
    if f.primary:
        return PRIMARY, "the main checkout"
    if not f.exists:
        return DEAD, "folder is gone"
    if f.locked:
        return LOCKED, "git worktree lock"
    if not f.managed:
        return OTHER, "outside the worktree folder"
    if f.age_seconds < FRESH_SECONDS:
        later, why = classify(dataclasses.replace(f, age_seconds=FRESH_SECONDS))
        return FRESH, f"created {f.age_seconds / 3600:.1f} h ago; otherwise {later}: {why}"
    if f.sessions:
        return IN_USE, ", ".join(f"session {name} ({status})" for name, status in f.sessions)
    if f.pids is None:
        return IN_USE, "can't check for processes on this OS"
    if f.pids:
        return IN_USE, ", ".join(f"{pid} {_short(cmd)}" for pid, cmd in f.pids[:3]) + \
            (f" (+{len(f.pids) - 3})" if len(f.pids) > 3 else "")
    if not f.in_main:
        if f.merged_heads is None:
            return UNMERGED, "not in origin/main; PR state unknown (gh failed)"
        if f.head not in f.merged_heads:
            why = "commits after the merged PR" if f.merged_heads else "not in origin/main, no merged PR"
            return UNMERGED, why
    if f.stashes:
        return STASHED, f"{f.stashes} stash entr{'y' if f.stashes == 1 else 'ies'}"
    if f.status:
        untracked = [l[3:] for l in f.status if l.startswith("?? ")]
        if len(untracked) == len(f.status) and all(is_junk(p, f.tracked_ts) for p in untracked):
            return JUNK, f"{len(untracked)} compile-output files"
        return DIRTY, f"{len(f.status)} uncommitted change{'s' if len(f.status) != 1 else ''}"
    return SAFE, "merged, clean, unused"


# ── GitHub branches ─────────────────────────────────────────────────────────────────────────

#: Never listed or deleted: the integration branch, and the weekly judge's orphan chart branch
#: (docs/ai-assist/AGENT_RECORD.md embeds its SVGs; it has no PR and is never in main).
KEEP_REMOTE = ("main", "judge-assets")
#: A branch with no PR this young is one an agent is about to open a PR for.
REMOTE_FRESH_DAYS = 14
GONE, STRAY = "gone", "stray"


@dataclasses.dataclass
class RemoteFacts:
    """Everything `classify_remote` needs about one branch on origin."""
    name: str
    sha: str
    age_days: float = 1e9            # since the tip's commit date
    in_main: bool = False            # tip is an ancestor of origin/main
    prs: list[dict] | None = dataclasses.field(default_factory=list)  # every PR from it; None = gh failed


def classify_remote(r: RemoteFacts) -> tuple[str, str] | None:
    """(GONE | STRAY, one-line reason), or None when the branch belongs on GitHub."""
    if r.name in KEEP_REMOTE:
        return None
    if r.in_main:
        return GONE, "already in origin/main"
    if r.prs is None:
        return STRAY, "not in origin/main; PR state unknown (gh failed)"
    if any(p.get("state") == "OPEN" for p in r.prs):
        return None
    done = [p for p in r.prs if p.get("state") in ("MERGED", "CLOSED")]
    if at := [p for p in done if p.get("headRefOid") == r.sha]:
        return GONE, f"PR #{at[0]['number']} {at[0]['state'].lower()} at this commit"
    if done:
        return STRAY, f"commits after PR #{done[0]['number']} ({done[0]['state'].lower()})"
    if r.age_days < REMOTE_FRESH_DAYS:
        return None
    return STRAY, f"no PR; last commit {r.age_days:.0f} days ago"


def survey_remote(primary: str, now: float) -> list[tuple[RemoteFacts, str, str]]:
    """Every origin branch that GONE or STRAY, from the remote-tracking refs (fetch first)."""
    refs = git_output("for-each-ref", "refs/remotes/origin",
                      "--format=%(refname:lstrip=3) %(objectname) %(committerdate:unix)", cwd=primary)
    rows = []
    for line in (refs or "").splitlines():
        name, sha, ts = line.split(" ")
        if name == "HEAD" or name in KEEP_REMOTE:
            continue
        r = RemoteFacts(name, sha, age_days=(now - int(ts)) / 86400)
        r.in_main = git_output("merge-base", "--is-ancestor", sha, "origin/main", cwd=primary) is not None
        if not r.in_main:
            r.prs = merged_pr_heads(name, cwd=primary, state="all")
        if verdict := classify_remote(r):
            rows.append((r, *verdict))
    return rows


def report_remote(rows: list[tuple[RemoteFacts, str, str]]) -> str:
    lines = []
    for bucket, head in ((STRAY, "a person decides"), (GONE, "deleted by --remove")):
        group = [(r, why) for r, b, why in rows if b == bucket]
        if not group:
            continue
        lines.append(f"\nGITHUB {bucket.upper()} ({len(group)}) — {head}")
        for r, why in group:
            lines.append(f"  {r.name[:44]:<44} {why}")
            if bucket == STRAY:
                lines.append(f"    ! git push origin --delete {r.name}")
    return "\n".join(lines)


def remove_remote(rows: list[tuple[RemoteFacts, str, str]], primary: str) -> list[str]:
    """Delete GONE branches on origin. The lease makes git refuse when the branch has moved since
    the survey (someone pushed to it), so a branch is only ever deleted at the commit judged GONE."""
    log = []
    for r, bucket, _ in rows:
        if bucket != GONE:
            continue
        ok = git_output("push", "--quiet", f"--force-with-lease=refs/heads/{r.name}:{r.sha}",
                        "origin", f":refs/heads/{r.name}", cwd=primary) is not None
        log.append(f"deleted origin/{r.name}" if ok else f"kept origin/{r.name}: push refused (moved?)")
    return log


# ── fact gathering ──────────────────────────────────────────────────────────────────────────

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


def scan_processes(own_pid: int | None = None) -> list[tuple[int, str, list[str]]] | None:
    """(pid, command, paths it touches) for every readable process, or None where there is no /proc."""
    proc = pathlib.Path("/proc")
    if not proc.is_dir():
        return None
    own_pid = os.getpid() if own_pid is None else own_pid
    out = []
    for d in proc.iterdir():
        if not d.name.isdigit() or int(d.name) == own_pid:
            continue
        paths = []
        for link in ("cwd", "exe"):
            try:
                paths.append(os.readlink(d / link))
            except OSError:
                pass
        try:
            argv = (d / "cmdline").read_bytes().split(b"\0")
        except OSError:
            argv = []
        args = [a.decode("utf-8", "replace") for a in argv if a]
        if paths or args:
            out.append((int(d.name), " ".join(args) or "?", paths + args))
    return out


def pids_under(root: str, procs: list[tuple[int, str, list[str]]] | None) -> list[tuple[int, str]] | None:
    if procs is None:
        return None
    # /proc cwd readlinks are physical; `root` may keep a symlinked prefix.
    return [(pid, cmd) for pid, cmd, paths in procs
            if any(under_resolved(p, root) or root + os.sep in p for p in paths)]


def sessions_under(root: str, sessions: list[Session]) -> list[tuple[str, str]]:
    """(name, status) of every Claude Code session that worked inside `root` recently
    (`claude_sessions.sessions_in`)."""
    return [(s.name, s.status) for s in sessions_in(root, sessions)]


def stash_counts(primary: str) -> dict[str, int]:
    """Stash entries per branch, from the `WIP on <branch>:` / `On <branch>:` subject git writes."""
    counts: dict[str, int] = {}
    for subject in (git_output("stash", "list", "--format=%gs", cwd=primary) or "").splitlines():
        for prefix in ("WIP on ", "On "):
            if subject.startswith(prefix):
                branch = subject[len(prefix):].split(":", 1)[0]
                counts[branch] = counts.get(branch, 0) + 1
                break
    return counts


def gather(entry: dict, primary: str, procs, stashes: dict[str, int], now: float,
           sessions: list[Session] = ()) -> Facts:
    path = entry["worktree"]
    branch = entry.get("branch", "").removeprefix("refs/heads/") or None
    f = Facts(path=path, branch=branch, head=entry.get("HEAD"), primary=os.path.normcase(path) == os.path.normcase(primary),
              locked="locked" in entry, exists=pathlib.Path(path).is_dir(),
              managed=under(path, str(pathlib.Path(primary).parent)))
    if f.primary or not f.exists or f.locked or not f.managed:
        return f
    git_file = pathlib.Path(path) / ".git"
    f.age_seconds = now - git_file.stat().st_mtime if git_file.exists() else 1e9
    f.pids = pids_under(path, procs)
    f.sessions = sessions_under(path, list(sessions))
    f.in_main = git_output("merge-base", "--is-ancestor", f.head or "HEAD", "origin/main", cwd=primary) is not None
    if not f.in_main:
        f.merged_heads = [] if branch is None else (
            None if (prs := merged_pr_heads(branch, cwd=primary)) is None
            else [p.get("headRefOid") for p in prs])
    f.stashes = stashes.get(branch, 0) if branch else 0
    status = git_output("status", "--porcelain", "--untracked-files=all", cwd=path)
    f.status = [l for l in (status or "").splitlines() if l.strip()] if status is not None else ["?? (git status failed)"]
    if any(l.startswith("?? frontend/") for l in f.status):
        f.tracked_ts = set((git_output("ls-files", "frontend", cwd=path) or "").splitlines())
    return f


def survey(primary: str, sessions: list[Session]) -> list[tuple[Facts, str, str]]:
    entries = parse_worktree_list(git_output("worktree", "list", "--porcelain", cwd=primary) or "")
    procs, stashes, now = scan_processes(), stash_counts(primary), time.time()
    return [(f, *classify(f)) for f in (gather(e, primary, procs, stashes, now, sessions)
                                        for e in entries)]


# ── report + removal ────────────────────────────────────────────────────────────────────────

def _name(f: Facts, primary: str) -> str:
    parent = str(pathlib.Path(primary).parent)
    return os.path.relpath(f.path, parent) if f.managed else f.path


def report(rows: list[tuple[Facts, str, str]], primary: str) -> str:
    lines = []
    for bucket in BUCKET_ORDER:
        group = [(f, why) for f, b, why in rows if b == bucket]
        if not group:
            continue
        lines.append(f"\n{bucket.upper()} ({len(group)})")
        if bucket == DEAD:
            lines.append("  git worktree prune  — entries whose folder no longer exists")
            continue
        for f, why in group:
            lines.append(f"  {_name(f, primary):<44} {(f.branch or '(detached)')[:36]:<36}  {why}")
            if bucket == JUNK:
                lines.append(f"    ! git worktree remove --force {f.path}")
    return "\n".join(lines)


def unreadable_note(sessions: list[Session]) -> str | None:
    """A Claude session whose files can't be read could be working in any worktree — say so."""
    pids = [str(s.pid) for s in sessions if not s.readable]
    return (f"! couldn't read Claude session {', '.join(pids)} — the worktree it works in isn't protected"
            if pids else None)


def summary(rows: list[tuple[Facts, str, str]], sessions: list[Session] = ()) -> str | None:
    """`3 removable, 2 dead — pixi run prune-worktrees --remove`, or None when nothing can go.
    An unreadable Claude session is appended, so the nudge never reads as all-clear past it."""
    safe, dead = (sum(b == bucket for _, b, _ in rows) for bucket in (SAFE, DEAD))
    if not safe and not dead:
        return None
    parts = [f"{safe} removable" if safe else "", f"{dead} dead" if dead else ""]
    line = f"{', '.join(p for p in parts if p)} worktree{'s' if safe + dead != 1 else ''}" \
        " — pixi run prune-worktrees --remove"
    note = unreadable_note(list(sessions))
    return f"{line}  ({note.lstrip('! ')})" if note else line


def disk_free(path: str) -> str:
    u = shutil.disk_usage(path)
    return f"{u.free / 1e9:.0f} GB free ({100 * u.used / u.total:.0f}% used)"


def remove(rows, primary: str) -> list[str]:
    """Remove SAFE worktrees (re-checked first) and prune DEAD entries. Returns one line per action."""
    log = []
    if any(b == DEAD for _, b, _ in rows):
        ok = git_output("worktree", "prune", cwd=primary) is not None
        log.append(f"pruned {sum(b == DEAD for _, b, _ in rows)} dead entries" if ok else "git worktree prune failed")
    for f, bucket, _ in rows:
        if bucket != SAFE:
            continue
        entry = next((e for e in parse_worktree_list(git_output("worktree", "list", "--porcelain", cwd=primary) or "")
                      if e["worktree"] == f.path), None)
        sessions = live_sessions() or []
        if (note := unreadable_note(sessions)) and note not in log:
            log.append(note)
        now = gather(entry, primary, scan_processes(), stash_counts(primary), time.time(), sessions) \
            if entry else None
        now_bucket, why = classify(now) if now else (DEAD, "gone")
        if now_bucket != SAFE:
            log.append(f"skipped {f.path}: now {now_bucket} ({why})")
            continue
        if git_output("worktree", "remove", f.path, cwd=primary) is None:
            log.append(f"FAILED  git worktree remove {f.path}")
            continue
        note = delete_branch(now.branch, now.head, primary) if now.branch and now.head else ""
        log.append(f"removed {f.path}{note}")
    return log


# ── the main checkout's `main` ──────────────────────────────────────────────────────────────

@dataclasses.dataclass
class PrimaryFacts:
    """Everything `classify_primary` needs about the main checkout."""
    branch: str | None = "main"
    changes: int = 0                 # tracked files changed or staged (untracked ones don't count)
    stashes: int = 0                 # stash entries on `main`
    local_commits: bool = False      # HEAD is not an ancestor of origin/main
    behind: int = 0                  # commits origin/main has that HEAD doesn't
    sessions: list[tuple[str, str]] = dataclasses.field(default_factory=list)


def classify_primary(p: PrimaryFacts) -> tuple[bool, str]:
    """(fast-forward?, one-line reason). Only a plain fast-forward of an untouched `main` nobody is
    working in: anything else is left for a person. A running process is no reason to wait — it keeps
    the code it loaded until it restarts."""
    if p.branch != "main":
        return False, f"on {p.branch or '(detached)'}, not main"
    if p.sessions:
        return False, ", ".join(f"session {name} ({status})" for name, status in p.sessions)
    if p.changes:
        return False, f"{p.changes} uncommitted change{'s' if p.changes != 1 else ''}"
    if p.stashes:
        return False, f"{p.stashes} stash entr{'y' if p.stashes == 1 else 'ies'} on main"
    if p.local_commits:
        return False, "main has commits that aren't in origin/main"
    if not p.behind:
        return False, "up to date"
    return True, f"{p.behind} commit{'s' if p.behind != 1 else ''} behind origin/main"


def gather_primary(primary: str, sessions: list[Session] = ()) -> PrimaryFacts:
    branch = git_output("symbolic-ref", "--quiet", "--short", "HEAD", cwd=primary)
    status = git_output("status", "--porcelain", "--untracked-files=no", cwd=primary)
    behind = git_output("rev-list", "--count", "HEAD..origin/main", cwd=primary)
    return PrimaryFacts(
        branch=branch.strip() if branch else None,
        changes=len([l for l in status.splitlines() if l.strip()]) if status is not None else 1,
        stashes=stash_counts(primary).get("main", 0),
        local_commits=git_output("merge-base", "--is-ancestor", "HEAD", "origin/main", cwd=primary) is None,
        behind=int(behind.strip()) if behind and behind.strip().isdigit() else 0,
        sessions=sessions_under(primary, list(sessions)))


def advance_primary(primary: str) -> str:
    """Fast-forward the main checkout's `main` to origin/main when `classify_primary` allows it,
    re-checked now. `merge --ff-only` itself refuses to overwrite a local change, so an edit made
    between the check and the merge is kept. Returns one log line."""
    sessions = live_sessions()
    if sessions is None:
        return "main checkout kept: couldn't read Claude sessions"
    go, why = classify_primary(gather_primary(primary, sessions))
    if not go:
        return f"main checkout kept: {why}"
    before = git_output("rev-parse", "--short", "HEAD", cwd=primary)
    if git_output("merge", "--ff-only", "--quiet", "origin/main", cwd=primary) is None:
        return f"FAILED  git merge --ff-only origin/main in {primary}"
    after = git_output("rev-parse", "--short", "HEAD", cwd=primary)
    return f"advanced main {(before or '').strip()}..{(after or '').strip()} ({why.split(' behind')[0]})"


def delete_branch(branch: str, head: str, primary: str) -> str:
    """Delete the local branch of a SAFE worktree just removed; returns the log suffix.

    SAFE already proved the commits are kept — in `origin/main`, or a PR merged at exactly `head`.
    `git branch -d` can't use that: it checks the primary checkout's own HEAD, which is usually
    behind `origin/main`, and knows nothing of PRs, so it refused merged branches. `update-ref -d`
    with `head` as the expected value deletes only if the branch is still at the commit judged
    SAFE (like the lease on `remove_remote`), and a branch checked out in another worktree is kept.
    """
    if not head.strip("0"):   # an all-zero expected value makes `update-ref -d` skip the check
        return f" (branch {branch} kept: no commit to check it against)"
    elsewhere = any(e.get("branch") == f"refs/heads/{branch}"
                    for e in parse_worktree_list(git_output("worktree", "list", "--porcelain", cwd=primary) or ""))
    if elsewhere:
        return f" (branch {branch} kept: checked out in another worktree)"
    if git_output("update-ref", "-d", f"refs/heads/{branch}", head, cwd=primary) is None:
        return f" (branch {branch} kept: it moved since the check)"
    return " + branch deleted"


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("--remove", action="store_true", help="remove SAFE worktrees and prune DEAD entries")
    ap.add_argument("--no-fetch", action="store_true", help="skip `git fetch --prune origin`")
    ap.add_argument("--local-only", action="store_true", help="leave GitHub branches out")
    ap.add_argument("--keep-main", action="store_true",
                    help="with --remove, don't fast-forward the main checkout's main to origin/main")
    ap.add_argument("--summary", action="store_true",
                    help="print only `N removable, M dead — …` (nothing when both are 0); "
                         "the bootstrap-worktree nudge")
    args = ap.parse_args(argv)
    primary_path = main_checkout(str(_REPO))
    if primary_path is None:
        print("not inside a git repository", file=sys.stderr)
        return 2
    primary = str(primary_path)
    if not args.no_fetch and git_output("fetch", "--prune", "--quiet", "origin", cwd=primary) is None:
        print("! git fetch failed — merged state is as of the last fetch", file=sys.stderr)
    sessions = live_sessions() or []
    rows = survey(primary, sessions)
    if args.summary:
        line = summary(rows, sessions)
        if line:
            print(line)
        return 0
    remote = [] if args.local_only else survey_remote(primary, time.time())
    before = disk_free(primary)
    print(report(rows, primary))
    if remote:
        print(report_remote(remote))
    if note := unreadable_note(sessions):
        print(note)
    if args.remove:
        print()
        for line in remove(rows, primary) + remove_remote(remote, primary):
            print(line)
        if not args.keep_main:
            print(advance_primary(primary))
        print(f"\ndisk: {before} → {disk_free(primary)}")
    else:
        go, why = classify_primary(gather_primary(primary, sessions))
        print(f"\nmain checkout: {why}" + (" — --remove fast-forwards it" if go else ""))
        n = sum(b in (SAFE, DEAD) for _, b, _ in rows) + sum(b == GONE for _, b, _ in remote)
        print(f"\ndisk: {before}.  {n} removable — rerun with --remove." if n else f"\ndisk: {before}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
