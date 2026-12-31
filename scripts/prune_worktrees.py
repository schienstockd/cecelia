"""`pixi run prune-worktrees` — say which sibling worktrees and GitHub branches can go; with `--remove`, remove only those.

Every worktree lands in ONE bucket. SAFE (merged, clean, unused, no stash) and DEAD (the folder is
gone) go with `git worktree remove` / `git worktree prune`, a SAFE worktree's branch at the commit judged
SAFE (`delete_branch`). STALE (unsaved work nobody touched for `STALE_DAYS`) goes only once its uncommitted
changes are in a patch that provably restores them (`save_patch`), the one use of `--force`; its branch
stays unless it is in origin/main. Never `branch -D` or `kill`: what needs one is printed as a command for a person
to run. Design and the reasons behind each rule: docs/todo/WORKTREE_CLEANUP_PLAN.md.

A worktree is in use when a process runs from it (`/proc`), a parked session that isn't finished will go on
in it (`park`), or a live Claude Code session is working in it: sessions are launched from the workspace root and `cd` into a worktree, so their own process
cwd never points there — `claude_sessions` reads the session's current folder from its transcript.

Branches on GitHub get the same treatment, in two buckets. GONE — the tip is in origin/main, or a
PR merged or closed at exactly this commit (GitHub keeps every PR's commits under `refs/pull/`, so
nothing is lost) — is deleted by `--remove`, only if the branch hasn't moved since the survey.
STRAY — no PR after two weeks, or commits pushed after its PR — is printed with the delete command
for a person. Open PRs, `main` and `judge-assets` are never listed.

`--remove` also fast-forwards the main checkout's `main` to origin/main (`--keep-main` skips it) —
only when it is on `main` with no uncommitted change to a file that `origin/main` changes too, no stash on
`main`, no commit of its own and no Claude session working in it; otherwise it says why it was kept, and the
recital console does once that has gone on for a day (`main_kept`). Edits to other files stay as they are. Running processes don't stop it:
they keep the code they loaded until they restart.

Fact gathering (git, gh, /proc, Claude Code's session files) is kept apart from `classify`, which is pure, so the tests drive
the bucket rules with made-up facts and never touch a real repo.
"""
from __future__ import annotations

import argparse
import dataclasses
import datetime as _dt
import os
import pathlib
import shutil
import subprocess
import sys
import tempfile
import time

_REPO = pathlib.Path(__file__).resolve().parents[1]

sys.path.insert(0, str(_REPO / "python"))
from cecelia.effectiveness import park  # noqa: E402
from cecelia.effectiveness.claude_sessions import Session, live_sessions, sessions_in, under, under_resolved  # noqa: E402
from cecelia.effectiveness.git_context import (git_dir, git_output, main_checkout, merged_pr_heads,  # noqa: E402
                                               parse_worktree_list)
from cecelia.effectiveness.night import judge_script  # noqa: E402
from cecelia.effectiveness.state import saved_patch  # noqa: E402

#: A worktree created this recently is never SAFE: an agent that has just bootstrapped one has no
#: commits or edits yet, so it reads as merged + clean until its first change.
FRESH_SECONDS = 24 * 3600
#: Days unsaved work may sit untouched before `--remove` keeps it as a patch instead of a worktree: what a
#: stopped night fix gets (`auto_fix.STRANDED_DAYS`).
STALE_DAYS = 14
#: More untracked bytes than this are data, not leftovers: the worktree is kept.
SAVE_MAX_BYTES = 50_000_000

PRIMARY, DEAD, LOCKED, OTHER, FRESH, IN_USE, UNMERGED, STASHED, JUNK, DIRTY, STALE, SAFE = (
    "primary", "dead", "locked", "other", "fresh", "in use", "unmerged", "stashed", "junk",
    "dirty", "stale", "safe")
#: Report order: what needs a person first, what the tool handles last.
BUCKET_ORDER = (IN_USE, DIRTY, JUNK, STASHED, UNMERGED, STALE, FRESH, LOCKED, OTHER, PRIMARY, DEAD, SAFE)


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
    merged_heads: list[str] | None = dataclasses.field(default_factory=list)  # merged or closed PRs' heads; None = gh failed
    behind_pr: bool = False          # HEAD is an ancestor of one of those: the PR has all of it, and more
    open_pr: bool = False
    status: list[str] = dataclasses.field(default_factory=list)              # porcelain lines
    tracked_ts: set[str] = dataclasses.field(default_factory=set)            # for the junk rule
    pids: list[tuple[int, str]] | None = dataclasses.field(default_factory=list)
    sessions: list[tuple[str, str]] = dataclasses.field(default_factory=list)  # (name, status)
    parked: list[str] = dataclasses.field(default_factory=list)              # unfinished parked sessions
    stashes: int = 0
    untouched_seconds: float = 0.0   # since the last change to its files or its HEAD
    night_fix: bool = False          # a stopped night fix `auto_fix.expire_stranded` will end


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


def _stale(f: Facts) -> bool:
    """Unsaved work that can go as a patch: old, nobody's, and with every commit still on a branch."""
    return (f.untouched_seconds >= STALE_DAYS * 86400 and not f.night_fix and not f.stashes and not f.open_pr
            and f.merged_heads is not None and (f.in_main or f.branch is not None))


def classify(f: Facts) -> tuple[str, str]:
    """(bucket, one-line reason). UNMERGED, DIRTY or JUNK that nobody touched for `STALE_DAYS` is STALE."""
    bucket, why = _classify(f)
    if bucket in (UNMERGED, DIRTY, JUNK) and _stale(f):
        return STALE, f"untouched for {f.untouched_seconds / 86400:.0f} days: {why}"
    return bucket, why


def _classify(f: Facts) -> tuple[str, str]:
    """First match wins; SAFE only when nothing else applies."""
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
    if f.parked:
        return IN_USE, ", ".join(f"parked session {name}" for name in f.parked)
    if f.pids is None:
        return IN_USE, "can't check for processes on this OS"
    if f.pids:
        return IN_USE, ", ".join(f"{pid} {_short(cmd)}" for pid, cmd in f.pids[:3]) + \
            (f" (+{len(f.pids) - 3})" if len(f.pids) > 3 else "")
    if not f.in_main:
        if f.merged_heads is None:
            return UNMERGED, "not in origin/main; PR state unknown (gh failed)"
        if f.open_pr:
            return UNMERGED, "its PR is open"
        if f.head not in f.merged_heads and not f.behind_pr:
            why = "commits after its merged or closed PR" if f.merged_heads else "not in origin/main, no finished PR"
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

#: Never listed or deleted: the integration branch, and the orphan chart branch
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


def parked_records() -> list[dict]:
    """The parked sessions that aren't finished: released again tonight, or waiting on the maintainer."""
    return [r for r in park.load() if not r.get("finished")]


def parked_in(path: str, records: list[dict]) -> list[str]:
    """The names of those whose worktree is `path`."""
    return [str(r.get("name") or r["session"][:8]) for r in records
            if r.get("worktree") and os.path.normpath(str(r["worktree"])) == path]


def locked(path: str) -> bool:
    """Is `path` held with `git worktree lock`? For a caller without `git worktree list`'s entry."""
    own = git_dir(path)
    return own is not None and (own / "locked").exists()


def night_fix_trees() -> set[str]:
    """The worktrees of stopped night fixes that `auto_fix.expire_stranded` ends itself, by its own rule: it also
    logs their bugs back into the queue; removed here first, those would stay `left` for good. A fix that
    stopped later, or has commits of its own (`gather`), it never takes, so STALE does."""
    backlog = judge_script("backlog")
    return {os.path.normpath(str(tree)) for tree in backlog.stopped_trees(backlog.read_auto())}


def behind_a_pr(head: str, prs: list[dict], primary: str, *, fetch: bool) -> bool:
    """Is `head` an ancestor of one of these PRs' heads: a local copy that never got what was pushed to the PR
    from elsewhere (a merge of main on GitHub, another worktree)? The PR's commits are often not here:
    with `fetch` they are got from `refs/pull/<n>/head`; without, an unknown head is no match."""
    for p in prs[:3]:
        oid = str(p.get("headRefOid") or "")
        if not oid:
            continue
        if fetch and git_output("cat-file", "-e", f"{oid}^{{commit}}", cwd=primary) is None:
            git_output("fetch", "--quiet", "--no-write-fetch-head", "origin", f"refs/pull/{p.get('number')}/head",
                       cwd=primary, timeout=60.0)
        if git_output("merge-base", "--is-ancestor", head, oid, cwd=primary) is not None:
            return True
    return False


def last_touched(path: str, status: list[str]) -> float:
    """Newest of: its changed files (a deleted one: the folder it was in), its HEAD's last move, its creation. The
    move's time is the one in the reflog: the file's own changes with every `git gc`."""
    root = pathlib.Path(path)
    seen = [root / ".git"]
    move = git_output("log", "-g", "-1", "--format=%gd", "--date=unix", "HEAD", cwd=path) or ""   # HEAD@{<seconds>}
    moved = move.partition("{")[2].rstrip("}")
    for line in status:
        f = root / line[3:].split(" -> ")[-1].strip('"')
        while not f.exists() and f != root and root in f.parents:
            f = f.parent
        seen.append(f)
    if not moved.isdigit():
        return time.time()   # can't tell: not old
    return max(float(moved), *(f.stat().st_mtime for f in seen if f.exists()))


def gather(entry: dict, primary: str, procs, stashes: dict[str, int], now: float,
           sessions: list[Session] = (), *, parked: list[dict] = (), night_trees: set[str] = frozenset(),
           fetch: bool = False) -> Facts:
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
        prs = [] if branch is None else merged_pr_heads(branch, cwd=primary, state="all")
        done = [p for p in prs or [] if p.get("state") != "OPEN"]
        f.merged_heads = None if prs is None else [p.get("headRefOid") for p in done]
        f.open_pr = len(done) < len(prs or [])
        f.behind_pr = f.head not in (f.merged_heads or []) and behind_a_pr(f.head or "HEAD", done, primary, fetch=fetch)
    f.stashes = stashes.get(branch, 0) if branch else 0
    status = git_output("status", "--porcelain", "--untracked-files=all", cwd=path)
    f.status = [l for l in (status or "").splitlines() if l.strip()] if status is not None else ["?? (git status failed)"]
    if any(l.startswith("?? frontend/") for l in f.status):
        f.tracked_ts = set((git_output("ls-files", "frontend", cwd=path) or "").splitlines())
    f.parked = parked_in(path, parked)
    f.night_fix = path in night_trees and f.in_main
    f.untouched_seconds = now - last_touched(path, f.status)
    return f


def survey(primary: str, sessions: list[Session], *, fetch: bool = False) -> list[tuple[Facts, str, str]]:
    entries = parse_worktree_list(git_output("worktree", "list", "--porcelain", cwd=primary) or "")
    procs, stashes, now = scan_processes(), stash_counts(primary), time.time()
    parked, night_trees = parked_records(), night_fix_trees()
    return [(f, *classify(f)) for f in (gather(e, primary, procs, stashes, now, sessions, parked=parked,
                                               night_trees=night_trees, fetch=fetch) for e in entries)]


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
    """`3 removable, 2 dead, 1 old one kept as a patch — pixi run prune-worktrees --remove`, or None when nothing can go.
    An unreadable Claude session is appended, so the nudge never reads as all-clear past it."""
    safe, dead, stale = (sum(b == bucket for _, b, _ in rows) for bucket in (SAFE, DEAD, STALE))
    if not safe and not dead and not stale:
        return None
    parts = [f"{safe} removable" if safe else "", f"{dead} dead" if dead else "",
             f"{stale} with old unsaved work (saved as patches)" if stale else ""]
    line = f"{', '.join(p for p in parts if p)} worktree{'s' if safe + dead + stale != 1 else ''}" \
        " — pixi run prune-worktrees --remove"
    note = unreadable_note(list(sessions))
    return f"{line}  ({note.lstrip('! ')})" if note else line


def disk_free(path: str) -> str:
    u = shutil.disk_usage(path)
    return f"{u.free / 1e9:.0f} GB free ({100 * u.used / u.total:.0f}% used)"


def save_patch(path: str, patch: pathlib.Path, branch: str | None) -> str | None:
    """Write `path`'s uncommitted changes, untracked files included, to `patch`, and prove it: applied to HEAD it
    must give the same tree. Its first lines, which `git apply` skips, name the commit it applies to and the
    branch. Returns why the worktree must stay, or None when `patch` holds everything git doesn't ignore.
    Works in an index of its own, so what is staged there stays as it is."""
    def run(*args: str, index: str) -> str | None:
        try:
            got = subprocess.run(["git", *args], cwd=path, capture_output=True, timeout=120, check=False,  # MAINT-EXEMPT: git_output takes no env, and this needs its own index
                                 env={**os.environ, "GIT_INDEX_FILE": index})
        except (OSError, subprocess.TimeoutExpired):
            return None
        return got.stdout.decode("utf-8", "replace").strip() if got.returncode == 0 else None

    names = git_output("ls-files", "--others", "--exclude-standard", "-z", cwd=path, errors="replace")
    if names is None:
        return "couldn't list its untracked files"
    size = sum((pathlib.Path(path) / n).lstat().st_size for n in names.split("\0") if n and (pathlib.Path(path) / n).exists())
    if size > SAVE_MAX_BYTES:
        return f"{size / 1e6:.0f} MB of untracked files, too much for a patch"
    with tempfile.TemporaryDirectory() as tmp:
        work, check = os.path.join(tmp, "work"), os.path.join(tmp, "check")
        if run("read-tree", "HEAD", index=work) is None or run("add", "-A", index=work) is None \
                or not (tree := run("write-tree", index=work)):
            return "couldn't read its changes"
        raw = run("diff", "--cached", "--raw", "HEAD", index=work)   # `:<old mode> <new mode> …`
        if raw is None or any(line.split(" ")[1:2] == ["160000"] for line in raw.splitlines()):
            return "it holds a git repository of its own"
        patch.parent.mkdir(parents=True, exist_ok=True)
        diff = pathlib.Path(tmp) / "diff"
        if run("diff", "--binary", "--full-index", "--no-ext-diff", "--no-textconv", "--no-color",
               "--src-prefix=a/", "--dst-prefix=b/", f"--output={diff}", "HEAD", tree, index=work) is None:
            return "couldn't write its patch"
        changes = diff.read_bytes()
        patch.write_bytes(f"{path}\nAt commit {git_output('rev-parse', 'HEAD', cwd=path)}, branch {branch or '(detached)'}\n"
                          f"{'Uncommitted changes:' if changes else 'No uncommitted changes.'}\n\n".encode() + changes)
        if run("read-tree", "HEAD", index=check) is None \
                or (changes and run("apply", "--cached", "--whitespace=nowarn", str(patch), index=check) is None) \
                or run("write-tree", index=check) != tree:
            patch.unlink(missing_ok=True)
            return "its patch didn't restore the same files"
    return None


def remove_stale(f: Facts, primary: str) -> str:
    """Remove a STALE worktree (just re-checked), its uncommitted changes kept as a patch: also when it has none,
    since those files are what the console names in the morning. Its branch stays unless it is in
    origin/main: the patch applies to that commit. One log line."""
    patch = saved_patch(pathlib.Path(f.path).name, _dt.date.today().isoformat())
    if why := save_patch(f.path, patch, f.branch):
        return f"kept {f.path}: {why}"
    done = f"removed {f.path}, saved in {patch}"
    if git_output("worktree", "remove", "--force", f.path, cwd=primary, timeout=120.0) is None:
        return f"FAILED  git worktree remove --force {f.path} (saved in {patch})"
    if not (f.branch and f.head):
        return done
    return done + (delete_branch(f.branch, f.head, primary) if f.in_main
                   else f" (branch {f.branch} kept: not in origin/main)")


def remove(rows, primary: str) -> list[str]:
    """Remove SAFE and STALE worktrees (re-checked first) and prune DEAD entries. Returns one line per action."""
    log = []
    if any(b == DEAD for _, b, _ in rows):
        ok = git_output("worktree", "prune", cwd=primary) is not None
        log.append(f"pruned {sum(b == DEAD for _, b, _ in rows)} dead entries" if ok else "git worktree prune failed")
    for f, bucket, _ in rows:
        if bucket not in (SAFE, STALE):
            continue
        entry = next((e for e in parse_worktree_list(git_output("worktree", "list", "--porcelain", cwd=primary) or "")
                      if e["worktree"] == f.path), None)
        sessions = live_sessions() or []
        if (note := unreadable_note(sessions)) and note not in log:
            log.append(note)
        now = gather(entry, primary, scan_processes(), stash_counts(primary), time.time(), sessions,
                     parked=parked_records(), night_trees=night_fix_trees()) if entry else None
        now_bucket, why = classify(now) if now else (DEAD, "gone")
        if now_bucket != bucket:
            log.append(f"skipped {f.path}: now {now_bucket} ({why})")
            continue
        if bucket == STALE:
            log.append(remove_stale(now, primary))
            continue
        if git_output("worktree", "remove", f.path, cwd=primary) is None:
            log.append(f"FAILED  git worktree remove {f.path}")
            continue
        note = delete_branch(now.branch, now.head, primary) if now.branch and now.head else ""
        log.append(f"removed {f.path}{note}")
    return log


# ── the main checkout's `main` ──────────────────────────────────────────────────────────────

#: How long origin/main may have a commit the main checkout lacks before `main_kept` says so: past a night run.
KEPT_SECONDS = 36 * 3600


@dataclasses.dataclass
class PrimaryFacts:
    """Everything `classify_primary` needs about the main checkout."""
    branch: str | None = "main"
    clashes: tuple[str, ...] | None = ()   # uncommitted files, untracked too, that origin/main changes; None: unread
    stashes: int = 0                 # stash entries on `main`
    local_commits: bool = False      # HEAD is not an ancestor of origin/main
    behind: int = 0                  # commits origin/main has that HEAD doesn't
    sessions: list[tuple[str, str]] = dataclasses.field(default_factory=list)


def classify_primary(p: PrimaryFacts) -> tuple[bool, str]:
    """(fast-forward?, one-line reason). Only a plain fast-forward of a `main` nobody is working in, past
    edits it doesn't touch: anything else is left for a person. A running process is no reason to wait — it keeps
    the code it loaded until it restarts."""
    if p.branch != "main":
        return False, f"on {p.branch or '(detached)'}, not main"
    if p.sessions:
        return False, ", ".join(f"session {name} ({status})" for name, status in p.sessions)
    if p.clashes is None:
        return False, "couldn't read its uncommitted changes"
    if p.clashes:
        n, more = len(p.clashes), ", …" if len(p.clashes) > 2 else ""
        return False, (f"{n} uncommitted file{'s' if n != 1 else ''} that origin/main changes too "
                       f"({', '.join(p.clashes[:2])}{more})")
    if p.stashes:
        return False, f"{p.stashes} stash entr{'y' if p.stashes == 1 else 'ies'} on main"
    if p.local_commits:
        return False, "main has commits that aren't in origin/main"
    if not p.behind:
        return False, "up to date"
    return True, f"{p.behind} commit{'s' if p.behind != 1 else ''} behind origin/main"


def clashing_files(primary: str) -> tuple[str, ...] | None:
    """The files with uncommitted changes in the main checkout, untracked ones included, that differ between
    its HEAD and origin/main: `git merge --ff-only` would refuse over them. None when git can't say."""
    names = [git_output(*args, cwd=primary) for args in (
        ("diff", "--name-only", "--no-renames", "-z", "HEAD"), ("ls-files", "--others", "--exclude-standard", "-z"),
        ("diff", "--name-only", "--no-renames", "-z", "HEAD", "origin/main"))]
    if None in names:
        return None
    edited, untracked, landed = ({n for n in out.split("\0") if n} for out in names)
    return tuple(sorted((edited | untracked) & landed))


def gather_primary(primary: str, sessions: list[Session] = ()) -> PrimaryFacts:
    branch = git_output("symbolic-ref", "--quiet", "--short", "HEAD", cwd=primary)
    behind = git_output("rev-list", "--count", "HEAD..origin/main", cwd=primary)
    return PrimaryFacts(
        branch=branch.strip() if branch else None,
        clashes=clashing_files(primary),
        stashes=stash_counts(primary).get("main", 0),
        local_commits=git_output("merge-base", "--is-ancestor", "HEAD", "origin/main", cwd=primary) is None,
        behind=int(behind.strip()) if behind and behind.strip().isdigit() else 0,
        sessions=sessions_under(primary, list(sessions)))


def main_kept(primary: str, sessions: list[Session], now: float) -> str:
    """Why the main checkout lacks a commit that has been on origin/main for `KEPT_SECONDS`, for the recital
    console; "" when it doesn't. A night has gone by without the update, so someone has to look."""
    landed = git_output("log", "--format=%ct", "HEAD..origin/main", cwd=primary)
    if not landed or now - min(int(t) for t in landed.split()) < KEPT_SECONDS:
        return ""
    facts = gather_primary(primary, sessions)
    go, why = classify_primary(facts)
    behind = f"{facts.behind} commit{'s' if facts.behind != 1 else ''} behind origin/main"
    return f"{pathlib.Path(primary).name} is {behind}" + ("" if go else f": {why}")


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
    ap.add_argument("--remove", action="store_true", help="remove SAFE worktrees, STALE ones once saved as a patch, and prune DEAD entries")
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
    rows = survey(primary, sessions, fetch=not args.no_fetch)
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
        n = sum(b in (SAFE, DEAD, STALE) for _, b, _ in rows) + sum(b == GONE for _, b, _ in remote)
        print(f"\ndisk: {before}.  {n} removable — rerun with --remove." if n else f"\ndisk: {before}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
