"""git `pre-push` hook (`.githooks/pre-push`): three refusals.

1. A branch whose PR already merged or closed.

GitHub deletes a branch when its PR merges. A later push to the same name brings it back, carrying
commits no PR shows and nobody reviews — the main way stray branches pile up on origin
(docs/todo/WORKTREE_CLEANUP_PLAN.md decision 15). The fix is a fresh branch off origin/main and a new PR, so the hook says that.

Lets the push through when the branch has an open PR, no PR yet, when the push deletes the branch,
when it re-pushes the exact head the PR ended at, or when `gh` can't answer (offline is not a
reason to block).

2. Files that may be data, or too big. A push to a public repo cannot be taken back, so the
check runs here, not in CI. Every file a pushed commit adds or changes (not only the branch's end
state: a file added then deleted is still in the history) is refused when it is one of these, as `push` in
`recital.json` says (`settings.Push`):
- a raw data file, anywhere;
- an array file outside the one folder for them;
- a file the project's own check refuses (here `repo_images.refusal`: an image or video where no page or the app
  shows it, the same rule CI's image convention test holds, checked before the push instead of after);
- over 2 MB (the files without a size limit exempt).
`CECELIA_PUSH_ALLOW="<path> <dir>/"` lets the named paths (or everything under a `dir/`) through once
a person has looked at them.

3. A broken repo convention: `push.tests`, the tests that most often turn CI's Python job red
(docs/ai-assist/EXTERNAL_AUDITS.md, Agent Orchestrator row). About 4 s here, a red PR otherwise. They read the working tree, so they run only when the push is of the commit checked out, and the
message says when uncommitted changes may be the cause. A run that can't start or finish lets the push through:
CI runs them too. `CECELIA_PUSH_RED=1` pushes anyway (work in progress).

`git push --no-verify` skips all three.
"""
from __future__ import annotations

import fnmatch
import os
import pathlib
import subprocess
import sys
from typing import Callable, Iterable

sys.path.insert(0, str(pathlib.Path(__file__).resolve().parents[1] / "python"))
from cecelia.effectiveness.git_context import git_output, merged_pr_heads, repo_root  # noqa: E402
from cecelia.effectiveness.settings import SettingsError, command, function, load  # noqa: E402
from cecelia.utils.proc_tree import run_tree  # noqa: E402


def refusals(stdin_lines: list[str], prs_for: Callable[[str], list[dict] | None]) -> list[str]:
    """One message per pushed branch that must not be pushed. `stdin_lines` is what git hands a
    pre-push hook: `<local ref> <local sha> <remote ref> <remote sha>` per ref."""
    out, new = [], command("new_worktree")
    for line in stdin_lines:
        parts = line.split()
        if len(parts) != 4:
            continue
        _, local_sha, remote_ref, _ = parts
        if not local_sha.strip("0") or not remote_ref.startswith("refs/heads/"):
            continue    # a delete, or a tag
        branch = remote_ref.removeprefix("refs/heads/")
        prs = prs_for(branch)
        if not prs or any(p.get("state") == "OPEN" for p in prs):
            continue
        done = [p for p in prs if p.get("state") in ("MERGED", "CLOSED")]
        if not done or any(p.get("headRefOid") == local_sha for p in done):
            continue
        p = done[0]
        out.append(f"pre-push: PR #{p['number']} from `{branch}` is already {p['state'].lower()} — this "
                   "push would bring the branch back with commits no PR shows.\n"
                   f"  Branch fresh off origin/main ({f'{new}, or ' if new else ''}"
                   "`git switch -c <new> origin/main` + cherry-pick) and open a new PR.\n"
                   "  Reopened the PR on purpose? Reopen it on GitHub first, then push.")
    return out


_MAX_BYTES = 2 * 1024 * 1024
_SHOW = 12


def file_refusal(path: str, size: int) -> str | None:
    """Why `path` (`size` bytes) must not be pushed, or None."""
    push = load().push
    low = path.lower()

    def one_of(types: tuple[str, ...]) -> bool:
        return any(t in low if t.endswith("/") else low.endswith(t) for t in types)

    if one_of(push.raw_files):
        return push.raw_files_are
    if one_of(push.array_files) and not path.startswith(push.array_folder):
        return f"array data outside {push.array_folder}"
    if push.file_check and (why := function(push.file_check)(path)):
        return why
    if size > _MAX_BYTES and not any(fnmatch.fnmatch(path, g) for g in push.no_size_limit):
        return f"{size / 1024 / 1024:.1f} MB"
    return None


def file_refusals(files: Iterable[tuple[str, int]], allow: Iterable[str] = ()) -> list[str]:
    """One message listing every refused `(path, size)`, or none. `allow` = paths a person cleared."""
    allowed = tuple(allow)
    ok = lambda p: any(p == a or (a.endswith("/") and p.startswith(a)) for a in allowed)   # noqa: E731
    bad = {p: why for p, size in files if not ok(p) and (why := file_refusal(p, size))}
    if not bad:
        return []
    shown = sorted(bad.items())
    lines = "\n".join(f"    {p} — {why}" for p, why in shown[:_SHOW])
    more = f"\n    … and {len(shown) - _SHOW} more" if len(shown) > _SHOW else ""
    return [f"pre-push: {len(bad)} file(s) may be lab data or too big, and this repo is public:\n{lines}{more}\n"
            "  Not meant to be committed: drop it from the commits (rewrite the branch, not a later delete —\n"
            "  the history still carries it).\n"
            "  Meant to be, and checked by a person (synthetic, or a page shows it):\n"
            "  CECELIA_PUSH_ALLOW=\"<path> <dir>/ …\" git push …\n"
            "  An agent stops here and asks; it does not set the variable itself."]


def pushed_files(stdin_lines: list[str], remote: str, cwd: str | None = None) -> list[tuple[str, int]]:
    """(path, blob size) for every file a commit in this push adds or changes — commits no ref on
    `remote` already has."""
    out: list[tuple[str, int]] = []
    for line in stdin_lines:
        parts = line.split()
        if len(parts) != 4 or not parts[1].strip("0"):
            continue    # malformed, or a delete
        log = git_output("log", parts[1], "--not", f"--remotes={remote}", "--raw", "--no-abbrev",
                         "--diff-filter=AM", "--no-renames", "--format=", "-z", cwd=cwd, errors="replace")
        if not log:
            continue
        # -z raw: ":<modes> <old> <new> <status>\0<path>\0" per file
        toks = [t.strip("\n") for t in log.split("\0") if t.strip("\n")]
        pairs = [(toks[i + 1], toks[i].split()[3]) for i in range(0, len(toks) - 1, 2) if toks[i].startswith(":")]
        if not pairs:
            continue
        # stdin, which `git_output` doesn't take: one call for every blob
        sizes = subprocess.run(["git", "cat-file", "--batch-check=%(objectsize)"], cwd=cwd, capture_output=True,
                               input="".join(f"{blob}\n" for _, blob in pairs).encode("utf-8"),
                               timeout=30).stdout.decode("utf-8", errors="replace").split()
        out += [(p, int(s) if s.isdigit() else 0) for (p, _), s in zip(pairs, sizes)]
    return out


_CONVENTION_TIMEOUT = 60


def convention_refusals(stdin_lines: list[str], *, cwd: str | None = None, tests: pathlib.Path | None = None,
                        names: Iterable[str] = ()) -> list[str]:
    """One message when a push of the checked-out commit breaks one of `names` in `tests`, or none. Default: the
    project's `push.tests`. Worth the wait before every push: standard library only (the hook runs under the
    system's `python3`), seconds each, and they fail for what someone else's file says about yours."""
    push = load().push
    names = tuple(names) or push.tests
    if not names:
        return []
    folder = push.tests_folder
    tests = tests or repo_root() / folder
    head = (git_output("rev-parse", "HEAD", cwd=cwd) or "").strip()
    pushed = [parts[1] for line in stdin_lines if len(parts := line.split()) == 4 and parts[2].startswith("refs/heads/")]
    if not head or head not in pushed:
        return []
    # git sets these for a hook; a test's own `git -C` elsewhere would follow them
    env = {k: v for k, v in os.environ.items() if not k.startswith("GIT_")}
    try:
        done = run_tree([sys.executable, "-m", "unittest", *names], cwd=tests, env=env, text=True,
                        encoding="utf-8", errors="replace", timeout=_CONVENTION_TIMEOUT)
    except (OSError, subprocess.TimeoutExpired):
        return []
    if done.returncode == 0 or "\nFAIL: " not in f"\n{done.stderr}":   # an ERROR is this machine's (an old python3)
        return []
    said = done.stderr[f"\n{done.stderr}".index("\nFAIL: "):].strip().splitlines()
    shown = "\n".join(f"    {line}" for line in said[:_CONVENTION_LINES])
    more = f"\n    … and {len(said) - _CONVENTION_LINES} more lines" if len(said) > _CONVENTION_LINES else ""
    dirty = ("  The working tree has uncommitted changes, and the check read those.\n"
             if (git_output("status", "--porcelain", "--untracked-files=no", cwd=cwd) or "").strip() else "")
    return [f"pre-push: a repo convention is broken, and CI would fail on it:\n{shown}{more}\n{dirty}"
            f"  Again: cd {folder} && python3 -m unittest {' '.join(names)}\n"
            "  Work in progress: CECELIA_PUSH_RED=1 git push …"]


#: Lines of a failure shown: enough for the list of places a convention test prints.
_CONVENTION_LINES = 40


def main() -> int:
    lines = sys.stdin.read().splitlines()
    try:
        return _main(lines)
    except SettingsError as e:   # unread rules refuse nothing, so nothing is pushed
        print(f"pre-push: {e}", file=sys.stderr)
        return 1


def _main(lines: list[str]) -> int:
    load(strict=True)   # a project without the file is told so, never checked by another one's rules
    repo = str(repo_root())   # git runs the hook in the checkout pushed from; this file may be another one's
    msgs = refusals(lines, lambda b: merged_pr_heads(b, cwd=repo, state="all"))
    remote = sys.argv[1] if len(sys.argv) > 1 else "origin"
    msgs += file_refusals(pushed_files(lines, remote, cwd=repo),
                          os.environ.get("CECELIA_PUSH_ALLOW", "").split())
    if not msgs and not os.environ.get("CECELIA_PUSH_RED"):
        msgs += convention_refusals(lines, cwd=repo)
    for m in msgs:
        print(m, file=sys.stderr)
    return 1 if msgs else 0


if __name__ == "__main__":
    sys.exit(main())
