"""git `pre-push` hook (`.githooks/pre-push`): two refusals, both about what must not reach GitHub.

1. A branch whose PR already merged or closed.

GitHub deletes a branch when its PR merges. A later push to the same name brings it back, carrying
commits no PR shows and nobody reviews — the main way stray branches pile up on origin
(docs/todo/WORKTREE_CLEANUP_PLAN.md decision 15). The fix is a fresh branch off origin/main and a new PR, so the hook says that.

Lets the push through when the branch has an open PR, no PR yet, when the push deletes the branch,
when it re-pushes the exact head the PR ended at, or when `gh` can't answer (offline is not a
reason to block).

2. Files that may be lab data, or too big. The repo is public and a push cannot be taken back, so the
check runs here, not in CI. Every file a pushed commit adds or changes (not only the branch's end
state: a file added then deleted is still in the history) is refused when it is:
- a vendor microscopy file or model weights (`.czi`, `.lif`, `.tif`, `.pt`, … — `_RAW_EXT`), anywhere;
- an array store (`.zarr/`, `.h5ad`, `.npy`, `.h5`, … — `_ARRAY_EXT`) outside `test-data/`, where the
  synthetic fixtures live;
- an image or video where `cecelia/effectiveness/repo_images.py` doesn't allow one (user-docs, the app
  icons, a plan's named evidence) — the same rule CI's image convention test holds, checked before
  the push instead of after;
- over 2 MB (lockfiles exempt).
`CECELIA_PUSH_ALLOW="<path> <dir>/"` lets the named paths (or everything under a `dir/`) through once
a person has looked at them.

`git push --no-verify` skips both.
"""
from __future__ import annotations

import fnmatch
import os
import pathlib
import subprocess
import sys
from typing import Callable, Iterable

_REPO = pathlib.Path(__file__).resolve().parents[1]
sys.path.insert(0, str(_REPO / "python"))
from cecelia.effectiveness.git_context import git_output, merged_pr_heads  # noqa: E402
from cecelia.effectiveness.licence_check import LOCKFILES  # noqa: E402
from cecelia.effectiveness.repo_images import image_allowed, is_image  # noqa: E402


def refusals(stdin_lines: list[str], prs_for: Callable[[str], list[dict] | None]) -> list[str]:
    """One message per pushed branch that must not be pushed. `stdin_lines` is what git hands a
    pre-push hook: `<local ref> <local sha> <remote ref> <remote sha>` per ref."""
    out = []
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
                   "  Branch fresh off origin/main (`pixi run bootstrap-worktree <name>`, or "
                   "`git switch -c <new> origin/main` + cherry-pick) and open a new PR.\n"
                   "  Reopened the PR on purpose? Reopen it on GitHub first, then push.")
    return out


#: Vendor microscopy files and model weights: never in the repo, wherever they sit.
_RAW_EXT = (".czi", ".lif", ".oir", ".ims", ".nd2", ".lsm", ".vsi", ".tif", ".tiff",
            ".pt", ".pth", ".ckpt", ".onnx", ".safetensors")
#: Array stores: the synthetic fixtures under test-data/ are some; anywhere else they are output.
_ARRAY_EXT = (".h5ad", ".npy", ".npz", ".h5", ".hdf5", ".mat")
_VIDEO_EXT = (".mp4", ".webm", ".mov", ".avi")
_MAX_BYTES = 2 * 1024 * 1024
_SHOW = 12


def file_refusal(path: str, size: int) -> str | None:
    """Why `path` (`size` bytes) must not be pushed, or None."""
    low = path.lower()
    if low.endswith(_RAW_EXT):
        return "microscopy file or model weights"
    if (low.endswith(_ARRAY_EXT) or ".zarr/" in low) and not path.startswith("test-data/"):
        return "array data outside test-data/"
    if (is_image(path) or low.endswith(_VIDEO_EXT)) and not image_allowed(path):
        return "image or video outside user-docs/images, the app icons and the plans' named evidence"
    if size > _MAX_BYTES and not any(fnmatch.fnmatch(path, g) for g in LOCKFILES):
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


def main() -> int:
    lines = sys.stdin.read().splitlines()
    msgs = refusals(lines, lambda b: merged_pr_heads(b, cwd=str(_REPO), state="all"))
    remote = sys.argv[1] if len(sys.argv) > 1 else "origin"
    msgs += file_refusals(pushed_files(lines, remote, cwd=str(_REPO)),
                          os.environ.get("CECELIA_PUSH_ALLOW", "").split())
    for m in msgs:
        print(m, file=sys.stderr)
    return 1 if msgs else 0


if __name__ == "__main__":
    sys.exit(main())
