#!/usr/bin/env python3
"""CLI wrapper for `cecelia.effectiveness.recital.run_recital`.

Reads `git diff --staged` (or from stdin with `--stdin`), spawns the reviewers, emits log
events, prints the recital body to stdout and saves it to `<git dir>/recital-body.md`. Agents
append that file to the commit message (`recital_body_path`).

Usage:
    pixi run recital
    pixi run recital -- --claim "<commit subject>"   # what the result review is told the change is for

    # Custom diff (e.g. reviewing a specific commit):
    git show <sha> | python scripts/recital.py --stdin

    # The diff on stdin is this worktree's staged diff: repeat rounds as without --stdin.
    git diff --staged | python scripts/recital.py --stdin --staged

Exit codes:
    0 — recital produced successfully (every reviewer ran, was skipped, or short-circuited cleanly).
    1 — one or more reviewer subprocesses failed hard. Recital still printed with an error
        note in the failed reviewer's section; log records the attempt with an `error` field.
    2 — invocation error (bad args, no staged diff to review).

A merge, cherry-pick or revert in progress (or a `rebase -i` reword) is skipped (exit 0, nothing logged): its staged diff is
other commits' already-reviewed changes, so the reviewers would flag main's code and leave
findings nothing can close (the commit hook doesn't ask for tags on such a commit).
"""
from __future__ import annotations

import argparse
import subprocess
import sys

from cecelia.effectiveness.git_context import git_output, in_sequencer_commit
from cecelia.effectiveness.public_text import quiet_closing
from cecelia.effectiveness.recital import RecitalError, recital_body_path, run_recital


def _parse_args() -> argparse.Namespace:
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("--stdin", action="store_true", help="Read the diff from stdin instead of `git diff --staged`.")
    p.add_argument("--staged", action="store_true",
                   help="With --stdin: the diff given is this worktree's staged diff, so a repeat round reviews "
                        "only what changed since the last one (docs/ai-assist/FANOUT_AUDIT.md, Repeat rounds).")
    p.add_argument("--claim", default=None,
                   help="What the change is for, in one line (the commit subject). The result reviewer "
                        "gets it marked unverified; docs/ai-assist/RESULT_REVIEW.md.")
    p.add_argument("--on-base-timeout", type=float, default=None, metavar="SECS",
                   help="Seconds the test value check's whole on-base round gets (Python, frontend and "
                        "Julia runs together); a run still going when it is spent is killed, and that "
                        "language and any not yet run are not judged (default: test_value.ON_BASE_CAP_S).")
    return p.parse_args()


def _get_diff(from_stdin: bool) -> str:
    if from_stdin:
        return sys.stdin.read()
    try:
        return subprocess.check_output(   # a non-UTF-8 text file must not crash the review
            ["git", "diff", "--staged"], text=True, encoding="utf-8", errors="replace"
        )
    except subprocess.CalledProcessError as e:
        print(f"recital: `git diff --staged` failed: {e}", file=sys.stderr)
        raise SystemExit(2)


def main() -> int:
    args = _parse_args()
    if not args.stdin and in_sequencer_commit():
        print("recital: skipped — a merge, cherry-pick, revert or rebase is in progress; its changes were "
              "reviewed in their own commits, and the commit hook doesn't ask for a recital here.",
              file=sys.stderr)
        return 0
    diff = _get_diff(args.stdin)
    if not diff.strip():
        print("recital: no staged diff — nothing to review.", file=sys.stderr)
        return 2

    try:
        # The index as a tree lets a repeat round review only what changed since the last one.
        staged_tree = None if args.stdin and not args.staged else git_output("write-tree")
        recital = run_recital(diff, claim=args.claim, staged_tree=staged_tree,
                              options={"on_base_timeout": args.on_base_timeout})
    except RecitalError as e:
        # A hard failure that run_recital itself couldn't recover from — unusual, since each
        # reviewer's error is caught inside `_run_reviewer` and folded into its section.
        print(f"recital: {e}", file=sys.stderr)
        return 1

    recital = quiet_closing(recital)   # the commit message carries it to main, where GitHub reads it
    print(recital)
    _save_body(recital)
    return 0


def _save_body(recital: str) -> None:
    """Also write the body to this worktree's `recital-body.md`, and say where on stderr.

    Best-effort: the body is already on stdout, so a failed write only loses the convenience.
    """
    path = recital_body_path()
    if path is None:
        return
    try:
        path.write_text(recital + "\n", encoding="utf-8")
    except OSError as e:
        print(f"recital: could not save the body to {path}: {e}", file=sys.stderr)
        return
    print(f"recital: body saved to {path} (append it to the commit message)", file=sys.stderr)


if __name__ == "__main__":
    sys.exit(main())
