"""Where the AI-assist tooling keeps its state, and the one-at-a-time lock its long jobs take.

`state_dir()` is the folder beside the effectiveness log (`~/.cecelia-effectiveness/`, or wherever
`CECELIA_EFFECTIVENESS_LOG` points, so tests get a temp dir). The judge keeps its state files,
worktree and lock there; guide runs keep their traces, log and lock there; generated scenario sets keep
their answer keys under `scenario_vault_dir()`, and agent fixtures theirs under `fixture_key_dir(kind)`.

`try_lock(path)` takes an exclusive, non-blocking lock on `path` and returns the open file (hold it,
or use it as a context manager, for as long as the job runs; closing it releases the lock), or `None`
when another process holds it; `wait=True` waits for it instead (a short read-modify-write). POSIX only: on Windows, where neither job runs, it always succeeds.
"""
from __future__ import annotations

import os
import pathlib
import secrets
import typing as _t

from cecelia.effectiveness.log import default_log_path


def state_dir() -> pathlib.Path:
    """The folder beside the effectiveness log."""
    return default_log_path().parent


def expired_dir() -> pathlib.Path:
    """The patches kept of worktrees that were removed: stopped night fixes, and `saved_patch`'s."""
    return state_dir() / "expired"


def saved_patch(tree: str, day: str) -> pathlib.Path:
    """Where `prune-worktrees --remove` saves a worktree nobody touched for weeks, before it removes it.
    `day`: an ISO date."""
    return expired_dir() / f"{tree}-old-{day}.patch"


def judge_worktree() -> pathlib.Path:
    """The judge's own worktree: `cron_pass.sh` resets it to main, and the
    systemd units run from it (`pixi run install-timers` links them into it)."""
    return state_dir() / "judge-worktree"


def scenario_vault_dir() -> pathlib.Path:
    """Where generated scenario sets keep their answer keys, one folder per set
    (docs/todo/SYNTHETIC_SCENARIOS_PLAN.md, Decision 4): outside every project and every arm's run
    root, and on every sandboxed agent's read-deny list (`agent_sandbox.SANDBOX_SETTINGS`). It holds
    JSON and `.npz` only, never a TIFF or zarr: `segment.importLabels` reads any TIFF or zarr path."""
    return state_dir() / "scenarios"


def fixture_key_dir(kind: str) -> pathlib.Path:
    """A fresh vault folder for one agent fixture's answers (`<vault>/<kind>-<id>/`): the ground truth of
    `fixture.py`, the reference rows of `crop.py`. Not created; the writer makes it."""
    return scenario_vault_dir() / f"{kind}-{secrets.token_hex(4)}"


def try_lock(path: pathlib.Path, *, wait: bool = False) -> _t.TextIO | None:
    """The lock on `path` as an open file, or None when another process holds it (never with
    `wait`: it waits until the holder lets go)."""
    path.parent.mkdir(parents=True, exist_ok=True)
    f = open(path, "w", encoding="utf-8")
    if os.name == "posix":
        import fcntl
        try:
            fcntl.flock(f, fcntl.LOCK_EX if wait else fcntl.LOCK_EX | fcntl.LOCK_NB)
        except OSError:
            f.close()
            return None
    return f
