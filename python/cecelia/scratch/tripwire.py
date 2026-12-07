"""What a scratch call wrote outside its scratch folder — reported, never refused
(docs/todo/AGENT_SCRATCH_PLAN.md → Decision 6).

Two views, because neither sees everything:

- `WriteHook` — a `sys.addaudithook` in the kernel: each Python-level `open` for writing, rename,
  remove, rmdir and rmtree, AS THE CODE DOES IT, so the paths are this kernel's own. It cannot see a C
  library opening a file itself (h5py, so `write_h5ad`) or a subprocess.
- `changed_since` — the backstop, run by the supervisor (so a killed call is walked too): a walk of the project (not `scratch/`, not inside a `*.zarr` store)
  listing files whose mtime moved during the call. It says nothing about WHO changed them: the GUI,
  running tasks and notebooks write to the project at the same time.

The hook is stdlib only and must never open a file itself (it would see its own event); the walk
imports `zarr_utils` for the store suffixes, so it runs in the supervisor, never inside the hook.
"""
from __future__ import annotations

import os
import sys
import tempfile
import time
from pathlib import Path

# Audit events (https://docs.python.org/3/library/audit_events.html) that change a path, and which of
# their arguments are paths. `open` is filtered to write modes below.
_PATH_ARGS = {"os.rename": (0, 1), "os.remove": (0,), "os.rmdir": (0,), "shutil.rmtree": (0,),
              "os.truncate": (0,), "os.mkdir": (0,)}
_WRITE_FLAGS = os.O_WRONLY | os.O_RDWR | os.O_CREAT | os.O_TRUNC | os.O_APPEND


def default_ignored() -> list[str]:
    """Folders whose writes are expected noise: temp (dask spill, tempfile), caches, matplotlib's and
    other libraries' config, and the device files."""
    home = Path.home()
    out = [tempfile.gettempdir(), str(home / ".cache"), str(home / ".config" / "matplotlib"),
           str(home / ".matplotlib"), str(home / ".numba"), str(home / ".dask"), os.devnull]
    for env in ("MPLCONFIGDIR", "XDG_CACHE_HOME", "NUMBA_CACHE_DIR", "TMPDIR", "TEMP", "TMP"):
        if os.environ.get(env):
            out.append(os.environ[env])
    if os.name == "posix":
        out += ["/dev", "/proc"]
    return [os.path.normcase(os.path.abspath(p)) for p in out]


def _inside(path: str, roots) -> bool:
    return any(path == r or path.startswith(r.rstrip(os.sep) + os.sep) for r in roots)


class WriteHook:
    """Records writes outside `scratch` while `armed`. One per kernel: an audit hook can't be removed."""

    def __init__(self, scratch, ignored=None, project=None):
        self.scratch = [os.path.normcase(os.path.abspath(scratch)),
                        os.path.normcase(os.path.realpath(scratch))]
        # the project is always watched, even when it lives under an ignored folder (a temp dir)
        self.project = [os.path.normcase(os.path.abspath(project))] if project else []
        self.ignored = default_ignored() if ignored is None else ignored
        self.armed = False
        self.seen: list[str] = []
        sys.addaudithook(self._hook)

    def _record(self, p) -> None:
        if isinstance(p, int) or p is None:   # an fd: already-open, not a path
            return
        try:
            s = os.fsdecode(os.fspath(p))
        except TypeError:
            return
        a = os.path.normcase(os.path.abspath(s))
        if (a.endswith(".pyc") or "__pycache__" in a or _inside(a, self.scratch)
                or (_inside(a, self.ignored) and not _inside(a, self.project))):
            return
        if a not in self.seen and len(self.seen) < 200:
            self.seen.append(a)

    def _hook(self, event: str, args) -> None:
        if not self.armed:
            return
        if event == "open":
            path, mode, flags = (tuple(args) + (None, None, None))[:3]
            writes = (isinstance(mode, str) and any(c in mode for c in "wax+")) or (
                isinstance(flags, int) and flags & _WRITE_FLAGS)
            if writes:
                self._record(path)
        elif event in _PATH_ARGS:
            for i in _PATH_ARGS[event]:
                if i < len(args):
                    self._record(args[i])

    def start(self) -> None:
        self.seen = []
        self.armed = True

    def stop(self) -> list[str]:
        self.armed = False
        return list(self.seen)


# The walk never enters a store, nor one being staged or replaced (`zarr_utils`' suffixes, imported where
# the walk runs, as `store_sweep.py` does, so it can't drift from the writer). One leftover staging store
# can hold ~100k chunk files; pruned, a 104k-file project walks in ~0.5 s.
WALK_BLIND_SPOT = "writes inside a .zarr store are not seen by this walk (only a store added or removed)"


def changed_since(project_dir, since: float, skip_top=("scratch",), limit: int = 50) -> tuple[list[str], int, float]:
    """Files under `project_dir` with an mtime at or after `since` — `(paths relative to the project,
    how many in all, the walk's ms)`. Prunes the top-level `skip_top` folders and every store folder
    (`*.zarr`, staged or superseded too): it never descends into one, so chunks cost nothing; the store's own folder is
    listed when an entry was added or removed in it."""
    from cecelia.utils.zarr_utils import STAGING_SUFFIX, SUPERSEDED_SUFFIX   # zarr: only where it walks
    store_endings = (".zarr", ".zarr" + STAGING_SUFFIX, ".zarr" + SUPERSEDED_SUFFIX)
    t0 = time.perf_counter()
    root = os.path.abspath(project_dir)
    hits: list[str] = []
    n = 0

    def visit(folder: str, top: bool) -> None:
        nonlocal n
        try:
            entries = list(os.scandir(folder))
        except OSError:
            return
        for e in entries:
            try:
                if e.is_dir(follow_symlinks=False):
                    if top and e.name in skip_top:
                        continue
                    if e.name.endswith(store_endings):
                        if e.stat(follow_symlinks=False).st_mtime >= since:
                            n += 1
                            len(hits) < limit and hits.append(os.path.relpath(e.path, root) + os.sep)
                        continue
                    visit(e.path, False)
                elif e.is_file(follow_symlinks=False) and e.stat(follow_symlinks=False).st_mtime >= since:
                    n += 1
                    len(hits) < limit and hits.append(os.path.relpath(e.path, root))
            except OSError:
                continue

    visit(root, True)
    return sorted(hits), n, (time.perf_counter() - t0) * 1000.0


def snapshot(folder) -> dict[str, tuple[float, int]]:
    """`{relative path: (mtime, size)}` of every file under `folder` — compared before and after a call
    to list what it made or changed in scratch."""
    root = os.path.abspath(folder)
    out = {}
    for dirpath, _, filenames in os.walk(root):
        for f in filenames:
            p = os.path.join(dirpath, f)
            try:
                st = os.stat(p)
            except OSError:
                continue
            out[os.path.relpath(p, root)] = (st.st_mtime, st.st_size)
    return out


def diff_snapshots(before: dict, after: dict) -> tuple[list[str], list[str]]:
    """`(created, modified)` between two `snapshot`s."""
    created = sorted(p for p in after if p not in before)
    modified = sorted(p for p in after if p in before and after[p] != before[p])
    return created, modified
