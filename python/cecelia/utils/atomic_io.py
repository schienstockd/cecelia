"""Atomic writes for durable outputs — THE Python way to write a file that must survive a kill.

The Python counterpart of Julia's `write_atomic`/`write_json_atomic` (`app/src/utils.jl`), and it
exists for the same reason. Writing straight to the destination TRUNCATES it before the new bytes
land, so anything that ends the process inside that window leaves a half-written file:

- **`task:cancel` kills the Python process by design.** `run_py` registers it for cancellation, so a
  user cancelling a clustering/tracking run while it saves obs is a routine action, not an edge case.
- the Quit button SIGKILLs the whole tree; and crashes/power loss exist.

For `.h5ad` that was the worst case in the codebase. The cell table *is* the measurement data (per-cell
morphology + intensity for up to ~100k cells), a truncated HDF5 is not partially readable the way a
truncated JSON is, and nothing of the previous content survives. `#420` fixed exactly this class on the
Julia side (`ccid.json`) and stopped at the language boundary; the canonical Python cell-data writer
`LabelPropsView.save()` was still rewriting the table in place.

**Temp names carry the extension suffix, never a real one** — `base.h5ad.tmp.a1b2c3d4`, not
`base.tmp.h5ad`. Discovery in several places is a directory listing filtered by extension
(`img_spatial_graph_suffixes` in `app/src/model/image.jl` does `endswith(f, ".h5ad")`;
`store_sweep.py` matches store suffixes; `/api/movies` lists `*.mp4`), so a leftover from
a killed process must not match. Getting this backwards would register a half-written file as a real
segmentation or movie.

**Files here; STORES elsewhere.** The multiscales-store equivalent is `zarr_utils.staged_store` /
`promote_store` (`#424`). They are deliberately NOT one helper, because replacing a *directory* is not
replacing a *file*: `os.replace` won't put a dir over an existing dir, so the store path renames the old
one aside first and deletes it only once the new one is in place. Their temp naming differs for a reason
too — a store uses a FIXED `.partial` suffix so debris is sweepable by a maintenance patch, while a file
uses a UNIQUE `.tmp.<uid>` so two concurrent writers of one path can't collide. Use `staged_store` for a
store, this module for a file; don't merge them.

**Scope, deliberately:** this defends against the process dying, which is the trigger we have. It is
not an fsync — a power loss can still lose a rename the OS hasn't flushed. It also costs a temp copy,
so **peak** disk for that one file doubles for the duration of the write, dropping back on the rename
(labelProps tables are KB–MB, so it's noise; it is also a net win when space is tight, since a failed
staged write leaves the original intact where an in-place write would leave it truncated).
"""

import contextlib
import json
import math
import os
import uuid

__all__ = ["atomic_path", "atomic_paths", "write_checkpoint_with_sidecar", "write_atomic",
           "write_json_atomic", "write_h5ad_atomic"]


def _tmp_path(path):
    """Sibling temp path — same directory (so the replace is atomic, not a copy across filesystems),
    unique (so two writers of one path never clobber each other's temp), and suffixed AFTER the real
    extension so a discovery glob can't pick it up."""
    return "{}.tmp.{}".format(path, uuid.uuid4().hex[:8])


@contextlib.contextmanager
def atomic_path(path):
    """Yield a temp path to write to; on clean exit, atomically move it onto `path`.

    Use this when the writer wants a *filename* rather than a file object (``adata.write_h5ad``,
    an imageio writer, a zarr store). ``os.replace`` — not ``os.rename`` — because only the former
    overwrites an existing destination atomically on Windows.

    On any exception the temp file is removed and `path` is left exactly as it was.

        with atomic_path(out) as tmp:
            adata.write_h5ad(tmp)
    """
    path = str(path)
    parent = os.path.dirname(path)
    if parent:
        os.makedirs(parent, exist_ok=True)
    tmp = _tmp_path(path)
    try:
        yield tmp
        os.replace(tmp, path)
    except BaseException:
        try:
            os.remove(tmp)
        except OSError:
            pass          # writer may have died before creating it
        raise


@contextlib.contextmanager
def atomic_paths(*paths):
    """`atomic_path` for files that are only correct TOGETHER — a checkpoint and its manifest sidecar.

    Yields one temp path per target. Nothing is replaced until the writer returns. The old files are
    then moved aside, all the temps are moved in, and the old files are deleted. If any step fails,
    whatever was moved in is removed and the old files are put back. A run that fails at any point
    therefore leaves the previous set intact, never new weights paired with an old manifest. A SIGKILL
    in the few microseconds between the renames can still leave the set incomplete (missing, not mixed).

        with atomic_paths(pt_path, json_path) as (tmp_pt, tmp_json):
            torch.save(state, tmp_pt)
            with open(tmp_json, "w", encoding="utf-8") as f:
                json.dump(manifest, f)
    """
    paths = [str(p) for p in paths]
    for p in paths:
        parent = os.path.dirname(p)
        if parent:
            os.makedirs(parent, exist_ok=True)
    tmps = [_tmp_path(p) for p in paths]
    asides, placed = [], []
    try:
        yield tmps
        for p in paths:
            if os.path.exists(p):
                aside = _tmp_path(p)
                os.replace(p, aside)
                asides.append((p, aside))
        for p, t in zip(paths, tmps):
            os.replace(t, p)
            placed.append(p)
    except BaseException:
        for p in placed:
            try:
                os.remove(p)
            except OSError:
                pass
        for p, aside in asides:
            os.replace(aside, p)
        for t in tmps:
            try:
                os.remove(t)
            except OSError:
                pass      # writer may have died before creating it
        raise
    for _, aside in asides:
        try:
            os.remove(aside)
        except OSError:
            pass          # a `.tmp.` leftover: discovery globs never match it


def _dump_json(path, payload):
    """Plain `json.dump` to a temp path that `atomic_paths` will commit."""
    with open(path, "w", encoding="utf-8") as f:
        json.dump(payload, f)


def write_checkpoint_with_sidecar(pt_path, save_pt, sidecar_path, sidecar):
    """Write a model checkpoint and its JSON sidecar as one unit (`atomic_paths`). `save_pt(tmp)`
    writes the checkpoint to the path it is given. A failure anywhere leaves the old pair as it was."""
    with atomic_paths(pt_path, sidecar_path) as (tmp_pt, tmp_json):
        save_pt(tmp_pt)
        _dump_json(tmp_json, sidecar)


@contextlib.contextmanager
def write_atomic(path, mode="w", **open_kwargs):
    """`open()` for durable output: writes to a sibling temp, then atomically replaces `path`.

        with write_atomic(qc_path) as f:
            json.dump(payload, f)

    Text mode defaults to UTF-8 — Python's default is the *locale* encoding, which on Windows is
    cp1252 and cannot represent most of what we write (µm in an OME-XML, `≥` in a QC message).
    """
    if "b" not in mode:
        open_kwargs.setdefault("encoding", "utf-8")
    with atomic_path(path) as tmp:
        with open(tmp, mode, **open_kwargs) as f:
            yield f


def write_json_atomic(path, payload, **dump_kwargs):
    """`json.dump` to `path`, atomically. Returns `path`."""
    with write_atomic(path) as f:
        json.dump(payload, f, **dump_kwargs)
    return path


def write_h5ad_atomic(adata, path, **write_kwargs):
    """`adata.write_h5ad(path)`, atomically. Returns `path`.

    THE way to write an `.h5ad` — creating one or rewriting one. Both matter: rewriting in place can
    destroy an existing table, and a half-written *new* file is worse than no file, because discovery
    is a directory listing (see the module docstring) and would present it as a real result.

    **Strings stay plain `string-array` datasets.** pandas 3 makes `str` the default string dtype,
    and anndata ≥0.13 writes that as a `nullable-string-array` GROUP (`values` + `mask`) — for the
    obs index too. The Julia reader (`app/src/label_props.jl`) and every table already on disk use
    the dataset form, so pin it here, the one place every `.h5ad` is written.
    """
    import anndata as ad  # H5AD-OK: the canonical writer — pins the string encoding
    with atomic_path(path) as tmp, ad.settings.override(allow_write_nullable_strings=False):
        adata.write_h5ad(tmp, **write_kwargs)
    return path


def json_safe(obj):
    """NaN/inf → None, recursively — the sidecar is read by JSON3 and the MCP, neither of which takes
    a bare NaN token."""
    if isinstance(obj, dict):
        return {k: json_safe(v) for k, v in obj.items()}
    if isinstance(obj, (list, tuple)):
        return [json_safe(v) for v in obj]
    if isinstance(obj, float) and not math.isfinite(obj):
        return None
    return obj
