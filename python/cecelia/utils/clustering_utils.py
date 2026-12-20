"""
Shared Leiden clustering engine (cells + tracks).

Granularity-blind and I/O-free: a caller builds a feature-matrix AnnData (cell
intensities + object measures, or per-track aggregates), hands it here, and gets cluster
labels (+ an optional UMAP embedding) back. The `cluster_cells` / `cluster_tracks` run
scripts own the I/O — they read the labelProps via `LabelPropsView`, build the matrix, call
`find_populations`, and write `clusters.{suffix}` (+ `obsm['X_umap']`) back to the H5AD. Track runs
also call `behaviour_axes` on the same graph (diffusion axes + path position).

Port of the old R cecelia `inst/py/scanpy_utils.py` `find_populations`
(transform -> normalise -> `sc.pp.neighbors(use_rep='X')` -> `sc.tl.leiden(key_added='clusters')`
-> optional UMAP). Reference: scanpy (Wolf et al. 2018, Genome Biology, doi:10.1186/s13059-017-1382-0);
Leiden (Traag et al. 2019, Sci Rep, doi:10.1038/s41598-019-41695-z).

Backend is AUTO-DETECTED, never a task param (CLAUDE.md hard rule — no `useGPU`). CPU path
(scanpy + leidenalg) is the cross-platform default and ships now. GPU path (rapids_singlecell,
CUDA-only) is built but parked — see docs/todo/CLUSTERING_PLAN.md (Decision 5).
"""
import importlib.util

import numpy as np
import pandas as pd
import scanpy as sc

from cecelia.utils.label_props_utils import LabelPropsView


# ── backend detection (cached) ───────────────────────────────────────────────────
_GPU_AVAILABLE = None


def gpu_available() -> bool:
    """True iff rapids_singlecell + a CUDA device are usable. Cached after the first call."""
    global _GPU_AVAILABLE
    if _GPU_AVAILABLE is None:
        _GPU_AVAILABLE = _detect_gpu()
    return _GPU_AVAILABLE


def _detect_gpu() -> bool:
    try:
        if importlib.util.find_spec("rapids_singlecell") is None:
            return False
        import cupy  # noqa: only imported to probe the runtime
        return cupy.cuda.runtime.getDeviceCount() > 0
    except Exception:
        return False


def _resolve_backend(backend: str) -> str:
    """'auto' -> 'gpu' when available else 'cpu'; pass-through otherwise."""
    if backend == "auto":
        return "gpu" if gpu_available() else "cpu"
    return backend


# ── normalisation / transform (ports of scanpy_utils) ─────────────────────────────
def _log_cols(X, transformation: str, log_base: float):
    """Log / reversed-log of a feature block `X` (rows = points, columns = features)."""
    if transformation == "log":
        out = np.log1p(X)
        return out / np.log(log_base) if log_base and log_base > 0 else out
    # nan-aware: one can't-compute value must not turn its whole column into NaN
    col_max = np.nanmax(X, axis=0)
    log = np.log if log_base == 0 else (np.log2 if log_base == 2 else np.log10)  # default base 10
    out = log((-X + col_max) + 1)
    return -out + np.nanmax(out, axis=0)


def apply_transform(adata, transformation: str = "NONE", log_base: float = 10, cols=None):
    """Log / reversed-log transform of `adata.X` in place (no-op for 'NONE').

    `cols` names the features to transform; `None` transforms every feature. One log over a mix of
    measures squashes the ones it should not (an angle in degrees, a bounded fraction) and depends on
    each one's unit through the +1, so the caller can keep it to the heavy-tailed ones."""
    if transformation not in ("log", "reversedLog"):
        return
    if cols is None:
        if transformation == "log":
            sc.pp.log1p(adata, base=(log_base if log_base and log_base > 0 else None))
        else:
            adata.X = _log_cols(adata.X, transformation, log_base)
        return
    names = list(adata.var_names)
    missing = [c for c in cols if c not in names]
    if missing:
        raise ValueError(f"transform columns not among the features: {missing}")
    idx = [names.index(c) for c in cols]
    if idx:
        adata.X[:, idx] = _log_cols(adata.X[:, idx], transformation, log_base)


def normalise_per_channel(adata, percentile: float, percentile_bottom: float = 0.0,
                          to_median: bool = False):
    """Rescale each channel to [0,1] over its [percentile_bottom, percentile] range, in place.
    Degenerate columns (flat / all-zero) fall back to the column min/max, then to [0,1], to avoid
    divide-by-zero (matches the old behaviour for rare-transition columns)."""
    if to_median:
        adata.X = adata.X / np.median(adata.X, axis=0)

    max_p = np.percentile(adata.X, percentile, axis=0)
    min_p = np.percentile(adata.X, percentile_bottom, axis=0)
    max_total = np.max(adata.X, axis=0)
    min_total = np.min(adata.X, axis=0)

    failed = max_p == min_p
    if np.any(failed):
        max_p[failed] = max_total[failed]
        min_p[failed] = min_total[failed]
    failed = max_p == min_p           # still degenerate (all-zero column) -> map to [0,1]
    if np.any(failed):
        max_p[failed] = 1
        min_p[failed] = 0

    adata.X = (adata.X - min_p) / (max_p - min_p)
    adata.X[adata.X < 0] = 0
    adata.X[adata.X > 1] = 1


def normalise_adata(adata, axis: str = "channels", to_median: bool = False,
                    max_fraction: float = 0.0, percentile: float = 99.8,
                    percentile_bottom: float = 0.0):
    """Normalise `adata.X` in place. axis='channels' -> per-channel percentile rescale;
    'cells' -> `sc.pp.normalize_total` per cell; 'NONE' -> no-op.

    Expects a finite matrix: `find_populations` leaves rows with a can't-compute value out before
    calling this."""
    if axis == "cells":
        sc.pp.normalize_total(adata, target_sum=1,
                              exclude_highly_expressed=(max_fraction > 0),
                              max_fraction=max_fraction, inplace=True)
    elif axis == "channels" and percentile > 0:
        normalise_per_channel(adata, percentile=percentile,
                              percentile_bottom=percentile_bottom, to_median=to_median)


# ── main entry point ──────────────────────────────────────────────────────────────
def find_populations(adata, resolution: float = 1.0, axis: str = "channels",
                     to_median: bool = False, max_fraction: float = 0.0,
                     percentile: float = 99.8, percentile_bottom: float = 0.0,
                     transformation: str = "NONE", log_base: float = 0, transform_cols=None,
                     create_umap: bool = True, use_paga: bool = False,
                     paga_threshold: float = 0.1, backend: str = "auto",
                     random_state: int = 0, log=None, run_env: dict | None = None):
    """Cluster `adata` in place: transform -> normalise -> neighbours -> Leiden (`obs['clusters']`,
    categorical string codes) -> optional UMAP (`obsm['X_umap']`).

    Granularity-blind — `adata.X` is whatever feature matrix the caller built. Returns
    `(clusters, x_umap)` for convenience; the mutation on `adata` is the source of truth.
    `random_state` makes a run reproducible. `backend='auto'` uses the GPU when available and
    silently falls back to CPU (logged). Pass a dict as `run_env` to learn which one ran: `device` is
    set to `"cuda"` (rapids_singlecell) or `"cpu"` once that path has succeeded — the run log's `env`.

    A row with any non-finite feature in the input (a measure that could not be computed — a
    track's first turn angle, a cell that never moved has no straightness) is LEFT OUT of the fit, as
    the HMM fit leaves out non-finite rows (app/src/behaviour/hmm.jl): it gets no cluster (NaN in
    `obs['clusters']`), a NaN UMAP position and no edges in the neighbour graph, and the count is
    logged. Setting it to 0 instead made it a real value, often an extreme one after normalisation.
    A measured value the transform cannot map (log of a value below -1) is an error naming the columns:
    dropping those rows would silently cluster a biased subset."""
    _log = log if callable(log) else (lambda _m: None)

    # Every step below rewrites `adata.X` in place, so it must be writable. A matrix built with
    # `DataFrame.to_numpy()` is a read-only view under pandas 3 copy-on-write, even when converting
    # the dtype; copy only then.
    adata.X = np.require(adata.X, requirements="W")
    # what is left out is decided on the INPUT: a value missing before the transform, never one the
    # transform could not map (log1p of a measured value below -1, e.g. an orientation in radians)
    fit = np.all(np.isfinite(np.asarray(adata.X)), axis=1)
    apply_transform(adata, transformation=transformation, log_base=log_base, cols=transform_cols)
    made = ~np.isfinite(np.asarray(adata.X)) & fit[:, None]
    if made.any():
        cols = [str(c) for c, m in zip(adata.var_names, made.any(axis=0)) if m]
        raise ValueError(f"the {transformation} transform has no value for measured values of {cols} "
                         "(below -1 for log) — leave them out of the transform ('Only these') or "
                         "choose no transform")
    n_out = int((~fit).sum())
    if n_out == adata.n_obs:
        raise ValueError(f"every one of the {adata.n_obs} rows has a feature that could not be "
                         "computed (NaN/inf) — nothing to cluster")
    if n_out:
        _log(f">> {n_out} of {adata.n_obs} rows have a feature that could not be computed (NaN/inf) "
             "— left out of the clustering (no cluster, no UMAP position)")
    target = adata if n_out == 0 else adata[fit].copy()

    normalise_adata(target, axis=axis, to_median=to_median, max_fraction=max_fraction,
                    percentile=percentile, percentile_bottom=percentile_bottom)
    _cluster_rows(target, resolution=resolution, create_umap=create_umap, use_paga=use_paga,
                  paga_threshold=paga_threshold, backend=backend, random_state=random_state,
                  log=_log, run_env=run_env)
    if target is not adata:
        _merge_fit_back(adata, target, fit)
    return adata.obs["clusters"], adata.obsm.get("X_umap")


def _merge_fit_back(adata, sub, fit):
    """Copy a fit made on the rows `fit` of `adata` (as `sub`) back onto every row of `adata`: the left-out
    rows get a NaN cluster, a NaN UMAP position, NaN in X, and no edges in the neighbour graph."""
    from scipy import sparse

    n, idx = adata.n_obs, np.flatnonzero(fit)
    X = np.full(adata.X.shape, np.nan, dtype=np.asarray(sub.X).dtype)
    X[fit] = np.asarray(sub.X)
    adata.X = X
    codes = sub.obs["clusters"]
    full = np.full(n, np.nan, dtype=object)
    full[fit] = codes.astype(str).to_numpy()
    adata.obs["clusters"] = pd.Categorical(full, categories=codes.cat.categories)
    for key, emb in sub.obsm.items():
        emb = np.asarray(emb)
        out = np.full((n,) + emb.shape[1:], np.nan)
        out[fit] = emb
        adata.obsm[key] = out
    for key, mat in sub.obsp.items():
        coo = sparse.coo_matrix(mat)
        adata.obsp[key] = sparse.csr_matrix((coo.data, (idx[coo.row], idx[coo.col])), shape=(n, n))
    for key, val in sub.uns.items():
        adata.uns[key] = val


def _cluster_rows(adata, resolution, create_umap, use_paga, paga_threshold, backend, random_state,
                  log, run_env):
    """Neighbours -> Leiden (-> UMAP) on a finite, normalised `adata`, GPU first when available."""
    _log = log
    use_rep = "X"
    backend = _resolve_backend(backend)
    if backend == "gpu":
        try:
            _log(">> clustering on GPU (rapids_singlecell)")
            _find_gpu(adata, resolution=resolution, create_umap=create_umap,
                      random_state=random_state)
            if run_env is not None:
                run_env["device"] = "cuda"   # rapids_singlecell is CUDA-only
            return
        except Exception as e:  # CUDA / import failure mid-run -> fall back, don't crash the task
            _log(f">> GPU clustering failed ({e}); falling back to CPU")

    _log(">> clustering on CPU (scanpy + leidenalg)")
    sc.pp.neighbors(adata, use_rep=use_rep)
    # flavor='leidenalg' keeps parity with the old engine (scanpy's default flavor is migrating to
    # 'igraph', which would change labels); random_state pins reproducibility.
    sc.tl.leiden(adata, resolution=resolution, key_added="clusters",
                 flavor="leidenalg", random_state=random_state)
    if create_umap:
        if use_paga:
            sc.tl.paga(adata, groups="clusters")
            sc.pl.paga(adata, plot=False, show=False, threshold=paga_threshold)
            sc.tl.umap(adata, init_pos="paga", random_state=random_state)
        else:
            sc.tl.umap(adata, random_state=random_state)

    if run_env is not None:
        run_env["device"] = "cpu"


def find_populations_on_distinct_rows(adata, log=None, **kwargs):
    """`find_populations` for a feature matrix with many EXACTLY repeated rows — clusters each distinct
    row once and gives every cell its row's cluster (and UMAP position).

    Leiden runs on a kNN graph (15 neighbours). When more than 15 cells share one row, every cell of
    that row links only to its own copies, so the graph falls apart into one island per repeated row
    and Leiden returns roughly one cluster per island — resolution cannot merge islands. Neighbourhood
    compositions are this case: over a ~6-cell Delaunay neighbourhood each fraction is a step of 1/6.
    Identical rows must share a cluster anyway, so clustering the distinct rows loses nothing that
    defines a cluster; it does drop how many cells sit on each row from the graph, so a region holding
    most of the cells can split at a resolution that suits balanced data (weighting rows by their cell
    count splits it more, not less). On a matrix without repeats it is exactly `find_populations`."""
    _log = log if callable(log) else (lambda _m: None)
    X = np.asarray(adata.X)
    distinct, first, inverse = np.unique(X, axis=0, return_index=True, return_inverse=True)
    inverse = np.asarray(inverse).ravel()
    if len(distinct) == X.shape[0]:
        return find_populations(adata, log=log, **kwargs)
    _log(f">> {X.shape[0]} rows hold {len(distinct)} distinct values — clustering the distinct rows")
    sub = adata[np.sort(first)].copy()
    sub.X = distinct.astype(X.dtype)     # `distinct` is sorted by value; `inverse` indexes into it
    if len(distinct) < 3:                # too few points for a kNN graph: each value is its own cluster
        sub.obs["clusters"] = pd.Categorical([str(i) for i in range(len(distinct))])
    else:
        find_populations(sub, log=log, **kwargs)
    codes = sub.obs["clusters"]
    adata.obs["clusters"] = pd.Categorical(codes.to_numpy()[inverse], categories=codes.cat.categories)
    if "X_umap" in sub.obsm:
        adata.obsm["X_umap"] = np.asarray(sub.obsm["X_umap"])[inverse]
    return adata.obs["clusters"], adata.obsm.get("X_umap")


# ── QC: per-segment cluster distribution ─────────────────────────────────────────
# ── behaviour axes: diffusion map + path position (track runs) ─────────────────────
def behaviour_axes(adata, features=None, n_axes: int = 2, reverse: bool = False,
                   n_comps: int = 10, top_n: int = 3, log=None):
    """Named behaviour axes + a path position per point, from the neighbour graph `find_populations`
    already built (`adata.obsp['connectivities']`) — no second kNN.

    Diffusion map (Coifman & Lafon 2006, doi:10.1016/j.acha.2006.04.006; scanpy `tl.diffmap`, Haghverdi
    et al. 2015, doi:10.1093/bioinformatics/btv325) → DC1..DC`n_axes`; diffusion pseudotime (Haghverdi
    et al. 2016, doi:10.1038/nmeth.3971; scanpy `tl.dpt`) → one number per point along the continuum.

    Axes name themselves (docs/todo/TRACK_BEHAVIOUR_AXES_PLAN.md, Decisions 2–3): each DC is flipped so
    its strongest-correlated feature (Spearman, against `features` — the UN-normalised matrix, same
    columns as `adata.var_names`; defaults to `adata.X`) is positive, and carries its `top_n` features.
    The path is rooted at the low end of the sign-aligned DC1, or the high end when `reverse`.

    Writes `adata.obsm['X_diffmap_axes']` (n × n_axes) and `adata.obs['path']` (0..1; NaN for points
    the root's graph component can't reach). Returns the metadata dict
    `{axes: [{name, top: [{feature, rho}]}], root: {end, cluster}, evals}`, or None (logged) when the
    run is too small or has no neighbour graph.

    Points `find_populations` left out of the fit (NaN cluster: a feature could not be computed) have no
    edges, so they are left out here too and get NaN axes and path."""
    import scanpy as sc

    _log = log if callable(log) else (lambda _m: None)
    if "clusters" in adata.obs:
        fit = adata.obs["clusters"].notna().to_numpy()
        if not fit.all():
            sub = adata[fit].copy()
            meta = behaviour_axes(sub, features=None if features is None else np.asarray(features)[fit],
                                  n_axes=n_axes, reverse=reverse, n_comps=n_comps, top_n=top_n, log=log)
            if meta is None:
                return None
            path = np.full(adata.n_obs, np.nan)
            path[fit] = sub.obs["path"].to_numpy(dtype=float)
            ax = np.full((adata.n_obs, n_axes), np.nan, dtype=np.float32)
            ax[fit] = sub.obsm["X_diffmap_axes"]
            adata.obs["path"] = path
            adata.obsm["X_diffmap_axes"] = ax
            return meta
    n = adata.n_obs
    if "neighbors" not in adata.uns or n <= n_comps + 1:
        _log(f">> behaviour axes skipped ({n} points, graph {'present' if 'neighbors' in adata.uns else 'missing'})")
        return None

    sc.tl.diffmap(adata, n_comps=n_comps)
    dm = adata.obsm["X_diffmap"]                # column 0 is the trivial stationary component
    feats = pd.DataFrame(np.asarray(adata.X if features is None else features, dtype=float),
                         columns=list(adata.var_names))

    axes, aligned = [], np.empty((n, n_axes), dtype=np.float32)
    for i in range(1, n_axes + 1):
        rho = feats.corrwith(pd.Series(dm[:, i]), method="spearman").fillna(0.0)
        top = rho.abs().sort_values(ascending=False).index[:top_n]
        sign = -1.0 if rho[top[0]] < 0 else 1.0
        aligned[:, i - 1] = sign * dm[:, i]
        axes.append({"name": f"DC{i}",
                     "top": [{"feature": f, "rho": round(float(sign * rho[f]), 3)} for f in top]})

    iroot = int(np.argmax(aligned[:, 0]) if reverse else np.argmin(aligned[:, 0]))
    adata.uns["iroot"] = iroot
    sc.tl.dpt(adata, n_dcs=n_comps)
    path = adata.obs["dpt_pseudotime"].to_numpy(dtype=float)
    unreached = ~np.isfinite(path)
    if unreached.any():                         # a disconnected graph component has no path from the root
        _log(f">> {int(unreached.sum())} point(s) unreachable from the path root → NaN")
        path[unreached] = np.nan
    adata.obs["path"] = path
    adata.obsm["X_diffmap_axes"] = aligned

    root_cluster = str(adata.obs["clusters"].iloc[iroot]) if "clusters" in adata.obs else None
    for a in axes:
        _log(f">> {a['name']}: " + ", ".join(f"{t['feature']} {t['rho']:+.2f}" for t in a["top"]))
    _log(f">> path rooted at the {'high' if reverse else 'low'} end of DC1 (cluster {root_cluster})")
    return {"axes": axes, "root": {"end": "high" if reverse else "low", "cluster": root_cluster},
            "evals": [round(float(e), 4) for e in adata.uns["diffmap_evals"][1:n_axes + 1]]}


def cluster_seg_stats(seg_codes):
    """Objective QC stats for one segment's cluster assignment (PURE → unit-tested).

    `seg_codes` is the integer cluster code of every point (cell/track) belonging to one
    (image, segmentation). Returns `{n, nClusters, largestClusterFrac}` — the point count, how
    many distinct clusters those points occupy, and the fraction in the single largest cluster
    (dominance). An image whose points collapse into far fewer clusters (or one dominant cluster)
    than the cohort is a batch/quality outlier — see qc.jl `cluster_qc_findings` + COHORT_METRICS."""
    n = int(np.asarray(seg_codes).size)
    if n == 0:
        return {"n": 0, "nClusters": 0, "largestClusterFrac": 0.0}
    _uniq, counts = np.unique(seg_codes, return_counts=True)
    return {"n": n, "nClusters": int(counts.size),
            "largestClusterFrac": float(counts.max() / n)}


# ── shared write-back (cells + tracks) ─────────────────────────────────────────────
def split_back_and_write(adata, segments, suffix: str, log=None, col_prefix: str = "clusters",
                         extra_obs=None, extra_obsm=None):
    """Split a pooled, clustered AnnData back per segment and write the cluster assignment
    into each segment's labelProps via `LabelPropsView` (the sanctioned writer — CLAUDE.md).

    `col_prefix` selects the obs-column family: "clusters" (default; clustPops/clustTracks →
    `clusters.{suffix}`) or "regions" (clustRegions spatial regions → `regions.{suffix}`). Both are
    pinned categorical by the same name-rule (track_props.jl `_is_categorical_col`), so region reuses
    this writer verbatim rather than a second copy (docs/todo/SPATIAL_REGIONS_PLAN.md, Decision 5).

    Granularity-blind, like `find_populations`: the caller decides what a "segment" and a "label"
    mean. For `clustPops` a segment is one (image, segmentation) and `label` is the CELL label;
    for `clustTracks` a segment is one (image, segmentation) and `label` is the track_id (the
    per-track table's obs index). Either way the mechanics are identical, so this lives here once
    rather than being re-implemented per runner.

    Requirements:
      • `adata.obs` carries `uID`, `valueName`, `label` (label matching each target file's index).
      • `adata.obs['clusters']` holds the scanpy categorical string codes ("0".."N").
      • each `segments` entry is a dict with `uID`, `valueName`, `propsPath` (the h5ad to write), and
        optionally `ownedCols`: the columns the run owns from its previous write (the caller reads them
        from the run's record). Any of them this write does not rewrite is dropped, so re-running under
        the same name with other inputs leaves no previous column looking current.

    Writes integer-code `clusters.{suffix}` obs (the new stack auto-detects integer obs as a
    categorical code set; a `clusters.*` name-rule pins it categorical above the level cap — see
    track_props.jl) and, when present, `obsm['X_umap.{suffix}']`.

    `extra_obs` (optional): a dict `{colname: array}` of extra CONTINUOUS per-cell obs written
    alongside, each array aligned to `adata.obs` row order and sliced per segment. Used by region
    clustering to persist the neighbourhood-composition vectors (`spatial.comp.{basis}.{suffix}`) so
    they become ordinary numeric measures — the region-composition heatmap then reuses the existing
    cluster-heatmap (region × measures) with no new plot family (SPATIAL_REGIONS_PLAN Decision 16).
    Names must NOT start with `clusters.`/`regions.` (that name-rule would pin them categorical).

    `extra_obsm` (optional): the same for embeddings — `{key: (n, k) matrix}` written as `obsm[key]`
    per segment. Track clustering uses it for `X_diffmap.{suffix}` beside the UMAP.

    Returns a QC dict `{nClusters, nTotal, perSegment:[{uID, valueName, n, nClusters,
    largestClusterFrac}]}` — the run total plus each segment's cluster distribution (via
    `cluster_seg_stats`), so the Julia caller can bank per-image QC metrics + findings (qc.jl)."""
    _log = log if callable(log) else (lambda _m: None)

    cluster_col = f"{col_prefix}.{suffix}"
    umap_key    = f"X_umap.{suffix}"

    # a row `find_populations` left out (a feature could not be computed) has no cluster: NaN code,
    # like a cell outside the run's populations
    clusters   = adata.obs["clusters"]
    done       = clusters.notna().to_numpy()
    codes      = np.full(adata.n_obs, np.nan)
    codes[done] = clusters[done].astype(int).to_numpy()
    n_clusters = len(np.unique(codes[done]))
    has_umap   = "X_umap" in adata.obsm
    _log(f">> {n_clusters} clusters; writing {cluster_col}"
         + (f" + obsm['{umap_key}']" if has_umap else " (no UMAP)")
         + (f"; {int((~done).sum())} row(s) left unclustered" if not done.all() else ""))

    uid_arr   = adata.obs["uID"].to_numpy()
    vn_arr    = adata.obs["valueName"].to_numpy()
    label_arr = adata.obs["label"].to_numpy()

    per_segment = []
    for seg in segments:
        mask = (uid_arr == seg["uID"]) & (vn_arr == seg["valueName"])
        if not mask.any():
            continue
        sub_labels = label_arr[mask]
        obs_cols = {"label": sub_labels, cluster_col: codes[mask]}
        if extra_obs:
            for cname, arr in extra_obs.items():
                obs_cols[cname] = np.asarray(arr)[mask]
        view = LabelPropsView(seg["propsPath"])
        stale = [c for c in seg.get("ownedCols", []) if c not in obs_cols]
        view = view.drop_obs(stale).add_obs(pd.DataFrame(obs_cols))
        if has_umap:
            view = view.add_obsm(umap_key, sub_labels, adata.obsm["X_umap"][mask])
        for key, mat in (extra_obsm or {}).items():
            view = view.add_obsm(key, sub_labels, np.asarray(mat)[mask])
        view.save()
        view.close()
        stats = cluster_seg_stats(codes[mask & done])
        per_segment.append({"uID": seg["uID"], "valueName": seg["valueName"], **stats})
        _log(f"> wrote {seg['uID']}/{seg['valueName']}: {int(mask.sum())} rows")

    return {"nClusters": int(n_clusters), "nTotal": int(done.sum()),
            "nUnclustered": int((~done).sum()), "perSegment": per_segment}


def _find_gpu(adata, resolution: float, create_umap: bool, random_state: int):
    """GPU path (rapids_singlecell). Mirrors the CPU pipeline; PAGA init is CPU-only so a GPU run
    always uses the plain UMAP. Parked until RAPIDS ships (CUDA-only) — see docs/todo/CLUSTERING_PLAN.md."""
    import rapids_singlecell as rsc

    rsc.get.anndata_to_GPU(adata)
    rsc.pp.neighbors(adata, use_rep="X")
    rsc.tl.leiden(adata, resolution=resolution, key_added="clusters", random_state=random_state)
    if create_umap:
        rsc.tl.umap(adata, random_state=random_state)
    rsc.get.anndata_to_CPU(adata)
