"""
Per-cell label measurement utility.

Computes morphology properties (via skimage.measure.regionprops_table) and
per-channel intensity statistics for each labelled cell, then writes the
result as an AnnData .h5ad file.

For 3D images, basic shape metrics come from skimage.  When extendedMeasures
is True, a trimesh mesh is built per cell via marching cubes, giving accurate
surface area, volume, convex hull metrics, and ellipsoid axes.  Meshes are
transient (never written to disk) — spatial contact analysis regenerates them
on the fly from label masks (see docs/todo/SPATIAL_REGIONS_PLAN.md, Decision 11).

Memory is bounded by a block, not a frame: every object is measured exactly once, from a crop of the
block that OWNS it (the block holding its bounding-box start), so a tile scan with tens of channels
and millions of cells never has a whole timepoint in RAM. See docs/todo/MEASURE_TILING_PLAN.md.
"""

from __future__ import annotations

import concurrent.futures as cf
import multiprocessing as mp
import os
import warnings
from pathlib import Path

import numpy as np
import pandas as pd
import skimage.measure as skmeas
import skimage.filters as skfilt
from scipy import ndimage as ndi
from cecelia.utils.atomic_io import write_h5ad_atomic
import cecelia.utils.zarr_utils as zarr_utils
import anndata as ad

from cecelia.utils.label_props_utils import LabelPropsView, is_categorical_obs, skimage_centroid_axis_names

try:
    import trimesh as _trimesh
    _HAS_TRIMESH = True
except ImportError:
    _HAS_TRIMESH = False

# 2D regionprops (standard set). `bbox` is intentionally NOT measured — it's a structural extent,
# not a QC morphology measure, and nothing downstream reads it (it only cluttered the h5ad var).
_PROPS_2D = [
    'label', 'centroid', 'area',
    'eccentricity', 'orientation', 'perimeter',
    'convex_area', 'equivalent_diameter', 'extent',
    'feret_diameter_max', 'major_axis_length', 'minor_axis_length', 'solidity',
]

# 3D regionprops — used when extendedMeasures is False or trimesh is unavailable.
# solidity excluded: qhull convex hull fails for cells spanning only one Z-slice,
# flooding stderr. feret_diameter_max excluded: O(n²) voxel distance matrix. bbox excluded (see 2D).
_PROPS_3D = [
    'label', 'centroid', 'area', 'extent',
    'equivalent_diameter_area', 'euler_number', 'inertia_tensor',
]

# Minimal 3D props used when trimesh handles shape descriptors. `inertia_tensor` stays: the ellipsoid
# axes come from the moments on BOTH paths (see `_add_3d_derived`).
_PROPS_3D_BASE = [
    'label', 'centroid', 'area', 'extent', 'inertia_tensor',
]


# Smallest XY block edge when the task doesn't send one. Rounded UP to a whole number of the label
# store's chunks (`block_size_for`), so a block read never over-fetches (MEASURE_TILING_PLAN, D8).
DEFAULT_BLOCK_SIZE = 1024

# How far an object may reach past its owning block's end before it is measured from its own crop
# instead of widening the block's read (Decision 2). Bounds a block read at (block + cap)².
MARGIN_CAP = 512

# scipy/skimage `gaussian` kernel radius for a given sigma at the default `truncate=4.0` — a block
# read with this halo smooths to the same values as the whole plane (Decision 5).
_GAUSS_TRUNCATE = 4.0



#: The obs columns measuring itself writes (model-group keys, not quantities: `_to_anndata`). Every
#: other obs column of a cell table was added later (clusters, regions, gates' pops, tracks).
MEASURE_OBS_COLUMNS = ("pass",)

#: Per-cell clipping: `clipped_voxels_<c>` = how many of the cell's voxels sit at channel `c`'s
#: detector ceiling. Written to obs (a count about the measurement, not a feature: in X it would join
#: every clustering and shape list), one column per channel the import probe found clipped
#: (`clipCeilings`, from `meta.saturation`). Counted on the RAW values, before any Gaussian pre-smooth.
CLIPPED_OBS_PREFIX = 'clipped_voxels_'

#: Corrected intensities (`segment.afCells`): made from the measured ones afterwards, not measured.
AF_PREFIX = 'af_'


def clipped_obs_column(c: int) -> str:
    """The obs column holding channel `c`'s per-cell clipped-voxel count."""
    return f'{CLIPPED_OBS_PREFIX}{int(c)}'


def is_clipped_obs_column(col: str) -> bool:
    """Whether `col` is a per-cell clipped-voxel count (`clipped_voxels_<c>`)."""
    return col.startswith(CLIPPED_OBS_PREFIX) and col[len(CLIPPED_OBS_PREFIX):].isdigit()


def is_measure_obs_column(col: str) -> bool:
    """Whether measuring writes obs column `col` itself: a pass key or a clipped count."""
    return col in MEASURE_OBS_COLUMNS or is_clipped_obs_column(col)


def block_size_for(label_arr, target: int = DEFAULT_BLOCK_SIZE) -> int:
    """`target` rounded up to a whole number of `label_arr`'s XY chunks (the store's own tile)."""
    tile = zarr_utils.store_xy_tile(label_arr) or zarr_utils.DEFAULT_XY_TILE
    return tile * max(1, -(-target // tile))


def map_label_blocks(fn, arr, la_t, t_idx: int, spatial_axes: list, block: int,
                     pool=None, store_axes: list | None = None) -> list:
    """`fn(crop, origin)` on every XY block (full Z) of one timepoint of a label store. `origin`: where the
    crop starts along `spatial_axes`. `store_axes`: see `scan_label_bboxes`."""
    store_axes = store_axes or spatial_axes
    store_shape = dict(zip(store_axes, (arr.shape[i] for i in range(arr.ndim) if i != la_t)))
    y_len, x_len = store_shape['Y'], store_shape['X']
    iy, ix = spatial_axes.index('Y'), spatial_axes.index('X')

    def _one(yx):
        sl = [slice(None)] * len(spatial_axes)
        sl[iy] = slice(yx[0], min(yx[0] + block, y_len))
        sl[ix] = slice(yx[1], min(yx[1] + block, x_len))
        crop = _read_label_region(arr, la_t, t_idx, _store_index(store_axes, spatial_axes, sl))
        return fn(crop, [s.start or 0 for s in sl])

    starts = [(y, x) for y in range(0, y_len, block) for x in range(0, x_len, block)]
    return list(pool.map(_one, starts) if pool is not None else map(_one, starts))


def scan_label_bboxes(arr, la_t, t_idx: int, spatial_axes: list, block: int,
                      pool=None, store_axes: list | None = None) -> pd.DataFrame | None:
    """Bounding box of every label in one timepoint of a label store, read block by block.

    Returns a DataFrame indexed by label id with `lo_<ax>` / `hi_<ax>` (half-open) per spatial axis,
    or None when the timepoint has no labels. Only one XY block (full Z) is ever resident.

    `store_axes` is the store's non-T axis order when it differs from `spatial_axes` — i.e. when a
    singleton Z is dropped (`_store_index`); default: the same.

    Each block is relabelled densely before `find_objects`, which is O(max label id) per call —
    with millions of ids that per-block cost, not the pixels, would dominate the scan.
    """
    def _one(crop, origin):
        ids = np.unique(crop)
        ids = ids[ids != 0]
        if ids.size == 0:
            return None
        dense = _dense_labels(crop, ids)
        objs = ndi.find_objects(dense)
        lo = np.array([[o[k].start + origin[k] for k in range(len(o))] for o in objs])
        hi = np.array([[o[k].stop + origin[k] for k in range(len(o))] for o in objs])
        return ids, lo, hi

    parts = [p for p in map_label_blocks(_one, arr, la_t, t_idx, spatial_axes, block, pool, store_axes) if p is not None]
    if not parts:
        return None
    ids = np.concatenate([p[0] for p in parts])
    cols = {}
    for k, ax in enumerate(spatial_axes):
        cols[f'lo_{ax}'] = np.concatenate([p[1][:, k] for p in parts])
        cols[f'hi_{ax}'] = np.concatenate([p[2][:, k] for p in parts])
    df = pd.DataFrame(cols, index=pd.Index(ids, name='label'))
    agg = {c: ('min' if c.startswith('lo_') else 'max') for c in df.columns}
    return df.groupby(level=0).agg(agg)


def plan_regions(bbox: pd.DataFrame, block: int, cap: int = MARGIN_CAP):
    """Assign each object to the block holding its bbox start and return the crops to measure.

    A region is `(lo, hi, ids)`: the union of the bboxes of the objects one block owns, so every
    owned object lies entirely inside it and is measured exactly once (Decision 1). An object
    reaching more than `cap` past its block's end gets a region of its own (Decision 2) — measured,
    never dropped. Returns `(regions, n_outliers)`.
    """
    axes = [c[3:] for c in bbox.columns if c.startswith('lo_')]
    lo_y, lo_x = bbox['lo_Y'].to_numpy(), bbox['lo_X'].to_numpy()
    by, bx = lo_y // block, lo_x // block
    reach = np.maximum(bbox['hi_Y'].to_numpy() - (by + 1) * block,
                       bbox['hi_X'].to_numpy() - (bx + 1) * block)
    outlier = reach > cap

    regions = []
    lo_cols = [f'lo_{a}' for a in axes]
    hi_cols = [f'hi_{a}' for a in axes]
    owned = bbox.loc[~outlier].assign(_by=by[~outlier], _bx=bx[~outlier])
    for _, g in owned.groupby(['_by', '_bx'], sort=True):
        regions.append((g[lo_cols].min().to_numpy(), g[hi_cols].max().to_numpy(),
                        np.sort(g.index.to_numpy())))
    for lbl, row in bbox.loc[outlier].iterrows():
        regions.append((row[lo_cols].to_numpy(), row[hi_cols].to_numpy(), np.array([lbl])))
    return regions, int(outlier.sum())


def _store_index(store_axes: list, spatial: list, sl: list) -> list:
    """Per-axis slices over the MEASURED axes → one index per store axis. A store axis that is not
    measured (a singleton Z, dropped) is read at 0, which squeezes it out of the crop."""
    by_ax = dict(zip(spatial, sl))
    return [by_ax.get(ax, 0) for ax in store_axes]


def _read_label_region(arr, la_t, t_idx: int, spatial_sl: list) -> np.ndarray:
    """One timepoint of a label store, cropped to `spatial_sl` (one index per non-T axis)."""
    it = iter(spatial_sl)
    sl = tuple(t_idx if i == la_t else next(it) for i in range(arr.ndim))
    return np.asarray(arr[sl])


def _dense_labels(crop: np.ndarray, ids: np.ndarray) -> np.ndarray:
    """Relabel `crop` so `ids[k]` becomes k+1 and every other value 0. `ids` sorted, non-empty."""
    idx = np.searchsorted(ids, crop)
    np.minimum(idx, len(ids) - 1, out=idx)
    return np.where(ids[idx] == crop, idx + 1, 0).astype(np.int32)


class _NullLog:
    def log(self, msg):
        pass


_WORKER: dict = {}


def _worker_init(mu, ctx):
    """Process-pool initializer: the measurer and its open stores, once per worker."""
    _WORKER['mu'] = mu
    _WORKER['ctx'] = {**ctx, 'log': _NullLog()}


def _worker_measure(region):
    return _WORKER['mu']._measure_region(*region, _WORKER['ctx'])


class MeasureUtils:
    def __init__(self, params: dict, dim_utils):
        self.params             = params
        self.dim_utils          = dim_utils
        self.task_dir           = params['taskDir']
        self.output_value_name  = params.get('outputValueName', 'default')
        # P1d pass-through: chain-run pinned version (docs/todo/VN_VERSIONING_PLAN.md → D3);
        # stored for logs / future writer routing. Path assembly stays legacy (P4b rewrites).
        self.version            = params.get('version')
        self.intensity_measure  = params.get('intensityMeasure', 'mean')
        self.gaussian_filter    = float(params.get('gaussianFilter', 0.0))
        self.extended_measures  = bool(params.get('extendedMeasures', False))
        # {channel index: ceiling value} — only channels the import probe flagged as clipped, and only
        # when the intensities come from the store it probed (the Julia handler decides; see
        # `measure_clip_ceilings`). A voxel AT the ceiling counts as clipped (`saturation_stats`).
        self.clip_ceilings      = {int(c): int(v) for c, v in
                                   (params.get('clipCeilings') or {}).items()}
        # Only these timepoints (0-based), or None for all of them. A cell's measures come from its own
        # timepoint, so its row is the one a full run writes (`splice_timepoints` relies on it).
        self.timepoints         = params.get('timepoints')

    # ── public entry point ────────────────────────────────────────────────────

    def measure_from_zarr(self, label_zarrs: dict, im_dat, log, label_passes=None,
                          n_workers: int = 1, label_axes: list | None = None,
                          intensity_gain: dict | None = None):
        """
        label_zarrs : {'base': [level0, level1, …], 'nuc': […], …}  – multiscale level lists
                      (as returned by zarr_utils.open_as_zarr; level 0 is full-res)
        im_dat      : multiscale level list for the intensity image (im_dat[0] = full-res)
        log         : script_utils logfile helper (has .log(str))
        label_passes: `zarr_utils.read_label_passes` entries for the BASE store, or None/[].
                      Turns into an `obs['pass']` column naming the model group that found each
                      object — which is what makes a multi-pass run usable downstream. Named
                      one-based, as the form and the preview number the same passes; see
                      `zarr_utils.pass_display_name`.
        n_workers   : worker processes for the measurement (threads for the cheap bbox scan).
        label_axes  : the BASE store's axis letters as written (`zarr_utils.store_axes`); default
                      the image's axes minus C. Every label type is read with these axes.
        intensity_gain: `zarr_utils.read_intensity_gain` of the image: each channel's factor is divided out,
                      so intensities compare between images and with channels that were not scaled.

        All label types are measured together and written to a single .h5ad file.
        Non-base types (nuc, cyto, halo) contribute extra intensity columns to the
        base measurement: {type}_mean_intensity_{c}.

        **Why the pass belongs here and not in a napari colour.** A two-pass run exists to find two
        POPULATIONS — cells in one pass, apoptotic fragments in the second — and the split between
        them is a gating decision, not a segmentation parameter (docs/SEGMENTATION.md). Gating reads
        `.h5ad`, so a column is the only form of this fact that anything downstream can act on; a
        colour in the viewer would answer "which pass" for the eye and for nothing else. The store
        has recorded the id ranges since two-pass shipped and NOTHING read them, which is why a
        two-pass result could not be told apart from a single-pass one.

        Returns the path to the written .h5ad file, or None on failure.
        """
        dim_order = self.dim_utils.im_dim_order
        dim_sizes = dict(zip(dim_order, self.dim_utils.im_dim))

        # Dimensionality is the image's REAL Z extent, not whether its axes name a Z: a single-plane
        # image keeps a length-1 Z whenever its source had one, and measuring that as 3D gave it the 3D
        # prop set (no perimeter, solidity, Feret, eccentricity) and an all-zero `centroid_z`. The
        # singleton Z is dropped at read time — the same rule segmentation applies (`drop_z` in
        # `predict_from_zarr`, docs/SEGMENTATION.md), so crops, centroids and blocks are all Y,X.
        is_3d  = self.dim_utils.is_3D()
        drop_z = 'Z' in dim_order and not is_3d
        n_t    = int(dim_sizes.get('T', 1))
        n_c    = int(dim_sizes.get('C', 1))
        la_t   = dim_order.index('T') if 'T'  in dim_order else None
        la_c   = dim_order.index('C') if 'C'  in dim_order else None

        # label axis order has no C — and may have no Z either (ridges writes a single plane (T)YX)
        label_dim_order = list(label_axes) if label_axes else [ax for ax in dim_order if ax != 'C']
        l_la_t = label_dim_order.index('T') if 'T' in label_dim_order else None

        base_arr = label_zarrs['base'][0]   # full-res array (level 0)
        im_arr   = im_dat[0]

        if is_3d and self.extended_measures and not _HAS_TRIMESH:
            log.log('[WARN] trimesh not installed — falling back to skimage 3D props')

        # One binary search per object rather than a dict per label — the ranges exist because the
        # label count is the big number here. `None` for a single-pass store, which is the common
        # case and must add no column at all (an all-one-value `pass` would be noise in every gate).
        group_of = zarr_utils.label_pass_lookup(label_passes) if label_passes else None
        pass_of = None
        if group_of is not None:
            # Stamped as the number the user has ALREADY been shown, not the raw key — see
            # `zarr_utils.pass_display_name`. The preview said "pass 1: 36, pass 2: 4"; a gate
            # offering 0 and 1 for that same run is one fact under two numberings.
            def pass_of(label, _group_of=group_of):
                group = _group_of(label)
                return None if group is None else zarr_utils.pass_display_name(group)

            names = list(dict.fromkeys(zarr_utils.pass_display_name(e['group'])
                                       for e in label_passes))
            log.log(f'>> label passes: {len(label_passes)} ranges over '
                    f'{len(names)} passes ({", ".join(names)})')

        store_axes = [ax for ax in label_dim_order if ax != 'T']        # the label store's own axes
        if is_3d and 'Z' not in store_axes:
            raise ValueError(
                f'labels are 2D but the image has {dim_sizes["Z"]} Z slices — '
                're-segment per Z slice to measure them against this image')
        spatial = [ax for ax in store_axes if not (drop_z and ax == 'Z')]   # the axes measured
        block = max(64, int(self.params.get('blockSize') or block_size_for(base_arr)))
        n_workers = max(1, int(n_workers))
        pool = cf.ThreadPoolExecutor(max_workers=n_workers) if n_workers > 1 else None
        # µm per voxel along the measured axes. Shape is measured on the voxel grid, but a 3D
        # voxel is rarely a cube (2P: ~0.5 µm in XY, 2-5 µm in Z), and an axis RATIO cannot be
        # rescaled afterwards — it depends on how each axis tilts against the grid. So the axis fit
        # and the mesh take the real spacing; counts (`area`) and centroids stay in voxels.
        # All axes or none: one uncalibrated axis read as 1 µm beside a calibrated 0.5 µm one would
        # stretch every cell along it — the voxel grid is at least consistently wrong.
        sizes = [self.dim_utils.im_physical_size_um(ax.lower(), default=None) for ax in spatial]
        if all(sz is not None for sz in sizes):
            spacing, shape_units = tuple(float(sz) for sz in sizes), 'um'
        else:
            spacing, shape_units = (1.0,) * len(spatial), 'px'
            if is_3d:
                missing = [ax for ax, sz in zip(spatial, sizes) if sz is None]
                log.log(f'[WARN] no physical pixel size for {", ".join(missing)} — 3D shape '
                        f'measures are in voxels; set the image calibration and re-measure')
        ctx = dict(label_zarrs=label_zarrs, im_arr=im_arr, l_la_t=l_la_t, la_t=la_t, la_c=la_c,
                   n_c=n_c, is_3d=is_3d, spatial=spatial, store_axes=store_axes, log=log,
                   spacing=spacing, intensity_gain=intensity_gain or {})

        try:
            # Pass 1 — labels only: where is every object? Secondary stores (nuc/cyto/halo) widen
            # an object's box, since a halo reaches past its cell and must fit in the same crop.
            regions: list = []
            n_outliers = n_objects = 0
            for t_idx in (range(n_t) if self.timepoints is None else self.timepoints):
                bbox = scan_label_bboxes(base_arr, l_la_t, t_idx, spatial, block, pool, store_axes)
                if bbox is None:
                    log.log(f'>> t {t_idx + 1}/{n_t}: no labels')
                    continue
                for ltype, lzarr in label_zarrs.items():
                    if ltype == 'base':
                        continue
                    sec = scan_label_bboxes(lzarr[0], l_la_t, t_idx, spatial, block, pool,
                                            store_axes)
                    if sec is not None:
                        sec = sec.reindex(bbox.index)
                        for c in bbox.columns:
                            op = np.fmin if c.startswith('lo_') else np.fmax
                            bbox[c] = op(bbox[c], sec[c]).astype(bbox[c].dtype)
                regs, n_out = plan_regions(bbox, block, MARGIN_CAP)
                regions += [(t_idx, lo, hi, ids) for lo, hi, ids in regs]
                n_outliers += n_out
                n_objects += len(bbox)

            if not regions:
                log.log('[WARN] No cells found — no output written')
                return None
            log.log(f'>> measuring {n_objects} objects in {len(regions)} blocks of {block} px '
                    f'across {n_workers} worker(s)')
            if n_outliers:
                log.log(f'>> {n_outliers} object(s) reach more than {MARGIN_CAP} px past their '
                        f'block; measured from their own crop')

            # Pass 2 — each owned object from its block's crop. PROCESSES, not threads: skimage's
            # per-object props hold the GIL, so threads stall at ~2 workers and get slower past 4,
            # while processes scale ~5x at 8 (measured, docs/todo/MEASURE_TILING_PLAN.md → P2).
            results: list = []
            step = max(1, len(regions) // 100)

            def _done(i, df):
                if df is not None:
                    if pass_of is not None:
                        # HERE, not after the concat: `pd.concat(..., ignore_index=True)` discards
                        # the index, and the index is the label id. Stamped as a column it survives.
                        df['pass'] = [pass_of(lbl) for lbl in df.index]
                    results.append(df)
                if (i + 1) % step == 0 or i + 1 == len(regions):
                    log.progress(i + 1, len(regions))

            if n_workers == 1 or len(regions) == 1:
                for i, r in enumerate(regions):
                    _done(i, self._measure_region(*r, ctx))
            else:
                # spawn on every OS: Windows has nothing else, it is macOS's default, and forking a
                # process that has run blosc/thread pools can deadlock on Linux. One behaviour on all
                # three, at the cost of each worker importing this module (~1-2 s, in parallel).
                wctx = {k: v for k, v in ctx.items() if k != 'log'}
                with cf.ProcessPoolExecutor(
                        max_workers=min(n_workers, len(regions)),
                        mp_context=mp.get_context('spawn'),
                        initializer=_worker_init, initargs=(self, wctx)) as ex:
                    futs = [ex.submit(_worker_measure, r) for r in regions]
                    for i, fut in enumerate(cf.as_completed(futs)):
                        _done(i, fut.result())
        finally:
            if pool is not None:
                pool.shutdown()

        all_dfs: list[pd.DataFrame] = results

        if not all_dfs:
            log.log('[WARN] No cells found — no output written')
            return None

        # Carry the label index through the concat — otherwise `_to_anndata` writes a 0..N-1 row
        # index which `label_props.jl` then reads AS the label id, silently shifting every row.
        for d in all_dfs:
            d['label'] = d.index
        # Blocks finish in any order; restore the (t, label) order a single whole-plane pass gives.
        full_df = (pd.concat(all_dfs, ignore_index=True)
                     .sort_values(['t', 'label'], kind='stable').set_index('label'))
        out_path = self._to_anndata(full_df, is_3d, n_t, shape_units)
        log.log(f'>> wrote {out_path}')
        return out_path

    # ── one block ─────────────────────────────────────────────────────────────

    def _measure_region(self, t_idx: int, lo, hi, ids: np.ndarray, ctx: dict) -> pd.DataFrame | None:
        """Measure the objects `ids` (sorted) from the crop `lo:hi` of timepoint `t_idx`.

        Every object in `ids` lies entirely inside the crop (`plan_regions`). Everything else in it
        is zeroed, and the owned ids are relabelled 1..k: skimage's per-call cost is O(max label id),
        and each object's values depend only on its own pixels, so this is the whole-plane result.
        """
        spatial = ctx['spatial']
        sl = [slice(int(a), int(b)) for a, b in zip(lo, hi)]
        store_sl = _store_index(ctx['store_axes'], spatial, sl)
        dense = _dense_labels(
            _read_label_region(ctx['label_zarrs']['base'][0], ctx['l_la_t'], t_idx, store_sl), ids)

        df = self._measure_morphology(dense, ctx['is_3d'], ctx['log'],
                                      origin=[s.start for s in sl], spacing=ctx['spacing'])
        if df is None or len(df) == 0:
            return None
        # Coordinates come out crop-local; move them into the image frame.
        for k, s in enumerate(sl):
            col = f'centroid-{k}'
            if col in df:
                df[col] = df[col] + s.start

        crops = {'base': dense}
        for ltype, lzarr in ctx['label_zarrs'].items():
            if ltype != 'base':
                crops[ltype] = _dense_labels(
                    _read_label_region(lzarr[0], ctx['l_la_t'], t_idx, store_sl), ids)
        # The label→pixel grouping is the same for every channel, so build it once per label type.
        groups = {lt: np.unique(c.ravel(), return_inverse=True) for lt, c in crops.items()} \
            if self.intensity_measure == 'mean' else None
        base_groups = (groups['base'] if groups is not None else
                       np.unique(dense.ravel(), return_inverse=True)) if self.clip_ceilings else None

        for c in range(ctx['n_c']):
            ceiling = self.clip_ceilings.get(c)
            chan, clipped = self._read_channel(ctx['im_arr'], ctx['la_t'], ctx['la_c'], t_idx, c,
                                               sl, spatial, ceiling=ceiling)
            chan = chan / np.float32(ctx['intensity_gain'].get(c, 1.0))
            if clipped is not None:
                # whole cell (base labels); a count, so a cell with none reads 0, never missing
                df[clipped_obs_column(c)] = df.index.map(
                    _count_by_label(*base_groups, clipped)).fillna(0).astype(np.int64)
            for ltype, crop in crops.items():
                prefix = '' if ltype == 'base' else f'{ltype}_'
                col = f'{prefix}{self.intensity_measure}_intensity_{c}'
                if groups is not None:
                    s = _mean_by_label(*groups[ltype], chan)
                else:
                    s = self._median_intensity(crop, chan, df.index, col)
                df[col] = df.index.map(s)

        df.index = ids[df.index.to_numpy() - 1]
        df.index.name = 'label'
        df['t'] = t_idx
        return df

    def _read_channel(self, im_arr, la_t, la_c, t_idx: int, c: int, sl: list,
                      spatial: list, ceiling: int | None = None):
        """Channel `c` of timepoint `t_idx` over the crop `sl` → `(chan, clipped)`: the values as
        float32, smoothed if asked, and — when `ceiling` is given — a bool mask of the voxels whose
        RAW value is at or above it (before the smoothing, which would spread a clipped voxel into
        its neighbours and pull it below the ceiling); `None` otherwise.

        With a Gaussian, the read carries a halo of the kernel radius on Y and X and is trimmed
        after — the same values as smoothing the whole plane (Z is always read whole). An image axis
        not in `spatial` (a dropped singleton Z) is read at 0, so the plane comes back Y,X."""
        halo = int(_GAUSS_TRUNCATE * self.gaussian_filter + 0.5) if self.gaussian_filter > 0 else 0
        read_sl, trim = [], []
        for ax, s in zip(spatial, sl):
            if halo and ax in ('Y', 'X'):
                n = im_arr.shape[self.dim_utils.im_dim_order.index(ax)]
                a, b = max(0, s.start - halo), min(n, s.stop + halo)
                read_sl.append(slice(a, b))
                trim.append(slice(s.start - a, s.start - a + (s.stop - s.start)))
            else:
                read_sl.append(s)
                trim.append(slice(None))
        by_ax = dict(zip(spatial, read_sl))
        full = tuple(t_idx if i == la_t else c if i == la_c else by_ax.get(ax, 0)
                     for i, ax in enumerate(self.dim_utils.im_dim_order))
        raw = np.asarray(im_arr[full])
        clipped = None if ceiling is None else (raw >= ceiling)[tuple(trim)]
        chan = raw.astype(np.float32)
        if halo:
            chan = skfilt.gaussian(chan, sigma=self.gaussian_filter,
                                   preserve_range=True).astype(np.float32)[tuple(trim)]
        return chan, clipped

    # ── morphology ────────────────────────────────────────────────────────────

    def _measure_morphology(self, vol: np.ndarray, is_3d: bool, log,
                            origin=None, spacing=None) -> pd.DataFrame | None:
        use_trimesh = is_3d and self.extended_measures and _HAS_TRIMESH
        if is_3d:
            props_list = _PROPS_3D_BASE if use_trimesh else _PROPS_3D
        else:
            props_list = _PROPS_2D

        with warnings.catch_warnings():
            warnings.simplefilter('ignore')
            tbl = skmeas.regionprops_table(vol, properties=props_list)

        df = pd.DataFrame(tbl).set_index('label')
        if len(df) == 0:
            return None

        if is_3d:
            spacing = tuple(spacing) if spacing is not None else (1.0, 1.0, 1.0)
            df = self._add_3d_derived(df, spacing)
            if use_trimesh:
                df = self._extended_3d_measures(vol, df, log, origin=origin, spacing=spacing)
        else:
            df = self._add_2d_derived(df)

        return df

    def _add_2d_derived(self, df: pd.DataFrame) -> pd.DataFrame:
        # 2D shape descriptors — ported verbatim from the old R measure_utils.py so the two versions
        # agree (2D block, lines ~570-596). Axis-length ratios (NOT the circularity proxy the interim
        # port used): oblate/prolate are minor↔major axis ratios, matching the 3D ellipticity set.
        if 'major_axis_length' in df and 'minor_axis_length' in df:
            maj  = df['major_axis_length'].replace(0, np.nan)
            minr = df['minor_axis_length'].replace(0, np.nan)
            df['oblate']  = df['minor_axis_length'] / maj      # ∈ (0,1], 1 = round
            df['prolate'] = df['major_axis_length'] / minr     # ≥ 1
        if 'major_axis_length' in df and 'equivalent_diameter' in df:      # Mesmer-style aspect ratio
            df['aspect_ratio'] = df['major_axis_length'] / df['equivalent_diameter'].replace(0, np.nan)
        if 'perimeter' in df and 'area' in df:
            df['perimeter_to_area'] = (df['perimeter'] ** 2) / df['area'].replace(0, np.nan)
        if 'convex_area' in df and 'area' in df:                          # fraction of hull NOT filled
            ca = df['convex_area'].replace(0, np.nan)
            df['fill'] = (df['convex_area'] - df['area']) / ca
        return df

    @staticmethod
    def _add_3d_derived(df: pd.DataFrame, spacing=(1.0, 1.0, 1.0)) -> pd.DataFrame:
        """Ellipsoid axis lengths, in µm, from each object's second moments; then the ellipticity set.

        skimage's `inertia_tensor` is per unit mass, in VOXEL coordinates: I = tr(Σ)·1 − Σ, with Σ the
        covariance of the object's voxel positions. Σ is recovered (tr I = 2 tr Σ), taken to µm by the
        spacing (Σ_µm = S Σ S) — identical to measuring with `spacing=` — and for a solid ellipsoid
        the variance along a semi-axis a is a²/5, so the FULL axis length is 2·√(5λ) (skimage's
        `axis_major_length` convention).

        µm, not voxels, because an axis RATIO cannot be rescaled after the fact: a Z-elongated cell
        (the PSF) sampled at 2 µm in Z and 0.5 µm in XY is SHORT in voxels along Z, so on the voxel
        grid the PSF axis lands in the minor slot, and `ellipticity_interm_oblate` — which exists to
        leave the PSF axis out — reads the PSF stretch as flattening instead.

        One fit for both paths: the extended (mesh) path used to overwrite these with the spread of
        the convex-hull vertices, which is densest where the surface curves most, so its ratios
        followed the triangulation rather than the shape. The moments treat the cell as a solid.
        """
        it_cols = [f'inertia_tensor-{i}-{j}' for i in range(3) for j in range(3)]
        if not all(c in df for c in it_cols):
            return df
        I = df[it_cols].to_numpy(float).reshape(-1, 3, 3)
        tr = np.trace(I, axis1=1, axis2=2)[:, None, None] / 2
        cov = tr * np.eye(3) - I
        S = np.diag(np.asarray(spacing, dtype=float))
        cov = S @ cov @ S
        ev = np.sort(np.linalg.eigvalsh(cov), axis=1)[:, ::-1]           # descending
        axes = 2 * np.sqrt(5 * np.clip(ev, 0, None))
        df['major_axis_length']  = axes[:, 0]
        df['interm_axis_length'] = axes[:, 1]
        df['minor_axis_length']  = axes[:, 2]
        df.drop(columns=it_cols, inplace=True)
        return MeasureUtils._add_ellipticity(df)

    @staticmethod
    def _add_ellipticity(df: pd.DataFrame) -> pd.DataFrame:
        """3D ellipticity ratios from major ≥ interm ≥ minor axis lengths (old R `ellipticity_*`)."""
        need = ('major_axis_length', 'interm_axis_length', 'minor_axis_length')
        if not all(c in df for c in need):
            return df
        maj    = df['major_axis_length'].replace(0, np.nan)
        interm = df['interm_axis_length'].replace(0, np.nan)
        minr   = df['minor_axis_length'].replace(0, np.nan)
        df['ellipticity_oblate']         = df['minor_axis_length']  / maj      # ∈ (0,1], 1 = spherical
        df['ellipticity_prolate']        = df['major_axis_length']  / minr     # ≥ 1
        df['ellipticity_interm_oblate']  = df['minor_axis_length']  / interm
        df['ellipticity_interm_prolate'] = df['interm_axis_length'] / minr
        return df

    # ── extended 3D via trimesh ───────────────────────────────────────────────

    def _extended_3d_measures(self, vol: np.ndarray, df: pd.DataFrame, log,
                              origin=None, spacing=(1.0, 1.0, 1.0)) -> pd.DataFrame:
        # Meshes come from the SHARED builder (mesh_utils.build_label_meshes), which marches cubes on
        # each label's BOUNDING BOX and offsets the vertices back into the full-volume frame. This
        # used to march cubes over `vol == lb` — the WHOLE volume — once per cell, which is
        # O(n_cells x volume) and was the single largest cost in the whole segment+measure pipeline:
        # 9.88 s of an 11.35 s timepoint on a 32x420x441 crop. It scales the wrong way twice, because
        # a bigger image has both more voxels AND more cells: 6.88x the volume measured 6.54x the
        # per-cell cost, so a full 37x1039x1060 x 181 T movie projected to ~27 h of measurement.
        #
        # The vertex OFFSET is not cosmetic — it is what keeps qhull's input coordinates identical to
        # the whole-volume form, which qhull is sensitive to (test_measure_extended_3d).
        #
        # phys=spacing: the mesh is in µm, as old R built it (`mesh_from_label_volume(…, im_scale)`).
        # Surface area, sphericity and feret are NOT scalars of their voxel-unit forms when Z is
        # coarser than XY, so no downstream factor could repair them. Volumes and solidity convert
        # exactly either way; they come out in µm³ / unchanged.
        from cecelia.utils.mesh_utils import build_label_meshes

        rows: dict[int, dict] = {}
        labels = df.index.tolist()
        # `origin` puts a block crop's vertices back in the image frame, for the same qhull reason.
        meshes = build_label_meshes(vol, labels, phys=tuple(spacing), min_voxels=4, origin=origin)

        for lb, mesh in meshes.items():
            ch = mesh.convex_hull
            row: dict = {
                'surface_area':       float(mesh.area),
                'volume_mesh':        float(mesh.volume),
                'convex_hull_area':   float(ch.area),
                'convex_hull_volume': float(ch.volume),
                'euler_number_mesh':  float(mesh.euler_number),
            }

            # solidity from mesh volumes (only meaningful measure of solidity in 3D → keep the plain
            # name, matching old R; the 2D regionprops `solidity` never coexists with the mesh path)
            if ch.volume > 0:
                row['solidity'] = float(mesh.volume) / float(ch.volume)

            # surface-to-volume
            if mesh.volume > 0:
                row['surface_to_volume'] = float(mesh.area) / float(mesh.volume)

            # sphericity (Wadell): area of the equal-volume sphere / actual area. Range (0,1], 1 = sphere.
            # NOTE: `compactness` was intentionally DROPPED. The old R version defined it as
            # surface_area**1.5 / volume, but that is a monotone transform of sphericity (both are pure
            # functions of the isoperimetric ratio A**3/V**2), so it carries no independent information —
            # and the earlier port had re-derived it to a formula that equalled sphericity exactly. Use
            # `solidity` / `extent` for genuinely orthogonal shape descriptors.
            if mesh.area > 0 and mesh.volume > 0:
                r_eq = (3 * mesh.volume / (4 * np.pi)) ** (1 / 3)
                row['sphericity'] = (4 * np.pi * r_eq ** 2) / float(mesh.area)

            # Feret diameter from mesh bounding box
            bb = mesh.bounding_box
            if hasattr(bb, 'extents') and bb.extents is not None:
                row['feret_diameter_max_mesh'] = float(np.max(bb.extents))

            rows[lb] = row

        if rows:
            ext_df = pd.DataFrame.from_dict(rows, orient='index')
            ext_df.index.name = 'label'
            for col in ext_df.columns:
                df[col] = ext_df[col]

        return df

    # ── intensity measurement ─────────────────────────────────────────────────

    def _median_intensity(self, label_vol: np.ndarray, chan: np.ndarray,
                          label_ids, col_name: str) -> pd.Series:
        vals = {}
        for lb in skmeas.regionprops(label_vol):
            slices = lb.slice
            mask   = label_vol[slices] == lb.label
            vals[lb.label] = float(np.median(chan[slices][mask]))
        return pd.Series(vals, name=col_name)

    # ── AnnData output ────────────────────────────────────────────────────────

    def _to_anndata(self, df: pd.DataFrame, is_3d: bool, n_t: int,
                    shape_units: str = 'um') -> str:
        # skimage names its centroid columns positionally (`centroid-0..N`, z,y,x order) — rename to
        # explicit axis names on the way into obsm so `centroid-N` never lands on disk (the readers
        # reject it; see docs/todo/CENTROID_AXES_PLAN.md). Sort by index to fix z,y,x order.
        spatial_src   = sorted((c for c in df.columns if c.startswith('centroid-')),
                               key=lambda c: int(c.split('-')[1]))
        temporal_src  = ['t'] if 't' in df.columns else []
        # A model-group key, not a quantity — categorical in `obs`, never a float in X, where it
        # would join every distance and clustering computation as if a pass number were a measurement.
        obs_src       = [c for c in MEASURE_OBS_COLUMNS if c in df.columns]
        # Per-cell clipped-voxel counts: numeric obs (float64, the obs convention — `add_obs`).
        clip_src      = [c for c in df.columns if is_clipped_obs_column(c)]

        # separate spatial/temporal into obsm; keep everything else in X
        obsm_spatial  = df[spatial_src].values.astype(np.float32) if spatial_src  else None
        obsm_temporal = df[temporal_src].values.astype(np.float32) if temporal_src else None

        feature_cols = [c for c in df.columns
                        if c not in spatial_src and c not in temporal_src
                        and c not in obs_src and c not in clip_src]
        X = df[feature_cols].values.astype(np.float32)

        # Strip the index name: AnnData stores an unnamed index at `obs/_index` (the readers'
        # convention). A named index writes to `obs/<name>` with the name in an `_index` attribute,
        # which `label_props.jl` doesn't follow and reads as an empty obs table.
        obs = pd.DataFrame(index=df.index.rename(None).astype(str))
        for c in obs_src:
            # str, and NaN spelt as a real category: an id no range covers means the store predates
            # pass recording, so "unknown" is the honest value and dropping the row would be a lie.
            obs[c] = pd.Categorical(df[c].astype('object')
                                        .where(df[c].notna(), 'unknown').astype(str).values)
        for c in clip_src:
            obs[c] = df[c].to_numpy(dtype=np.float64)

        adata = ad.AnnData(
            X   = X,
            obs = obs,
            var = pd.DataFrame(index=feature_cols),
        )
        if obsm_spatial is not None:
            adata.obsm['spatial']  = obsm_spatial
            adata.uns['spatial_cols'] = skimage_centroid_axis_names(len(spatial_src))  # centroid_z/_y/_x
        if obsm_temporal is not None:
            adata.obsm['temporal'] = obsm_temporal
            adata.uns['temporal_cols'] = ['centroid_t']
        adata.uns['intensity_measure'] = self.intensity_measure
        if is_3d:
            # Same words as the population unit stamp (population.jl SPATIAL_UNIT_*). 'um': the 3D
            # shape measures (axes, ellipticity, mesh surface/volume, feret) are in µm. 'px': the image
            # lacks a full calibration, so they are on the voxel grid. Tables without the key predate
            # the fix and are on the voxel grid too — re-measure to correct them.
            adata.uns['shape_units'] = shape_units

        out_dir = os.path.join(self.task_dir, 'labelProps')
        os.makedirs(out_dir, exist_ok=True)
        out_path = os.path.join(out_dir, f'{self.output_value_name}.h5ad')
        write_h5ad_atomic(adata, out_path)
        return out_path


def _mean_by_label(uniq: np.ndarray, inv: np.ndarray, chan: np.ndarray) -> pd.Series:
    """Per-label mean of `chan` from a precomputed `np.unique(labels, return_inverse=True)`.

    A sum and a count per label: ~5× faster than `regionprops` `mean_intensity` per channel."""
    inv = inv.ravel()
    sums = np.bincount(inv, weights=chan.ravel(), minlength=uniq.size)
    cnts = np.bincount(inv, minlength=uniq.size)
    keep = uniq != 0
    return pd.Series(sums[keep] / cnts[keep], index=uniq[keep])


def _count_by_label(uniq: np.ndarray, inv: np.ndarray, mask: np.ndarray) -> pd.Series:
    """Per-label count of the `True` voxels of `mask`, from the same `np.unique` grouping as
    `_mean_by_label` (`uniq` must hold the labels, `inv` the inverse)."""
    counts = np.bincount(inv.ravel(), weights=mask.ravel(), minlength=uniq.size)
    keep = uniq != 0
    return pd.Series(counts[keep].astype(np.int64), index=uniq[keep])


def splice_timepoints(old_path, part_path, out_path, timepoints, touched) -> bool:
    """Write the table a full re-measure would give, from ``old_path`` and a re-measure of ``timepoints``
    only (``part_path``; no such file = no cell left there). False, with nothing written, when the two
    can't be trusted to be measured alike: other columns or units, or a cell at those timepoints that
    is not in ``touched`` and came out different, or none to compare. Measure columns only: what else the
    old table holds is `carry_table`'s.
    """
    a = LabelPropsView(old_path).adata
    if 'temporal' not in a.obsm:
        return False
    at_edit = np.isin(np.asarray(a.obsm['temporal'])[:, 0], timepoints)
    cols = [v for v in a.var_names if not v.startswith(AF_PREFIX)]
    obs = [c for c in a.obs.columns if is_measure_obs_column(c)]
    parts = [_measured_part(a, ~at_edit, cols, obs)]
    like = a
    if os.path.exists(part_path):
        like = b = LabelPropsView(part_path).adata
        same_uns = all(np.array_equal(a.uns.get(k), b.uns.get(k)) for k in
                       ('shape_units', 'intensity_measure', 'spatial_cols', 'temporal_cols'))
        if (not same_uns or set(cols) != set(b.var_names) or set(obs) != set(b.obs.columns)
                or parts[0].obs_names.isin(b.obs_names).any()):
            return False
        cols, obs = list(b.var_names), list(b.obs.columns)
        both = a.obs_names[at_edit].intersection(b.obs_names).difference([str(int(i)) for i in touched])
        x, y = (_measured_part(t, t.obs_names.get_indexer(both), cols, obs) for t in (a, b))
        if not len(both) or not np.allclose(x.X, y.X, rtol=1e-4, atol=1e-6, equal_nan=True) \
                or any(list(x.obs[c]) != list(y.obs[c]) for c in obs):
            return False
        parts = [_measured_part(a, ~at_edit, cols, obs), b]
    if not sum(p.n_obs for p in parts):
        return False
    df = pd.concat([p.obs[obs].astype({c: object for c in obs if is_categorical_obs(p.obs[c])}) for p in parts])
    for c in obs:
        if is_categorical_obs(df[c]):
            df[c] = pd.Categorical(df[c].astype(str))
    out = ad.AnnData(X=np.concatenate([np.asarray(p.X, dtype=np.float32) for p in parts]), obs=df,
                     var=pd.DataFrame(index=cols),
                     obsm={k: np.concatenate([np.asarray(p.obsm[k], dtype=np.float32) for p in parts])
                           for k in ('spatial', 'temporal')},
                     uns={k: like.uns[k] for k in ('spatial_cols', 'temporal_cols', 'intensity_measure', 'shape_units')
                          if k in like.uns})
    order = np.lexsort((out.obs_names.astype(np.int64), out.obsm['temporal'][:, 0]))
    write_h5ad_atomic(out[order].copy(), out_path)
    return True


def _measured_part(adata, rows, cols, obs):
    t = adata[rows, cols]
    X = t.X.toarray() if hasattr(t.X, 'toarray') else np.asarray(t.X)
    return ad.AnnData(X=X, obs=t.obs[obs].copy(), var=pd.DataFrame(index=cols),
                      obsm={k: np.asarray(t.obsm[k]) for k in ('spatial', 'temporal') if k in t.obsm})
