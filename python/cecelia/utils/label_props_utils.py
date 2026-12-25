"""
Minimal Python reader for the AnnData label-property files (`labelProps/{value_name}.h5ad`).

Mirrors the Julia `app/src/label_props.jl` reader on the Python side. It is the *local*
column source for the no-bulk-data-over-HTTP contract (docs/POPULATION.md): membership
(which cells) comes from the Julia API; the measurement / centroid columns for those cells
are read here, directly from disk. Used by `pop_utils.PopUtils.pop_df` and by the napari
bridge (centroid lookup for population overlays + spatial cell selection).

H5AD layout (written by `measure_run.py`): `X` = feature matrix (var_names = feature cols);
`obs.index` = integer cell label; `obsm['spatial']` + `uns['spatial_cols']` = centroids
(`centroid_x`/`_y`/`_z`, present axes only); `obsm['temporal']` + `uns['temporal_cols']` =
time (`centroid_t`). Pre-migration files used skimage's positional `centroid-0..N` / `t`; those are NOT
accepted — the reader fails loudly (run the generic converter). Files are small (hundreds of KB), so a
plain in-memory read is fine.
"""
import os
import re

import anndata as ad

from cecelia.utils.atomic_io import write_h5ad_atomic
import numpy as np
import pandas as pd

# The ONE home for the centroid axis convention (mirror of app/src/label_props.jl; see
# docs/todo/CENTROID_AXES_PLAN.md). Centroids are labelled explicitly centroid_x/_y/_z (present axes
# only) in uns['spatial_cols'] + centroid_t in uns['temporal_cols']. Consumers select by axis, never by
# position. `centroid-N` (skimage's positional names) / bare `t` are NOT acceptable anywhere: the reader
# fails loudly on them (run the generic converter). `skimage_centroid_axis_names` is the writer/converter
# namer that turns skimage's centroid-0..N (z,y,x order) into the explicit names.
_SKIMAGE_SPATIAL_AXES = ("z", "y", "x")   # the trailing n are used for n spatial dims


def skimage_centroid_axis_names(n_spatial):
    """Explicit spatial names for `n_spatial` skimage centroid columns (`centroid-0..N`, z,y,x order):
    3 -> [centroid_z, centroid_y, centroid_x]; 2 -> [centroid_y, centroid_x]. Writer/converter only."""
    if n_spatial > len(_SKIMAGE_SPATIAL_AXES):
        raise ValueError(f"{n_spatial} spatial dims > 3")
    return [f"centroid_{a}" for a in _SKIMAGE_SPATIAL_AXES[-n_spatial:]] if n_spatial else []


def _check_centroid_names(names, kind):
    """Fail loudly if `names` are not the explicit axis form. `kind` is 'spatial' (centroid_x/_y/_z) or
    'temporal' (centroid_t). Guards every read so a pre-migration `centroid-N`/`t` file can't silently
    mis-map axes — run the generic converter (docs/todo/CENTROID_AXES_PLAN.md)."""
    pat = r"^centroid_[xyz]$" if kind == "spatial" else r"^centroid_t$"
    want = "centroid_x/_y/_z" if kind == "spatial" else "centroid_t"
    for n in names:
        if not re.match(pat, str(n)):
            raise ValueError(
                f"LabelPropsView: non-explicit {kind} centroid name '{n}' — expected {want}. "
                "This file predates the centroid-axis rename; run the migration "
                "(docs/todo/CENTROID_AXES_PLAN.md).")
    return [str(n) for n in names]


def axis_of(col):
    """'centroid_x' -> 'x', etc."""
    m = re.match(r"^centroid_([xyzt])$", str(col))
    if not m:
        raise ValueError(f"not a centroid axis column: {col}")
    return m.group(1)


def physical_size_for_axis(sizes_zyx, axis):
    """Physical pixel size (µm/px) for one spatial axis ('x'/'y'/'z') given the `[sz, sy, sx]` vector
    that Julia's `img_physical_sizes` produces (fixed z,y,x order). Mirror of the Julia
    `physical_size_for_axis` — lets a consumer map a `centroid_{axis}` column to its resolution by name,
    never by tail position (2D-safe)."""
    idx = {"z": 0, "y": 1, "x": 2}.get(axis)
    if idx is None:
        raise ValueError(f"physical_size_for_axis: axis must be x/y/z (got {axis})")
    return float(sizes_zyx[idx])


def scale_centroids(df, sizes_zyx, copy=True):
    """Scale whichever of ``centroid_x``/``_y``/``_z`` are present on `df` from **pixels to µm**, each
    column by ITS OWN axis resolution — never by tail position, so a 2D frame is handled correctly. An
    absent centroid column is skipped; a frame with none comes back unchanged.

    Mirror of the Julia ``scale_centroids!`` (`app/src/label_props.jl`) — THE one pixel→µm conversion for
    centroids in each language, so the two sides of the boundary cannot drift. `sizes_zyx` is the
    ``[sz, sy, sx]`` vector Julia's ``img_physical_sizes`` hands every task.

    ``centroid_t`` is deliberately NOT scaled: it stays a FRAME index (btrack's `t` is a frame number,
    and scaling it would silently redefine every frame-counted parameter — see PR #491).

    Centroids are stored in PIXELS on disk, always (docs/DATAMODEL.md); this converts on read only.
    `copy=False` scales in place.
    """
    out = df.copy() if copy else df
    for col in list(out.columns):
        if re.match(r"^centroid_[xyz]$", str(col)):
            out[col] = out[col].to_numpy(dtype=np.float64) * physical_size_for_axis(
                sizes_zyx, axis_of(col))
    return out


# ── channel-name ↔ raw intensity column (mirror of the Julia label_props.jl helpers) ─────────────────
# Intensity columns are stored raw as `{mean|median}_intensity_{i}` (+ optional channel-type prefix like
# `nuc_`); they display as the image's channel names, positionally (index i ↔ chans[i], 0-based). These
# two helpers are the ONE place channel-name selection is resolved, so a caller can request an intensity
# column by its channel name and the reader maps it to the raw column (parity with the Julia reader).
_CHANNEL_RE = re.compile(r"^(?:([a-z]+)_)?(?:mean|median)_intensity_(\d+)$")


def _channel_label(varname, chans):
    """Raw intensity var name -> channel display name. 'mean_intensity_3' -> chans[3];
    'nuc_mean_intensity_0' -> 'nuc_<ch0>'. Non-match / out-of-range returns the name unchanged."""
    m = _CHANNEL_RE.match(str(varname))
    if m is None:
        return varname
    prefix, idx = m.group(1), int(m.group(2))
    if idx >= len(chans):
        return varname
    return chans[idx] if prefix is None else f"{prefix}_{chans[idx]}"


def _channel_name_to_raw(var_names, chans):
    """Inverse: lowercase channel display name -> the raw var names carrying it (built from the var names
    present, prefixed variants included; more than one = the name sits on two channels). Empty when no
    channel names are set. Mirror of the Julia `_channel_label_index` (docs/todo/CHANNEL_NAMES_PLAN.md):
    names compare case-insensitively and an ambiguous name is refused, never last-wins."""
    out = {}
    if not chans:
        return out
    for v in var_names:
        d = _channel_label(v, chans)
        if d != v:
            out.setdefault(d.lower(), []).append(v)
    return out


def _legacy_placeholder_shift(want: str, have: str) -> bool:
    """A pick in the old reader's 0-based placeholder spelling (`Ch1` = channel 1) that matches a channel
    only in another case (`CH1`, channel 0) names a different channel: never resolve it. Both ways round —
    a kept `Ch1` here (ZEN's channel 0, or a register output's off-position legacy `Ch1`) is not matched by
    a `CH1` pick either. Mirror of the Julia `_legacy_placeholder_shift` (`label_props.jl`)."""
    pat = r"(?:^|_)Ch\d+$"
    return want != have and (re.search(pat, want) is not None or re.search(pat, have) is not None)


def is_categorical_obs(series: pd.Series) -> bool:
    """Whether an obs column copied to another table needs `add_categorical_obs` there: a pandas
    Categorical, or strings (HMM states, cluster ids written as ``"1"``). Pandas' nullable
    `StringDtype` is an extension dtype, not ``object``, and can't be made a float array either."""
    dtype = series.dtype
    if isinstance(dtype, pd.CategoricalDtype):
        return True
    if dtype == object:
        return True
    if isinstance(dtype, pd.StringDtype):
        return True
    return False


class LabelPropsView:
    """A chainable, read-only view over one label-props H5AD. Methods return ``self`` so
    calls compose: ``view.view_centroid_cols().filter_by_label(ids).as_df()``."""

    def __init__(self, filepath: str, channel_names=None, version=None):
        self.filepath = filepath
        self.adata = ad.read_h5ad(filepath)
        self.channel_names = list(channel_names) if channel_names else None  # image channels, for name↔raw
        # P1d pass-through: chain-run pinning (docs/todo/VN_VERSIONING_PLAN.md → D3) — stored for
        # logs / future writer routing; no-op today because path assembly is legacy (§10 of the audit,
        # rewritten in P4b).
        self.version = version
        self._cols = None            # None = all feature columns; else a subset
        self._with_centroids = False
        self._only_centroids = False
        self._rename_channels = False  # when True, intensity outputs are labelled with channel names
        self._label_ids = None       # None = all cells
        self._pending_obs = None     # staged obs columns to write; flushed by save()
        self._pending_drop = None    # staged obs column names to delete; flushed by save()
        self._pending_obsm = None    # staged obsm matrices to write; flushed by save()
        self._pending_obsm_drop = None  # staged obsm keys to delete; flushed by save()
        self._pending_cat = None     # staged categorical/string obs columns; flushed by save()
        self._pending_vars = None    # staged feature (X/var) columns; flushed by save()
        self._pending_uns = None     # staged uns entries; flushed by save()
        self._pending_var_drop_prefix = None  # var-name prefix to clear first; flushed by save()

    # ── metadata ────────────────────────────────────────────────────────────────
    def labels(self) -> np.ndarray:
        """Integer cell label IDs (the obs index)."""
        return self.adata.obs.index.astype(np.int64).to_numpy()

    def centroid_columns(self, order=None) -> list:
        """Explicit spatial centroid names (centroid_x/_y/_z, present axes only). ``order`` selects
        BY AXIS — ``order=['x','y','z']`` returns present axes in that order (z dropped for 2D), never
        a positional slice. Mirrors the old R ``LabelPropsView.centroid_columns``."""
        cols = _check_centroid_names(self.adata.uns.get("spatial_cols", []), "spatial")
        if order is None:
            return cols
        want = [f"centroid_{str(a).lower()}" for a in order]
        return [c for c in want if c in cols]

    def temporal_columns(self) -> list:
        """Temporal column name (['centroid_t']; empty for non-timecourse)."""
        return _check_centroid_names(self.adata.uns.get("temporal_cols", []), "temporal")

    def var_names(self) -> list:
        return list(self.adata.var_names)

    def branch_paths(self):
        """A branch table's drawn polylines (`segment.branching`, `utils/skeleton_paths.py`):
        `(polylines, axes)` — one K×D array per row in row order, voxel index of its frame, `axes`
        e.g. `['z','y','x']`. `None` for a table written without them."""
        from cecelia.utils.skeleton_paths import PATHS_KEY, PATH_AXES_KEY, unpack_polylines
        paths = self.adata.uns.get(PATHS_KEY)
        if paths is None:
            return None
        return unpack_polylines(paths), [str(a) for a in self.adata.uns.get(PATH_AXES_KEY, [])]

    def channel_columns(self, as_channel_names=False) -> list:
        """Per-channel intensity var names (`{measure}_intensity_i`), or their channel display names if
        `as_channel_names=True` (needs `channel_names`). Mirror of the Julia `channel_columns`."""
        measure = self.adata.uns.get("intensity_measure", "mean") or "mean"
        pat = re.compile(rf"(^|_){measure}_intensity_\d+$")
        cols = [v for v in map(str, self.adata.var_names) if pat.search(v)]
        if as_channel_names and self.channel_names:
            return [_channel_label(c, self.channel_names) for c in cols]
        return cols

    def obsm_keys(self) -> list:
        return list(self.adata.obsm.keys())

    def obsm(self, key: str):
        """The full (n_obs, k) obsm matrix for `key` (e.g. an embedding 'X_umap'), in obs order,
        or None if absent. Pair with `labels()` for label alignment. Mirrors the Julia `obsm`."""
        return np.asarray(self.adata.obsm[key]) if key in self.adata.obsm else None

    # ── view builders ─────────────────────────────────────────────────────────────
    def view_cols(self, cols):
        self._cols = list(cols)
        return self

    def rename_channels(self, on=True):
        """When on, intensity columns are output under their channel display names (needs
        `channel_names`). Off by default. Mirror of the Julia `rename_channels!`."""
        self._rename_channels = on
        return self

    def view_channel_cols(self):
        """Select the per-channel intensity columns (raw names). Mirror of the Julia `view_channel_cols`."""
        return self.view_cols(self.channel_columns())

    def view_centroid_cols(self):
        self._with_centroids = True
        return self

    def only_centroid_cols(self):
        """Centroids (+ temporal) + label only — skip the feature matrix."""
        self._with_centroids = True
        self._only_centroids = True
        return self

    def filter_by_label(self, label_ids):
        """Filter rows to these label IDs. Intersection semantics (mirrors the Julia
        `filter_rows`): IDs absent from the file are silently skipped — no row, no NaN, no
        error — so the result has ``<= len(label_ids)`` rows in file order."""
        self._label_ids = set(int(x) for x in label_ids)
        return self

    # ── materialise ───────────────────────────────────────────────────────────────
    def as_df(self) -> pd.DataFrame:
        a = self.adata
        # strict: reject a stale centroid-N / bare-t file on ANY read, so those names can never reach a
        # returned DataFrame — convert the file first (docs/todo/CENTROID_AXES_PLAN.md).
        if "spatial" in a.obsm:
            _check_centroid_names(a.uns.get("spatial_cols", []), "spatial")
        if "temporal" in a.obsm:
            _check_centroid_names(a.uns.get("temporal_cols", []), "temporal")
        labels = a.obs.index.astype(np.int64).to_numpy()
        data = {}

        if not self._only_centroids:
            X = np.asarray(a.X)
            var_names = list(a.var_names)
            chans = self.channel_names or []
            chan_to_raw = _channel_name_to_raw(var_names, chans)   # channel display name → raw column
            cols = self._cols if self._cols is not None else var_names
            for c in cols:
                if c in var_names:                                 # raw name (existing behaviour)
                    out = _channel_label(c, chans) if self._rename_channels else c
                    data[out] = X[:, var_names.index(c)]
                elif str(c).lower() in chan_to_raw:                # channel name → raw, keep requested name
                    hit = chan_to_raw[str(c).lower()]
                    if len(hit) > 1:
                        raise ValueError(f"channel name {c!r} is on more than one channel ({', '.join(hit)})"
                                         " — rename one of them")
                    if _legacy_placeholder_shift(str(c), _channel_label(hit[0], chans)):
                        continue                                   # an old 0-based `Ch<n>` pick: not this channel
                    data[c] = X[:, var_names.index(hit[0])]
            # obs columns (e.g. track_id for live pops) — include those present/requested
            for c in a.obs.columns:
                if self._cols is None or c in self._cols:
                    data[c] = a.obs[c].to_numpy()

        if self._with_centroids and "spatial" in a.obsm:
            sp = np.asarray(a.obsm["spatial"])
            for i, name in enumerate(_check_centroid_names(a.uns.get("spatial_cols", []), "spatial")):
                data[name] = sp[:, i]
            if "temporal" in a.obsm:
                tp = np.asarray(a.obsm["temporal"])
                for i, name in enumerate(_check_centroid_names(a.uns.get("temporal_cols", []), "temporal")):
                    data[name] = tp[:, i]

        df = pd.DataFrame(data)
        df["label"] = labels
        if self._label_ids is not None:
            df = df[df["label"].isin(self._label_ids)].reset_index(drop=True)
        return df

    # ── write path (mirror of the Julia LabelProps writer) ─────────────────────────
    # You read a label-keyed DataFrame (`as_df`); you write a label-keyed DataFrame
    # (`add_obs(...).save()`). Same chain idiom as Julia so there is one way to touch
    # H5AD storage in either language (docs/DATAMODEL.md).
    def add_obs(self, data):
        """Stage obs columns to write. ``data`` is a DataFrame with a ``label`` column
        plus one column per obs field (aligned to the obs index by label; labels absent
        from ``data`` get NaN), or a dict ``{name: array}`` already in obs order. Repeated
        calls accumulate. Terminal verb is ``save()``."""
        if self._pending_obs is None:
            self._pending_obs = {}
        labels = self.adata.obs.index.astype(np.int64).to_numpy()
        if isinstance(data, pd.DataFrame):
            if "label" not in data.columns:
                raise ValueError("add_obs: DataFrame needs a 'label' column")
            rowof = {int(l): i for i, l in enumerate(labels)}
            for c in data.columns:
                if c == "label":
                    continue
                arr = np.full(len(labels), np.nan)
                for lab, v in zip(data["label"].astype(np.int64), data[c]):
                    r = rowof.get(int(lab))
                    if r is not None:
                        arr[r] = v
                self._pending_obs[c] = arr
        else:
            for k, v in dict(data).items():
                self._pending_obs[k] = np.asarray(v)
        return self

    def add_categorical_obs(self, name, labels, values):
        """Stage a categorical / string obs column (HMM states, HMM transitions like ``"1_2"``,
        cluster ids), aligned by label like ``add_obs``. Encoded as a pandas ``Categorical``
        (anndata's categories + integer codes) rather than a float array — this is the encoding
        Julia's ``LabelProps`` writer can't produce (it writes float64 obs only), so categorical
        writes come through here. ``values`` is aligned to ``labels``; labels absent from the file,
        or with a null value, are left unset (category code -1). Repeated calls accumulate.
        Terminal verb is ``save()``."""
        if self._pending_cat is None:
            self._pending_cat = {}
        row_labels = self.adata.obs.index.astype(np.int64).to_numpy()
        rowof = {int(l): i for i, l in enumerate(row_labels)}
        arr = np.full(len(row_labels), None, dtype=object)
        for lab, v in zip(labels, values):
            if v is None:
                continue
            r = rowof.get(int(lab))
            if r is not None:
                arr[r] = str(v)
        self._pending_cat[name] = pd.Categorical(arr)
        return self

    def drop_obs(self, names):
        """Stage obs columns to delete (by name). Names absent from the file are ignored
        (idempotent). Mirror of the Julia `drop_obs`. Use to invalidate derived columns whose
        source changed — e.g. tracking drops stale ``live.cell.*`` / ``live.track.*`` measures
        when it writes new tracks. Combine with ``add_obs`` in one chain."""
        if self._pending_drop is None:
            self._pending_drop = []
        for nm in ([names] if isinstance(names, str) else names):
            if nm not in self._pending_drop:
                self._pending_drop.append(nm)
        return self

    def drop_obsm(self, keys):
        """Stage obsm matrices to delete (by key), e.g. an embedding whose clustering run is gone. Keys
        absent from the file are ignored. Terminal verb is ``save()``."""
        if self._pending_obsm_drop is None:
            self._pending_obsm_drop = []
        for k in ([keys] if isinstance(keys, str) else keys):
            if k not in self._pending_obsm_drop:
                self._pending_obsm_drop.append(k)
        return self

    def add_obsm(self, key, labels, values):
        """Stage a 2-D obsm matrix to write — e.g. a UMAP embedding ``add_obsm('X_umap', labels,
        xy)``. Aligned to the file's obs index **by label** (mirror of `add_obs`): ``values`` is
        ``(m, k)`` for the ``m`` ``labels``; obs rows whose label is absent get NaN. Repeated calls
        accumulate (later key wins). Terminal verb is ``save()``."""
        if self._pending_obsm is None:
            self._pending_obsm = {}
        vals = np.asarray(values, dtype=float)
        if vals.ndim == 1:
            vals = vals.reshape(-1, 1)
        self._pending_obsm[key] = (np.asarray(labels).astype(np.int64), vals)
        return self

    def add_uns(self, entries):
        """Stage ``uns`` entries (run records kept beside the table) to write. Repeated calls accumulate.
        Terminal verb is ``save()``."""
        self._pending_uns = {**(self._pending_uns or {}), **entries}
        return self

    def set_vars(self, data, drop_prefix=None):
        """Stage FEATURE (X/var) columns to write — derived per-cell measures that must sit beside
        the measured ones so every channel picker and the channel-name resolver see them (e.g.
        `af_mean_intensity_3`, which displays as `af_<channel 3>`). ``data`` is ``{var name: array}``
        in obs order. A name already in var is replaced in place. ``drop_prefix`` first removes every
        var starting with it, so a re-run cannot leave stale columns from an earlier one. Terminal
        verb is ``save()``."""
        if self._pending_vars is None:
            self._pending_vars = {}
        n = self.adata.n_obs
        for k, v in dict(data).items():
            arr = np.asarray(v, dtype=np.float64)
            if arr.shape != (n,):
                raise ValueError(f"set_vars: {k} has shape {arr.shape}, expected ({n},)")
            self._pending_vars[str(k)] = arr
        if drop_prefix:
            self._pending_var_drop_prefix = str(drop_prefix)
        return self

    def _apply_vars(self):
        """Rebuild X/var with the staged feature columns (obs, obsm, uns kept as they are)."""
        prefix = self._pending_var_drop_prefix
        names = list(self.adata.var_names)
        keep = [i for i, v in enumerate(names) if not (prefix and v.startswith(prefix))]
        X = self.adata.X
        X = X.toarray() if hasattr(X, "toarray") else np.asarray(X)
        X = X[:, keep]
        names = [names[i] for i in keep]
        new = self._pending_vars or {}
        cols = []
        for k, v in new.items():
            if k in names:
                X[:, names.index(k)] = v.astype(X.dtype, copy=False)
            else:
                names.append(k)
                cols.append(v)
        if cols:
            X = np.hstack([X, np.column_stack(cols).astype(X.dtype, copy=False)])
        a = self.adata
        out = ad.AnnData(X=X, obs=a.obs, var=pd.DataFrame(index=pd.Index(names, dtype=object)),
                         uns=dict(a.uns), obsm=dict(a.obsm.items()))
        self.adata = out

    def save(self):
        """Terminal write: flush staged obs adds/drops, feature (var) columns and obsm matrices into
        the .h5ad via anndata. No-op if nothing is staged. Drops are applied before adds (so a column
        can be dropped and re-added in one chain)."""
        if (not self._pending_obs and not self._pending_drop and not self._pending_obsm
                and not self._pending_cat and not self._pending_vars
                and not self._pending_var_drop_prefix and not self._pending_obsm_drop
                and not self._pending_uns):
            return self
        if self._pending_vars or self._pending_var_drop_prefix:
            self._apply_vars()
        labels = self.adata.obs.index.astype(np.int64).to_numpy()
        for c in (self._pending_drop or []):
            if c in self.adata.obs.columns:
                del self.adata.obs[c]
        for k in (self._pending_obsm_drop or []):
            if k in self.adata.obsm:
                del self.adata.obsm[k]
        for k, v in (self._pending_obs or {}).items():
            self.adata.obs[k] = v
        for k, v in (self._pending_cat or {}).items():
            self.adata.obs[k] = v
        for key, (lab, vals) in (self._pending_obsm or {}).items():
            rowof = {int(l): i for i, l in enumerate(labels)}
            full = np.full((len(labels), vals.shape[1]), np.nan)
            for l, row in zip(lab, vals):
                r = rowof.get(int(l))
                if r is not None:
                    full[r] = row
            self.adata.obsm[key] = full
        for k, v in (self._pending_uns or {}).items():
            self.adata.uns[k] = v
        # atomic: this rewrites the WHOLE cell table in place, and `task:cancel` kills this
        # process by design — a truncated .h5ad is not partially readable and the previous
        # content is gone. See atomic_io.py.
        write_h5ad_atomic(self.adata, self.filepath)
        self._pending_obs = None
        self._pending_drop = None
        self._pending_obsm = None
        self._pending_obsm_drop = None
        self._pending_cat = None
        self._pending_vars = None
        self._pending_uns = None
        self._pending_var_drop_prefix = None
        return self

    def close(self):
        self.adata = None


class LabelPropsUtils:
    """Resolves and opens label-props views for an image's task dir. Keeps the old cecelia
    ``label_props_view(value_name=...)`` entry point so `pop_utils.pop_df` is unchanged."""

    def __init__(self, task_dir: str, value_name: str = "default", channel_names=None,
                 version=None):
        self.task_dir = task_dir
        self.value_name = value_name
        # the image's channel names (from ccid.json, passed by the caller) — enables channel-name column
        # selection in the views this opens; None ⇒ raw names only (unchanged behaviour).
        self.channel_names = list(channel_names) if channel_names else None
        # P1d pass-through: default version for opened views (docs/todo/VN_VERSIONING_PLAN.md → D3).
        self.version = version

    def label_props_filepath(self, value_name: str = None, version: str = None) -> str:
        vn = value_name or self.value_name
        # `version` is stored for the view; path assembly stays legacy today (rewritten in P4b to
        # compose through the resolver for the grouped `labelProps/{vn}/{vN}/…` layout).
        _ = version if version is not None else self.version
        return os.path.join(self.task_dir, "labelProps", f"{vn}.h5ad")

    def label_props_view(self, value_name: str = None, version: str = None) -> LabelPropsView:
        ver = version if version is not None else self.version
        return LabelPropsView(self.label_props_filepath(value_name, version=ver),
                              channel_names=self.channel_names, version=ver)
