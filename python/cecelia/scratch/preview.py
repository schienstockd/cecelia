"""A segmentation task's own compute on a small region, from the scratch kernel (`preview_task`).

The task preview's worker does the work (`POST /api/preview/run`, api/src/preview_api.jl →
preview/preview_worker.py): the task's inference and post-processing on the crop, normalised with the
whole image's statistics, its omitted params filled as a run fills them. That worker computes one plane at
one timepoint per request, so a range of timepoints is one request each and a range of planes is refused.
The mask comes back in a preview store under this layer's own name, never the user's preview; nothing is
registered on the image.
"""
from __future__ import annotations

import json
import re
import time
import urllib.error

import numpy as np

from cecelia.scratch import layers

START_WAIT_S = 240.0         # the worker's first start imports torch and cellpose
REQUEST_TIMEOUT_S = 900.0    # one plane, a cold model load included; run_scratch's timeout_s ends it sooner
_POLL_S = 2.0
_NAME = re.compile(r"^[A-Za-z0-9_-]+$")


def preview_bounds(bounds, axes, shape) -> dict:
    """`{axis: (lo, hi)}` for a preview: `layer_bounds`' forms, plus a plain index for Z or T. X and Y
    default to the whole image. On a stack or a movie Z and T must be named, and Z must be one plane."""
    viewer_region = isinstance(bounds, dict) and "xy" in bounds
    if isinstance(bounds, dict) and not viewer_region:
        bounds = {k: (v, v + 1) if isinstance(v, (int, np.integer)) else v for k, v in bounds.items()}
    b = layers.layer_bounds(bounds)
    if viewer_region:   # it names z and t whatever the image has
        b = {a: v for a, v in b.items() if a in axes}
    size = {a: int(n) for a, n in zip(axes, shape)}
    for a, what in (("T", "timepoints"), ("Z", "planes")):
        if a in size and a not in b:
            if size[a] > 1:
                raise ValueError(f"bounds: name {a}, the image has {size[a]} {what}")
            b[a] = (0, 1)
    for a in ("Y", "X"):
        b.setdefault(a, (0, size[a]))
    if "Z" in b and b["Z"][1] - b["Z"][0] != 1:
        raise ValueError("bounds: Z must be one plane. A preview segments one plane at a time and cannot stitch "
                         "cells through z; try planes one by one, or crop the image and run the task on the crop")
    return b


def _ask(client, body: dict) -> dict:
    """One preview request, waiting while the worker starts."""
    t0 = time.monotonic()
    while True:
        try:
            r = client.post_json("/api/preview/run", body, timeout=REQUEST_TIMEOUT_S)
        except urllib.error.HTTPError as e:
            raise RuntimeError(f"HTTP {e.code}: {e.reason}") from None
        if not r.get("starting"):
            return r
        if time.monotonic() - t0 > START_WAIT_S:
            raise RuntimeError(f"the preview worker did not start within {START_WAIT_S:.0f}s; "
                               "get_recent_logs (source `preview`) says why")
        time.sleep(_POLL_S)


def _measure_params(params: dict) -> dict:
    """`params` with the `measureOptions` section lifted, a top-level value winning, as a run lifts it
    (`_flatten_sections`, app/src/tasks/task/sections.jl)."""
    return {**(params.get("measureOptions") or {}), **params}


def _measured_image(im, px, params: dict):
    """The image version the run's measure step reads (`intensityValueName`, by default "default"), which need not
    be the one segmented. Refused when the labels would not fit it."""
    vn = params.get("intensityValueName") or "default"
    if vn == px.value_name:
        return px
    ipx = im.pixels(vn)
    sizes = [{a: n for a, n in zip(p.axes or [], p[0].shape) if a != "C"} for p in (px, ipx)]
    if sizes[0] != sizes[1]:
        raise ValueError(f"measure: intensities come from image version {vn!r} {sizes[1]}, which does not fit the "
                         f"segmented {px.value_name!r} {sizes[0]}; set params['intensityValueName']")
    return ipx


def _region_table(ipx, block, axes, b: dict, params: dict):
    """One row per object, in the run's column names where the value is the run's kind: `label`, `centroid_*`
    (whole-image level-0 px), `mean_intensity_<c>` (or `median_`) per channel of `ipx`, read, smoothed and
    gain-corrected as the run does (`MeasureUtils._read_channel`), and `cut_by_region`: it touches a side of the
    region that is not the image's own edge. Size is `area` (px) on a one-plane image. On a stack a run's `area`
    is the whole cell's voxels, which one plane cannot give, so it is `plane_area` there."""
    from types import SimpleNamespace
    import pandas as pd
    from scipy import ndimage
    from cecelia.utils import zarr_utils
    from cecelia.utils.measure_utils import MeasureUtils   # skimage, anndata: only when asked
    how = "median" if params.get("intensityMeasure") == "median" else "mean"
    mu = MeasureUtils({"taskDir": "", "intensityMeasure": how, "gaussianFilter": params.get("gaussianFilter") or 0},
                      SimpleNamespace(im_dim_order=ipx.axes))
    gain = zarr_utils.read_intensity_gain(ipx.path)
    size = dict(zip(ipx.axes, ipx[0].shape))
    stack = size.get("Z", 1) > 1
    at_ax = {a: ipx.axes.index(a) if a in ipx.axes else None for a in ("T", "C")}
    lead = [a for a in axes if a not in ("Y", "X")]
    (y0, y1), (x0, x1) = b["Y"], b["X"]

    def channel(c, at):
        """Channel `c` over the region on this plane; the run's smoothing reaches through z, so it reads all of it."""
        sl, spatial = [slice(y0, y1), slice(x0, x1)], ["Y", "X"]
        if not stack:
            return mu._read_channel(ipx[0], at_ax["T"], at_ax["C"], at.get("T", 0), c, sl, spatial)[0]
        z = at["Z"]
        zs = slice(0, size["Z"]) if mu.gaussian_filter > 0 else slice(z, z + 1)
        vol = mu._read_channel(ipx[0], at_ax["T"], at_ax["C"], at.get("T", 0), c, [zs, *sl], ["Z", *spatial])[0]
        return vol[z - zs.start]

    rows = []
    for idx in np.ndindex(*(block.shape[axes.index(a)] for a in lead)):
        step = dict(zip(lead, idx))
        at = {a: b[a][0] + i for a, i in step.items()}
        lab = block[tuple(step.get(a, slice(None)) for a in axes)]
        ids = np.unique(lab[lab > 0])
        if not ids.size:
            continue
        cy, cx = np.array(ndimage.center_of_mass(lab > 0, lab, ids)).T
        df = pd.DataFrame({"label": ids.astype(np.int64),
                           "plane_area" if stack else "area": ndimage.sum_labels(lab > 0, lab, ids),
                           "centroid_x": cx + x0, "centroid_y": cy + y0})
        for a in lead:
            df[f"centroid_{a.lower()}"] = float(at[a])
        for c in range(int(size.get("C", 1))):
            chan = channel(c, at) / np.float32(gain.get(c, 1.0))
            df[f"{how}_intensity_{c}"] = getattr(ndimage, how)(chan, lab, ids)
        sides = ((lab[0], y0 > 0), (lab[-1], y1 < size["Y"]), (lab[:, 0], x0 > 0), (lab[:, -1], x1 < size["X"]))
        cut = [side for side, inner in sides if inner]
        df["cut_by_region"] = np.isin(ids, np.concatenate(cut)) if cut else False
        rows.append(df)
    return pd.concat(rows, ignore_index=True) if rows else pd.DataFrame({"label": np.zeros(0, np.int64)})


def _table_notes(ipx, px) -> list:
    out = []
    if ipx.value_name != px.value_name:
        out.append(f"table: intensities are from image version {ipx.value_name!r}, as the run's measure step reads "
                   f"them (params['intensityValueName']), not from the segmented {px.value_name!r}")
    if dict(zip(ipx.axes, ipx[0].shape)).get("Z", 1) > 1:
        out.append("table: measured on one plane of a stack. A run measures whole cells, so intensities are "
                   "approximate, and size is `plane_area`, not the run's `area` (voxels of the whole cell): a gate on "
                   "`area` cannot be applied to this table")
    return out


def _notes(replies: list) -> list:
    """What the previews could not show or did not find, once each."""
    first, out = replies[0], []
    empty = sorted({r.get("noSignalWhy") or "blank" for r in replies if not r.get("hasSignal", True)})
    if empty:
        out.append(f"no image data in this region ({', '.join(empty)}) on {sum(not r.get('hasSignal', True) for r in replies)} "
                   f"of {len(replies)} timepoints: 0 cells there says nothing about the settings")
    if first.get("runSeams"):
        out.append(f"a run tiles at blockSize {first.get('blockSize')} and has a seam inside this region "
                   f"({first['runSeams']}); the preview does not, so cells on it may differ")
    if first.get("notPreviewed"):
        out.append(f"the run also does steps not previewed: {json.dumps(first['notPreviewed'])}")
    return out


def preview_task(image, fun_name: str, params: dict, bounds, name: str = "preview", measure: bool = False,
                 show: bool = True, *, project, scratch_dir) -> dict:
    """Run segmentation task `fun_name` on one region of `image` and show its labels in the viewer.

    `params` as run_task takes them; an omitted one takes the run's default, and `params["valueName"]` is
    the image version read (default "default"). `bounds` as `show_layer`'s, with Z one plane; T may be a
    range (one request per timepoint, ids unique across them). Normalised over the whole image, as the run
    is. Returns `{labels, axes, bounds, counts, notes, shown}`: `labels` the block over `bounds` with axes
    `axes`, `counts` the objects per timepoint, `shown` `show_layer`'s reply under `name` (None with
    `show=False`), plus with `measure=True` `table`: one row per object, in the columns
    `ImageView.gate_df` reads, measured with the run's measure settings (`intensityValueName`, `intensityMeasure`,
    `gaussianFilter`). On a stack that is one plane of each cell: its size is `plane_area`, never the run's `area`. Writes no segmentation: the labels are a scratch layer.
    """
    from cecelia.utils import slice_utils, zarr_utils   # zarr: only when asked
    if not str(fun_name).startswith("segment."):
        raise ValueError(f"{fun_name!r}: preview_task runs segmentation tasks (segment.*); any other runs on "
                         "the whole image, with run_task")
    if not _NAME.match(name or ""):
        raise ValueError(f"name {name!r}: letters, digits, '_' and '-' only")
    im = layers._image_of(project, image)
    params = dict(params or {})
    px = im.pixels(params.get("valueName") or "default")
    if not px.axes:
        raise ValueError(f"{im.name}: its image store names no axes, so a region cannot be placed on it")
    b = preview_bounds(bounds, px.axes, px[0].shape)
    axes, _, _ = layers.layer_geometry(px.axes, px[0].shape, b)   # refuses a bound outside the image
    mp = _measure_params(params)
    ipx = _measured_image(im, px, mp) if measure else None   # before the segmentation: a refusal costs nothing
    xy = {"X": list(b["X"]), "Y": list(b["Y"])}
    blocks, counts, replies, top = [], [], [], 0
    for t in (range(*b["T"]) if "T" in b else (None,)):
        r = _ask(im.client, {
            "projectUid": project.uid, "imageUid": im.uid, "funName": fun_name, "params": params,
            "valueName": f"scratch_{name}",   # names the preview store: not one the user's own preview writes
            "region": {"xy": xy, "z": b["Z"][0] if "Z" in b else None, "t": t, "ndisplay": 2},
            "zarrPath": px.path, "taskDir": str(im.task_dir)})
        store = next((lay["path"] for lay in r.get("layers") or [] if lay.get("kind") == "labels"), None)
        if store is None:
            raise RuntimeError(f"{fun_name}: the preview returned no labels")
        at = b if t is None else {**b, "T": (t, t + 1)}
        sl = slice_utils.crop_slice_tuple(len(axes), {a: i for i, a in enumerate(axes)}, at)
        block = np.array(zarr_utils.open_as_zarr(store, as_dask=False)[0][0][sl]).astype(np.uint32)
        counts.append(int(np.unique(block[block > 0]).size))
        block[block > 0] += np.uint32(top)
        top = max(top, int(block.max()))
        blocks.append(block)
        replies.append(r)
    block = np.concatenate(blocks, axis=axes.index("T")) if len(blocks) > 1 else blocks[0]
    out = {"labels": block, "axes": axes, "bounds": {a: list(v) for a, v in b.items()}, "counts": counts,
           "notes": _notes(replies), "shown": None}
    if measure:
        out["table"] = _region_table(ipx, block, axes, b, mp)
        out["notes"] += _table_notes(ipx, px)
    if show:
        out["shown"] = layers.show_layer(im, block, b, name=name, source=px, project=project,
                                         scratch_dir=scratch_dir)
    return out
