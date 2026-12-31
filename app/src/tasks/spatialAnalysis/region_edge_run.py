"""
spatialAnalysis.regionEdge (image-scope) — Python runner.

Every cell's distance to a region's boundary, and whether it is inside, with the region's shape drawn
from its own cells' centroids (`cecelia.utils.region_edge_utils`). Per frame on a timecourse; in 3D on
a stack (the boundary LINES are drawn per plane, from the 3D shape at that plane's depth).

Params (built in `regionEdge.jl`): imPath, propsPath, regionLabels (null = every cell — the tissue),
physicalSizes [sz,sy,sx] µm, closeRadius µm, fillHoles, distCol, insideCol (null = not written),
pieceCol, edgePath (the boundary file), maskPath (the shape file), qcOutPath.

A frame's border is that of the part of the canvas that holds image (`zarr_utils.read_valid_box`): where
the padding of a drift-corrected movie starts is no edge, and no cell of the grid there has a distance.

The boundary file (`{image}/regionEdges/<segmentation>/<name>.json`): `{closeRadius, step, fillHoles, lines}`, each
line `{t, plane, x, y}` in NATIVE PIXELS — the same space the centroids are stored in, scaled to µm by
the Julia reader on the way out (`region_edge_lines.jl`). `t` -1 on a still image, `plane` 0 in 2D.

The shape file (`regionEdges/<segmentation>/<name>.h5`, `img_region_edge_mask_path`): the grid the distances
were measured on, one entry per frame, for what needs the AREA around the edge (density per band):
`t` (F), `inside` (F × grid, uint8), `signed` (F × grid, float32 µm, negative inside, NaN with no
boundary in view), `piece` (F × grid, int32, `edge_fields`) and `box` (F × axis × 2, the µm from–to of the
frame's image on the canvas). Attributes `step` (µm per grid cell,
cell `i` covering `[i·step, (i+1)·step)` from the image origin), `axes` (e.g. `["y","x"]`), `extent`
(the image's µm per axis; the grid's cells nearest the far side reach past it — the last one starts at
or beyond it — so an area clips every cell to it), `extentFromImage` (false when the image store could
not be read: `extent` is then the cells' own extent plus twice the radius, not the frame), `closeRadius`,
`fillHoles`, `wholeTissue` (the region was every cell — a tissue outline — not a population). Piece numbers are per frame: piece 1 at one time point is not piece 1 at
the next.
"""

import contextlib

import numpy as np
import pandas as pd

# `cecelia.*` resolves via PYTHONPATH=python/, set by the Julia launcher (app/src/py_runner.jl::run_py).
import cecelia.utils.zarr_utils as zarr_utils
import cecelia.utils.script_utils as script_utils
import cecelia.utils.region_edge_utils as reu
from cecelia.utils.label_props_utils import LabelPropsView, scale_centroids
from cecelia.utils.atomic_io import atomic_path, write_json_atomic


@contextlib.contextmanager
def _shape_file(path, frame_ids, grid, step, axes, extent, extent_from_image, close_um, fill_holes, whole):
    """The shape file (module docstring), filled one frame at a time — a long movie's grids are never all
    in memory. Yields ``put(i, mask, fields, window, box)``, mask and fields on that `frame_window`; the
    file appears only when the run gets through every frame (`atomic_path`). ``path`` None = not written."""
    if not path:
        yield lambda *_: None
        return
    import h5py   # H5AD-OK: a plain HDF5 grid (the region's shape), not a cell table
    with atomic_path(path) as tmp, h5py.File(tmp, "w") as f:
        n, chunks = len(frame_ids), (1,) + tuple(grid)
        f.create_dataset("t", data=np.asarray(frame_ids, np.int64), compression="gzip")
        for name, dt in (("inside", np.uint8), ("signed", np.float32), ("piece", np.int32)):
            f.create_dataset(name, shape=(n,) + tuple(grid), dtype=dt, chunks=chunks, compression="gzip")
        f.create_dataset("box", shape=(n, len(axes), 2), dtype=np.float64, compression="gzip")
        f.attrs["step"] = float(step)
        f.attrs["axes"] = list(axes)
        f.attrs["extent"] = [float(e) for e in extent]
        f.attrs["extentFromImage"] = bool(extent_from_image)
        f.attrs["closeRadius"] = float(close_um)
        f.attrs["fillHoles"] = bool(fill_holes)
        f.attrs["wholeTissue"] = bool(whole)

        def put(i, mask, fields, window, box):
            for name, part, empty in (("inside", mask, 0), ("signed", fields[0], np.nan), ("piece", fields[1], 0)):
                full = np.full(grid, empty, dtype=f[name].dtype)
                full[window] = part
                f[name][i] = full
            f["box"][i] = box if box is not None else [(0.0, e) for e in extent]
        yield put


def _frame_extent(im_path, axes_zyx, sizes, coords_px, close_um, log):
    """``(extent_um, n_px, from_image)`` per centroid axis (``axes_zyx`` e.g. ``['y','x']``) from the image's level-0
    shape. Without a readable image store the frame is unknown: the cells' own extent plus twice the
    radius stands in, so on the far sides the region's edge counts even where it runs off the image. The
    near sides are still the image's own origin."""
    size_of = {"z": sizes[0], "y": sizes[1], "x": sizes[2]}
    try:
        shape = zarr_utils.open_as_zarr(im_path)[0][0].shape
        names = [a.lower() for a in (zarr_utils.read_axes(im_path) or [])]
        n_px = {a: int(shape[names.index(a)]) for a in axes_zyx}
        from_image = True
    except Exception as e:          # noqa: BLE001 — any unreadable store means "frame unknown"
        log.log(f"[WARN] regionEdge: image store unreadable ({e}); the far image borders are not known, so edges there count")
        from_image = False
        n_px = {a: int(np.ceil(np.nanmax(coords_px[:, k]) + 2 * close_um / size_of[a])) + 1 for k, a in enumerate(axes_zyx)}
    return [n_px[a] * size_of[a] for a in axes_zyx], n_px, from_image


def _lines_for_frame(mask, step, axes, n_px, sizes, t, window, box):
    """Boundary lines of one frame's shape (on its `frame_window`), native pixels of the canvas. A 3D shape
    is cut at every plane that holds image."""
    sz, sy, sx = sizes
    planes = [(0, mask)]
    if "z" in axes:
        lo, hi = (0, n_px["z"]) if box is None else (int(round(v / sz)) for v in box[0])
        planes = [(k, mask[min(int(np.floor(k * sz / step)) - window[0].start, mask.shape[0] - 1)]) for k in range(lo, hi)]
    y0, x0 = reu.window_origin(window, step)[-2:]
    return [{"t": t, "plane": k, "y": ((c[:, 0] + y0) / sy).round(2).tolist(), "x": ((c[:, 1] + x0) / sx).round(2).tolist()}
            for k, plane in planes for c in reu.edge_contours(plane, step)]


def run(params):
    log = script_utils.get_logfile_utils(params)
    sizes = [float(v) for v in script_utils.get_param(params, "physicalSizes", default=[1.0, 1.0, 1.0])]
    close_um = float(script_utils.get_param(params, "closeRadius", default=75.0))
    fill_holes = bool(script_utils.get_param(params, "fillHoles", default=True))   # resolved Julia-side
    region_labels = script_utils.get_param(params, "regionLabels", default=None)
    dist_col = params["distCol"]
    inside_col = script_utils.get_param(params, "insideCol", default=None)
    piece_col = script_utils.get_param(params, "pieceCol", default=None)

    view = LabelPropsView(params["propsPath"]).only_centroid_cols()
    d = view.as_df(); ccols = view.centroid_columns(order=["z", "y", "x"]); tcols = view.temporal_columns(); view.close()
    if d.shape[0] == 0:
        log.log("[ERROR] regionEdge: the segmentation has no cells")
        return
    axes = [c.split("_")[1] for c in ccols]
    extent, n_px, extent_from_image = _frame_extent(params["imPath"], axes, sizes, d[ccols].to_numpy(dtype=np.float64), close_um, log)
    if "z" in axes and n_px["z"] <= 1:          # a single plane stored with a z centroid: draw it in 2D
        ccols, axes = ccols[1:], axes[1:]
        extent = extent[1:]
        n_px.pop("z")
    coords = scale_centroids(d, sizes)[ccols].to_numpy(dtype=np.float64)
    labels = d["label"].to_numpy(dtype=np.int64)
    in_region = np.ones(len(labels), bool) if region_labels is None else np.isin(labels, np.asarray(region_labels, dtype=np.int64))
    frames = d[tcols[0]].to_numpy() if tcols and tcols[0] in d.columns else np.full(len(labels), -1.0)
    frame_ids = sorted(set(np.where(np.isfinite(frames), frames, -1).astype(int).tolist()))

    dist = np.full(len(labels), np.nan)
    inside = np.zeros(len(labels), bool)
    piece = np.zeros(len(labels), np.int32)
    lines, pieces, small, snaps, step = [], [], [], [], reu.grid_step(close_um)
    with _shape_file(params.get("maskPath"), frame_ids, reu.grid_shape(extent, step), step, axes, extent,
                     extent_from_image, close_um, fill_holes, region_labels is None) as put:
        for i, t in enumerate(frame_ids):
            here = np.where(np.isfinite(frames), frames, -1).astype(int) == t
            valid = zarr_utils.read_valid_box(params["imPath"], timepoint=t if t >= 0 else None) if extent_from_image else None
            box = reu.image_box_um(valid, axes, n_px, sizes)
            window = reu.frame_window(box, extent, step)
            local = coords - reu.window_origin(window, step)
            mask, step, snap_um = reu.region_shape(local[here & in_region], extent, close_um, fill_holes, window,
                                                   others_um=local[here & ~in_region], box_um=box)
            f = reu.edge_fields(mask, step)
            ins, dd = reu.edge_distances(mask, step, local[here], fields=f)
            inside[here] = ins; dist[here] = dd
            piece[here] = reu.sample_grid(f[1], step, local[here])
            put(i, mask, f, window, box)
            snaps.append(snap_um)
            pieces.append(reu.n_pieces(mask))
            small.append(reu.frac_in_small_pieces(mask, step, local[here & in_region]))
            lines.extend(_lines_for_frame(mask, step, axes, n_px, sizes, t if tcols else -1, window, box))
            print(f"[PROGRESS] {i + 1}/{len(frame_ids)}", flush=True)

    cols = {"label": labels, dist_col: dist}
    if inside_col:
        cols[inside_col] = inside.astype(float)
    if piece_col:
        # 0 = the shape is empty that frame: no piece (NaN, as a distance with no boundary is)
        cols[piece_col] = np.where(piece > 0, piece, np.nan)
    LabelPropsView(params["propsPath"]).add_obs(pd.DataFrame(cols)).save()
    write_json_atomic(params["edgePath"], {
        "closeRadius": close_um, "step": step, "fillHoles": fill_holes, "axes": axes, "lines": lines})

    n_region = int(in_region.sum())
    qc = {"nCells": int(len(labels)), "nRegionCells": n_region,
          "fracInside": float(inside.mean()) if len(labels) else 0.0,
          "fracNoBoundary": float(np.isnan(dist).mean()) if len(labels) else 0.0,
          "maxPieces": int(max(pieces, default=0)), "fracInSmallPieces": float(max(small, default=0.0)), "medianDist": float(np.nanmedian(dist)) if np.isfinite(dist).any() else None,
          "nLines": len(lines)}
    log.log(f">> regionEdge: {n_region} region cells, {qc['nCells']} cells measured, "
            f"{round(qc['fracInside'] * 100)}% inside, {qc['maxPieces']} piece(s), {len(lines)} boundary line(s)")
    lo, hi = (round(max(v, step)) for v in (min(snaps), max(snaps)))   # one grid step at least
    log.log(f">> regionEdge: gaps between the outline and the image border were closed up to "
            f"{lo if lo == hi else f'{lo} to {hi}'} µm wide")
    if params.get("qcOutPath"):
        write_json_atomic(params["qcOutPath"], qc)


def main():
    params = script_utils.script_params()
    if params is None:
        print("[ERROR] no --params file", flush=True)
        return
    run(params)


if __name__ == "__main__":
    main()
