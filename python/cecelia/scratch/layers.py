"""The kernel's side of the agent's scratch layers (docs/todo/SCRATCH_VIEWS_PLAN.md → S3).

`show_layer` writes a labels array the agent computed over a region into
`SCRATCH/layers/<imageUid>/labels/<name>.ome.zarr` with the task preview's writer
(`zarr_utils.write_region_levels`: full-image geometry, as many levels as the image, only the region's
chunks written) inside `zarr_utils.staged_store`, then announces it (`POST /api/viewer/scratch-layer`).
The open viewer draws it in the mask slot, marked ✦; only the user closes it. A second call under the
same name replaces it. Nothing here counts as a result.
"""

import re
from pathlib import Path

import numpy as np

LAYER_KINDS = ("labels",)            # S4 adds "image"
MAX_LAYER_BYTES = 1 << 30            # open decision 3, the plan's proposed cap (not measured)
_NAME = re.compile(r"^[A-Za-z0-9_.-]+$")


def layer_bounds(bounds) -> dict:
    """`{axis: (lo, hi)}` in level-0 px from either that form (axes T, Z, Y, X; a missing axis = all
    of it) or `get_viewer_screenshot`'s `region` (`{"xy": {"X": [lo, hi], "Y": [lo, hi]}, "z", "t"}`,
    which becomes one plane at one timepoint)."""
    if not isinstance(bounds, dict):
        raise ValueError("bounds: a dict {axis: (lo, hi)} in level-0 px, or a viewer region")
    if "xy" in bounds:
        xy = bounds["xy"]
        out = {"X": tuple(xy["X"]), "Y": tuple(xy["Y"])}
        if bounds.get("z") is not None:
            out["Z"] = (int(bounds["z"]), int(bounds["z"]) + 1)
        if bounds.get("t") is not None:
            out["T"] = (int(bounds["t"]), int(bounds["t"]) + 1)
        return {k: (int(v[0]), int(v[1])) for k, v in out.items()}
    out = {}
    for ax, b in bounds.items():
        a = str(ax).upper()
        if a not in ("T", "Z", "Y", "X"):
            raise ValueError(f"bounds: axis {ax!r} is not one of T, Z, Y, X")
        lo, hi = (int(b[0]), int(b[1]))
        out[a] = (lo, hi)
    return out


def layer_geometry(image_axes, image_shape, bounds: dict):
    """`(axes, full_shape, block_shape)` of a labels layer on an image of `image_axes` (upper-case,
    with C) / `image_shape` (level 0): the image's axes without C, and the block `bounds` covers.
    Raises ValueError naming a bound outside the image or an axis the image does not have."""
    axes = [a for a in image_axes if a != "C"]
    full = [int(n) for a, n in zip(image_axes, image_shape) if a != "C"]
    extra = sorted(set(bounds) - set(axes))
    if extra:
        raise ValueError(f"bounds: the image has no {', '.join(extra)} axis (its axes: {''.join(axes)})")
    block = []
    for a, n in zip(axes, full):
        lo, hi = bounds.get(a, (0, n))
        if not 0 <= lo < hi <= n:
            raise ValueError(f"bounds: {a} [{lo}, {hi}) is outside the image's 0..{n}")
        block.append(hi - lo)
    return axes, full, tuple(block)


def fit_block(array, block_shape) -> np.ndarray:
    """`array` as label ids of exactly `block_shape`: length-1 axes may be left out (a YX plane for a
    one-plane region), any other mismatch is refused. Ids are cast to uint32; a float, a negative or an
    id past 2^32 is refused rather than changed."""
    a = np.asarray(array)
    if a.dtype == bool:
        a = a.astype(np.uint32)
    if not np.issubdtype(a.dtype, np.integer):
        raise ValueError(f"labels must be integer ids (got {a.dtype}); label a mask with skimage.measure.label")
    if a.shape != tuple(block_shape):
        squeezed = tuple(n for n in block_shape if n != 1)
        if tuple(n for n in a.shape if n != 1) != squeezed:
            raise ValueError(f"array shape {a.shape} does not fit the bounds' {tuple(block_shape)}")
        a = a.reshape(block_shape)
    if a.size and (a.min() < 0 or int(a.max()) >= 2 ** 32):
        raise ValueError("label ids must be in 0..2^32-1")
    return a.astype(np.uint32, copy=False)


def _image_of(project, image):
    return project.image(image) if isinstance(image, str) else image


def show_layer(image, array, bounds, kind: str = "labels", name: str = "scratch", source=None, *,
               project, scratch_dir) -> dict:
    """Show `array` (label ids over `bounds`) on `image` in the user's open viewer.

    `image` an `ImageView` or its uid / name. `bounds` `{axis: (lo, hi)}` in level-0 px (a missing axis
    = all of it), or the `region` `get_viewer_screenshot` replies with. `source` the image version the
    layer's levels follow: a value name or a `.pixels()` handle; None = the version the image opens on,
    and the reply says which. Writes `SCRATCH/layers/<imageUid>/labels/<name>.ome.zarr` and replaces a
    layer of that name. Returns `{shown, image, kind, source, bounds, path}`.
    """
    from cecelia.utils import zarr_utils   # zarr: only when asked
    if kind not in LAYER_KINDS:
        raise ValueError(f"kind {kind!r}: one of {', '.join(LAYER_KINDS)}")
    if not _NAME.match(name or "") or name in (".", ".."):
        raise ValueError(f"name {name!r}: letters, digits, '.', '_' and '-' only")
    im = _image_of(project, image)
    vn = source.value_name if getattr(source, "kind", None) == "image" else source
    px = im.pixels(vn if isinstance(vn, str) else None)
    if not px.axes:
        raise ValueError(f"{im.name}: its image store names no axes, so a layer cannot be placed on it")
    b = layer_bounds(bounds)
    if "xy" in bounds:   # a viewer region names z and t whatever the image has
        b = {a: v for a, v in b.items() if a in px.axes}
    axes, full, block_shape = layer_geometry(px.axes, px[0].shape, b)
    block = fit_block(array, block_shape)
    if block.nbytes > MAX_LAYER_BYTES:
        raise ValueError(f"layer of {block.nbytes / 2**30:.1f} GiB is over the 1 GiB cap; show a smaller region")
    scratch = Path(scratch_dir)
    final = scratch / "layers" / im.uid / kind / f"{name}.ome.zarr"
    final.parent.mkdir(parents=True, exist_ok=True)
    with zarr_utils.staged_store(str(final)) as staging:
        zarr_utils.write_region_levels(staging, block, axes, full, b, px.path, kind)
    im.client.post_json("/api/viewer/scratch-layer", {
        "projectUid": project.uid, "imageUid": im.uid, "session": scratch.name, "kind": kind, "name": name,
        "valueName": px.value_name})
    return {"shown": name, "image": im.uid, "kind": kind, "source": px.value_name,
            "bounds": {a: list(v) for a, v in b.items()}, "path": str(final)}
