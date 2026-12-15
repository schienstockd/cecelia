"""The kernel's side of the agent's scratch layers (docs/todo/SCRATCH_VIEWS_PLAN.md → S3, S4).

`show_layer` writes an array the agent computed over a region into
`SCRATCH/layers/<imageUid>/<kind>/<name>.ome.zarr` with the task preview's writer
(`zarr_utils.write_region_levels`: full-image geometry, as many levels as the image, only the region's
chunks written) inside `zarr_utils.staged_store`, then announces it (`POST /api/viewer/scratch-layer`).
A `labels` layer is drawn in the mask slot; an `image` layer is one channel, drawn in place of the
source channel it names, as the AF preview's per-channel store is (channel-less, the source's dtype).
Both are marked ✦; only the user closes them. A second call under the same name and kind replaces it.
Nothing here counts as a result.
"""

import re
from pathlib import Path

import numpy as np

LAYER_KINDS = ("labels", "image")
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


def fit_image_block(array, block_shape, dtype) -> np.ndarray:
    """`array` as one channel's intensities of exactly `block_shape`, in the source image's `dtype`
    (the viewer's texture and shape guard read that many bytes per voxel). Length-1 axes may be left
    out, as for labels. Cast only when no value changes: a fraction, a negative into an unsigned type,
    a value past the type's range or a NaN is refused with how to fit it, never rounded or clipped
    here."""
    a = np.asarray(array)
    dt = np.dtype(dtype)
    if a.dtype == bool or not (np.issubdtype(a.dtype, np.number)):
        raise ValueError(f"an image layer is intensities (got {a.dtype})")
    if a.shape != tuple(block_shape):
        squeezed = tuple(n for n in block_shape if n != 1)
        if tuple(n for n in a.shape if n != 1) != squeezed:
            raise ValueError(f"array shape {a.shape} does not fit the bounds' {tuple(block_shape)} "
                             "(one channel: no C axis)")
        a = a.reshape(block_shape)
    if a.dtype == dt:
        return a
    with np.errstate(invalid="ignore", over="ignore"):
        out = a.astype(dt)
        same = np.array_equal(out.astype(a.dtype), a, equal_nan=np.issubdtype(dt, np.floating))
    if not same:
        if np.issubdtype(dt, np.integer):
            info = np.iinfo(dt)
            how = f"np.clip(np.rint(a), {info.min}, {info.max}).astype(np.{dt.name})"
        else:
            how = f"a.astype(np.{dt.name})"
        raise ValueError(f"the source channel is {dt.name} and these values do not fit it unchanged; "
                         f"scale them to its range and cast first, e.g. {how}")
    return out


def layer_channel(channel, names, n_channels: int) -> int:
    """The source channel an image layer replaces: an index (0-based) or a channel name, checked
    against the image's channels. Names compare case-insensitively and a name on two channels is
    refused, and so is an old 0-based `Ch<n>` placeholder matching only in case (the CHANNEL_NAMES_PLAN
    rule, as `label_props_utils._channel_name_to_raw` and `_legacy_placeholder_shift`)."""
    if isinstance(channel, str):
        from cecelia.utils.label_props_utils import _legacy_placeholder_shift   # anndata: only on a name
        hit = [i for i, n in enumerate(names) if str(n).lower() == channel.lower()]
        if not hit:
            raise ValueError(f"channel {channel!r} is not one of {', '.join(map(str, names)) or 'none'}")
        if len(hit) > 1:
            raise ValueError(f"channel {channel!r} names channels {', '.join(map(str, hit))}; pass the index")
        if _legacy_placeholder_shift(channel, str(names[hit[0]])):
            # the old 0-based `Ch<n>` spelling: a case-only match lands one channel off
            raise ValueError(f"channel {channel!r} matches {names[hit[0]]!r} (channel {hit[0]}) only in case; "
                             "pass the index or the name as listed")
        channel = hit[0]
    elif isinstance(channel, (bool, np.bool_)) or not isinstance(channel, (int, np.integer)):
        raise ValueError(f"channel {channel!r}: a channel index or name")
    if not 0 <= int(channel) < n_channels:
        raise ValueError(f"channel {int(channel)} is outside the image's 0..{n_channels - 1}")
    return int(channel)


def _image_of(project, image):
    return project.image(image) if isinstance(image, str) else image


def show_layer(image, array, bounds, kind: str = "labels", name: str = "scratch", source=None,
               channel=None, *, project, scratch_dir) -> dict:
    """Show `array` over `bounds` on `image` in the user's open viewer.

    `kind="labels"`: label ids, drawn in the mask slot. `kind="image"`: one channel's intensities
    (no C axis), drawn in place of source channel `channel` (an index or a channel name; required for
    an image, refused for labels), in the source's dtype — values that do not fit it unchanged are
    refused. `image` an `ImageView` or its uid / name. `bounds` `{axis: (lo, hi)}` in level-0 px (a
    missing axis = all of it), or the `region` `get_viewer_screenshot` replies with. `source` the image
    version the layer's levels follow: a value name or a `.pixels()` handle; None = the version the
    image opens on, and the reply says which. Writes `SCRATCH/layers/<imageUid>/<kind>/<name>.ome.zarr`
    and replaces a layer of that name and kind. Returns `{shown, image, kind, source, bounds, path}`,
    plus `channel` for an image.
    """
    from cecelia.utils import zarr_utils   # zarr: only when asked
    if kind not in LAYER_KINDS:
        raise ValueError(f"kind {kind!r}: one of {', '.join(LAYER_KINDS)}")
    if kind == "labels" and channel is not None:
        raise ValueError("channel is for kind='image' (the channel it replaces); a labels layer has none")
    if kind == "image" and channel is None:
        raise ValueError("kind='image' needs channel: the source channel (index or name) it is shown in place of")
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
    ch = None
    if kind == "image":
        # one channel-less store per layer, as the AF preview's per-channel store: the slab swaps it in
        # for that one channel, so its geometry is the image's without C and its dtype the image's
        n_c = int(px[0].shape[px.axes.index("C")]) if "C" in px.axes else 1
        ch = layer_channel(channel, list(im.channel_names), n_c)
        block = fit_image_block(array, block_shape, px[0].dtype)
    else:
        block = fit_block(array, block_shape)
    if block.nbytes > MAX_LAYER_BYTES:
        raise ValueError(f"layer of {block.nbytes / 2**30:.1f} GiB is over the 1 GiB cap; show a smaller region")
    scratch = Path(scratch_dir)
    final = scratch / "layers" / im.uid / kind / f"{name}.ome.zarr"
    final.parent.mkdir(parents=True, exist_ok=True)
    with zarr_utils.staged_store(str(final)) as staging:
        zarr_utils.write_region_levels(staging, block, axes, full, b, px.path, kind)
    body = {"projectUid": project.uid, "imageUid": im.uid, "session": scratch.name, "kind": kind,
            "name": name, "valueName": px.value_name}
    if ch is not None:
        body["channel"] = ch
    # the timepoints and planes written: the viewer draws the layer only on those, and the source
    # (or the ticked mask) everywhere else — never a whole channel of zeros on frames not computed
    for a, n in zip(axes, full):
        if a in ("T", "Z"):
            body[a.lower()] = list(b.get(a, (0, n)))
    im.client.post_json("/api/viewer/scratch-layer", body)
    out = {"shown": name, "image": im.uid, "kind": kind, "source": px.value_name,
           "bounds": {a: list(v) for a, v in b.items()}, "path": str(final)}
    if ch is not None:
        out["channel"] = ch
    return out
