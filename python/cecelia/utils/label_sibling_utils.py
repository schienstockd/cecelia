"""
A segmentation's sibling label stores, carried onto corrected base ids.

A segmentation can register stores beside its base `<vn>.zarr` that carry the SAME cell ids
(docs/SEGMENTATION.md → *Label type convention*, *Halo*): a matched nucleus store (`<vn>_nuc.zarr`)
and a halo grown from the base (`<vn>_halo.zarr`). A label correction (merge / remove / split)
rewrites the base ids, so every sibling has to follow or the viewer draws rings around deleted cells
and Measure reads halo / nuc intensities under ids that no longer exist.

`carry_label_rewrite` derives what happened to each id from the base frame before and after the
correction, not from the op list, so any sequence of ops in one run is handled the same way:

- an id that became ONE id (unchanged, merged into another, removed → 0) is relabelled in place;
- an id that became SEVERAL (a split, maybe followed by an op on one of its parts) is divided:
  - a DERIVED store (the halo) gives each pixel the corrected id of the nearest pixel of the old
    cell. That is exactly what re-growing the halo from the corrected base gives
    (`skimage.segmentation.expand_labels` assigns each pixel the id of its nearest labelled pixel,
    and a correction never moves a labelled pixel, only renames it), so it needs no halo size;
  - a MATCHED store (a nucleus) goes whole to the part holding most of it — the coverage rule
    `match_nuclei_to_cells` matched it by, but without its `matchThreshold` gate (a split never
    unmatches a nucleus) and with a tie going to the smaller id, so it is not called here.

A DERIVED store's id that the old base does not hold is dropped: a halo is grown from the base, so
such a ring is a leftover (an earlier correction that rewrote the base only) and would otherwise join
whatever cell later takes the id. A matched store keeps such ids — an imported nucleus store with
matching off holds its own.

One difference from re-growing remains, on a REMOVE: the deleted cell's ring is dropped, but its
neighbours' rings are not grown into the space it held (that needs the halo size, which the store
does not record). A merge's two nuclei both take the merged id.
"""

import numpy as np
from scipy import ndimage

from cecelia.utils import zarr_utils
from cecelia.utils.segmentation_utils import halo_labels


def id_fates(old_base, new_base):
    """`(single, split)` for one frame: `single` maps each old id that became exactly one id
    (0 = removed) to it; `split` is the set of old ids now carrying several."""
    m = old_base > 0
    o = old_base[m].astype(np.uint64)
    n = new_base[m].astype(np.uint64)
    pairs = np.unique((o << np.uint64(32)) | n)
    po = (pairs >> np.uint64(32)).astype(np.int64)
    pn = (pairs & np.uint64(0xFFFFFFFF)).astype(np.int64)
    ids, counts = np.unique(po, return_counts=True)
    many = set(int(i) for i in ids[counts > 1])
    single = {int(a): int(b) for a, b in zip(po, pn) if int(a) not in many}
    return single, many


def _bbox(mask):
    """The bounding box of `mask` as a tuple of slices (one per axis)."""
    return tuple(slice(int(ix.min()), int(ix.max()) + 1) for ix in np.nonzero(mask))


def _majority(values):
    """The most common value of a 1-D int array (ties → the smallest), or None when empty."""
    if values.size == 0:
        return None
    u, c = np.unique(values, return_counts=True)
    return int(u[np.argmax(c)])


def carry_label_rewrite(old_base, new_base, sibling, derived):
    """`sibling` (one frame, same shape as the base) with its ids carried from `old_base` to
    `new_base`. `derived=True` for a store grown from the base (halo), False for a matched one
    (nucleus). Returns a new array. An id the old base does not hold is dropped from a derived store
    and left as it is in a matched one."""
    if sibling.shape != old_base.shape or old_base.shape != new_base.shape:
        raise ValueError(f'sibling {sibling.shape} and base {old_base.shape} / {new_base.shape} '
                         'frames differ in shape')
    single, split = id_fates(old_base, new_base)

    ids, inv = np.unique(sibling, return_inverse=True)
    mapped = ids.copy()
    held = set(single) | split
    for k, i in enumerate(ids.tolist()):
        if i in single:
            mapped[k] = single[i]
        elif derived and i != 0 and i not in held:
            mapped[k] = 0
    out = mapped[inv].reshape(sibling.shape).astype(sibling.dtype, copy=False)

    present = set(ids.tolist())
    for i in sorted(split & present):
        sib_i = sibling == i
        cell_i = old_base == i
        if derived:
            box = _bbox(sib_i | cell_i)
            # distance to the nearest pixel of the OLD cell; its corrected id is the pixel's id
            _, near = ndimage.distance_transform_edt(~cell_i[box], return_indices=True)
            corrected = new_base[box][tuple(near)]
            sub = out[box]
            sub[sib_i[box]] = corrected[sib_i[box]]
            out[box] = sub
        else:
            to = _majority(new_base[sib_i & cell_i])
            if to is None:
                to = _majority(new_base[cell_i])
            out[sib_i] = 0 if to is None else to
    return out


# ── A drawn edit (`segment.update_measures`): outlines move, so a store follows by where things are ──

def halo_growth(base, halo):
    """How ``halo`` was grown from ``base`` (one frame), read off its pixels: ``(radius_px, whole_cell)``.
    Growth stops at the radius, so the furthest halo pixel from its own cell lies on it, unless the cells are
    so crowded that no halo got that far: it is a lower bound. ``(0, False)`` when the frame holds no halo."""
    inside = base > 0
    if not inside.any():
        return 0, False
    whole = bool(((halo == base) & inside).any())
    ring = (halo > 0) & ~inside
    if not ring.any():
        return 0, whole
    dist, near = ndimage.distance_transform_edt(~inside, return_indices=True)
    own = ring & (base[tuple(near)] == halo)             # not a ring left behind by a removed cell
    return (int(np.ceil(dist[own].max())) if own.any() else 0), whole


def follow_halo(old_base, new_base, halo, radius_px, whole_cell):
    """``halo`` (one frame) after its cells went from ``old_base`` to ``new_base``: where growing them again
    gives something else than before, that; every other pixel as it was."""
    changed = old_base != new_base
    out = halo.copy()
    if not changed.any():
        return out
    # an edit reaches `radius` pixels, and the cells competing there lie another `radius` away
    pad = 2 * radius_px + 1
    box = tuple(slice(max(0, s.start - pad), s.stop + pad) for s in _bbox(changed))
    was, now = (halo_labels(b[box], radius_px, whole_cell) for b in (old_base, new_base))
    out[box] = np.where(was != now, now, out[box])
    return out


def follow_matched(old_base, new_base, sibling):
    """``sibling`` (one frame of a nucleus store) after its cells went from ``old_base`` to ``new_base``.

    Each nucleus under an edited pixel that belonged to the cell of its id stays with that cell while it lies
    in it more than in any other; else it goes to the cell holding at least half of it (`match_nuclei_to_cells`'
    default), or is removed. Two separate nuclei of one id (a merged cell) are decided one by one; a piece that
    lies beside its cell, on background, goes where the rest of that nucleus went. A nucleus under another
    cell's id is an import that wasn't matched, and is left alone.
    """
    out = sibling.copy()
    for i in np.unique(sibling[(old_base != new_base) & (sibling > 0)]).tolist():
        nucleus = sibling == i
        if _majority(old_base[nucleus & (old_base > 0)]) != i:
            continue
        box = _bbox(nucleus)
        parts, n = ndimage.label(nucleus[box], np.ones((3,) * sibling.ndim))
        beside, went = [], {}
        for k in range(1, n + 1):
            part = parts == k
            under, was = new_base[box][part], old_base[box][part]
            if not (under > 0).any() and not (was > 0).any():
                beside.append(part)
                continue
            home = i
            if (under != was).any():
                home = _majority(under[under > 0]) or 0
                if home != i and 2 * np.count_nonzero(under == home) < under.size:
                    home = 0
                out[box][part] = home
            went[home] = went.get(home, 0) + under.size
        for part in beside:
            out[box][part] = max(went, key=went.get)
    return out


def _stops_short(base, halo, reached, radius_px):
    """Does one frame show halos that end ``reached`` pixels from their cells with room up to ``radius_px``?
    Room = empty space beyond ``reached``. Space that is also empty within ``reached`` says nothing: it was
    not filled at any size (a cell removed there without its neighbours growing in), nor does a blank border."""
    held = (base > 0) | (halo > 0)
    if not held.any():
        return False
    box = _bbox(held)
    dist = ndimage.distance_transform_edt(base[box] == 0)
    empty = ~held[box] & (dist <= radius_px)
    parts, n = ndimage.label(empty, np.ones((3,) * base.ndim))
    return n > np.unique(parts[empty & (dist <= reached)]).size


def halo_settings(base, halo, axes, times, logged=None):
    """``(radius_px, whole_cell)`` to grow a halo store with, ``logged`` being what a run on record used.
    The store decides: a logged radius counts only while no halo reaches further and none stops short of it
    with room left (the pixel size was changed since, or another run made the mask). It is needed where the
    cells are too crowded to show their halo's size; with no run on record that size comes out too small.
    Looks at up to 8 of the edited timepoints and up to 8 of all."""
    def some(ts):
        return {ts[i] for i in np.linspace(0, len(ts) - 1, 8).astype(int)}

    frame = [zarr_utils.label_frames(a, axes, False)[1] for a in (base, halo)]
    looked = sorted(some(sorted(times)) | some(range(base.shape[axes.index('T')] if 'T' in axes else 1)))
    read = [halo_growth(*(f(t) for f in frame)) for t in looked]
    radius, whole = max(r for r, _ in read), any(w for _, w in read)
    if logged and not any((frame[0](t) > 0).any() for t in looked):
        return logged                                                   # no cell there to judge it by
    if not logged or radius >= logged[0]:
        return radius, whole
    if radius and any(_stops_short(*(f(t) for f in frame), radius, logged[0]) for t in looked):
        return radius, whole
    return logged[0], whole


def follow_siblings(old_base, new_base, levels, axes, times, halo=None):
    """Write one sibling store after an edit of its cells, in place: ``levels`` is its pyramid, ``old_base`` /
    ``new_base`` the level-0 cell masks, ``times`` the edited timepoints. ``halo`` = its `halo_settings`, or
    ``None`` for a nucleus store. Returns the ids whose pixels changed: neighbours too, as rings share the
    space between them."""
    frames = [zarr_utils.label_frames(a, axes, False)[1] for a in (old_base, new_base, levels[0])]
    ids = set()
    for t in times:
        old, new, was = (f(t) for f in frames)
        now = follow_halo(old, new, was, *halo) if halo else follow_matched(old, new, was)
        diff = was != now
        if not diff.any():
            continue
        ids.update(np.union1d(was[diff], now[diff]).tolist())
        box = _bbox(diff)
        bounds = {'T': (t, t + 1), **{a: (s.start, s.stop) for a, s in zip([a for a in axes if a != 'T'], box)}}
        block = now[box] if 'T' not in axes else np.expand_dims(now[box], axes.index('T'))
        for k, arr in enumerate(levels):
            _, region, part = zarr_utils.level_region(axes, levels[0].shape, bounds, 2 ** k)
            if block[part].size:
                arr[region] = block[part]
    return ids - {0}
