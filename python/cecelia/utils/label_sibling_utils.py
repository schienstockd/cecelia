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

numpy + scipy only, so the correction runner stays free of skimage.
"""

import numpy as np
from scipy import ndimage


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
