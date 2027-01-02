"""
Shared mesh helpers for the spatial MESH route (surface-based contact + aggregates), the counterpart
to the fast points (centroid) route — mostly used for live images where cell surfaces matter
(docs/todo/SPATIAL_REGIONS_PLAN.md, Decision 11). Meshes are built ON THE FLY from label submasks
(marching cubes) — never persisted (the legacy saveMeshes was dropped). trimesh is a bundled dep
(THIRD_PARTY.md); this mirrors the mesh building already in measure_utils._extended_3d_measures.

On a 2D label image a cell's surface is its OUTLINE (`Outline`): the surface search below only ever
reads a mesh's `vertices` (plus `centroid` / `extents` for the pre-filter), so contacts, aggregates and
enclosure run on 2D images unchanged.
"""
import numpy as np


def require_mesh_dims(n_spatial, task):
    """Raise unless the label store has 2 (y, x) or 3 (z, y, x) spatial axes. Called by the mesh
    runners BEFORE any read, so a store with an axis layout we cannot mesh fails up front rather than
    after reading each whole label frame into RAM."""
    if n_spatial not in (2, 3):
        raise ValueError(
            f"{task}: the mesh route needs a 2D (y, x) or 3D (z, y, x) label image, but this image "
            f"has {n_spatial} spatial axes")


class Outline:
    """A 2D cell's surface: its outline as points (µm), with the slice of the trimesh interface the
    surface search uses — `vertices`, `centroid` (bounding-box centre, so every vertex lies within
    `_radius` of it) and `extents`."""

    def __init__(self, vertices):
        self.vertices = np.asarray(vertices, dtype=float)
        lo, hi = self.vertices.min(axis=0), self.vertices.max(axis=0)
        self.centroid = (lo + hi) / 2
        self.extents = hi - lo


def _outline_points(submask):
    """Outline of a 2D mask in pixel units (row, col): the iso-0.5 contour of the zero-padded mask,
    which runs along the pixel edges — the 2D counterpart of marching-cubes vertices on voxel faces.
    Every contour is kept (a cell with a hole has an inner surface too)."""
    from skimage.measure import find_contours

    padded = np.pad(submask.astype(np.uint8), 1)
    return np.concatenate(find_contours(padded, 0.5)) - 1.0


def build_label_meshes(vol, labels, phys, min_voxels=None, origin=None):
    """Build a physical-scaled surface per label: a trimesh via marching cubes in 3D, an `Outline` in 2D.

    `vol`: 3D (z, y, x) or 2D (y, x) label image (int); `labels`: label ids to build; `phys`: µm per
    voxel along the same axes. Returns `{label: mesh}` in the full-image physical frame (vertices offset
    by the submask origin, then scaled). Cells with < `min_voxels` voxels or that fail meshing are
    skipped — default 8 in 3D (marching cubes on fewer is degenerate), 1 in 2D (an outline exists for
    any pixel set, and a speck of a few pixels is often the very object being placed). Uses
    `scipy.ndimage.find_objects` so each cell is meshed from its own bounding box, not the whole image.
    `origin` (z0, y0, x0) / (y0, x0) is where `vol` sits in a larger image, for a crop."""
    from scipy import ndimage

    flat = vol.ndim == 2
    if min_voxels is None:
        min_voxels = 1 if flat else 8
    phys = np.asarray(phys, dtype=float)
    wanted = {int(l) for l in labels}
    objs = ndimage.find_objects(vol)          # objs[label-1] = tuple of slices, or None
    out = {}
    for i, sl in enumerate(objs):
        lb = i + 1
        if sl is None or lb not in wanted:
            continue
        submask = vol[sl] == lb
        if submask.sum() < min_voxels:
            continue
        start = np.array([s.start for s in sl], dtype=float)       # (z0,) y0, x0
        if origin is not None:
            start = start + np.asarray(origin, dtype=float)
        if flat:
            out[lb] = Outline((_outline_points(submask) + start) * phys[-2:])
            continue
        import trimesh
        try:
            m = trimesh.voxel.ops.matrix_to_marching_cubes(submask)
            if not m.is_watertight:
                m.fill_holes()
        except Exception:
            continue
        m.vertices = (m.vertices + start) * phys[: m.vertices.shape[1]]
        out[lb] = m
    return out


def _radius(m):
    return 0.5 * float(np.linalg.norm(m.extents))          # half the bbox diagonal (bounding radius)


def _surface_distance(ma, mb):
    """Min surface-to-surface distance (µm) as the nearest VERTEX pair of the two meshes. Marching-cubes
    vertices sit on every voxel face, so this is within half a voxel of the true surface gap (up to
    ~1 µm along a 2 µm z step) and ~0 when the meshes touch; a 2D `Outline` runs along the pixel edges,
    so the same holds per pixel. The same definition `nearest_surface`
    answers in bulk; a triangle-exact search cost minutes per frame on a dense image."""
    from scipy.spatial import cKDTree

    d, _ = cKDTree(mb.vertices).query(ma.vertices, k=1)
    return float(d.min())


def _nearest_other(m, tree, owner, b_labels, own):
    """`nearest_surface` of one mesh to the B vertices that are not its own (``owner`` ≠ ``own``). Its own
    vertices are the nearest to it, so the search runs from the others: those within a growing distance of
    its bounding sphere, until the nearest found is no further than that distance."""
    from scipy.spatial import cKDTree

    centre = (m.vertices.min(axis=0) + m.vertices.max(axis=0)) / 2
    radius = float(np.linalg.norm(m.vertices - centre, axis=1).max())
    own_tree = cKDTree(m.vertices)
    for pad in (2.0, 10.0, _SURFACE_SEARCH_PAD):
        near = np.asarray(tree.query_ball_point(centre, radius + pad), dtype=np.int64)
        near = np.sort(near[owner[near] != own])
        if len(near):
            d, _ = own_tree.query(tree.data[near], k=1)
            j = int(np.argmin(d))
            if d[j] <= pad:
                return float(d[j]), b_labels[owner[near[j]]]
    return float("inf"), None


def nearest_surface(a_meshes, b_meshes, same_labels=False):
    """For each A mesh, the nearest B mesh surface distance (µm, `_surface_distance`'s vertex-pair
    definition) + that B's label. ONE KD-tree over every B vertex, queried with each A's vertices, so a
    frame is a bulk lookup rather than a mesh-pair search. A with no B vertex within
    `_SURFACE_SEARCH_PAD` µm reads `(inf, None)`. ``same_labels``: A and B are one segmentation, so an A
    label that is also a B label is the same cell, and gets its nearest OTHER one. Returns `{a_label: (min_dist_µm, b_label|None)}`."""
    from scipy.spatial import cKDTree

    if not a_meshes or not b_meshes:
        return {lb: (float("inf"), None) for lb in a_meshes}
    b_labels = list(b_meshes.keys())
    verts = np.concatenate([b_meshes[l].vertices for l in b_labels])
    owner = np.repeat(np.arange(len(b_labels)), [len(b_meshes[l].vertices) for l in b_labels])
    tree = cKDTree(verts)
    out = {}
    index_of = {l: i for i, l in enumerate(b_labels)} if same_labels else {}
    for lb, m in a_meshes.items():
        if lb in index_of:
            out[lb] = _nearest_other(m, tree, owner, b_labels, index_of[lb])
            continue
        d, i = tree.query(m.vertices, k=1, distance_upper_bound=_SURFACE_SEARCH_PAD)
        j = int(np.argmin(d))
        out[lb] = (float(d[j]), b_labels[owner[i[j]]]) if np.isfinite(d[j]) else (float("inf"), None)
    return out


def nearest_surface_per_target(a_meshes, b_meshes, targets, a_vol=None, b_vol=None, same_labels=False):
    """`nearest_surface` once per target population: `targets` is `[(name, {b_label, ...}), ...]`,
    each searched only among its own B meshes (one contact column set per target, #1734). B is
    meshed once by the caller and split here. Returns `{name: {a_label: (min_dist_µm, b_label|None)}}`.

    Given the label images (`a_vol`, `b_vol`, A and B from different segmentations), an A cell that
    OVERLAPS the target's B cells is placed on the one it overlaps most, at distance 0
    (`overlap_hosts`). Surfaces alone cannot see this: a speck lying inside a nucleus has its outline
    inside the nucleus' outline, so the nearest surface can belong to the neighbouring nucleus.
    ``same_labels`` = A and B are one segmentation (`nearest_surface`)."""
    out = {}
    for name, labs in targets:
        nearest = nearest_surface(a_meshes, {bl: m for bl, m in b_meshes.items() if bl in labs},
                                  same_labels=same_labels)
        if a_vol is not None and b_vol is not None:
            # only B cells with a surface: one too small to mesh is no contact partner of a NEAR A
            # cell either, so it must not become one of an overlapping A cell
            meshed_b = [bl for bl in labs if bl in b_meshes]
            for al, bl in overlap_hosts(a_vol, a_meshes.keys(), b_vol, meshed_b).items():
                nearest[al] = (0.0, bl)
        out[name] = nearest
    return out


def _overlaps(a_vol, a_labels, b_vol, b_labels):
    """`[(a_label, b_label, n_voxels)]`, sorted, of every listed A and B cell that share voxels."""
    wanted_a = np.fromiter((int(l) for l in a_labels), dtype=np.int64)
    wanted_b = np.fromiter((int(l) for l in b_labels), dtype=np.int64)
    both = (a_vol > 0) & (b_vol > 0)
    a, b = a_vol[both].astype(np.int64), b_vol[both].astype(np.int64)
    keep = np.isin(a, wanted_a) & np.isin(b, wanted_b)
    if not keep.any():
        return []
    pairs, counts = np.unique(np.stack([a[keep], b[keep]], axis=1), axis=0, return_counts=True)
    return [(al, bl, n) for (al, bl), n in zip(pairs.tolist(), counts.tolist())]


def overlap_hosts(a_vol, a_labels, b_vol, b_labels):
    """`{a_label: b_label}` for each listed A cell whose voxels overlap any listed B cell: the B covering
    most of its voxels (ties → the lower B label). A and B are label images of the same shape."""
    out, best = {}, {}
    for al, bl, n in _overlaps(a_vol, a_labels, b_vol, b_labels):   # sorted by (a, b): first max wins ties
        if n > best.get(al, 0):
            best[al], out[al] = n, bl
    return out


def surfaces_in_range(a_meshes, b_meshes, nearest, max_dist, a_vol=None, b_vol=None, same_labels=False):
    """`{(a_label, b_label)}` for EVERY B cell each A cell is in contact with: surfaces within ``max_dist`` µm
    (`_surface_distance`'s definition) or, given the label images, shared voxels. ``nearest`` is
    `nearest_surface_per_target`'s answer for these B meshes: an A cell whose nearest is out of range has none, and
    the nearest itself is always in. ``same_labels`` as in `nearest_surface`."""
    from scipy.spatial import cKDTree

    touching = {al: bl for al, (d, bl) in nearest.items() if bl is not None and d <= max_dist}
    out = set(touching.items())
    if not touching:
        return out
    if a_vol is not None and b_vol is not None:
        out |= {(al, bl) for al, bl, _ in _overlaps(a_vol, touching, b_vol, b_meshes)}
    b_labels = list(b_meshes)
    lo = np.array([b_meshes[bl].vertices.min(axis=0) for bl in b_labels])
    hi = np.array([b_meshes[bl].vertices.max(axis=0) for bl in b_labels])
    trees = {}
    for al in touching:
        va = a_meshes[al].vertices
        # boxes further apart than max_dist hold no vertex pair within it
        gap = np.maximum(0, np.maximum(lo - va.max(axis=0), va.min(axis=0) - hi))
        for i in np.flatnonzero(np.linalg.norm(gap, axis=1) <= max_dist * (1 + 1e-9)):
            bl = b_labels[i]
            if (al, bl) in out or (same_labels and al == bl):
                continue
            if i not in trees:
                trees[i] = cKDTree(b_meshes[bl].vertices)
            if trees[i].query(va, k=1)[0].min() <= max_dist:
                out.add((al, bl))
    return out


# how far to look for the nearest surface (µm): a near-but-not-touching neighbour is still found for
# the min_distance readout, not just contacts; beyond it reads as none.
_SURFACE_SEARCH_PAD = 50.0


def mesh_proximity_edges(meshes, max_dist):
    """Undirected edges between meshes whose SURFACE distance ≤ max_dist. Candidate pairs pre-filtered
    by centroid KDTree (Decision 11), so O(edges) not O(N²). Returns list of (labelA, labelB)."""
    from scipy.spatial import cKDTree

    labels = list(meshes.keys())
    if len(labels) < 2:
        return []
    cent = np.array([meshes[l].centroid for l in labels])
    rad = {l: _radius(meshes[l]) for l in labels}
    max_rad = max(rad.values())
    tree = cKDTree(cent)
    edges = []
    for i, li in enumerate(labels):
        reach = max_dist + rad[li] + max_rad
        for j in tree.query_ball_point(cent[i], reach):
            if j <= i:
                continue
            if _surface_distance(meshes[li], meshes[labels[j]]) <= max_dist:
                edges.append((li, labels[j]))
    return edges


def mesh_aggregates(meshes, max_dist, min_cells):
    """Aggregate ids by mesh-proximity connected components: cells whose meshes are within `max_dist`
    (surface) are linked; a component with ≥ `min_cells` meshes is an aggregate (legacy
    cellClustersMeshes). Returns `{label: aggregate_id}` (0 = not aggregated). Union-find, no extra deps."""
    labels = list(meshes.keys())
    parent = {l: l for l in labels}

    def find(x):
        while parent[x] != x:
            parent[x] = parent[parent[x]]
            x = parent[x]
        return x

    for a, b in mesh_proximity_edges(meshes, max_dist):
        parent[find(a)] = find(b)

    comps = {}
    for l in labels:
        comps.setdefault(find(l), []).append(l)
    out = {l: 0 for l in labels}
    aid = 0
    for members in comps.values():
        if len(members) >= min_cells:
            aid += 1
            for m in members:
                out[m] = aid
    return out


# ── Enclosure: how much of an A cell is wrapped by a B cell, and how many B cells an A cell wraps ───
# Measured on the LABEL voxels the meshes come from: the share of a thin shell around the object that
# lies on the host. An engulfed fragment sits in a vacuole that is open in some planes, or spills past
# it, so "inside a sealed hole" almost never holds on real segmentations; the share of its surroundings
# that is host does, and stays a measure (0–1) rather than a verdict.

ENCLOSURE_SHELL = 2          # voxels (pixels in 2D): the shell grown round the object
ENCLOSED_FRAC = 0.5          # a host wraps an object when this much of its shell is that host


def _shells(vol, labels, shell):
    """`{label: (slices, ring mask)}` per listed object in `vol`: the `shell`-voxel ring round it (3D
    dilation minus the object — 2D on a 2D image), inside its bounding box grown by `shell`."""
    from scipy import ndimage

    wanted = {int(l) for l in labels}
    out = {}
    for i, sl in enumerate(ndimage.find_objects(vol)):
        if sl is None or i + 1 not in wanted:
            continue
        box = tuple(slice(max(0, s.start - shell), min(n, s.stop + shell)) for s, n in zip(sl, vol.shape))
        obj = vol[box] == i + 1
        ring = ndimage.binary_dilation(obj, iterations=shell) & ~obj
        if ring.any():
            out[i + 1] = (box, ring)
    return out


def enclosure_per_target(a_vol, a_labels, b_vol, targets, shell=ENCLOSURE_SHELL, frac=ENCLOSED_FRAC):
    """Per target: how enclosed each A cell is by that target's B cells, and how many of them each A wraps.

    `targets` is `[(name, {b_label, ...}), ...]` as for `nearest_surface_per_target`. `enclosed[a]` =
    the share (0–1) of A's `shell`-voxel ring lying on the target's B labels in `b_vol`; `holds[a]` =
    how many of the target's B cells have ≥ `frac` of THEIR ring on A. A and B may be the same label
    image (one segmentation gated twice). Returns `{name: (enclosed {a: float}, holds {a: int})}` over
    the A labels present in `a_vol`."""
    b_all = set().union(*(labs for _, labs in targets)) if targets else set()
    a_rings = _shells(a_vol, a_labels, shell)
    present = {int(l) for l in np.unique(a_vol)} & {int(l) for l in a_labels}
    # which A label wraps each B (≥ frac of B's ring on one A)
    wrapped_by = {}
    for b, (box, ring) in _shells(b_vol, b_all, shell).items():
        under = a_vol[box][ring].astype(np.int64)
        labs, cnt = np.unique(under[under > 0], return_counts=True)
        if len(labs):
            k = int(np.argmax(cnt))
            if cnt[k] >= frac * ring.sum() and int(labs[k]) in present:
                wrapped_by[b] = int(labs[k])
    out = {}
    for name, labs in targets:
        ids = np.fromiter((int(l) for l in labs), dtype=np.int64)
        enclosed = {a: 0.0 for a in present}
        for a, (box, ring) in a_rings.items():
            enclosed[a] = float(np.isin(b_vol[box][ring], ids).mean())
        holds = {a: 0 for a in present}
        for b, a in wrapped_by.items():
            if b in labs:
                holds[a] += 1
        out[name] = (enclosed, holds)
    return out
