"""Morphology layer: a cell's shape as voxel masks, and painting a frame's labels.

Shapes: `ellipsoid` (round cells, tissue nuclei), `dendritic` (an ellipsoid body plus tapering processes)
and the 2D `soft_disc` of the migration preset (`soft_discs`). Each cell also has a nucleus (a smaller
ellipsoid at its centre) drawn into a separate map, from geometry, never from what survived painting: the
acceptance tests then check that no label covers another cell's nucleus (Decision 7).

A process is rasterised plane by plane so that it is one face-connected piece on any grid, however thin
or steep (`_process`). What can still fall apart (a process
cut by a cell parked on it) is dropped by `keep_one_component`, so the key's label is always one
face-connected component, and the pixels are rendered from that label.
"""
from __future__ import annotations

from dataclasses import dataclass, field

import numpy as np
from scipy import ndimage as ndi


@dataclass
class Cell:
    """One object of the scene. Positions are scene µm (z, y, x); `path` has one row per frame."""
    id: int
    cls: str
    shape: str
    radii_um: np.ndarray
    nucleus_scale: tuple[float, float]
    expr: dict[str, float]
    motility: str
    path: np.ndarray
    states: list[str] = field(default_factory=list)
    processes: list[np.ndarray] = field(default_factory=list)    # vectors from the centre, µm
    process_radius_um: float = 1.0
    group_scaled: bool = False


def _box(centre_vox, reach_vox, shape):
    lo = np.maximum(np.floor(centre_vox - reach_vox).astype(int), 0)
    hi = np.minimum(np.ceil(centre_vox + reach_vox).astype(int) + 1, shape)
    if np.any(hi <= lo):
        return None
    return tuple(slice(a, b) for a, b in zip(lo, hi))


def masks(cell: Cell, centre_um, voxel_um, shape) -> tuple | None:
    """(slices, body mask, nucleus mask) of `cell` centred at `centre_um`, or None when it is off the grid."""
    voxel = np.asarray(voxel_um, float)
    reach_um = np.asarray(cell.radii_um, float) + 0.5 * voxel
    if cell.processes:
        reach_um = reach_um + max(np.linalg.norm(v) for v in cell.processes) + cell.process_radius_um + voxel
    sl = _box(np.asarray(centre_um) / voxel, reach_um / voxel, shape)
    if sl is None:
        return None
    zz, yy, xx = np.ogrid[sl[0], sl[1], sl[2]]
    dz, dy, dx = zz * voxel[0] - centre_um[0], yy * voxel[1] - centre_um[1], xx * voxel[2] - centre_um[2]
    rz, ry, rx = cell.radii_um
    body = (dz / rz) ** 2 + (dy / ry) ** 2 + (dx / rx) ** 2 <= 1.0
    for v in cell.processes:
        body |= _process(sl, centre_um, v, cell.process_radius_um, voxel)
    nz, nxy = cell.nucleus_scale
    nuc = (dz / (rz * nz)) ** 2 + (dy / (ry * nxy)) ** 2 + (dx / (rx * nxy)) ** 2 <= 1.0
    return sl, body, nuc


def process_reach_um(rho: float, voxel_um) -> tuple[float, float]:
    """How far a rasterised process reaches from its centre line: (z, xy) µm. z: its nearest plane plus
    the bridging plane at a plane change, so up to one z step."""
    return float(voxel_um[0]), max(float(rho), _MIN_XY_RADIUS * float(voxel_um[1]))


# ≥ half the xy voxel diagonal (0.354 voxels): every disc holds a voxel centre and a run of them is
# 4-connected in its plane.
_MIN_XY_RADIUS = 0.75


def _process(sl, centre_um, v, rho: float, voxel) -> np.ndarray:
    """A process from the centre along `v` (µm), tapering to 40% of `rho`, as a mask over the box `sl`.
    Built to be one face-connected piece on any grid: each sample point paints an xy disc on its nearest
    z plane, and where the nearest plane changes the disc goes on both planes."""
    shape = tuple(x.stop - x.start for x in sl)
    lo = np.array([x.start for x in sl])
    L = float(np.linalg.norm(v))
    n = max(int(np.ceil(L / (0.25 * voxel[1]))), 2)
    f = np.linspace(0, 1, n)
    pts = np.asarray(centre_um, float) + f[:, None] * np.asarray(v, float)[None, :]
    r = np.maximum(rho * (1 - 0.6 * f), _MIN_XY_RADIUS * voxel[1])
    kz = np.rint(pts[:, 0] / voxel[0]).astype(int)
    planes = [kz] + [np.r_[kz[0], kz[:-1]]]                  # this sample's plane and the previous one's
    w = int(np.ceil(r.max() / voxel[1])) + 1
    oy, ox = np.mgrid[-w:w + 1, -w:w + 1]
    cy, cx = np.rint(pts[:, 1] / voxel[1]).astype(int), np.rint(pts[:, 2] / voxel[2]).astype(int)
    yy, xx = cy[:, None] + oy.ravel()[None], cx[:, None] + ox.ravel()[None]
    inside = (yy * voxel[1] - pts[:, 1:2]) ** 2 + (xx * voxel[2] - pts[:, 2:3]) ** 2 <= (r ** 2)[:, None]
    mask = np.zeros(shape, bool)
    for kk in planes:
        zz = np.broadcast_to(kk[:, None], yy.shape)
        idx = np.stack([zz[inside], yy[inside], xx[inside]]) - lo[:, None]
        ok = np.all((idx >= 0) & (idx < np.array(shape)[:, None]), axis=0)
        mask[tuple(idx[:, ok])] = True
    return mask


def keep_one_component(labels: np.ndarray, ids, centres_vox: dict) -> None:
    """In place: each id in `ids` keeps only the face-connected piece holding its centre (else its
    largest piece); the rest goes to background."""
    objs = ndi.find_objects(labels)
    for i in ids:
        if i > len(objs) or objs[i - 1] is None:
            continue
        sl = objs[i - 1]
        m = labels[sl] == i
        comp, n = ndi.label(m)
        if n <= 1:
            continue
        c = np.round(np.asarray(centres_vox.get(i, (-1, -1, -1)))).astype(int) - [s.start for s in sl]
        inside = all(0 <= c[k] < m.shape[k] for k in range(3))
        keep = comp[tuple(c)] if inside and comp[tuple(c)] else np.bincount(comp.ravel())[1:].argmax() + 1
        sub = labels[sl]
        sub[m & (comp != keep)] = 0


def paint_frame(cells: list[Cell], t: int, offset_um, voxel_um, shape) -> tuple[np.ndarray, np.ndarray]:
    """(labels, nuclei) for frame `t`, cells painted in list order (later ones win any overlap), each
    shifted by `offset_um` (the drift)."""
    labels = np.zeros(shape, np.uint16)
    nuclei = np.zeros(shape, np.uint16)
    centres, branched = {}, []
    for c in cells:
        p = c.path[t]
        if not np.all(np.isfinite(p)):
            continue
        centre = p + offset_um
        got = masks(c, centre, voxel_um, shape)
        if got is None:
            continue
        sl, body, nuc = got
        labels[sl][body] = c.id
        nuclei[sl][nuc] = c.id
        centres[c.id] = centre / np.asarray(voxel_um)
        if c.processes:
            branched.append(c.id)
    keep_one_component(labels, branched, centres)
    return labels, nuclei


def soft_discs(rows: list[dict], t_n: int, size: int, radius_px: float, amplitude: float,
               background: float) -> tuple[np.ndarray, np.ndarray]:
    """The migration preset's look: (signal T×Y×X float32, labels T×Y×X uint16, label = cell + 1); each
    cell a disc with a sigmoid edge, the label the disc's inside."""
    yy, xx = np.mgrid[0:size, 0:size].astype(np.float32)
    image = np.full((t_n, size, size), background, dtype=np.float32)
    labels = np.zeros((t_n, size, size), dtype=np.uint16)
    for r in rows:
        d = np.hypot(yy - r["y"], xx - r["x"])
        image[r["t"]] += r.get("amplitude", amplitude) / (1 + np.exp(np.minimum((d - radius_px) / 0.8, 50)))
        labels[r["t"]][d <= radius_px] = r["cell"] + 1
    return image, labels
