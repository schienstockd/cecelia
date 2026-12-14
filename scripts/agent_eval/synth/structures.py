"""Structures layer: static extracellular structures. Collagen fibres for now: smooth random polylines in
scene µm, rasterised per frame at that frame's drift so they move with the tissue."""
from __future__ import annotations

import numpy as np
from scipy import ndimage as ndi


def fibre_points(n: int, steps: int, step_um: float, lo_um, hi_um, rng) -> np.ndarray:
    """(N, 3) points along `n` fibres, scene µm (z, y, x)."""
    pts = []
    for _ in range(n):
        p = rng.uniform(lo_um, hi_um)
        d = rng.standard_normal(3) * [0.15, 1, 1]
        d /= np.linalg.norm(d)
        for _ in range(steps):
            d += rng.standard_normal(3) * [0.01, 0.05, 0.05]
            d /= np.linalg.norm(d)
            p = p + d * step_um
            pts.append(p.copy())
    return np.array(pts).reshape(-1, 3)


def rasterise(points: np.ndarray, offset_um, voxel_um, shape, texture: np.ndarray | None = None) -> np.ndarray:
    """A fibre density in [0, 1] on the grid: points deposited, blurred, scaled to their 90th percentile."""
    vol = np.zeros(shape, np.float32)
    idx = np.floor((points + offset_um) / np.asarray(voxel_um) + 0.5).astype(int)
    ok = np.all((idx >= 0) & (idx < np.asarray(shape)), axis=1)
    np.add.at(vol, tuple(idx[ok].T), 1.0)
    vol = ndi.gaussian_filter(vol, (0.4, 1.2, 1.2))
    nz = vol[vol > 0]
    vol = np.clip(vol / (np.percentile(nz, 90) + 1e-9), 0, 1) if nz.size else vol
    if texture is not None:
        vol *= np.clip(1 + 0.4 * texture, 0, None)
    return vol
