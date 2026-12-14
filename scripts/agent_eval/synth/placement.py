"""Placement layer: where cells sit, with a guarantee that no two cells overlap.

Two continuous shapes that do not intersect can never share a voxel centre, so checking the continuous
geometry is enough to keep every label whole whatever the voxel grid or the drift offset. The check is
conservative: every cell is wrapped in a spheroid of one shared z aspect `q` (`R = max(r_xy, r_z / q)`),
and spheroids of one aspect are disjoint exactly when their distance in `(z / q, y, x)` space is at least
the sum of their `R`. A dendritic process is a segment of radius `rho` in real space, so in that space it
fits in a tube of radius `rho / q`.

Objects are static (a sphere for all frames), segments (processes), or movers (one sphere per frame).
"""
from __future__ import annotations

import numpy as np


def wrap_radius(radii_um, q: float) -> float:
    """The radius of the aspect-`q` spheroid that contains an ellipsoid with radii (z, y, x)."""
    rz, ry, rx = radii_um
    return float(max(ry, rx, rz / q))


def _seg_dist(p: np.ndarray, a: np.ndarray, b: np.ndarray) -> np.ndarray:
    """Distance from point `p` to each segment a[i]–b[i] (all already scaled)."""
    ab = b - a
    t = np.clip(np.einsum("ij,ij->i", p - a, ab) / np.maximum(np.einsum("ij,ij->i", ab, ab), 1e-12), 0, 1)
    return np.linalg.norm(a + t[:, None] * ab - p, axis=1)


class Occupancy:
    """What is already placed, frame by frame, in scene µm (z, y, x)."""

    def __init__(self, n_frames: int, q: float, margin_um: float = 0.3):
        self.n_frames, self.q, self.margin = n_frames, q, margin_um
        self._scale = np.array([1 / q, 1.0, 1.0])
        self._c = np.empty((0, 3))           # static spheres (scaled centres) + their owner id
        self._r = np.empty(0)
        self._owner = np.empty(0, dtype=int)
        self._sa = np.empty((0, 3))          # segments (scaled), radius in scaled space, owner
        self._sb = np.empty((0, 3))
        self._sr = np.empty(0)
        self._sowner = np.empty(0, dtype=int)
        self._mc = [np.empty((0, 3)) for _ in range(n_frames)]   # movers per frame
        self._mr = [np.empty(0) for _ in range(n_frames)]
        self._mowner = [np.empty(0, dtype=int) for _ in range(n_frames)]

    def scaled(self, p) -> np.ndarray:
        return np.asarray(p, float) * self._scale

    def add_static(self, owner: int, p, R: float) -> None:
        self._c = np.vstack([self._c, self.scaled(p)])
        self._r = np.append(self._r, R)
        self._owner = np.append(self._owner, owner)

    def add_segment(self, owner: int, a, b, rho_um: float) -> None:
        self._sa = np.vstack([self._sa, self.scaled(a)])
        self._sb = np.vstack([self._sb, self.scaled(b)])
        self._sr = np.append(self._sr, rho_um / self.q)
        self._sowner = np.append(self._sowner, owner)

    def add_path(self, owner: int, path: np.ndarray, R: float) -> None:
        """A mover: one sphere per frame where its path is defined (NaN = not placed that frame)."""
        for t, p in enumerate(path):
            if np.all(np.isfinite(p)):
                self._mc[t] = np.vstack([self._mc[t], self.scaled(p)])
                self._mr[t] = np.append(self._mr[t], R)
                self._mowner[t] = np.append(self._mowner[t], owner)

    def freeze_movers(self) -> None:
        """Every mover's every frame becomes a static sphere: what static cells placed afterwards (the
        tissue) must avoid at all times, checked in one pass."""
        for t in range(self.n_frames):
            self._c = np.vstack([self._c, self._mc[t]])
            self._r = np.append(self._r, self._mr[t])
            self._owner = np.append(self._owner, self._mowner[t])
            self._mc[t], self._mr[t], self._mowner[t] = np.empty((0, 3)), np.empty(0), np.empty(0, dtype=int)

    def clear(self, p, R: float, t: int | None = None, ignore: frozenset = frozenset(),
              extra_um: float = 0.0, movers: bool = True) -> bool:
        """True when a cell of wrap radius `R` at `p` overlaps nothing placed (at frame `t` for movers;
        `t=None` checks the movers of EVERY frame, for something static). `ignore` = owner ids not to
        check against; `extra_um` widens the clearance (keep-away zones); `movers=False` skips the movers."""
        s, gap = self.scaled(p), self.margin + extra_um
        keep = ~np.isin(self._owner, list(ignore)) if ignore else slice(None)
        if len(self._r) and np.any(np.linalg.norm(self._c[keep] - s, axis=1) < self._r[keep] + R + gap):
            return False
        if len(self._sr):
            skeep = ~np.isin(self._sowner, list(ignore)) if ignore else slice(None)
            if np.any(_seg_dist(s, self._sa[skeep], self._sb[skeep]) < self._sr[skeep] + R + gap):
                return False
        frames = () if not movers else range(self.n_frames) if t is None else (t,)
        for f in frames:
            if not len(self._mr[f]):
                continue
            mkeep = ~np.isin(self._mowner[f], list(ignore)) if ignore else slice(None)
            if np.any(np.linalg.norm(self._mc[f][mkeep] - s, axis=1) < self._mr[f][mkeep] + R + gap):
                return False
        return True


def place_static(occ: Occupancy, owner: int, R: float, lo, hi, rng: np.random.Generator,
                 tries: int = 400, extra_um: float = 0.0):
    """A random centre in the box [lo, hi] (µm, z y x) clear of everything placed at every frame, or
    None. The caller adds the cell to `occ` once its other parts (processes) are known."""
    lo, hi = np.asarray(lo, float), np.asarray(hi, float)
    for _ in range(tries):
        p = rng.uniform(lo, hi)
        if occ.clear(p, R, None, extra_um=extra_um):
            return p
    return None
