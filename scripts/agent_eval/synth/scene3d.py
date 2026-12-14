"""A 3D + t scene from a preset's drawn values: the cells and their paths, through the placement and
dynamics layers (DCs first, then the movers, then the static tissue, which packs around every frame of
the movers). `render3d.render` paints it through morphology, structures and optics.

Effects (each can be a planted null, preset.draw_pattern): `true_double_positives`,
`contact_dependent_arrest`, `group_speed`.
"""
from __future__ import annotations

import numpy as np
from . import dynamics as dyn
from .morphology import Cell, process_reach_um
from .placement import Occupancy, place_static, wrap_radius

_PAINT_RANK = {"tissue": 0, "dc": 1}            # movers after (rank 2): a parked cell is painted over its DC
_PAD_UM = 8.0                                   # tissue beyond the field edge, so drift never shows a gap
# A parked cell sits this far into its DC's body (xy, at the DC's z), painted over it. Off a z plane
# both cross-sections shrink by up to ~0.5 µm; 1 µm keeps them touching and clear of the DC nucleus
# (0.62 of its radius), whatever the grid.
_CONTACT_OVERLAP_UM = 1.0


def _per_cell(v, rng):
    lo, hi = v
    return int(rng.integers(lo, hi + 1)) if isinstance(lo, int) and isinstance(hi, int) else float(rng.uniform(lo, hi))


class _Builder:
    def __init__(self, values: dict, pattern: dict, treated: bool, rng: np.random.Generator):
        g = values["grid"]
        self.v, self.pattern, self.treated, self.rng = values, pattern, treated, rng
        self.T, self.Z, self.Y, self.X = g["shape"]
        self.voxel = np.asarray(g["voxel_um"], float)
        self.ext = np.array([self.Z, self.Y, self.X]) * self.voxel
        self.dt = float(g["frame_interval_s"])
        pops = values["populations"]
        self.q = max(p["z_aspect"] for p in pops.values())
        self.occ = Occupancy(self.T, self.q)
        self.cells: list[Cell] = []
        self.planted: list[dict] = []
        self.spread = values.get("expression", {}).get("spread", 0.3)

    # ── helpers ──
    def _new(self, cls: str, shape: str, motility: str, **kw) -> Cell:
        p = self.v["populations"][cls]
        s = 1 + self.rng.uniform(-p["size_spread"], p["size_spread"])
        r = p["radius_um"] * s
        radii = np.array([r * p["z_aspect"], r, r])
        expr = {ch: float(b * self.rng.uniform(1 - self.spread, 1 + self.spread))
                for ch, b in p["expression"].items()}
        ns = p["nucleus_scale"]
        return Cell(id=len(self.cells) + 1, cls=cls, shape=shape, radii_um=radii,
                    nucleus_scale=(ns["z"], ns["xy"]), expr=expr, motility=motility,
                    path=np.full((self.T, 3), np.nan), **kw)

    def _R(self, c: Cell) -> float:
        return wrap_radius(c.radii_um, self.q)

    def _zb(self, c: Cell):
        return (c.radii_um[0] + 0.5, self.ext[0] - c.radii_um[0] - 0.5)

    def _add_mover(self, c: Cell, path: np.ndarray, states: list[str]) -> None:
        c.path, c.states = path, states
        self.occ.add_path(c.id, path, self._R(c))
        self.cells.append(c)

    # ── layers ──
    def dcs(self):
        p = self.v["populations"]["dc"]
        rz, rxy = process_reach_um(p["process_radius_um"], self.voxel)   # as rasterised: the wider of the two
        rho = max(rz, rxy)
        for _ in range(p["count"]):
            c = self._new("dc", "dendritic", dyn.STATIC)
            lo = [c.radii_um[0] + 1, 6, 6]
            hi = [self.ext[0] - c.radii_um[0] - 1, self.ext[1] - 6, self.ext[2] - 6]
            at = place_static(self.occ, c.id, self._R(c), lo, hi, self.rng, extra_um=2.0)
            if at is None:
                continue
            self.occ.add_static(c.id, at, self._R(c))
            for _ in range(_per_cell(p["per_cell"]["processes"], self.rng)):
                u = self.rng.standard_normal(3) * [0.3, 1, 1]
                v = u / np.linalg.norm(u) * _per_cell(p["per_cell"]["process_length_um"], self.rng)
                pts = [at + v * f for f in np.linspace(0.4, 1.0, 6)]
                if all(self.occ.clear(q, rho, None, ignore=frozenset({c.id})) for q in pts):
                    c.processes.append(v)
                    self.occ.add_segment(c.id, at, at + v, rho)
            c.path[:] = at
            c.states = [dyn.STATIC] * self.T
            self.cells.append(c)

    def _walk_kw(self, c: Cell, speed: float) -> dict:
        return {"speed_um": speed, "turn": self.v["dynamics"]["walker_turn"], "z_bounds": self._zb(c),
                "xy_bounds": None, "R": self._R(c), "occ": self.occ, "owner": c.id}

    def parked(self):
        eff = self.pattern["effects"]["contact_dependent_arrest"]
        on = self.pattern["flags"]["contact_dependent_arrest"]
        dcs = [c for c in self.cells if c.cls == "dc"]
        speed = self.v["dynamics"]["walker_speed_um_per_min"] * self.dt / 60
        jit = self.v["dynamics"]["arrest_jitter_um"]
        for _ in range(eff["parked"]):
            c = self._new("t_cell", "ellipsoid", "parked")
            L = min(_per_cell(eff["per_cell"]["contact_frames"], self.rng), self.T)
            f0 = int(self.rng.integers(0, self.T - L + 1))
            window = (f0, f0 + L - 1)
            if on and dcs:
                def spot_fn(c=c):
                    d = dcs[self.rng.integers(len(dcs))]
                    a = self.rng.uniform(0, 2 * np.pi)
                    dist = c.radii_um[1] + d.radii_um[1] - _CONTACT_OVERLAP_UM
                    centre = d.path[0]
                    spot = centre + [self.rng.uniform(-0.3, 0.3), dist * np.sin(a), dist * np.cos(a)]
                    spot[0] = np.clip(spot[0], *self._zb(c))
                    c._park = (centre, a, dist, spot[0])
                    return spot, d.id, np.array([0, np.sin(a), np.cos(a)])

                def jitter_fn(spot, t, c=c):        # slide around the DC, staying in touch
                    centre, a, dist, z = c._park
                    b = a + self.rng.normal(0, jit / dist)
                    return np.array([z + self.rng.normal(0, 0.15), centre[1] + dist * np.sin(b),
                                     centre[2] + dist * np.cos(b)])
            else:
                def spot_fn(c=c):
                    lo, hi = [self._zb(c)[0], 4, 4], [self._zb(c)[1], self.ext[1] - 4, self.ext[2] - 4]
                    p = self.rng.uniform(lo, hi)           # ≥ 4 µm from every DC and process
                    if not self.occ.clear(p, self._R(c), None, extra_um=4.0, movers=False):
                        return None
                    return p, None, dyn._xy_heading(self.rng)

                def jitter_fn(spot, t):
                    return spot + self.rng.standard_normal(3) * [0.3, 1, 1] * jit / 1.7
            got = dyn.park(self.occ, c.id, self._R(c), spot_fn, window, self.T, jitter_fn,
                           {k: w for k, w in self._walk_kw(c, speed).items()
                            if k not in ("R", "occ", "owner")}, self.rng)
            if got is None:
                continue
            path, states, info = got
            self._add_mover(c, path, states)
            if info["partner"] is not None:
                self.planted.append({"cell": c.id, "partner": info["partner"], "first": info["first"],
                                     "last": info["last"], "planted": True})

    def double_positives(self):
        if not self.pattern["flags"]["true_double_positives"]:
            return
        p = self.v["populations"]["double_positive"]
        for _ in range(self.pattern["effects"]["true_double_positives"]["count"]):
            c = self._new("double_positive", "ellipsoid", dyn.CONFINED)
            lo, hi = [self._zb(c)[0], 4, 4], [self._zb(c)[1], self.ext[1] - 4, self.ext[2] - 4]
            for _ in range(200):
                a = self.rng.uniform(lo, hi)
                path = np.array([a + self.rng.standard_normal(3) * [0.3, 1, 1] * p["confine_um"] / 1.7
                                 for _ in range(self.T)])
                if all(self.occ.clear(path[t], self._R(c), t, extra_um=2.0) for t in range(self.T)):
                    self._add_mover(c, path, [dyn.CONFINED] * self.T)
                    break

    def walkers(self):
        p = self.v["populations"]["t_cell"]
        base = self.v["dynamics"]["walker_speed_um_per_min"] * self.dt / 60
        ratio = self.pattern["effects"]["group_speed"]["ratio"]
        scaled = self.treated and self.pattern["flags"]["group_speed"]
        speed = base * (ratio if scaled else 1.0)
        n_enter, n_leave = p["entering"], p["leaving"]
        for k in range(p["walkers"]):
            c = self._new("t_cell", "ellipsoid", "walker", group_scaled=scaled)
            kw = self._walk_kw(c, speed)
            zb, r = self._zb(c), c.radii_um[1]
            for _ in range(200):
                side = self.rng.integers(4)
                axis, far = (1 + side % 2), side >= 2
                if k < n_enter:                       # starts outside, walks in
                    out = self.rng.uniform(r + 1, r + 1 + speed * self.T / 3)
                    start = self.rng.uniform([zb[0], 0, 0], [zb[1], self.ext[1], self.ext[2]])
                    start[axis] = self.ext[axis] + out if far else -out
                    heading = np.zeros(3)
                    heading[axis] = -1 if far else 1
                    xy = None
                elif k < n_enter + n_leave:           # starts inside near an edge, walks out
                    d_in = self.rng.uniform(speed * 2, max(speed * self.T / 2, speed * 2 + 1))
                    start = self.rng.uniform([zb[0], r, r], [zb[1], self.ext[1] - r, self.ext[2] - r])
                    start[axis] = self.ext[axis] - d_in if far else d_in
                    heading = np.zeros(3)
                    heading[axis] = 1 if far else -1
                    xy = None
                else:
                    start = self.rng.uniform([zb[0], r, r], [zb[1], self.ext[1] - r, self.ext[2] - r])
                    heading, xy = None, ((r, r), (self.ext[1] - r, self.ext[2] - r))
                if self.occ.clear(start, self._R(c), 0):
                    break
            else:
                continue
            kw["xy_bounds"] = xy
            walk = dyn.persistent_walk(start=start, frames=list(range(self.T)), heading=heading,
                                       rng=self.rng, **kw)
            if walk is None:
                continue
            self._add_mover(c, np.array([walk[t] for t in range(self.T)]), [dyn.WALKING] * self.T)

    def tissue(self):
        p = self.v["populations"]["tissue"]
        area = (self.ext[1] + 2 * _PAD_UM) * (self.ext[2] + 2 * _PAD_UM) / (self.ext[1] * self.ext[2])
        self.occ.freeze_movers()
        for _ in range(int(round(p["count"] * area))):
            c = self._new("tissue", "ellipsoid", dyn.STATIC)
            at = place_static(self.occ, c.id, self._R(c), [0, -_PAD_UM, -_PAD_UM],
                              [self.ext[0], self.ext[1] + _PAD_UM, self.ext[2] + _PAD_UM], self.rng, tries=40)
            if at is None:
                continue
            self.occ.add_static(c.id, at, self._R(c))
            c.path[:] = at
            c.states = [dyn.STATIC] * self.T
            self.cells.append(c)

    def build(self):
        self.dcs()
        self.parked()
        self.double_positives()
        self.walkers()
        self.tissue()
        self.cells.sort(key=lambda c: (_PAINT_RANK.get(c.cls, 2), c.id))
        return self
