"""Dynamics layer: how cells move. Positions are scene µm (z, y, x), one row per frame; NaN = not placed.

- `persistent_walk`: a correlated random walk, steered around everything already placed; it can start
  outside the field and walk in, or walk out (entering / leaving tracks).
- `park`: arrest at a spot for a window of frames (jitter around it), walking in before and out after.
  On a DC (the spot touches the DC body) when contact-dependent arrest is planted; away from every DC when
  it is a planted null.
- `confined`: jitter around one anchor for the whole movie.
- `switching_walk`: the 2D migration preset's cells, switching between migrating and arrested at known
  frames.
"""
from __future__ import annotations

import numpy as np

from .placement import Occupancy

WALKING, ARRESTED, CONFINED, STATIC = "walking", "arrested", "confined", "static"
MIGRATING = "migrating"


def _unit(v):
    return v / max(np.linalg.norm(v), 1e-12)


def _xy_heading(rng, z_weight=0.2):
    return _unit(rng.standard_normal(3) * [z_weight, 1, 1])


def persistent_walk(occ: Occupancy, owner: int, R: float, start, frames, speed_um: float, turn: float,
                    z_bounds, rng, heading=None, xy_bounds=None, ignore=frozenset()) -> dict:
    """{frame: position} for `frames` in order (forward or backward in time), starting at `start` on the
    first one, or None when the cell gets boxed in. Each step tries 12 headings around the current one,
    then staying put, then 24 random short steps; every candidate is checked at ITS frame.
    `xy_bounds` ((lo_y, lo_x), (hi_y, hi_x)) reflects off those walls; None lets the cell leave."""
    v = _unit(np.asarray(heading, float)) if heading is not None else _xy_heading(rng)
    pos = np.asarray(start, float)
    out = {frames[0]: pos.copy()}
    for t in frames[1:]:
        moved = False
        for k in range(12):
            w = _unit(v + rng.standard_normal(3) * [0.05, turn, turn] * (1 + k))
            nxt = pos + w * speed_um
            if not z_bounds[0] <= nxt[0] <= z_bounds[1]:
                w[0] = -w[0]
                nxt = pos + w * speed_um
            if xy_bounds is not None:
                for d in (1, 2):
                    if not xy_bounds[0][d - 1] <= nxt[d] <= xy_bounds[1][d - 1]:
                        w[d] = -w[d]
                nxt = pos + w * speed_um
            if occ.clear(nxt, R, t, ignore=ignore):
                pos, v, moved = nxt, w, True
                break
        if not moved and not occ.clear(pos, R, t, ignore=ignore):    # staying put must be clear too
            for _ in range(24):
                w = _xy_heading(rng)
                nxt = pos + w * speed_um * rng.uniform(0.3, 1.0)
                if z_bounds[0] <= nxt[0] <= z_bounds[1] and occ.clear(nxt, R, t, ignore=ignore):
                    pos, v, moved = nxt, w, True
                    break
            else:
                return None
        if not moved:
            v = _xy_heading(rng)
        out[t] = pos.copy()
    return out


def jitter_path(anchor, frames, jitter_um: float, rng, z_weight=0.3):
    return {t: np.asarray(anchor, float) + rng.standard_normal(3) * [z_weight, 1, 1] * jitter_um / 1.7
            for t in frames}


def park(occ: Occupancy, owner: int, R: float, spot_fn, window: tuple[int, int], n_frames: int,
         jitter_fn, walk_kw: dict, rng, tries: int = 60) -> tuple[np.ndarray, list[str], dict] | None:
    """A parked cell: `spot_fn()` → (spot, partner id or None, outward heading); `jitter_fn(spot, t)` →
    that frame's position inside the window. Walks in before the window and out after it. Returns
    (path, states, info) or None when no clear spot was found."""
    f0, f1 = window
    for _ in range(tries):
        got = spot_fn()
        if got is None:
            continue
        spot, partner, outward = got
        ignore = frozenset() if partner is None else frozenset({partner})
        inside = {t: jitter_fn(spot, t) for t in range(f0, f1 + 1)}
        if not all(occ.clear(p, R, t, ignore=ignore) for t, p in inside.items()):
            continue
        path = dict(inside)
        legs = []
        if f0 > 0:     # walk in: walked backwards in time from the spot
            legs.append(persistent_walk(occ, owner, R, inside[f0], list(range(f0, -1, -1)),
                                        heading=outward, rng=rng, **walk_kw))
        if f1 < n_frames - 1:
            legs.append(persistent_walk(occ, owner, R, inside[f1], list(range(f1, n_frames)),
                                        heading=outward, rng=rng, **walk_kw))
        if any(leg is None for leg in legs):
            continue
        for leg in legs:
            path.update(leg)
        arr = np.array([path[t] for t in range(n_frames)])
        states = [ARRESTED if f0 <= t <= f1 else WALKING for t in range(n_frames)]
        return arr, states, {"partner": partner, "first": f0, "last": f1}
    return None


# ── the 2D migration preset ──────────────────────────────────────────────────────────────────────

def switching_walk(size: int, n_frames: int, n_cells: int, radius_px: float, px_um: float, dt_s: float,
                   speed_migrating_um_min: float, speed_arrested_um_min: float, persistence: float,
                   min_dwell: int, rng: np.random.Generator) -> list[dict]:
    """Cell trajectories: one row per (cell, frame) with centroid in pixels and the regime."""
    lo, hi = radius_px + 3, size - radius_px - 3
    min_gap = 2 * radius_px + 2

    pos = []
    while len(pos) < n_cells:
        p = rng.uniform(lo, hi, size=2)
        if all(np.hypot(*(p - q)) >= min_gap for q in pos):
            pos.append(p)
    pos = np.array(pos)
    heading = rng.uniform(0, 2 * np.pi, n_cells)

    # Regime schedule: start at random, switch at 1–2 frames that leave every segment ≥ min_dwell long.
    states = np.empty((n_cells, n_frames), dtype=object)
    for c in range(n_cells):
        s = rng.choice([MIGRATING, ARRESTED])
        n_switch = rng.integers(1, 3)
        cuts = sorted(rng.choice(np.arange(min_dwell, n_frames - min_dwell), size=n_switch, replace=False))
        if n_switch == 2 and cuts[1] - cuts[0] < min_dwell:
            cuts = cuts[:1]
        t0 = 0
        for cut in list(cuts) + [n_frames]:
            states[c, t0:cut] = s
            s = ARRESTED if s == MIGRATING else MIGRATING
            t0 = cut

    step = {MIGRATING: speed_migrating_um_min * dt_s / 60 / px_um,
            ARRESTED: speed_arrested_um_min * dt_s / 60 / px_um}
    rows = []
    for t in range(n_frames):
        if t > 0:
            for c in range(n_cells):
                if states[c, t] == MIGRATING:
                    heading[c] += rng.normal(0, (1 - persistence) * np.pi)
                    d = step[MIGRATING] * np.array([np.sin(heading[c]), np.cos(heading[c])])
                else:
                    d = rng.normal(0, step[ARRESTED], size=2)
                new = pos[c] + d
                # mirror off the borders (y moves with sin(heading), x with cos(heading))
                for k in range(2):
                    if new[k] < lo or new[k] > hi:
                        new[k] = np.clip(2 * (lo if new[k] < lo else hi) - new[k], lo, hi)
                        heading[c] = -heading[c] if k == 0 else np.pi - heading[c]
                # refuse a move into a neighbour — turn instead
                others = np.delete(pos, c, axis=0)
                if len(others) and np.min(np.hypot(*(others - new).T)) < min_gap:
                    heading[c] = rng.uniform(0, 2 * np.pi)
                    continue
                pos[c] = new
        for c in range(n_cells):
            rows.append({"cell": c, "t": t, "y": float(pos[c, 0]), "x": float(pos[c, 1]),
                         "state": str(states[c, t])})
    return rows
