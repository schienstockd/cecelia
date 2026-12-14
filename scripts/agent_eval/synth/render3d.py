"""Render a built 3D scene frame by frame, and read the key's tables off the painted labels.

The pixels come from the labels: each channel's biological signal is a per-cell level looked up through
the label (markers: dim cytoplasm, bright rim) or the nucleus map (the identity stain), so what the key
says is where the signal is. Optics then blurs, bleeds, attenuates, bleaches and adds noise.

Key tables: `cells` (biological expression before bleed, detectability), `tracks` (every mover's
centre per frame in image µm with drift, its label centroid, state, `clipped`), `contacts` (every run of
frames a T cell touches a DC in the pixels, marked `planted` when it is one the dynamics planted),
`planted_contacts`, `drift_um`, `bleach`.
"""
from __future__ import annotations

import numpy as np
from scipy import ndimage as ndi

from . import optics, structures
from .morphology import paint_frame

_REACH = np.ones((5, 5, 5), bool)        # A dilated by 2 hits B ⟺ at most one voxel between them


def _rim(lab: np.ndarray) -> np.ndarray:
    rim = np.zeros(lab.shape, bool)
    for ax in range(lab.ndim):
        a = np.moveaxis(lab, ax, 0)
        r = np.moveaxis(rim, ax, 0)
        d = a[1:] != a[:-1]
        r[1:] |= d
        r[:-1] |= d
    return rim & (lab > 0)


def _touching_partners(lab, objs, a: int, partners: set[int]) -> set[int]:
    sl = objs[a - 1] if a <= len(objs) else None
    if sl is None:
        return set()
    box = tuple(slice(max(s.start - 2, 0), min(s.stop + 2, n)) for s, n in zip(sl, lab.shape))
    sub = lab[box]
    near = ndi.binary_dilation(sub == a, _REACH)
    return {int(i) for i in np.unique(sub[near]) if int(i) in partners}


def _runs(frames: list[int]) -> list[tuple[int, int]]:
    out, start = [], None
    for i, f in enumerate(frames):
        if start is None:
            start = f
        if i + 1 == len(frames) or frames[i + 1] != f + 1:
            out.append((start, f))
            start = None
    return out


def render(b, rng: np.random.Generator) -> dict:
    """`b` = a built scene3d._Builder. Returns image (T, C, Z, Y, X) uint16, labels and nuclei (T, Z, Y,
    X) uint16, and the key's tables."""
    v, opt = b.v, b.v["optics"]
    chans = v["grid"]["channels"]
    ident, struct_ch = v["grid"]["identity_channel"], v["structures"]["channel"]
    shape = (b.Z, b.Y, b.X)
    drift = optics.drift_path(b.T, opt["drift_um_per_frame"], rng)
    rates = [float(rng.uniform(*opt["per_channel"]["bleach_per_frame"])) for _ in chans]
    bleach = optics.bleach_factors(b.T, rates)
    B = optics.bleed_matrix(chans, opt["bleed"])
    atten = optics.depth_attenuation(b.Z, b.voxel[0], opt["depth_decay_um"])
    nuc_tex = np.clip(1 + 0.35 * optics.value_noise(shape, (0.6, 1.2, 1.2), rng), 0.2, None)
    cyt_tex = np.clip(1 + 0.25 * optics.value_noise(shape, (0.6, 2.0, 2.0), rng), 0.2, None)
    fib_tex = optics.value_noise(shape, (1, 3, 3), rng)
    s = v["structures"]
    fibres = structures.fibre_points(s["fibres"], s["fibre_steps"], s["fibre_step_um"], [0, 0, 0], b.ext, rng)

    n_ids = max(c.id for c in b.cells) + 1
    lut = np.zeros((len(chans), n_ids), np.float32)
    for c in b.cells:
        for ch, e in c.expr.items():
            lut[chans.index(ch), c.id] = e
    movers = [c for c in b.cells if c.motility not in ("static",)]
    dc_ids = {c.id for c in b.cells if c.cls == "dc"}
    ids = np.array([c.id for c in b.cells])

    image = np.empty((b.T, len(chans)) + shape, np.uint16)
    labels = np.empty((b.T,) + shape, np.uint16)
    nuclei = np.empty((b.T,) + shape, np.uint16)
    snr = np.full((b.T, len(chans), n_ids), np.nan)
    touch: dict[tuple[int, int], list[int]] = {}
    for t in range(b.T):
        lab, nuc = paint_frame(b.cells, t, drift[t], b.voxel, shape)
        labels[t], nuclei[t] = lab, nuc
        ideal = np.zeros((len(chans),) + shape, np.float32)
        rim = _rim(lab)
        for k, ch in enumerate(chans):
            if ch == ident:
                ideal[k] = lut[k][nuc] * nuc_tex * (lab == nuc)
            elif ch == struct_ch:
                ideal[k] = structures.rasterise(fibres, drift[t], b.voxel, shape, fib_tex) * 0.9
            elif lut[k].any():
                ideal[k] = lut[k][lab] * cyt_tex * (0.35 + 0.65 * rim)
            if ch != struct_ch:              # detectability: true signal, before bleed, after optics
                ref = np.where(lab == nuc, nuc, 0) if ch == ident else lab
                with np.errstate(invalid="ignore", divide="ignore"):     # ids absent this frame → NaN
                    mean = ndi.mean(ideal[k] * atten * bleach[t, k], ref, ids)
                snr[t, k, ids] = optics.snr(np.nan_to_num(mean), opt["photons"], opt["background"],
                                            opt["read_noise"])
        image[t] = optics.to_counts(ideal, B, opt["psf_sigma_vox"], atten, bleach[t], opt["photons"],
                                    opt["background"], opt["offset"], opt["read_noise"], rng)
        objs = ndi.find_objects(lab)
        for c in movers:
            for d in _touching_partners(lab, objs, c.id, dc_ids):
                touch.setdefault((c.id, d), []).append(t)

    return {"image": image, "labels": labels, "nuclei": nuclei,
            **_tables(b, labels, drift, bleach, chans, snr, touch, opt["detect_snr"], ident)}


def _tables(b, labels, drift, bleach, chans, snr, touch, detect_snr, ident) -> dict:
    voxel, dt = b.voxel, b.dt
    present = {t: set(np.unique(labels[t]).tolist()) - {0} for t in range(b.T)}
    cells, tracks = [], []
    grid_hi = (np.array(labels.shape[1:]) - 0.5) * voxel
    for c in sorted(b.cells, key=lambda c: c.id):
        frames = [t for t in range(b.T) if c.id in present[t]]
        if not frames:
            continue
        by_ch = {}
        for ch, e in c.expr.items():
            if e > 0 and ch in chans:
                k = chans.index(ch)
                by_ch[ch] = float(np.nanmedian(snr[frames, k, c.id]))
        cells.append({"id": c.id, "class": c.cls, "shape": c.shape, "motility": c.motility,
                      "radii_um": [round(float(r), 3) for r in c.radii_um],
                      "expression": {ch: round(e, 4) for ch, e in c.expr.items()},
                      "snr": {ch: round(x, 2) for ch, x in by_ch.items()},
                      "detectable_by_channel": {ch: x >= detect_snr for ch, x in by_ch.items()},
                      "detectable": all(x >= detect_snr for x in by_ch.values()),
                      "first_frame": frames[0], "last_frame": frames[-1],
                      "enters": frames[0] > 0, "leaves": frames[-1] < b.T - 1,
                      "group_scaled": c.group_scaled})
        if c.motility == "static":
            continue
        cents = {t: ndi.center_of_mass(labels[t] == c.id) for t in frames}
        for t in frames:
            p = c.path[t] + drift[t]
            clipped = bool(np.any(p - c.radii_um < -0.5 * voxel) or np.any(p + c.radii_um > grid_hi))
            cz, cy, cx = np.asarray(cents[t]) * voxel
            tracks.append({"cell": c.id, "t": t, "z_um": round(float(p[0]), 3), "y_um": round(float(p[1]), 3),
                           "x_um": round(float(p[2]), 3), "centroid_z_um": round(float(cz), 3),
                           "centroid_y_um": round(float(cy), 3), "centroid_x_um": round(float(cx), 3),
                           "state": c.states[t], "clipped": clipped})
    planted = {(p["cell"], p["partner"]): p for p in b.planted}
    contacts = []
    for (cell, partner), frames in sorted(touch.items()):
        for f0, f1 in _runs(frames):
            pl = planted.get((cell, partner))
            contacts.append({"cell": cell, "partner": partner, "first": f0, "last": f1, "frames": f1 - f0 + 1,
                             "duration_s": (f1 - f0 + 1) * dt,
                             "planted": bool(pl and f0 <= pl["last"] and f1 >= pl["first"])})
    return {"cells": cells, "tracks": tracks, "contacts": contacts, "planted_contacts": list(b.planted),
            "drift_um": np.round(drift, 4).tolist(),
            "bleach": {ch: np.round(bleach[:, k], 5).tolist() for k, ch in enumerate(chans)}}
