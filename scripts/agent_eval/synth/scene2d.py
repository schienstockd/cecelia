"""The 2D + t migration scene (preset `migration_2d`; `fixture.py` is its fixed-spec entry): round cells
switching between migrating and arrested at known frames (dynamics.switching_walk), soft discs
(morphology.soft_discs), drift, bleaching, Poisson + read noise. Effect: `group_speed`."""
from __future__ import annotations

import numpy as np
from scipy import ndimage as ndi

from . import dynamics as dyn, optics
from .morphology import soft_discs


def poisson_read(image: np.ndarray, read_noise: float, rng) -> np.ndarray:
    """Photon noise on `image` (already in counts) plus Gaussian read noise, as uint16."""
    image = rng.poisson(image).astype(np.float32) + rng.normal(0, read_noise, image.shape)
    return np.clip(image, 0, 65535).astype(np.uint16)


def generate(values: dict, pattern: dict, treated: bool, seed: int) -> dict:
    g, pop, d, opt = values["grid"], values["populations"]["cells"], values["dynamics"], values["optics"]
    rng = np.random.default_rng([seed, 0])
    noise = np.random.default_rng([seed, 1])
    size, T, px, dt = g["size_px"], g["n_frames"], g["px_um"], g["frame_interval_s"]
    scaled = treated and pattern["flags"]["group_speed"]
    ratio = pattern["effects"]["group_speed"]["ratio"] if scaled else 1.0
    rows = dyn.switching_walk(size, T, pop["count"], pop["radius_px"], px, dt,
                              d["speed_migrating_um_per_min"] * ratio, d["speed_arrested_um_per_min"],
                              d["persistence"], d["min_dwell_frames"], rng)
    drift = optics.drift_path(T, opt["drift_um_per_frame"] / px, noise)[:, 1:]      # px, (y, x)
    rates = [float(noise.uniform(*opt["per_channel"]["bleach_per_frame"])) for _ in g["channels"]]
    bleach = optics.bleach_factors(T, rates)
    amp = {c: float(pop["amplitude"] * noise.uniform(0.85, 1.15)) for c in range(pop["count"])}
    shown = [{**r, "y": r["y"] + drift[r["t"], 0], "x": r["x"] + drift[r["t"], 1], "amplitude": amp[r["cell"]]}
             for r in rows]
    signal, labels = soft_discs(shown, T, size, pop["radius_px"], pop["amplitude"], opt["background"])
    signal = opt["background"] + (signal - opt["background"]) * bleach[:, 0, None, None]
    image = poisson_read(signal, opt["read_noise"], noise)

    ids = np.arange(1, pop["count"] + 1)
    with np.errstate(invalid="ignore", divide="ignore"):
        snr = np.array([optics.snr(ndi.mean(signal[t] - opt["background"], labels[t], ids), 1.0,
                                   opt["background"], opt["read_noise"]) for t in range(T)])
    r = pop["radius_px"]
    cells = [{"id": int(i), "class": "cell", "shape": "soft_disc", "motility": "switching",
              "radii_um": [r * px, r * px], "expression": {g["channels"][0]: round(amp[i - 1] / pop["amplitude"], 4)},
              "snr": {g["channels"][0]: round(float(np.nanmedian(snr[:, i - 1])), 2)},
              "detectable_by_channel": {g["channels"][0]: bool(np.nanmedian(snr[:, i - 1]) >= opt["detect_snr"])},
              "detectable": bool(np.nanmedian(snr[:, i - 1]) >= opt["detect_snr"]),
              "first_frame": 0, "last_frame": T - 1, "enters": False, "leaves": False,
              "group_scaled": bool(scaled)} for i in ids]
    tracks = []
    for row, s in zip(rows, shown):
        t, lab = row["t"], labels[row["t"]] == row["cell"] + 1
        cy, cx = ndi.center_of_mass(lab) if lab.any() else (np.nan, np.nan)
        clipped = bool(s["y"] - r < -0.5 or s["x"] - r < -0.5 or s["y"] + r > size - 0.5 or s["x"] + r > size - 0.5)
        tracks.append({"cell": row["cell"] + 1, "t": t, "y_um": round(s["y"] * px, 3), "x_um": round(s["x"] * px, 3),
                       "centroid_y_um": round(float(cy) * px, 3), "centroid_x_um": round(float(cx) * px, 3),
                       "state": row["state"], "clipped": clipped})
    return {"image": image[:, None], "labels": labels, "nuclei": None, "cells": cells, "tracks": tracks,
            "contacts": [], "planted_contacts": [], "drift_um": np.round(drift * px, 4).tolist(),
            "bleach": {ch: np.round(bleach[:, k], 5).tolist() for k, ch in enumerate(g["channels"])}}
