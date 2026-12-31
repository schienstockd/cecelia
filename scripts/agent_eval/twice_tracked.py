#!/usr/bin/env python3
"""Colour check of the "one cell tracked twice" flag, read-only (docs/validation/runs/2026-12-31-one-cell-tracked-twice.md).

Tracks the movies of `cut_cells.py` with all cell types together and applies the flag's rule (`_twice_tracked`,
app/src/tracking/track_correction.jl). Two tracks of different colour are two cells, so such a flag is wrong.

    pixi run python scripts/agent_eval/twice_tracked.py --project <project dir> --value-name Tcells [--drop uid,uid]
"""
import argparse
import concurrent.futures as cf
import json
import pathlib

import numpy as np
import pandas as pd
from scipy.spatial import cKDTree

from cut_cells import CLEAR_COLOUR, Movie, equivalent_diameter, halves
from score_scenario import segmentation_paths

REACH, FRAMES, SHARES = 0.8, 5, (0.5, 0.8)
CHANCE = 0.41     # two separate cells of clear colour that match (TRACK_CUT_TOUCH_PLAN.md)
DUP_DEG, DUP_UM, DUP_SHARED = 5, 10, 3      # TRACK_DUP_* of find_duplicate_tracks


def top_colour(c) -> int:
    s = np.sort(c)
    return int(np.argmax(c)) if s[-1] - s[-2] > CLEAR_COLOUR else -1


def pairs(image_dir: str, value_name: str) -> tuple[pd.DataFrame, int]:
    """Every pair of tracks ever within 20 µm, and how many tracks there are."""
    m = Movie(pathlib.Path(image_dir), value_name)
    d = m.tracks[m.tracks.groupby("track_id").track_id.transform("size") >= m.tracker.min_timepoints]
    ids, t = d.track_id.to_numpy(int), d.t.to_numpy(int)
    cells = m.cells.loc[d.label_id.astype(int)]
    xyz, diameter = cells[["x", "y", "z"]].to_numpy(float), equivalent_diameter(cells.volume.to_numpy())
    colour = m.colour.loc[d.label_id.astype(int)].to_numpy()
    found = []
    for u in np.unique(t):
        at = np.flatnonzero(t == u)
        near = cKDTree(xyz[at]).query_pairs(20, output_type="ndarray")
        i, j = at[near[:, 0]], at[near[:, 1]]
        i, j = np.where(ids[i] < ids[j], i, j), np.where(ids[i] < ids[j], j, i)
        um = np.linalg.norm(xyz[i] - xyz[j], axis=1)
        found.append(pd.DataFrame({"a": ids[i], "b": ids[j], "i": i, "j": j, "um": um,
                                   "near": um <= REACH * (diameter[i] + diameter[j]) / 2}))
    frames = {k: set(t[ids == k]) for k in np.unique(ids)}
    moved = {k: xyz[(w := np.flatnonzero(ids == k))[t[w].argmax()]] - xyz[w[t[w].argmin()]] for k in frames}
    out = []
    for (a, b), g in pd.concat(found).groupby(["a", "b"]):
        n = np.linalg.norm(moved[a]) * np.linalg.norm(moved[b])
        out.append(dict(near=int(g.near.sum()), shared=len(frames[a] & frames[b]), um=g.um.min(),
                        angle=np.degrees(np.arccos(np.clip(moved[a] @ moved[b] / n, -1, 1))) if n else np.nan,
                        ca=top_colour(colour[g.i].mean(0)), cb=top_colour(colour[g.j].mean(0))))
    return pd.DataFrame(out), len(frames)


def main():
    p = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    p.add_argument("--project", type=pathlib.Path, required=True)
    p.add_argument("--value-name", required=True)
    p.add_argument("--drop", default="", help="image uids left out, comma separated")
    p.add_argument("--jobs", type=int, default=7)
    a = p.parse_args()
    images = {}
    for f in sorted((a.project / "1").glob("*/ccid.json")):
        if segmentation_paths(a.project, f.parent.name, a.value_name)[0] and f.parent.name not in a.drop.split(","):
            attr = json.loads(f.read_text(encoding="utf-8"))["attr"]
            images[f.parent.name] = (attr["Mouse"], attr["Date"])
    with cf.ProcessPoolExecutor(a.jobs) as pool:
        got = list(pool.map(pairs, [str(a.project / "1" / u) for u in images], [a.value_name] * len(images)))
    test = halves(images)["test"]
    d = pd.concat([g[0].assign(half="test" if u in test else "held") for u, g in zip(images, got)])
    rules = {"find_duplicate_tracks": (d.angle <= DUP_DEG) & (d.um <= DUP_UM) & (d.shared >= DUP_SHARED),
             **{f"near in {s:.0%} of shared": (d.near >= FRAMES) & (d.near >= s * d.shared) for s in SHARES}}
    print(len(images), "movies,", sum(g[1] for g in got), "tracks")
    for name, rule in rules.items():
        clear = d[rule & (d.ca >= 0) & (d.cb >= 0)]
        same = (clear.ca == clear.cb).groupby(clear.half).mean()
        print(f"{name}: {rule.sum()} flags, {len(clear)} clear, {(clear.ca == clear.cb).mean():.1%} same colour, corrected",
              {h: round((v - CHANCE) / (1 - CHANCE), 3) for h, v in same.items()})


if __name__ == "__main__":
    main()
