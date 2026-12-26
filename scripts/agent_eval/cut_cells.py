#!/usr/bin/env python3
"""Known-answer check of a rule that rejoins the track of a cell cut in two for one frame, read-only.

Tracks real movies in memory with cells changed on purpose, then counts what the rule does
(docs/todo/TRACK_CUT_TOUCH_PLAN.md → P0):

- cuts: one cell's mask is cut in two across its long axis for one frame. Of the cuts that break the
  track, how many does the rule put back?
- coincidences: of two touching cells of different colour, one is made to disappear in the frame the
  other is first detected. Sizes in that frame are drawn from this movie's own track ends and starts.
  Of the pairs that reach the rule, how many does it join? Every join is wrong.

The movies are split by mouse and date, so repeat recordings of one field stay on one side.

    pixi run python scripts/agent_eval/cut_cells.py --project <project dir> --value-name Tcells \\
        --half test [--drop uid,uid] [--reps 3] [--out result.json]
"""
import argparse
import concurrent.futures as cf
import json
import pathlib

import numpy as np
import pandas as pd
from scipy.spatial import cKDTree

import cecelia.utils.zarr_utils as zarr_utils
from cecelia.utils.atomic_io import write_json_atomic
from cecelia.utils.label_props_utils import LabelPropsView, scale_centroids
from cecelia.utils.tracking_utils import BayesianTrackingUtils
from cecelia.utils.vn_versioning import versioned_get_field_at

from score_scenario import segmentation_paths

CONFIG = pathlib.Path(__file__).resolve().parents[2] / "app/src/tasks/tracking/cell_config.json"
SPLIT_SEED = 20261224
PLANTS = 60                  # changed cells per movie and repeat
CLEAR_COLOUR = 0.3           # brightest channel over the second, each scaled 0-1
NEAR_FRAMES, NEAR_UM = 8, 40  # two changes never closer than this in both


#: `planned` failed on the test half (11.6% of coincidences joined); `tightened` was picked there, before the held half.
RULES = {"planned": {"volume": 1.5, "reach": 1.0}, "tightened": {"volume": 1.5, "reach": 0.8}}


def equivalent_diameter(volume):
    """Diameter of the sphere with this volume."""
    return np.cbrt(6.0 * volume / np.pi)


def cut_cell_candidates(track_df: pd.DataFrame, cells: pd.DataFrame, rule: dict) -> pd.DataFrame:
    """Every track A that ends in the frame another track B starts, B within one cell diameter of A.

    `track_df` is btrack's output without its gap rows, before short tracks are dropped; `cells` has one row
    per label: `label_id`, `x, y, z` and `volume` in µm. The diameter is A's in the frame before. Only pairs
    with a cell of A one frame before and of B one frame after, so there is something to compare with.
    `joined` is the rule: both pieces add up to the whole cell before and after within `rule["volume"]`, no
    further apart than `rule["reach"]` diameters, and neither track has a second partner.
    """
    at = pd.Index(cells["label_id"]).get_indexer(track_df["label_id"].astype(np.int64))
    df = track_df[["track_id", "parent", "t", "label_id"]].astype(np.int64)
    df[["x", "y", "z", "volume"]] = cells[["x", "y", "z", "volume"]].to_numpy(dtype=np.float64)[at]
    df = df.sort_values(["track_id", "t"])
    by_id = df.groupby("track_id")
    # a division: the parent ends and its daughters start, which is not a cut
    divided = df.loc[df["parent"] != df["track_id"], "parent"].unique()

    def edge(piece: int, whole: int, side: str) -> pd.DataFrame:
        """Each track's cell in the shared frame, with the whole cell's volume one frame further in."""
        e = by_id.nth(piece).merge(by_id.nth(whole)[["track_id", "t", "volume"]], on="track_id",
                                   suffixes=("", "_whole"))
        e = e[(e["t"] - e["t_whole"]).abs() == 1]
        return e.rename(columns={c: f"{c}_{side}" for c in e.columns if c != "t"})

    a, b = edge(-1, -2, "a"), edge(0, 1, "b")
    a = a[~a["track_id_a"].isin(divided)]
    b = b[b["parent_b"] == b["track_id_b"]]
    m = a.merge(b, on="t")
    m = m[m["track_id_a"] != m["track_id_b"]]
    dist = np.sqrt(sum((m[f"{c}_a"] - m[f"{c}_b"]) ** 2 for c in "xyz"))
    both = m["volume_a"] + m["volume_b"]
    out = pd.DataFrame({
        "a": m["track_id_a"], "b": m["track_id_b"], "t": m["t"],
        "label_a": m["label_id_a"], "label_b": m["label_id_b"], "dist": dist,
        "diameter": equivalent_diameter(m["volume_whole_a"]),
        "ratio_before": both / m["volume_whole_a"], "ratio_after": both / m["volume_whole_b"]})
    out = out[out["dist"] <= out["diameter"]].reset_index(drop=True)
    kept = lambda r: r.between(1 / rule["volume"], rule["volume"])
    out["only"] = ~out["a"].duplicated(keep=False) & ~out["b"].duplicated(keep=False)
    out["joined"] = (kept(out["ratio_before"]) & kept(out["ratio_after"])
                     & out["only"] & (out["dist"] <= rule["reach"] * out["diameter"]))
    return out


class _Quiet:
    def log(self, *_):
        pass

    progress = log


def halves(images: dict, seed: int = SPLIT_SEED) -> dict:
    """`{"test": [...], "held": [...]}` image uids; `images` maps uid → its mouse and date."""
    groups = sorted(set(images.values()))
    order = np.random.default_rng(seed).permutation(len(groups))
    test = {groups[i] for i in order[:(len(groups) + 1) // 2]}
    return {"test": sorted(u for u, g in images.items() if g in test),
            "held": sorted(u for u, g in images.items() if g not in test)}


class Movie:
    def __init__(self, image_dir: pathlib.Path, value_name: str):
        meta = json.loads((image_dir / "ccid.json").read_text(encoding="utf-8"))
        m = meta["meta"]
        self.sizes = [float(m[f"PhysicalSize{a}"]) for a in "ZYX"]
        stored = next(m["funParams"][k] for k in ("tracking.bayesian_track_measures", "tracking.bayesian_tracking")
                      if k in m["funParams"])
        # noiseProcessing: a stored value had no effect before the Q fix, so 1 is what those runs used
        self.tracker = BayesianTrackingUtils(
            {**stored, "noiseProcessing": 1, "taskDir": str(image_dir), "physicalSizes": self.sizes,
             "btrackConfig": str(CONFIG)}, _Quiet())
        colours = [f"mean_intensity_{i}" for i, n in enumerate(versioned_get_field_at(meta, "imChannelNames")) if n != "AF"]
        table, store = segmentation_paths(image_dir.parents[1], image_dir.name, value_name)
        view = LabelPropsView(str(table))
        raw = view.view_cols(["area", *colours]).view_centroid_cols().as_df()
        um = scale_centroids(raw, self.sizes)
        self.voxel = float(np.prod(self.sizes))
        self.cells = pd.DataFrame({"t": um.centroid_t, "x": um.centroid_x, "y": um.centroid_y, "z": um.centroid_z,
                                   "label_id": um.label.astype(np.int64),
                                   "volume": um.area.astype(float) * self.voxel}).set_index("label_id", drop=False)
        self.cells.index.name = None
        c = raw[colours].to_numpy(float)
        lo, hi = np.percentile(c, 10, 0), np.percentile(c, 95, 0)
        self.colour = pd.DataFrame((c - lo) / (hi - lo), index=self.cells.index)
        self.labels = zarr_utils.open_as_zarr(str(store))[0][0]
        self._xyz = dict(zip(self.cells.index, self.cells[["x", "y", "z"]].to_numpy(float)))
        self._diameter = dict(zip(self.cells.index, equivalent_diameter(self.cells.volume.to_numpy())))
        self.tracks = self.track(self.cells)
        self.at = {(r.track_id, r.t): r.label_id for r in self.tracks.itertuples()}

    def track(self, cells):
        return self.tracker._track(cells[["t", "x", "y", "z", "label_id"]]).dropna()

    def steady(self, before: int, after: int):
        """`(track, t)` where the track has a cell in every frame from `t - before` to `t + after`."""
        return [(i, t) for i, t in self.at if all((i, t + d) in self.at for d in range(-before, after + 1))]

    def diameter(self, label) -> float:
        return self._diameter[label]

    def xyz(self, label):
        return self._xyz[label]


def spread(items, n, movie, rng):
    """Up to `n` of `items` (`(…, label, t)` last), in random order, none close to another in space and time."""
    out, placed = [], []
    for i in rng.permutation(len(items)):
        label, t = items[i][-2:]
        p = movie.xyz(label)
        if all(abs(t - u) > NEAR_FRAMES or np.linalg.norm(p - q) > NEAR_UM for u, q in placed):
            out.append(items[i])
            placed.append((t, p))
        if len(out) == n:
            break
    return out


def cut(movie, label, t, rng):
    """The two pieces of a cell cut across its long axis, as cell rows; None if a piece would be empty."""
    half = movie.diameter(label) * 1.5
    centre = movie.xyz(label) / np.array([movie.sizes[2], movie.sizes[1], movie.sizes[0]])
    frame = [slice(max(0, int(c - half / s)), int(c + half / s) + 2) for c, s in zip(centre[::-1], movie.sizes)]
    crop = np.asarray(movie.labels[(int(t), *frame)])
    vox = np.argwhere(crop == label) + np.array([f.start for f in frame])
    if len(vox) < 20:
        return None
    um = vox * np.array(movie.sizes)
    axis = np.linalg.svd(um - um.mean(0), full_matrices=False)[2][0]
    along = (um - um.mean(0)) @ axis
    small = along <= np.quantile(along, rng.uniform(0.15, 0.5))
    rows = []
    for k, part in enumerate((um[small], um[~small])):
        if not len(part):
            return None
        z, y, x = part.mean(0)
        rows.append(dict(t=t, x=x, y=y, z=z, volume=len(part) * movie.voxel, label_id=label if k else None))
    return rows


def plant_cuts(movie, rng):
    trees = {t: (cKDTree(g[["x", "y", "z"]]), g.index) for t, g in movie.cells.groupby("t")}
    kinds = {"alone": [], "crowded": []}
    for i, t in movie.steady(3, 3):
        label = movie.at[i, t]
        near = len(trees[t][0].query_ball_point(movie.xyz(label), 2 * movie.diameter(label))) > 1
        kinds["crowded" if near else "alone"].append((i, label, t))
    picked = spread(kinds["alone"], PLANTS // 2, movie, rng), spread(kinds["crowded"], PLANTS // 2, movie, rng)
    rows, planted, new = [], [], int(movie.cells.index.max())
    for kind, items in zip(kinds, picked):
        for i, label, t in items:
            pieces = cut(movie, label, t, rng)
            if pieces is None:
                continue
            new += 1
            pieces[0]["label_id"] = new
            rows += pieces
            planted.append((kind, movie.at[i, t - 1], movie.at[i, t + 1]))
    pieces = pd.DataFrame(rows).astype({"label_id": np.int64}).set_index("label_id", drop=False)
    pieces.index.name = None
    cells = pd.concat([movie.cells.drop(index=pieces.index, errors="ignore"), pieces[movie.cells.columns]])
    return [dict(kind=k, **case) for (k, _, _), case in zip(planted, look_up(movie, cells, [p[1:] for p in planted]))]


def look_up(movie, cells, planted) -> list[dict]:
    """Track the changed cells; for each `(cell before, cell after)`: is it one track, and if not, what the
    rule sees: the handover's distance in diameters, both volume ratios and whether it has one partner."""
    tracks = movie.track(cells)
    of = tracks.set_index("label_id").track_id
    last = tracks.groupby("track_id").t.max()
    found = cut_cell_candidates(tracks, cells, RULES["planned"]).set_index(["a", "b"])
    out = []
    for x, y in planted:
        a, b = of.get(x), of.get(y)
        case = dict(broken=bool(a is None or a != b), seen=(a, b) in found.index,
                    goes_on=bool(a is not None and last[a] > movie.cells.t[x] + 1))
        if case["seen"]:
            f = found.loc[(a, b)]
            case |= dict(reach=float(f.dist / f.diameter), before=float(f.ratio_before),
                         after=float(f.ratio_after), only=bool(f.only))
        out.append(case)
    return out


def joins(case: dict, rule: dict) -> bool:
    v = rule["volume"]
    return bool(case["seen"] and case["only"] and case["reach"] <= rule["reach"]
                and all(1 / v <= case[k] <= v for k in ("before", "after")))


def edge_ratios(movie):
    """Volume of a track's last cell over the one before, and of its first over the next, away from cuts."""
    pairs = cut_cell_candidates(movie.tracks, movie.cells, RULES["planned"])
    ends, starts = [], []
    tmax = movie.cells.t.max()
    for i, g in movie.tracks.sort_values("t").groupby("track_id"):
        if len(g) < 3:
            continue
        v = movie.cells.volume[g.label_id].to_numpy()
        if g.t.iloc[-1] < tmax and i not in set(pairs.a):
            ends.append(v[-1] / v[-2])
        if g.t.iloc[0] > 0 and i not in set(pairs.b):
            starts.append(v[0] / v[1])
    return np.array(ends), np.array(starts)


def plant_coincidences(movie, rng):
    colour = {}
    for i, g in movie.tracks.groupby("track_id"):
        c = movie.colour.loc[g.label_id].mean().to_numpy()
        order = np.argsort(c)
        colour[i] = order[-1] if c[order[-1]] - c[order[-2]] > CLEAR_COLOUR else None
    ends, starts = movie.steady(2, 0), set(movie.steady(0, 2))
    by_t: dict = {}
    for j, t in starts:
        if colour[j] is not None:
            by_t.setdefault(t, []).append(j)
    pairs = []
    for i, t in ends:
        if colour[i] is None:
            continue
        x, reach = movie.at[i, t], movie.diameter(movie.at[i, t - 1])
        for j in by_t.get(t, ()):
            if colour[j] != colour[i] and np.linalg.norm(movie.xyz(x) - movie.xyz(movie.at[j, t])) <= reach:
                pairs.append((i, j, x, t))
    used, chosen = set(), []
    for i, j, x, t in spread(pairs, len(pairs), movie, rng):
        if not {i, j} & used:
            used |= {i, j}
            chosen.append((i, j, x, t))
    r_end, r_start = edge_ratios(movie)
    cells, gone, planted = movie.cells.copy(), [], []
    for i, j, x, t in chosen[:PLANTS]:
        y = movie.at[j, t]
        cells.loc[x, "volume"] = cells.volume[movie.at[i, t - 1]] * rng.choice(r_end)
        cells.loc[y, "volume"] = cells.volume[movie.at[j, t + 1]] * rng.choice(r_start)
        gone += [l for (k, u), l in movie.at.items() if (k == i and u > t) or (k == j and u < t)]
        planted.append((movie.at[i, t - 1], movie.at[j, t + 1]))
    return look_up(movie, cells.drop(index=gone), planted)


def run(image_dir: str, value_name: str, rep: int) -> dict:
    movie, rng = Movie(pathlib.Path(image_dir), value_name), np.random.default_rng([SPLIT_SEED, rep])
    return {"cuts": plant_cuts(movie, rng), "coincidences": plant_coincidences(movie, rng)}


def summary(results: list[dict], rule: dict) -> dict:
    broken = [c for r in results for c in r["cuts"] if c["broken"]]
    seen = [c for r in results for c in r["coincidences"] if c["seen"]]
    share = lambda cases: round(float(np.mean([joins(c, rule) for c in cases])), 3) if cases else None
    return {"rule": rule, "cuts": sum(len(r["cuts"]) for r in results), "broken": len(broken),
            "restored": share(broken),
            **{f"restored_{k}": share([c for c in broken if c["kind"] == k]) for k in ("alone", "crowded")},
            "broken_old_track_goes_on": sum(c["goes_on"] and not c["seen"] for c in broken),
            "broken_seen_by_rule": sum(c["seen"] for c in broken),
            "coincidences": sum(len(r["coincidences"]) for r in results), "reached": len(seen),
            "joined": share(seen)}


def colour_check(image_dir, value_name):
    """Per rule, the joins it makes with nothing planted: how many have a clear colour on both sides (mean of
    up to four frames before and after), and how many of those change colour, so join two cells."""
    movie = Movie(pathlib.Path(image_dir), value_name)
    by_track = dict(list(movie.tracks.groupby("track_id")))

    def colour(track, first, last):
        g = by_track[track]
        g = g[g.t.between(first, last)]
        if g.empty:
            return -1
        mean = movie.colour.loc[g.label_id].mean().to_numpy()
        top = np.sort(mean)
        return int(mean.argmax()) if top[-1] - top[-2] > CLEAR_COLOUR else -1
    out = {}
    for name, rule in RULES.items():
        c = cut_cell_candidates(movie.tracks, movie.cells, rule)
        c = c[c.joined]
        pairs = [(colour(a, t - 4, t - 1), colour(b, t + 1, t + 4)) for a, b, t in zip(c.a, c.b, c.t)]
        clear = [p for p in pairs if min(p) >= 0]
        out[name] = {"joins": len(pairs), "clear": len(clear), "colour_changes": sum(x != y for x, y in clear)}
    return out


def main():
    p = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    p.add_argument("--project", type=pathlib.Path, required=True)
    p.add_argument("--value-name", required=True)
    p.add_argument("--half", choices=["test", "held"], help="which half to plant in")
    p.add_argument("--colour", action="store_true", help="instead: score the joins the rule makes in every unmodified movie")
    p.add_argument("--drop", default="", help="image uids left out, comma separated")
    p.add_argument("--reps", type=int, default=3)
    p.add_argument("--jobs", type=int, default=10)
    p.add_argument("--out", type=pathlib.Path)
    a = p.parse_args()
    images = {}
    for f in sorted((a.project / "1").glob("*/ccid.json")):
        if segmentation_paths(a.project, f.parent.name, a.value_name)[0] and f.parent.name not in a.drop.split(","):
            attr = json.loads(f.read_text(encoding="utf-8"))["attr"]
            images[f.parent.name] = (attr["Mouse"], attr["Date"])
    if a.colour:
        with cf.ProcessPoolExecutor(a.jobs) as pool:
            got = list(pool.map(colour_check, [str(a.project / "1" / u) for u in images], [a.value_name] * len(images)))
        print(json.dumps({k: {n: sum(g[k][n] for g in got) for n in got[0][k]} for k in RULES}, indent=1))
        return
    if not a.half:
        p.error("--half or --colour")
    chosen = halves(images)[a.half]
    with cf.ProcessPoolExecutor(a.jobs) as pool:
        jobs = [pool.submit(run, str(a.project / "1" / u), a.value_name, r) for r in range(a.reps) for u in chosen]
        results = [j.result() for j in jobs]
    out = {"half": a.half, "groups": len({images[u] for u in chosen}), "movies": len(chosen),
           "rules": {k: summary(results, rule) for k, rule in RULES.items()}}
    print(json.dumps(out, indent=1))
    if a.out:
        write_json_atomic(a.out, {**out, "results": results})


if __name__ == "__main__":
    main()
