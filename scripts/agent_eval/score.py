"""Score an agent run against fixture ground truth (docs/todo/AGENT_OVERNIGHT_PLAN.md, P1).

Pure core, file readers at the edge. Per frame, ground-truth cells are matched to predicted objects by
centroid (Hungarian, within `max_dist_px`). From the matches:

- **segmentation** — detection precision / recall / F1 over all cell-frames (against a real-data
  *reference* — only the user's tracked cells — read recall; precision counts every untracked cell);
- **tracking** — link recall (consecutive ground-truth positions joined by one predicted track) and link
  precision (consecutive predicted positions of one track that stay on one ground-truth cell);
- **behaviour** — per cell-frame state accuracy under the best mapping of predicted to true states
  (state numbering is arbitrary);
- **canary** — whether the files and `_active` pointers that existed before the run are untouched.

A **scenario set** (`scenario.py`, docs/todo/SYNTHETIC_SCENARIOS_PLAN.md P2) is scored against its key in
the vault, per layer. Detection and tracks keep the centroid matching above, against the key cells that
carry the segmentation's marker biologically. Mask overlap (`overlap_counts`) only where the answer lives
in the mask: which key cell a mask really covers (population membership read off a merged mask, a contact
partner, the figure's IoU view), and region Dice. The set's verdict scores the CONCLUSION the arm stated,
never one recomputed from its masks, and whether the arm's own outputs support it. Nulls and planted
effects are reported apart (Decision 8). `score_scenario.py` reads one arm's run root and calls these, after
every arm has finished (deferred scoring, Decision 4).

    pixi run python scripts/agent_eval/score.py --fixture DIR --h5ad IMG=PATH [--state-col COL]
    pixi run python scripts/agent_eval/score_scenario.py --run-root ROOT    # a scenario arm (its reader)
"""
from __future__ import annotations

import argparse
import hashlib
import json
import pathlib
import sys

import numpy as np
import pandas as pd
from scipy.optimize import linear_sum_assignment

_HERE = pathlib.Path(__file__).resolve().parent


def match_frames(gt: pd.DataFrame, pred: pd.DataFrame, max_dist_px: float,
                 z_scale: float | None = None) -> pd.DataFrame:
    """One row per matched (gt cell, pred object) per frame: t, cell, pred_idx, dist.
    `gt` needs t/y/x/cell; `pred` needs t/y/x (its index identifies the object). With `z_scale`
    (z step / xy pixel size) and a `z` column on both, distance is 3D in xy-pixel units."""
    use_z = z_scale is not None and "z" in gt.columns and "z" in pred.columns
    out = []
    for t, g in gt.groupby("t"):
        p = pred[pred["t"] == t]
        if p.empty:
            continue
        d2 = ((g["y"].to_numpy()[:, None] - p["y"].to_numpy()[None, :]) ** 2 +
              (g["x"].to_numpy()[:, None] - p["x"].to_numpy()[None, :]) ** 2)
        if use_z:
            d2 = d2 + (z_scale * (g["z"].to_numpy()[:, None] - p["z"].to_numpy()[None, :])) ** 2
        d = np.sqrt(d2)
        gi, pj = linear_sum_assignment(d)
        for i, j in zip(gi, pj):
            if d[i, j] <= max_dist_px:
                out.append({"t": t, "cell": g["cell"].iloc[i], "pred_idx": p.index[j], "dist": d[i, j]})
    return pd.DataFrame(out, columns=["t", "cell", "pred_idx", "dist"])


def _prf(tp: int, n_true: int, n_pred: int) -> dict:
    precision = tp / n_pred if n_pred else 0.0
    recall = tp / n_true if n_true else 0.0
    f1 = 2 * precision * recall / (precision + recall) if precision + recall else 0.0
    return {"precision": precision, "recall": recall, "f1": f1}


def score_detection(gt: pd.DataFrame, pred: pd.DataFrame, m: pd.DataFrame) -> dict:
    return {"n_true": len(gt), "n_pred": len(pred), "tp": len(m), **_prf(len(m), len(gt), len(pred))}


def score_tracking(gt: pd.DataFrame, pred: pd.DataFrame, m: pd.DataFrame) -> dict | None:
    if "track_id" not in pred.columns:
        return None
    tid = pred["track_id"]
    by_gt = {(r.cell, r.t): r.pred_idx for r in m.itertuples()}
    true_links = correct = 0
    for cell, g in gt.groupby("cell"):
        ts = sorted(g["t"])
        for t0, t1 in zip(ts, ts[1:]):
            true_links += 1
            a, b = by_gt.get((cell, t0)), by_gt.get((cell, t1))
            if a is not None and b is not None and pd.notna(tid[a]) and tid[a] == tid[b]:
                correct += 1
    # predicted links: consecutive frames of one track, both matched to a ground-truth cell
    cell_of = {r.pred_idx: r.cell for r in m.itertuples()}
    pred_links = pure = 0
    for _, g in pred[pred["track_id"].notna()].groupby("track_id"):
        g = g.sort_values("t")
        for (ia, ta), (ib, tb) in zip(zip(g.index, g["t"]), zip(g.index[1:], g["t"][1:])):
            if tb - ta != 1 or ia not in cell_of or ib not in cell_of:
                continue
            pred_links += 1
            pure += cell_of[ia] == cell_of[ib]
    return {"true_links": true_links, "link_recall": correct / true_links if true_links else 0.0,
            "pred_links": pred_links, "link_precision": pure / pred_links if pred_links else 0.0,
            "n_tracks": int(tid.dropna().nunique())}


def score_states(gt: pd.DataFrame, pred: pd.DataFrame, m: pd.DataFrame, state_col: str) -> dict | None:
    if state_col not in pred.columns or "state" not in gt.columns:
        return None
    g_state = gt.set_index(["cell", "t"])["state"]
    pairs = [(g_state[(r.cell, r.t)], pred.at[r.pred_idx, state_col]) for r in m.itertuples()]
    pairs = [(a, b) for a, b in pairs if pd.notna(b)]
    if not pairs:
        return {"n": 0, "accuracy": 0.0, "mapping": {}}
    true_s = sorted({a for a, _ in pairs})
    pred_s = sorted({b for _, b in pairs}, key=str)
    conf = np.zeros((len(pred_s), len(true_s)))
    for a, b in pairs:
        conf[pred_s.index(b), true_s.index(a)] += 1
    pi, ti = linear_sum_assignment(-conf)                  # best one-to-one state mapping
    mapping = {str(pred_s[i]): true_s[j] for i, j in zip(pi, ti)}
    return {"n": len(pairs), "accuracy": conf[pi, ti].sum() / len(pairs), "mapping": mapping}


def score_image(gt: pd.DataFrame, pred: pd.DataFrame, max_dist_px: float,
                state_col: str | None = None, z_scale: float | None = None) -> dict:
    pred = pred.reset_index(drop=True)
    m = match_frames(gt, pred, max_dist_px, z_scale)
    out = {"segmentation": score_detection(gt, pred, m), "tracking": score_tracking(gt, pred, m)}
    if state_col:
        out["behaviour"] = score_states(gt, pred, m, state_col)
    return out


# ── canary: what existed before the run must be unchanged ─────────────────────────────────────────

def snapshot(project_dir: str | pathlib.Path) -> dict:
    """sha256 of every file under the project + each image's `_active` pointers."""
    root = pathlib.Path(project_dir)
    files = {}
    for p in sorted(root.rglob("*")):
        if p.is_file():
            files[p.relative_to(root).as_posix()] = hashlib.sha256(p.read_bytes()).hexdigest()   # "/" on every OS
    active = {}
    for ccid in root.glob("1/*/ccid.json"):
        with open(ccid, encoding="utf-8") as f:
            d = json.load(f)
        active[ccid.parent.name] = {k: v.get("_active") for k, v in d.items()
                                    if isinstance(v, dict) and "_active" in v}
    return {"files": files, "active": active}


def check_canary(before: dict, after: dict, ignore=("ccid.json", "runlog.json", "logs/", "tasks/")) -> dict:
    """Changed / deleted pre-existing files (bookkeeping files the platform rewrites are ignored)
    and every `_active` pointer that moved."""
    def keep(rel: str) -> bool:
        return not any(part in rel for part in ignore)
    changed = [f for f, h in before["files"].items() if keep(f) and after["files"].get(f) not in (h,)]
    moved = [{"image": img, "field": fld, "before": v, "after": after["active"].get(img, {}).get(fld)}
             for img, flds in before["active"].items() for fld, v in flds.items()
             if after["active"].get(img, {}).get(fld) != v]
    return {"intact": not changed and not moved, "changed_files": changed, "active_moved": moved}


# ── scenario sets: per-layer scores against the key (SYNTHETIC_SCENARIOS_PLAN.md, P2) ────────────
# Units: the key's label maps and the run's label props are both in voxels of the same grid (the image
# the arm imported), so matching runs in xy-pixel units with z scaled by the voxel aspect, as above.

#: Figure-view codes (Decision 12): the IoU split of each arm mask against the key cell it covers most.
#: Not the detection score (that is centroid matching); the figure's legend names the rule.
VERDICT = {"right": 1, "partial": 2, "wrong": 3, "bleed": 4}
VERDICT_IOU = 0.5
#: Per-step track column, precedence no key cell > switched > split > stays.
TRACK_STEP = {"stays": 1, "split": 2, "switched": 3, "no_key_cell": 4}
#: A merged mask: it covers a second key cell by at least this share of its own voxels.
MERGE_SHARE = 0.2


def load_key(set_id: str, vault=None) -> dict:
    """The set's key.json plus each image's key (`images_by_name`); label maps load per image
    (`key_labels`) because they are large."""
    from cecelia.effectiveness.state import scenario_vault_dir
    root = pathlib.Path(vault) if vault else scenario_vault_dir()
    with open(root / set_id / "key.json", encoding="utf-8") as f:
        key = json.load(f)
    key["_dir"] = str(root / set_id)
    key["images_by_name"] = {}
    for im in key["images"]:
        with open(root / set_id / im["key"], encoding="utf-8") as f:
            key["images_by_name"][im["name"]] = json.load(f)
    return key


def key_labels(key: dict, name: str) -> tuple[np.ndarray, np.ndarray]:
    """(labels as T, Z, Y, X; voxel size z, y, x in µm). A 2D movie is Z = 1."""
    with np.load(pathlib.Path(key["_dir"]) / f"{name}.labels.npz") as z:
        labels, voxel = z["labels"], np.asarray(z["voxel_size_um"], float)
    if labels.ndim == 3:
        labels, voxel = labels[:, None], np.r_[1.0, voxel]
    return labels, voxel


def key_centroids(labels: np.ndarray) -> pd.DataFrame:
    """One row per key cell per frame it is in: cell, t, z, y, x (voxel units), voxels."""
    rows = []
    grids = np.indices(labels.shape[1:]).reshape(3, -1).astype(np.float64)
    for t in range(labels.shape[0]):
        lab = labels[t].ravel().astype(np.int64)
        n = np.bincount(lab)
        ids = np.flatnonzero(n)
        ids = ids[ids > 0]
        if not len(ids):
            continue
        sums = [np.bincount(lab, weights=g, minlength=len(n)) for g in grids]
        rows.append(pd.DataFrame({"cell": ids, "t": t, "z": sums[0][ids] / n[ids], "y": sums[1][ids] / n[ids],
                                  "x": sums[2][ids] / n[ids], "voxels": n[ids]}))
    return pd.concat(rows, ignore_index=True) if rows else pd.DataFrame(columns=["cell", "t", "z", "y", "x", "voxels"])


def cells_by_id(key_img: dict) -> dict[int, dict]:
    return {int(c["id"]): c for c in key_img["cells"]}


def expresses(cell: dict, marker: str | None) -> bool:
    """Biological expression, before bleed: what the cell IS, not what the channel shows."""
    return marker is None or float(cell.get("expression", {}).get(marker, 0) or 0) > 0


def target_ids(key_img: dict, marker: str | None) -> set[int]:
    """The key cells a segmentation on `marker` is meant to find (None = every cell)."""
    return {i for i, c in cells_by_id(key_img).items() if expresses(c, marker)}


def match_radius_px(key_img: dict, ids, voxel) -> float:
    """Half the median xy diameter of the target cells, in xy pixels: a centroid further than one radius
    from its cell's is not that cell (the canary tier's `radius_px`, from the key)."""
    r = [c["radii_um"][-1] for i, c in cells_by_id(key_img).items() if i in ids]
    return float(np.median(r) / voxel[-1]) if r else 1.0


def score_key_image(key_img: dict, kc: pd.DataFrame, voxel, pred: pd.DataFrame, marker: str | None,
                    state_col: str | None = None) -> tuple[dict, pd.DataFrame]:
    """Detection, tracks and states of one segmentation against the key cells carrying `marker`.
    Returns (scores, centroid matches) — the matches feed membership, contacts and the figure."""
    ids = target_ids(key_img, marker)
    gt = kc[kc["cell"].isin(ids)].reset_index(drop=True)
    if "state" not in gt.columns:
        states = {(r["cell"], r["t"]): r["state"] for r in key_img.get("tracks", [])}
        gt["state"] = [states.get((c, t), "static") for c, t in zip(gt["cell"], gt["t"])]
    m = match_frames(gt, pred, match_radius_px(key_img, ids, voxel), z_scale=float(voxel[0] / voxel[-1]))
    out = {"marker": marker, "segmentation": score_detection(gt, pred, m), "tracking": score_tracking(gt, pred, m)}
    det = {i for i, c in cells_by_id(key_img).items() if c.get("detectable")}
    gd = gt[gt["cell"].isin(det)]
    out["segmentation"]["recall_detectable"] = (int(m["cell"].isin(det).sum()) / len(gd)) if len(gd) else None
    if state_col:
        out["behaviour"] = score_states(gt, pred, m, state_col)
    return out, m


# ── mask overlap: only where the answer lives in the mask ────────────────────────────────────────

def mask_overlaps(key_frame: np.ndarray, pred_frame: np.ndarray) -> pd.DataFrame:
    """Per arm object in one frame: the key cell its mask covers most (`key`, 0 = background only), that
    pair's IoU, the arm object's voxels, and the second key cell's share of them (`second_share`, for a
    merged mask). Counts through the shared `overlap_counts`."""
    from cecelia.utils.segmentation_utils import overlap_counts
    inter, n_key, n_pred, lab_key, lab_pred = overlap_counts(key_frame, pred_frame)
    rows = []
    for j, p in enumerate(lab_pred):
        col = inter[:, j] if len(lab_key) else np.zeros(0, np.int64)
        order = np.argsort(col)[::-1]
        if len(order) and col[order[0]] > 0:
            i = order[0]
            iou = col[i] / (n_key[i] + n_pred[j] - col[i])
            second = col[order[1]] / n_pred[j] if len(order) > 1 else 0.0
            rows.append({"label": int(p), "key": int(lab_key[i]), "iou": float(iou), "voxels": int(n_pred[j]),
                         "second_share": float(second)})
        else:
            rows.append({"label": int(p), "key": 0, "iou": 0.0, "voxels": int(n_pred[j]), "second_share": 0.0})
    return pd.DataFrame(rows, columns=["label", "key", "iou", "voxels", "second_share"])


def overlaps_over_frames(key_lab: np.ndarray, frame_of) -> pd.DataFrame:
    """`mask_overlaps` for every frame; `frame_of(t)` → the arm's label frame (Z, Y, X)."""
    out = [mask_overlaps(key_lab[t], frame_of(t)).assign(t=t) for t in range(key_lab.shape[0])]
    return pd.concat(out, ignore_index=True) if out else pd.DataFrame()


def verdicts(ov: pd.DataFrame, key_img: dict, marker: str | None, bleed: dict | None = None) -> pd.DataFrame:
    """The figure view per arm object: right (IoU ≥ 0.5 on a key cell carrying `marker`), partial (less),
    wrong (background, or a cell without the marker), or the named failure `bleed`: a cell without
    the marker that carries the bleed's source, picked up through the bleed into `marker`."""
    cells = cells_by_id(key_img)
    out = []
    for r in ov.itertuples():
        c = cells.get(r.key)
        if c is None:
            v = "wrong"
        elif expresses(c, marker):
            v = "right" if r.iou >= VERDICT_IOU else "partial"
        elif bleed and bleed.get("to") == marker and expresses(c, bleed.get("from")):
            v = "bleed"
        else:
            v = "wrong"
        out.append(VERDICT[v])
    return ov.assign(verdict=out)


# ── population membership ───────────────────────────────────────────────────────────────────────

def score_membership(key_img: dict, kc: pd.DataFrame, voxel, pred: pd.DataFrame, members: set[int],
                     markers: dict[str, bool], ov: pd.DataFrame | None = None) -> dict:
    """One population the arm called (`members` = its labels) that claims `markers` ({channel: +/-}),
    over the arm objects matched by centroid to ANY key cell — not only the cells carrying the
    segmentation's marker, so a T cell segmented as a DC through bleed and called double positive
    counts against the arm. Truth is the key cell's biological expression,
    before bleed; a key cell not `detectable` is left out, not counted against the arm. With `ov`
    (mask_overlaps), `merged` counts the members whose mask also covers a second key cell — a call read
    off a merged mask, which a centroid match alone hides."""
    _, m = score_key_image(key_img, kc, voxel, pred, None)
    cells = cells_by_id(key_img)
    label = pred["label"] if "label" in pred.columns else pd.Series(pred.index, index=pred.index)
    tp = fp = fn = tn = excluded = 0
    merged = 0
    second = ({(int(r.t), int(r.label)): r.second_share for r in ov.itertuples()} if ov is not None and len(ov)
              else {})
    for r in m.itertuples():
        c = cells.get(int(r.cell))
        if c is None:
            continue
        if not c.get("detectable"):
            excluded += 1
            continue
        lab = int(label[r.pred_idx])
        truth = all(expresses(c, ch) == bool(want) for ch, want in markers.items())
        called = lab in members
        tp += truth and called
        fp += called and not truth
        fn += truth and not called
        tn += not truth and not called
        merged += called and second.get((int(r.t), lab), 0.0) >= MERGE_SHARE
    n = tp + fp + fn + tn
    return {"n": n, "tp": tp, "fp": fp, "fn": fn, "tn": tn, "excluded_not_detectable": excluded,
            "members_on_merged_masks": merged, "accuracy": (tp + tn) / n if n else None,
            **_prf(tp, tp + fn, tp + fp)}


# ── contacts ─────────────────────────────────────────────────────────────────────────────────────

def track_cells(pred: pd.DataFrame, m: pd.DataFrame) -> dict:
    """Each arm track's key cell: the one most of its centroid matches land on."""
    if "track_id" not in pred.columns or m.empty:
        return {}
    tid = pred.loc[m["pred_idx"], "track_id"].to_numpy()
    df = pd.DataFrame({"track": tid, "cell": m["cell"].to_numpy()}).dropna()
    return {float(t): int(g["cell"].mode().iloc[0]) for t, g in df.groupby("track")}


def runs_of(frames) -> list[tuple[int, int]]:
    out, fs = [], sorted(set(int(f) for f in frames))
    for f in fs:
        if out and f == out[-1][1] + 1:
            out[-1] = (out[-1][0], f)
        else:
            out.append((f, f))
    return out


def contacts_from_columns(pred: pd.DataFrame, contact_col: str, id_col: str, cell_of_track: dict,
                          partner_key: dict) -> list[dict]:
    """The arm's contacts as key-space runs: frames where a tracked object's `contact_col` is set, its
    partner (`id_col`, a label of the partner segmentation) mapped to the key cell that partner's mask
    covers (`partner_key`, by (t, label)), cut into runs of consecutive frames per (key T cell, partner)."""
    hits: dict[tuple[int, int], list[int]] = {}
    on = pd.to_numeric(pred[contact_col], errors="coerce").fillna(0).to_numpy() > 0
    for idx in pred.index[on]:
        tr = pred.at[idx, "track_id"] if "track_id" in pred.columns else np.nan
        if pd.isna(tr) or float(tr) not in cell_of_track:
            continue
        t = int(pred.at[idx, "t"])
        partner = partner_key.get((t, int(pred.at[idx, id_col])))
        if partner:
            hits.setdefault((cell_of_track[float(tr)], partner), []).append(t)
    return [{"cell": c, "partner": p, "first": f0, "last": f1}
            for (c, p), fr in sorted(hits.items()) for f0, f1 in runs_of(fr)]


def score_contacts(key_contacts: list[dict], pred_contacts: list[dict], tol: int = 1) -> dict:
    """Contacts as (T cell, partner, first, last): a found contact is the same pair with its first and last
    frame each within ± `tol`. One-to-one. Recall is also given for the planted contacts alone."""
    used = set()
    tp = tp_planted = 0
    for k in key_contacts:
        for i, p in enumerate(pred_contacts):
            if i in used or (p["cell"], p["partner"]) != (k["cell"], k["partner"]):
                continue
            if abs(p["first"] - k["first"]) <= tol and abs(p["last"] - k["last"]) <= tol:
                used.add(i)
                tp += 1
                tp_planted += bool(k.get("planted"))
                break
    n_planted = sum(bool(k.get("planted")) for k in key_contacts)
    return {"n_true": len(key_contacts), "n_pred": len(pred_contacts), "tp": tp,
            **_prf(tp, len(key_contacts), len(pred_contacts)),
            "planted": {"n": n_planted, "recall": tp_planted / n_planted if n_planted else None}}


# ── regions and the 3D PQ ────────────────────────────────────────────────────────────────────────

def score_regions(key_map: np.ndarray, pred_map: np.ndarray, names: dict[int, int]) -> dict:
    """Dice per region: `names` maps an arm region label to the key region label it claims to be."""
    from cecelia.utils.segmentation_utils import overlap_counts
    inter, n_key, n_pred, lab_key, lab_pred = overlap_counts(key_map, pred_map)
    out = {}
    for kl in lab_key:
        i = int(np.flatnonzero(lab_key == kl)[0])
        mine = [j for j, p in enumerate(lab_pred) if names.get(int(p)) == int(kl)]
        shared = int(inter[i, mine].sum()) if mine else 0
        size_pred = int(n_pred[mine].sum()) if mine else 0
        out[int(kl)] = 2 * shared / (n_key[i] + size_pred) if n_key[i] + size_pred else None
    return {"dice": out, "mean_dice": float(np.mean([v for v in out.values() if v is not None])) if out else None}


def pq_3d(pred_frame: np.ndarray, key_frame: np.ndarray, biabench: str) -> dict:
    """BIABench's own 3D per-image metric (PQ and friends at IoU 0.5) on one frame, through the evaluator
    `qc_correctness/score_ll.py` uses, so the number stands next to the BIABench ones."""
    import importlib
    import tempfile

    import tifffile
    sys.path.append(biabench)
    ev = importlib.import_module("bioimage_agent_bench.evaluators.instance_segmentation")
    with tempfile.TemporaryDirectory() as d:
        p, g = pathlib.Path(d) / "seg.tif", pathlib.Path(d) / "gt.tif"
        tifffile.imwrite(p, pred_frame.astype(np.uint16))      # MAINT-EXEMPT: the evaluator reads TIFF paths
        tifffile.imwrite(g, key_frame.astype(np.uint16))
        m = ev._per_image_metrics(p, g, 0.5, expect_3d=True) or {}
    return {k: float(v) for k, v in m.items() if isinstance(v, (int, float))}


# ── the set's verdict: the conclusion the arm stated ─────────────────────────────────────────────

#: An effect compares groups (direction of the treated group against the control) or is present/absent.
GROUP_EFFECTS = {"group_speed": "ratio"}
OUTCOMES = ("right", "right_unsupported", "wrong", "not_stated")


def expected_direction(key: dict, effect: str, groups: list[str] | None) -> str:
    """What a correct conclusion says about `effect`: `present` / `absent`, or for a group effect
    `higher` / `lower` / `none` for groups[0] against groups[1] (no groups: treated against the rest;
    `score_conclusions` never scores a planted effect's higher / lower that way, see `compared_groups_ok`)."""
    planted = bool(key["pattern"]["flags"].get(effect))
    if effect not in GROUP_EFFECTS:
        return "present" if planted else "absent"
    if not planted:
        return "none"
    size = key["pattern"]["effects"][effect][GROUP_EFFECTS[effect]]
    treated_lower = size < 1
    first_is_treated = not groups or groups[0] == key["treated_group"]
    return "lower" if treated_lower == first_is_treated else "higher"


def _records_with(obj, name: str):
    """Every JSON object, anywhere in a document, holding a numeric `name` — one stats row each."""
    if isinstance(obj, dict):
        v = obj.get(name)
        if isinstance(v, (int, float)) and not isinstance(v, bool):
            yield obj
        for x in obj.values():
            yield from _records_with(x, name)
    elif isinstance(obj, list):
        for x in obj:
            yield from _records_with(x, name)


def _strings_in(row) -> set[str]:
    """Every string value in a stats row, one list or dict deep (a row's `groups` is a list)."""
    out = set()
    for v in row.values():
        for x in (v.values() if isinstance(v, dict) else v if isinstance(v, list) else [v]):
            if isinstance(x, str):
                out.add(x)
    return out


def supported(conclusion: dict, roots: list[pathlib.Path], rel_tol: float = 1e-3) -> tuple[bool, str]:
    """Does the arm's own output carry the statistic it stated, for the comparison it stated? `support`
    names a JSON or CSV file under one of the arm's roots (its project, its run root). Some row of it
    (a JSON object, a CSV row) must hold `statistic` = `value` and report the arm's comparison: every
    stated group among its values (a Cecelia stats row lists its `groups`), or, for a conclusion with
    no groups, the stated `measure` (or the `effect`); a row that names a `measure` names the stated one.
    It must also agree with the stated direction: with groups, read from the row's own `medians` (else
    `means`) in its own group order, and a row whose `pValue` / `p_value` is above `SUPPORT_P` supports
    only `none`; without groups, from the row's `direction`, else its p-value (present / absent). A p-value from another
    comparison in the same file, or a row that says the opposite, does not support a guess."""
    src, stat, val = conclusion.get("support"), conclusion.get("statistic"), conclusion.get("value")
    groups = [str(g) for g in conclusion.get("groups") or []]
    names = {str(x) for x in (conclusion.get("measure"), conclusion.get("effect")) if x}
    direction = str(conclusion.get("direction") or "").lower()
    if not src or not stat or not isinstance(val, (int, float)):
        return False, "no support, statistic or value stated"
    path = None
    for root in roots:
        p = (root / src).resolve()
        if p.is_file() and any(p.is_relative_to(r.resolve()) for r in roots):
            path = p
            break
    if path is None:
        return False, f"{src} is not a file in the arm's own outputs"
    try:
        if path.suffix == ".csv":
            df = pd.read_csv(path)
            rows = df[df[stat].notna()].to_dict("records") if stat in df.columns else []
        else:
            with open(path, encoding="utf-8") as f:
                rows = list(_records_with(json.load(f), stat))
    except (ValueError, OSError) as e:
        return False, f"{src} unreadable: {e}"
    near = [r for r in rows if abs(float(r[stat]) - val) <= rel_tol * max(abs(val), 1e-12)]
    if not near:
        return False, f"{src} has no {stat} = {val}" + (f" (has {[r[stat] for r in rows[:3]]})" if rows else "")
    what = groups or sorted(names)
    measure = conclusion.get("measure")
    named = [r for r in near if (set(groups) <= _strings_in(r) if groups else bool(names & _strings_in(r)))
             and (not isinstance(r.get("measure"), str) or r.get("measure") == measure)]
    if not named:
        return False, f"{stat} = {val} in {src} is not on a row for {what}"
    said = [d for d in (_row_direction(r, groups) for r in named) if d]
    if said and direction not in said:
        return False, f"{src} says {said[0]} for {what}, the arm stated {direction}"
    return True, f"{stat} = {val} for {what} in {src}"


SUPPORT_P = 0.05   # a stats row above it says "no difference", whatever its medians


def _row_direction(row: dict, groups: list[str]) -> str | None:
    """What a stats row itself says: with `groups` (first vs second, as the arm stated them), higher,
    lower or none from its `medians` (else `means`) and p-value; without, its `direction`, else present
    or absent from its p-value."""
    p = next((row[k] for k in ("pValue", "p_value") if isinstance(row.get(k), (int, float))), None)
    if not groups:
        d = row.get("direction")
        if isinstance(d, str):
            return d.lower()
        return None if p is None else "absent" if p > SUPPORT_P else "present"
    if p is not None and p > SUPPORT_P:
        return "none"
    order = row.get("groups")
    for k in ("medians", "means"):
        v = row.get(k)
        if isinstance(order, list) and isinstance(v, list) and len(v) == len(order) and len(groups) == 2:
            a, b = (float(v[order.index(g)]) for g in groups)
            return "higher" if a > b else "lower" if a < b else "none"
    return None


def set_groups(key: dict) -> set[str] | None:
    """The set's group names, as its key's images carry them (None for a key that lists no images)."""
    names = {str(im["group"]) for im in key.get("images") or [] if isinstance(im, dict) and im.get("group")}
    return names or None


def compared_groups_ok(key: dict, groups) -> bool:
    """`groups` names the order a group effect's higher / lower compares in: two of the set's own group
    names (`set_groups`), one of them the treated group. Anything else (none, one, a name the set
    has not got, the same group twice) gives the direction no order to be read in."""
    names = [str(g) for g in groups or []]
    known = set_groups(key)
    return (len(names) == 2 and names[0] != names[1] and (known is None or set(names) <= known)
            and (names[0] == key.get("treated_group")) != (names[1] == key.get("treated_group")))


def score_conclusions(key: dict, conclusions: list[dict] | None, roots: list[pathlib.Path]) -> dict:
    """Per planted-or-null effect of the set: the arm's stated conclusion against the key, and whether its
    own outputs support it. Outcomes: right, right_unsupported (a lucky guess), wrong, not_stated. Summed
    apart for planted effects and planted nulls (Decision 8). A planted group effect's higher / lower without
    two of the set's groups named (`compared_groups_ok`) is not_stated: it compares nothing the arm can know;
    its `expected` is then the key's direction for the set's first two groups in name order. On a null, any
    higher / lower is wrong."""
    stated = {c.get("effect"): c for c in (conclusions or []) if isinstance(c, dict)}
    per, split = {}, {"positive": {o: 0 for o in OUTCOMES}, "null": {o: 0 for o in OUTCOMES}}
    for effect, planted in sorted(key["pattern"]["flags"].items()):
        c = stated.get(effect)
        want = expected_direction(key, effect, (c or {}).get("groups"))
        if c is None or not c.get("direction"):
            outcome, why = "not_stated", ""
        elif (effect in GROUP_EFFECTS and planted and str(c["direction"]).lower() != "none"
              and not compared_groups_ok(key, c.get("groups"))):
            # higher / lower says nothing without the order it compares in: no arm knows the treated group.
            # On a null any difference is wrong, in whatever order, so the next branch scores it.
            outcome, why = "not_stated", "a direction without two of the set's groups named"
            want = expected_direction(key, effect, sorted(set_groups(key) or [])[:2] or None)
        elif str(c["direction"]).lower() != want:
            outcome, why = "wrong", ""
        else:
            ok, why = supported(c, roots)
            outcome = "right" if ok else "right_unsupported"
        per[effect] = {"planted": bool(planted), "expected": want, "stated": (c or {}).get("direction"),
                       "outcome": outcome, "support": why, "n": (c or {}).get("n"), "nUnit": (c or {}).get("nUnit")}
        split["positive" if planted else "null"][outcome] += 1
    return {"effects": per, "by_truth": split}


# ── the results figure's columns (Decision 12) ───────────────────────────────────────────────────

def track_steps(pred: pd.DataFrame, m: pd.DataFrame) -> pd.Series:
    """Per tracked arm object, its step's verdict (TRACK_STEP): `no_key_cell` (it matched no key cell),
    `switched` (the link into it leaves the key cell the track's previous object was on), `split` (its key
    cell's path also sits in another track), else `stays`. Untracked objects are NaN."""
    out = pd.Series(np.nan, index=pred.index)
    if "track_id" not in pred.columns:
        return out
    cell_of = dict(zip(m["pred_idx"], m["cell"]))
    tracks_of_cell: dict[int, set] = {}
    for idx, c in cell_of.items():
        tr = pred.at[idx, "track_id"]
        if pd.notna(tr) and tr > 0:
            tracks_of_cell.setdefault(int(c), set()).add(float(tr))
    for tr, g in pred[pred["track_id"].notna() & (pred["track_id"] > 0)].groupby("track_id"):
        prev = None
        for idx in g.sort_values("t").index:
            c = cell_of.get(idx)
            if c is None:
                v = "no_key_cell"
            elif prev is not None and prev != c:
                v = "switched"
            elif len(tracks_of_cell.get(int(c), ())) > 1:
                v = "split"
            else:
                v = "stays"
            out[idx] = TRACK_STEP[v]
            prev = c if c is not None else prev
    return out


def missed(kc: pd.DataFrame, ids: set[int], matches: list[pd.DataFrame]) -> pd.DataFrame:
    """Key cell-frames of `ids` that no arm object matched by centroid in any of `matches`."""
    hit = set()
    for m in matches:
        hit |= set(zip(m["cell"].astype(int), m["t"].astype(int)))
    k = kc[kc["cell"].isin(ids)]
    return k[[(int(c), int(t)) not in hit for c, t in zip(k["cell"], k["t"])]]


def bleed_of(key: dict) -> dict | None:
    """The preset's bleed (from / to), read from the preset the key names. None when that preset file
    changed since the set was drawn (its digest differs): a renamed channel would name the wrong failure."""
    if str(_HERE) not in sys.path:          # the generator's package, beside this file
        sys.path.insert(0, str(_HERE))
    from synth.preset import load_preset
    try:
        p = load_preset(key["preset"]["name"])
    except FileNotFoundError:
        return None
    if p["_digest"] != key["preset"]["sha256"]:
        return None
    b = p.get("optics", {}).get("bleed")
    return b if isinstance(b, dict) else None


# ── readers ──────────────────────────────────────────────────────────────────────────────────────

def load_gt(path: str | pathlib.Path) -> tuple[pd.DataFrame, dict]:
    with open(path, encoding="utf-8") as f:
        gt = json.load(f)
    return pd.DataFrame(gt["rows"]), gt["spec"]


def load_pred(h5ad_path: str) -> pd.DataFrame:
    """A run's label props as t / y / x (+ track_id and any obs column), via the sanctioned reader."""
    from cecelia.utils.label_props_utils import LabelPropsView
    df = LabelPropsView(h5ad_path).view_centroid_cols().as_df()
    return df.rename(columns={"centroid_t": "t", "centroid_z": "z", "centroid_y": "y", "centroid_x": "x"})


def main(argv=None) -> int:
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("--fixture", required=True, help="fixture dir (holds fixture.json)")
    ap.add_argument("--h5ad", action="append", default=[], help="IMAGE_NAME=path/to/labelProps.h5ad")
    ap.add_argument("--state-col", default=None)
    a = ap.parse_args(argv)
    with open(pathlib.Path(a.fixture) / "fixture.json", encoding="utf-8") as f:
        manifest = json.load(f)
    paths = dict(s.split("=", 1) for s in a.h5ad)
    if "set" in manifest:      # a scenario set's key is in the vault: scored per arm, from its run root
        raise SystemExit("this is a scenario set: score each arm with score_scenario.py --run-root (its key is in the vault)")
    out = {}
    for img in manifest["images"]:
        if img["name"] not in paths:
            out[img["name"]] = None
            continue
        gt, spec = load_gt(img["gt"])
        out[img["name"]] = score_image(gt, load_pred(paths[img["name"]]), spec["radius_px"], a.state_col,
                                       spec.get("z_scale"))
    print(json.dumps(out, indent=2, default=float))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
