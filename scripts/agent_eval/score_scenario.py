"""Score one arm of a scenario comparison against the set's key, from its run root
(docs/todo/SYNTHETIC_SCENARIOS_PLAN.md, P2). Deferred: it runs after every arm of the comparison has
finished (Decision 4), never during an arm's run.

The layers are `score.py`'s; this module reads an arm's outputs and hands them over:

- per new segmentation of each image: detection, tracks and states against the key cells that carry the
  segmentation's marker biologically (the arm's declared `segmentations`, else the marker that fits best,
  marked `markerInferred`), and the mask overlap the figure and the layers below read;
- `populations` the arm declared: membership against the key's biological expression;
- `contacts` the arm declared (a contact column on its tracked segmentation): key-space contact runs;
- the set's `conclusions`: what the arm stated, and whether its own outputs support it.

What the arm declares is its `RESULT {json}` line (`run_overnight.parse_result_line`), kept in its
`record.json` as `declared`; a chain arm has no record and passes `--declared FILE`. Fields, all optional:

    {"valueName": "tcells", "stateColumn": "...",
     "segmentations": {"tcells": "CD8", "dcs": "CD11c"},
     "populations": [{"valueName": "tcells", "popType": "flow", "path": "/dp", "markers": {"CD8": true, "CD11c": true}}],
     "contacts": {"valueName": "tcells", "column": "live.cell.contact#dcs", "idColumn": "live.cell.contact_id#dcs",
                  "partnerValueName": "dcs"},
     "conclusions": [{"effect": "group_speed", "direction": "lower", "groups": ["G2", "G1"], "measure": "speed",
                      "statistic": "pValue", "value": 0.01, "n": 3, "nUnit": "images",
                      "support": "stats/speed.json"}]}

`support` is the arm's own output carrying `statistic` = `value` on a row for its comparison: the stated
groups (Cecelia's stats rows list them), or for a conclusion without groups its `measure` / `effect`.

    pixi run python scripts/agent_eval/score_scenario.py --run-root ROOT [--declared FILE] [--biabench DIR]
"""
from __future__ import annotations

import argparse
import importlib.util
import json
import os
import pathlib
import sys
import tempfile

import numpy as np

from cecelia.effectiveness.proc_tree import run_tree
from cecelia.utils import zarr_utils
from cecelia.utils.atomic_io import write_json_atomic

HERE = pathlib.Path(__file__).resolve().parent
REPO = HERE.parents[1]


def _load(path: pathlib.Path, key: str):
    if key in sys.modules:
        return sys.modules[key]
    spec = importlib.util.spec_from_file_location(key, path)
    mod = importlib.util.module_from_spec(spec)
    sys.modules[key] = mod
    spec.loader.exec_module(mod)
    return mod


score = _load(HERE / "score.py", "agent_eval_score")


# ── an arm's outputs ─────────────────────────────────────────────────────────────────────────────

def label_frames_of(store: pathlib.Path):
    """`frame(t)` → one timepoint of a label store as (Z, Y, X), through the shared readers."""
    levels, _ = zarr_utils.open_as_zarr(str(store))
    arr = levels[0]
    order = zarr_utils.store_axes(str(store), arr.ndim, ["T", "Z", "Y", "X"][-arr.ndim:])
    axes, frame = zarr_utils.label_frames(arr, order, drop_z=False)
    has_z = "Z" in axes

    def frame_zyx(t: int) -> np.ndarray:
        f = frame(t)
        return f if has_z else f[None]
    return frame_zyx


def segmentation_paths(project_dir, image_uid: str, vn: str) -> tuple[pathlib.Path | None, pathlib.Path | None]:
    """(cell table, label store) of segmentation `vn`, as the image's ccid.json registers them."""
    from cecelia.utils import vn_versioning
    meta = pathlib.Path(project_dir) / "1" / image_uid
    with open(meta / "ccid.json", encoding="utf-8") as f:
        ccid = json.load(f)
    fn = vn_versioning.versioned_get_field_at(ccid, "label_props", vn)   # the `_latest` leaf
    h5ad = meta / "labelProps" / str(fn) if fn else None
    files = (ccid.get("labels") or {}).get(vn)
    store = files[0] if isinstance(files, list) and files else files
    zp = meta / "labels" / str(store) if isinstance(store, str) else None
    return (h5ad if h5ad and h5ad.is_file() else None), (zp if zp and zp.exists() else None)


def julia_members(run: dict, queries: list[dict]) -> list[set[int]]:
    """Each queried population's labels, from Cecelia's own gating (`pop_members.jl`), one Julia call."""
    if not queries:
        return []
    julia = os.environ.get("CECELIA_JULIA") or "julia"
    with tempfile.NamedTemporaryFile("w", suffix=".json", delete=False, encoding="utf-8") as f:
        json.dump(queries, f)
    try:
        p = run_tree([julia, "--project=app", str(HERE / "pop_members.jl"), run["devDir"], run["projectUid"],
                      f.name], cwd=REPO, text=True, encoding="utf-8", timeout=None)
        if p.returncode:
            raise RuntimeError(f"pop_members.jl failed:\n{p.stderr[-4000:]}")
    finally:
        os.unlink(f.name)
    return [set(map(int, x)) for x in json.loads(p.stdout.strip().splitlines()[-1])]


# ── per image ────────────────────────────────────────────────────────────────────────────────────

def score_image(key: dict, name: str, image_uid: str, project_dir, vns: list[str], declared: dict | None,
                members=None, biabench: str | None = None, keep: dict | None = None) -> dict:
    """Every layer for one image's new segmentations `vns`. `members(queries)` resolves declared
    populations; `keep` (a dict) receives the per-segmentation matches, overlaps and cell tables for the
    figure writer."""
    declared = declared or {}
    k = key["images_by_name"][name]
    labels, voxel = score.key_labels(key, name)
    kc = score.key_centroids(labels)
    segs = declared.get("segmentations") or {}
    state_col = declared.get("stateColumn")
    markers = [ch for ch in k["channels"] if any(score.expresses(c, ch) for c in k["cells"])]
    bleed = score.bleed_of(key)
    per_vn, ctx = {}, {}
    for vn in vns:
        h5ad, store = segmentation_paths(project_dir, image_uid, vn)
        if h5ad is None:
            continue
        pred = score.load_pred(str(h5ad)).reset_index(drop=True)
        col = state_col if state_col in pred.columns else next(
            (c for c in pred.columns if str(c).startswith("live.cell.hmm.state.")), None)
        if vn in segs:
            res, m = score.score_key_image(k, kc, voxel, pred, segs[vn], col)
            res["markerInferred"] = False
        else:   # the marker it fits best: an undeclared segmentation is scored at its most charitable
            tries = [score.score_key_image(k, kc, voxel, pred, mk, col) for mk in markers]
            res, m = max(tries, key=lambda rm: rm[0]["segmentation"]["f1"])
            res["markerInferred"] = True
        res["stateColumn"] = col
        ov = score.overlaps_over_frames(labels, label_frames_of(store)) if store is not None else None
        if ov is not None and len(ov):
            right = score.verdicts(ov, k, res["marker"], bleed)["verdict"]
            res["figureView"] = {"rule": f"IoU >= {score.VERDICT_IOU} right, else partial (not the detection score)",
                                 **{v: int((right == code).sum()) for v, code in score.VERDICT.items()}}
        if biabench and store is not None:
            ids = score.target_ids(k, res["marker"])
            frame = label_frames_of(store)
            pqs = [score.pq_3d(frame(t), np.where(np.isin(labels[t], list(ids)), labels[t], 0), biabench)
                   for t in range(labels.shape[0])]
            res["pq_3d"] = {m_: float(np.mean([p[m_] for p in pqs if m_ in p])) for m_ in (pqs[0] if pqs else {})}
        per_vn[vn] = res
        ctx[vn] = {"pred": pred, "m": m, "ov": ov, "store": store, "marker": res["marker"], "bleed": bleed}

    pops = [p for p in declared.get("populations") or [] if p.get("valueName") in ctx]
    if pops and members is not None:
        got = members([{"image": image_uid, "valueName": p["valueName"], "popType": p.get("popType", "flow"),
                        "path": p["path"]} for p in pops])
        for p, labs in zip(pops, got):
            c = ctx[p["valueName"]]
            per_vn[p["valueName"]].setdefault("membership", {})[p["path"]] = score.score_membership(
                k, kc, voxel, c["pred"], labs, p.get("markers") or {}, c["ov"])

    cd = declared.get("contacts") or {}
    tvn, pvn = cd.get("valueName"), cd.get("partnerValueName")
    if tvn in ctx and pvn in ctx and cd.get("column") in ctx[tvn]["pred"].columns and ctx[pvn]["ov"] is not None:
        c, pov = ctx[tvn], ctx[pvn]["ov"]
        partner = {(int(r.t), int(r.label)): int(r.key) for r in pov.itertuples() if r.key}
        found = score.contacts_from_columns(c["pred"], cd["column"], cd.get("idColumn", ""),
                                            score.track_cells(c["pred"], c["m"]), partner)
        per_vn[tvn]["contacts"] = score.score_contacts(k["contacts"], found)

    if keep is not None:
        keep.update({"labels": labels, "voxel": voxel, "kc": kc, "key_image": k, "segmentations": ctx})
    return per_vn


def score_set(run: dict, declared: dict | None, news: dict[str, list[str]], members=None,
              biabench: str | None = None, vault=None) -> dict:
    """`run_overnight.score_outputs`'s shape for a scenario set: per image name, `byValueName`."""
    with open(pathlib.Path(run["fixtureDir"]) / "fixture.json", encoding="utf-8") as f:
        key = score.load_key(json.load(f)["set"], vault)
    return {im["name"]: {"declared": (declared or {}).get("valueName"),
                         "byValueName": score_image(key, im["name"], im["uid"], run["projectDir"], news[im["uid"]],
                                                    declared, members, biabench)}
            for im in run["images"]}


def score_run_root(root, declared: dict | None = None, *, members=None, biabench: str | None = None,
                   vault=None) -> dict:
    """Deferred scoring of one arm: its run root's outputs and stated conclusions against the key.
    `declared` defaults to the RESULT line its `record.json` kept (`parse_result_line` of the final
    message); the scores come through `run_overnight.score_outputs`, the one run-root scorer. Writes
    `scored.json` beside the record."""
    runner = _load(HERE / "run_overnight.py", "agent_eval_run_overnight")
    root = pathlib.Path(root)
    with open(root / "run.json", encoding="utf-8") as f:
        run = json.load(f)
    if declared is None and (root / "record.json").is_file():
        with open(root / "record.json", encoding="utf-8") as f:
            declared = json.load(f).get("declared")
    with open(pathlib.Path(run["fixtureDir"]) / "fixture.json", encoding="utf-8") as f:
        set_id = json.load(f)["set"]
    key = score.load_key(set_id, vault)
    if members is None:
        members = lambda qs: julia_members(run, qs)   # noqa: E731
    scores = runner.score_outputs(run, declared, members, biabench=biabench, vault=vault)
    roots = [root, pathlib.Path(run["projectDir"])]
    out = {"set": set_id, "declared": declared, "scores": scores, "headline": runner.headline(scores),
           "conclusions": score.score_conclusions(key, (declared or {}).get("conclusions"), roots)}
    write_json_atomic(root / "scored.json", out, indent=1, default=float)
    return out


def main(argv=None) -> int:
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("--run-root", required=True)
    ap.add_argument("--declared", default=None, help="JSON file: what the arm stated (a chain arm has no record)")
    ap.add_argument("--biabench", default=os.environ.get("BIABENCH"), help="a BIABench checkout, for the 3D PQ")
    a = ap.parse_args(argv)
    declared = None
    if a.declared:
        with open(a.declared, encoding="utf-8") as f:
            declared = json.load(f)
    out = score_run_root(a.run_root, declared, biabench=a.biabench)
    print(json.dumps({"scored": str(pathlib.Path(a.run_root) / "scored.json"), "headline": out["headline"],
                      "conclusions": out["conclusions"]["by_truth"]}, default=float))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
