"""One scenario arm's results figure, drawn by Cecelia itself (docs/todo/SYNTHETIC_SCENARIOS_PLAN.md,
Decision 12). Scoring-time only: after every arm's verdict is in, never during an arm's run.

1. COPY the arm's project into an isolated figure dev dir (the arm's own project is never written).
2. Import the key's own labels into the copy as label set `key` (`results_figure.jl import`), so the
   missed cells have masks to draw. The TIFF goes in `--out`, never in the vault.
3. Write the scorer's verdicts as cell columns (`LabelPropsView.add_obs`), from the scorer's own matching
   code (`score_scenario.score_image`):
   - `key.verdict` per arm object of every segmentation: the IoU split (right ≥ 0.5 / partial / wrong)
     and the named failure (`bleed`), a FIGURE view, not the detection score;
   - `key.track` per tracked object: stays / split / switched / no key cell (`score.TRACK_STEP`);
   - `key.class` per tracked object: its track's key class (walker / parked / double positive / other);
   - `key.missed` on the `key` set: key cells no arm object matched by centroid.
4. `results_figure.jl draw`: the filter populations on those columns (one per level, plus `tracked` =
   `track_id > 0`), one figure per segmentation, one for the missed layer and one for the tracks (a
   figure `look` draws one mask set), and an Analysis board.
5. Render the board with `board_render.py` (needs the isolated app running on its own port slot, on the
   figure dev dir: `--board`), and `compose` lays the PNGs out, arms stacked in rows.

    pixi run python scripts/agent_eval/results_figure.py --run-root ROOT --declared F --dev-dir FIGDEV \
        --out OUT [--image img01] [--frame 6] [--arm chain] [--board]
    pixi run python scripts/agent_eval/results_figure.py --compose OUT_A OUT_B ... --to FIG.png
"""
from __future__ import annotations

import argparse
import json
import os
import pathlib
import shutil
import sys

import numpy as np
import pandas as pd

from cecelia.effectiveness.proc_tree import run_tree
from cecelia.utils.atomic_io import write_atomic, write_json_atomic

HERE = pathlib.Path(__file__).resolve().parent
REPO = HERE.parents[1]
sys.path.insert(0, str(HERE))
import score_scenario  # noqa: E402 — a sibling script, as run_app imports its siblings

score = score_scenario.score
KEY_VN = "key"

VERDICT_POPS = {"right": "#e5e5e5", "partial": "#f59e0b", "wrong": "#3b82f6", "bleed": "#ff2d55"}
VERDICT_LABEL = {"right": "right (IoU ≥ 0.5)", "partial": "partial (IoU < 0.5)", "wrong": "wrong",
                 "bleed": "a T cell, through bleed"}
TRACK_COLOURS = {"stays": "#22c55e", "split": "#eab308", "switched": "#ef4444", "no_key_cell": "#a855f7"}
TRACK_LABEL = {"stays": "stays on its key cell", "split": "split (its cell is in another track too)",
               "switched": "switched cell", "no_key_cell": "no key cell"}
#: `key.class` codes: what the key says a tracked cell is (its track's majority key cell)
CLASSES = {"walker": 1, "parked": 2, "double_positive": 3, "other": 4}
CLASS_COLOURS = {"walker": "#22c55e", "parked": "#0ea5e9", "double_positive": "#eab308", "other": "#9ca3af"}
MISSED_COLOUR = "#f43f5e"
FOUND_COLOUR = "#6b7280"


# ── 1. the copy ──────────────────────────────────────────────────────────────────────────────────

def copy_project(run: dict, dev_dir: pathlib.Path) -> pathlib.Path:
    """The arm's project, copied into `dev_dir/projects` (replaced if an earlier figure run left one),
    with a config that points there and reuses the arm's converter and interpreter."""
    src = pathlib.Path(run["projectDir"])
    if dev_dir.resolve() == pathlib.Path(run["devDir"]).resolve():
        raise SystemExit("the figure dev dir must not be the arm's own dev dir: the figure writes into a copy")
    dst = dev_dir / "projects" / src.name
    if dst.exists():
        shutil.rmtree(dst)
    shutil.copytree(src, dst)
    conf = pathlib.Path(run["devDir"]) / "custom.toml"
    import tomllib
    with open(conf, "rb") as f:
        dirs = tomllib.load(f).get("dirs", {})
    dirs["projects"] = str(dev_dir / "projects")
    lines = ["[dirs]"] + [f"{k} = {json.dumps(str(v))}" for k, v in sorted(dirs.items())]
    with write_atomic(dev_dir / "custom.toml", encoding="utf-8") as f:
        f.write("\n".join(lines) + "\n")
    return dst


def julia(dev_dir: pathlib.Path, plan: pathlib.Path, phase: str) -> str:
    j = os.environ.get("CECELIA_JULIA") or "julia"
    # `run_tree`: a Ctrl-C also stops the Python tasks the import phase starts, not Julia alone
    p = run_tree([j, "--project=api", str(HERE / "results_figure.jl"), str(dev_dir), str(plan), phase],
                 cwd=REPO, text=True, encoding="utf-8", timeout=None)
    if p.returncode:
        raise RuntimeError(f"results_figure.jl {phase} failed:\n{p.stderr[-4000:]}")
    return p.stdout


# ── 3. the columns ───────────────────────────────────────────────────────────────────────────────

def _class_of(cell: dict) -> str:
    if cell.get("class") == "double_positive":
        return "double_positive"
    if cell.get("class") == "t_cell":
        return "parked" if cell.get("motility") == "parked" else "walker"
    return "other"


def columns_for(ctx: dict, vn: str) -> pd.DataFrame:
    """One segmentation's figure columns, by label: key.verdict, and on a tracked one key.track and
    key.class."""
    c = ctx["segmentations"][vn]
    pred, m, k = c["pred"], c["m"], ctx["key_image"]
    out = pd.DataFrame({"label": pred["label"].astype(int)})
    if c["ov"] is not None and len(c["ov"]):
        v = score.verdicts(c["ov"], k, c["marker"], c["bleed"])
        out["key.verdict"] = out["label"].map(dict(zip(v["label"].astype(int), v["verdict"].astype(float))))
    if "track_id" in pred.columns and pred["track_id"].notna().any():
        out["key.track"] = score.track_steps(pred, m).to_numpy()
        cells = score.cells_by_id(k)
        cls_of_track = {tr: CLASSES[_class_of(cells.get(cell, {}))]
                        for tr, cell in score.track_cells(pred, m).items()}
        out["key.class"] = [float(cls_of_track.get(float(t), np.nan)) if pd.notna(t) and t > 0 else np.nan
                            for t in pred["track_id"]]
    return out


def missed_column(ctx: dict, key_store: pathlib.Path, key_h5ad: pathlib.Path, marker_ids: set[int]) -> pd.DataFrame:
    """`key.missed` on the imported key set: 1 where its key cell-frame no arm object matched by centroid."""
    miss = score.missed(ctx["kc"], marker_ids, [c["m"] for c in ctx["segmentations"].values()])
    missed = set(zip(miss["cell"].astype(int), miss["t"].astype(int)))
    ov = score.overlaps_over_frames(ctx["labels"], score_scenario.label_frames_of(key_store))
    labels = score.load_pred(str(key_h5ad))["label"].astype(int)
    hit = {int(r.label): float((int(r.key), int(r.t)) in missed) for r in ov.itertuples()}
    return pd.DataFrame({"label": labels, "key.missed": [hit.get(int(l), 0.0) for l in labels]})


def write_columns(h5ad: pathlib.Path, df: pd.DataFrame) -> None:
    from cecelia.utils.label_props_utils import LabelPropsView
    LabelPropsView(str(h5ad)).add_obs(df).save()


# ── 4. the plan ──────────────────────────────────────────────────────────────────────────────────

def _spec(channels: list[str], frame: int, shape, look: dict, label: str) -> dict:
    T, C, Z, Y, X = shape
    colours = {"CD8": "#00ff66", "CD11c": "#ff00ff", "Hoechst": "#3355ff", "Collagen": "#666666"}
    shown = [{"c": ch, "colour": colours.get(ch, "#ffffff")} for ch in channels if ch in colours and ch != "Collagen"]
    return {"kind": "sequence", "frames": [frame], "center": [Y // 2, X // 2], "sizePx": min(Y, X),
            "z": Z // 2, "zHalf": Z // 2 + 1, "rows": [{"label": label, "channels": shown}],
            "display": {"percentiles": [1, 99.8]}, "tilePx": 900, "look": look}


def mask_look(vn: str, pops: list[str]) -> dict:
    """One segmentation's masks, outlined and coloured by its verdict populations; no dots."""
    return {"labelValueNames": [vn], "labelContour": 1, "labelOpacity": 1.0, "showPopulations": True,
            "popValueName": vn, "popTypes": ["flow"], "popsFilter": pops, "maskAllCells": False,
            "pointsSize": 0, "overlaySizeUnit": "image"}


def track_look(vn: str) -> dict:
    """Every tracked cell's ribbon (ONE stored pop on track_id > 0), coloured per step by key.track."""
    return {"labelValueNames": [], "showPopulations": True, "showGatedTracks": True, "popValueName": vn,
            "popTypes": ["flow"], "popsFilter": ["/tracked"], "trackColourMode": "cell",
            "colourBy": "key.track", "colourOverrides": {str(score.TRACK_STEP[k]): c for k, c in TRACK_COLOURS.items()},
            "tailLength": 30, "tailWidth": 3, "pointsSize": 0, "overlaySizeUnit": "image"}


def build_plan(project_uid: str, image: dict, segs: dict[str, str], tracked: str | None, frame: int,
               shape, channels: list[str], arm: str) -> dict:
    uid = image["uid"]
    pops, figures = [], []
    for vn, marker in segs.items():
        levels = [v for v in VERDICT_POPS if v != "bleed" or marker == "CD11c"]
        for v in levels:
            pops.append({"image": uid, "valueName": vn, "name": v, "measure": "key.verdict", "fun": "eq",
                         "value": score.VERDICT[v], "colour": VERDICT_POPS[v]})
        figures.append({"image": uid, "name": f"{arm}-{image['name']}-{vn}",
                        "spec": _spec(channels, frame, shape, mask_look(vn, [f"/{v}" for v in levels]),
                                      f"{vn} vs key"), "legend": {VERDICT_LABEL[v]: VERDICT_POPS[v] for v in levels}})
    # both levels as pops: a mask coloured by populations draws the cells outside them in its parent's
    # pale grey, which would read as a third level
    for name, value, colour in (("missed", 1, MISSED_COLOUR), ("found", 0, FOUND_COLOUR)):
        pops.append({"image": uid, "valueName": KEY_VN, "name": name, "measure": "key.missed", "fun": "eq",
                     "value": value, "colour": colour})
    figures.append({"image": uid, "name": f"{arm}-{image['name']}-missed",
                    "spec": _spec(channels, frame, shape, mask_look(KEY_VN, ["/missed", "/found"]), "key cells"),
                    "legend": {"missed: no arm cell matched": MISSED_COLOUR, "found": FOUND_COLOUR}})
    board_plots = [{"plot": "population_summary", "chart": "bar", "title": f"{vn}: verdict shares",
                    "pops": [f"{vn}/{p['name']}" for p in pops if p["valueName"] == vn]} for vn in segs]
    if tracked:
        pops.append({"image": uid, "valueName": tracked, "name": "tracked", "measure": "track_id", "fun": "gt",
                     "value": 0, "colour": "#ffffff"})
        for c, code in CLASSES.items():
            pops.append({"image": uid, "valueName": tracked, "name": f"key {c}", "measure": "key.class", "fun": "eq",
                         "value": code, "colour": CLASS_COLOURS[c]})
        figures.append({"image": uid, "name": f"{arm}-{image['name']}-tracks",
                        "spec": _spec(channels, frame, shape, track_look(tracked), f"{tracked} tracks vs key"),
                        "legend": {TRACK_LABEL[k]: c for k, c in TRACK_COLOURS.items()}})
        class_pops = [f"{tracked}/key {c}" for c in CLASSES if c != "other"]
        board_plots += [{"plot": "track_measures", "chart": "boxplot", "measure": m, "title": t, "pops": class_pops}
                        for m, t in (("live.track.speed", "Track speed by key class"),
                                     ("live.track.straightness", "Straightness by key class"))]
    board = {"projectUid": project_uid, "name": f"{arm} vs key", "plots": board_plots}
    return {"projectUid": project_uid, "keyValueName": KEY_VN, "pops": pops, "figures": figures, "board": board}


# ── the whole arm ────────────────────────────────────────────────────────────────────────────────

def arm_figure(run_root, declared: dict, dev_dir, out, image_name: str | None = None, frame: int | None = None,
               arm: str = "arm", vault=None, board: bool = False) -> dict:
    run_root, dev_dir, out = pathlib.Path(run_root), pathlib.Path(dev_dir), pathlib.Path(out)
    out.mkdir(parents=True, exist_ok=True)
    with open(run_root / "run.json", encoding="utf-8") as f:
        run = json.load(f)
    copy = copy_project(run, dev_dir)
    with open(pathlib.Path(run["fixtureDir"]) / "fixture.json", encoding="utf-8") as f:
        key = score.load_key(json.load(f)["set"], vault)
    image = next(im for im in run["images"] if image_name in (None, im["name"]))
    k = key["images_by_name"][image["name"]]
    runner = score_scenario._load(HERE / "run_overnight.py", "agent_eval_run_overnight")
    vns = runner.new_value_names(run)[image["uid"]]
    segs = {vn: m for vn, m in (declared.get("segmentations") or {}).items() if vn in vns}
    ctx: dict = {}
    score_scenario.score_image(key, image["name"], image["uid"], copy, list(segs), declared, keep=ctx)
    frame = k["shape"][0] // 2 if frame is None else frame

    # the key's labels of every declared marker's cells, as a TIFF the import reads (never in the vault)
    ids = set().union(*(score.target_ids(k, m) for m in segs.values()))
    tif = out / f"{image['name']}_key_labels.tif"
    import tifffile
    tifffile.imwrite(tif, np.where(np.isin(ctx["labels"], list(ids)), ctx["labels"], 0).astype(np.uint16),
                     imagej=True, metadata={"axes": "TZYX"})          # MAINT-EXEMPT: the label import reads TIFFs
    plan_path = out / "plan.json"
    write_json_atomic(plan_path, {"projectUid": run["projectUid"], "keyValueName": KEY_VN,
                                  "images": [{"uid": image["uid"], "keyLabels": str(tif)}]}, indent=1)
    julia(dev_dir, plan_path, "import")

    tracked = None
    for vn in segs:
        df = columns_for(ctx, vn)
        h5ad, _ = score_scenario.segmentation_paths(copy, image["uid"], vn)
        write_columns(h5ad, df)
        if "key.track" in df.columns:
            tracked = tracked or vn
    key_h5ad, key_store = score_scenario.segmentation_paths(copy, image["uid"], KEY_VN)
    write_columns(key_h5ad, missed_column(ctx, key_store, key_h5ad, ids))

    plan = build_plan(run["projectUid"], image, segs, tracked, frame, k["shape"], k["channels"], arm)
    write_json_atomic(plan_path, plan, indent=1)
    drawn = json.loads(julia(dev_dir, plan_path, "draw").strip().splitlines()[-1])
    panels = []
    for f, spec in zip(drawn["figures"], plan["figures"]):
        dst = out / f"{f['name']}.png"
        shutil.copyfile(f["file"], dst)
        panels.append({"png": str(dst), "title": spec["spec"]["rows"][0]["label"], "legend": spec["legend"]})
    plots = []
    if board:
        # the isolated app on the figure dev dir answers only that dev dir's token
        os.environ["CECELIA_DEV_DIR"] = str(dev_dir)
        br = score_scenario._load(HERE / "board_render.py", "agent_eval_board_render")
        # the board on this image alone: the verdict columns and pops exist on the figure's image only
        br.main([run["projectUid"], plan["board"]["name"], "--images", image["uid"], "--out", str(out / "board")])
        titles = [p.get("title", p["plot"]) for p in plan["board"]["plots"]]
        files = sorted((out / "board").glob("*.png"), key=lambda p: int(p.stem.rsplit("-", 2)[-2]))
        plots = [{"png": str(f), "title": t} for f, t in zip(files, titles)]
    manifest = {"arm": arm, "image": image["name"], "frame": frame, "panels": panels, "plots": plots,
                "board": drawn.get("board")}
    write_json_atomic(out / "figure.json", manifest, indent=1)
    return manifest


# ── 5. compose ───────────────────────────────────────────────────────────────────────────────────

def compose(arm_dirs: list[pathlib.Path], to: pathlib.Path) -> pathlib.Path:
    """The arms' panels laid out, one arm per row (image panels, then the board's plots). Every pixel
    inside a panel is the app's; this adds only titles, the legends and the row labels."""
    import matplotlib
    matplotlib.use("Agg")
    import matplotlib.pyplot as plt
    from matplotlib.patches import Patch
    from PIL import Image
    arms = []
    for d in arm_dirs:
        with open(pathlib.Path(d) / "figure.json", encoding="utf-8") as f:
            arms.append(json.load(f))
    ncol = max(len(a["panels"]) + len(a["plots"]) for a in arms)
    fig, axes = plt.subplots(len(arms), ncol, figsize=(4.2 * ncol, 4.6 * len(arms)), squeeze=False,
                             facecolor="white")
    for r, a in enumerate(arms):
        for c, ax in enumerate(axes[r]):
            ax.set_axis_off()
            items = a["panels"] + [{**p, "legend": {}} for p in a["plots"]]
            if c >= len(items):
                continue
            it = items[c]
            ax.imshow(Image.open(it["png"]).convert("RGB"))
            ax.set_title(it["title"], fontsize=10, loc="left")
            if it["legend"]:
                ax.legend(handles=[Patch(facecolor="none", edgecolor=col, lw=2.5, label=lab)
                                   for lab, col in it["legend"].items()], loc="lower left", fontsize=7,
                          facecolor="#111", labelcolor="w", edgecolor="none", framealpha=0.85)
        axes[r][0].text(-0.08, 0.5, f"{a['arm']} · {a['image']} · t{a['frame']}", transform=axes[r][0].transAxes,
                        rotation=90, va="center", ha="right", fontsize=11, fontweight="bold")
    fig.suptitle("Scenario arms against the answer key — drawn by Cecelia; outlines: IoU split (figure view, "
                 "not the detection score)", fontsize=10)
    to.parent.mkdir(parents=True, exist_ok=True)
    fig.savefig(to, dpi=110, bbox_inches="tight")
    plt.close(fig)
    return to


def main(argv=None) -> int:
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("--run-root")
    ap.add_argument("--declared", help="JSON: what the arm stated (default: its record's RESULT line)")
    ap.add_argument("--dev-dir", help="an isolated dev dir for the copy (never the arm's or the user's)")
    ap.add_argument("--out")
    ap.add_argument("--image", default=None)
    ap.add_argument("--frame", type=int, default=None)
    ap.add_argument("--arm", default="arm")
    ap.add_argument("--board", action="store_true", help="render the board (the isolated app must be running)")
    ap.add_argument("--compose", nargs="+", default=None, help="arm output dirs, one row each")
    ap.add_argument("--to", default=None)
    a = ap.parse_args(argv)
    if a.compose:
        print(compose([pathlib.Path(d) for d in a.compose], pathlib.Path(a.to)))
        return 0
    declared = None
    if a.declared:
        with open(a.declared, encoding="utf-8") as f:
            declared = json.load(f)
    else:
        with open(pathlib.Path(a.run_root) / "record.json", encoding="utf-8") as f:
            declared = json.load(f).get("declared") or {}
    m = arm_figure(a.run_root, declared, a.dev_dir, a.out, a.image, a.frame, a.arm, board=a.board)
    print(json.dumps({"out": a.out, "panels": [p["png"] for p in m["panels"]], "plots": [p["png"] for p in m["plots"]]}))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
