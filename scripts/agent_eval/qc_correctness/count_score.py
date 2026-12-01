"""Counting task: centroids from Cecelia's measure table → per-image CSV → BIABench's counting metric.
Usage: count_score.py SETUP BIABENCH TASK_DIR OUT_DIR ARM"""
import csv, glob, importlib, json, os, sys
from cecelia.utils.label_props_utils import LabelPropsView
setup, biab, task, out, arm = sys.argv[1:]
sys.path.append(biab)
ev = importlib.import_module("bioimage_agent_bench.evaluators.cell_counting")
s = json.load(open(setup, encoding="utf-8")); P = s["projectDir"]
pred = os.path.join(out, arm); os.makedirs(pred, exist_ok=True)
qc = {}
for im in s["images"]:
    h5 = os.path.join(P, "1", im["uid"], "labelProps", f"{arm}.h5ad")
    rows = []
    if os.path.exists(h5):    # no cells → the measure step writes no table
        df = LabelPropsView(h5).view_centroid_cols().as_df()
        xc = [c for c in df.columns if c.endswith("_x")][0]; yc = [c for c in df.columns if c.endswith("_y")][0]
        rows = list(zip(df[xc], df[yc]))
    with open(os.path.join(pred, im["name"] + ".csv"), "w", newline="", encoding="utf-8") as fh:
        w = csv.writer(fh); w.writerow(["X", "Y"]); w.writerows(rows)
    fs = json.load(open(os.path.join(P, "1", im["uid"], "qc", "segment.cellpose", f"{arm}.json"), encoding="utf-8")).get("findings", [])
    imp = json.load(open(os.path.join(P, "1", im["uid"], "qc", "importImages.omezarr", "default.json"), encoding="utf-8")).get("findings", [])
    qc[im["name"]] = (len(rows), [f["code"] for f in fs], sorted({f["code"] for f in imp} - {"metadata.pixel_size_no_unit"}))
res = ev.compute_cell_counting_metrics(pred, os.path.join(task, "evaluation"), {}, task_dir=task)
per = {r.get("image", r.get("stem")): r for r in res.get("per_image", [])} if isinstance(res.get("per_image"), list) else {}
print(json.dumps({k: v for k, v in res.items() if k != "per_image"}, default=str)[:600])
for name, (n, codes, imp) in sorted(qc.items(), key=lambda kv: int(kv[0])):
    gt = sum(1 for _ in open(os.path.join(task, "evaluation", name + ".csv"), encoding="utf-8")) - 1
    print(f"{name:>3} pred {n:4d}  gt {gt:4d}  seg-qc {codes}  import-qc {imp}")
