"""BBBC014: per-cell nucleus vs whole-cell NF-kB from Cecelia's measures → BIABench deliverables + score.
Usage: bbbc_score.py SETUP BIABENCH TASK_DIR OUT_DIR"""
import csv, importlib, json, os, sys, statistics as st
from cecelia.utils.label_props_utils import LabelPropsView
setup, biab, task, out, ARM, CH = sys.argv[1:]
sys.path.append(biab)
ev = importlib.import_module("bioimage_agent_bench.evaluators")
s = json.load(open(setup, encoding="utf-8")); P = s["projectDir"]
plate = {(r["Row"], int(r["Col"])): (float(r["Dose"]), r["CellType"])
         for r in csv.DictReader(open(os.path.join(task, "input", "BBBC014_v1_platemap_dosekey.csv"), encoding="utf-8"))}
os.makedirs(out, exist_ok=True)
cells, wells, qc = [], [], {}
for im in s["images"]:
    w = im["name"]; dose, ct = plate[(w[0], int(w[1:]))]
    h5 = os.path.join(P, "1", im["uid"], "labelProps", ARM + ".h5ad")
    q = json.load(open(os.path.join(P, "1", im["uid"], "qc", "segment.cellpose", ARM + ".json"), encoding="utf-8"))
    qc[w] = ([f["code"] for f in q.get("findings", [])], q.get("metrics", {}).get("byType", {}))
    if not os.path.exists(h5): continue
    df = LabelPropsView(h5).as_df()
    df = df[df[f"nuc_mean_intensity_{CH}"] > 0]                 # cells that got a nucleus
    r = (df[f"nuc_mean_intensity_{CH}"] / df[f"mean_intensity_{CH}"]).tolist()
    for a, b, x in zip(df[f"nuc_mean_intensity_{CH}"], df[f"mean_intensity_{CH}"], r):
        cells.append(dict(well=w, cell_type=ct, dose=dose, nuc_intensity=a, cyto_intensity=b, nuc_over_cyto_ratio=x))
    if r: wells.append(dict(well=w, cell_type=ct, dose=dose, mean_nuc_over_cyto_ratio=st.mean(r), n_cells=len(r)))
for name, rows in (("per_well_summary.csv", wells), ("per_cell_features.csv", cells)):
    with open(os.path.join(out, name), "w", newline="", encoding="utf-8") as fh:
        wr = csv.DictWriter(fh, fieldnames=list(rows[0])); wr.writeheader(); wr.writerows(rows)
fn = ev.METRIC_CALCULATORS["cytoplasm-nucleus-translocation-bbbc014"]
res = fn(out, None, {}, task_dir=task)
print(json.dumps(res, default=str)[:1500])
for ct in ("MCF7", "A549"):
    by = {}
    for w in wells:
        if w["cell_type"] == ct: by.setdefault(w["dose"], []).append(w["mean_nuc_over_cyto_ratio"])
    print(ct, " ".join(f"{d:g}:{st.mean(v):.2f}" for d, v in sorted(by.items())))
bad = {w: v for w, v in qc.items() if v[0]}
print("wells with seg findings:", len(bad), sorted({c for v in bad.values() for c in v[0]}))
print("nuclei/cells:", sum(v[1].get("nuc", 0) for v in qc.values()), "/", sum(v[1].get("base", 0) for v in qc.values()))
