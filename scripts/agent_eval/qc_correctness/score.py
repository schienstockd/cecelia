"""Score each arm's labels against BIABench HeLa GT with BIABench's own per-image metric, and collect
the segmentation QC findings banked for that image+arm. Usage: score.py SETUP BIABENCH_EVAL_PY GT_DIR OUT ARM..."""
import csv, glob, importlib.util, json, os, sys, tempfile
import numpy as np, tifffile
from cecelia.utils import zarr_utils

setup, ev_py, gt_dir, out, *arms = sys.argv[1:]
# ev_py = BIABench repo root; import its evaluator as a package (it uses relative imports)
sys.path.append(ev_py)
import importlib; ev = importlib.import_module("bioimage_agent_bench.evaluators.instance_segmentation")
s = json.load(open(setup, encoding="utf-8"))
proj = s["projectDir"]
tmp = tempfile.mkdtemp()
rows = []
for im in s["images"]:
    stem, uid = im["name"], im["uid"]
    imdir = os.path.join(proj, "1", uid)
    for arm in arms:
        qc = []
        for f in glob.glob(os.path.join(imdir, "qc", "segment.*", f"{arm}.json")):
            for x in json.load(open(f, encoding="utf-8")).get("findings", []):
                qc.append(f'{x.get("level")}:{x.get("code") or x.get("id")}')
        metrics = json.load(open(os.path.join(imdir, "qc", "segment.cellpose", f"{arm}.json"),
                                 encoding="utf-8")).get("metrics", {})
        for comp, store, gt_sub in (("cyto", f"{arm}.zarr", "cytoplasm_masks"), ("nuc", f"{arm}_nuc.zarr", "nuclei_masks")):
            lab = np.asarray(zarr_utils.open_as_zarr(os.path.join(imdir, "labels", store))[0][0]).squeeze()
            p = os.path.join(tmp, f"{stem}_{arm}_{comp}.tif"); tifffile.imwrite(p, lab.astype(np.uint32))
            from pathlib import Path
            m = ev._per_image_metrics(Path(p), Path(gt_dir) / gt_sub / f"{stem}.tif", 0.5) or {}
            rows.append(dict(image=stem, arm=arm, comp=comp, pq=m.get("pq"), dice=m.get("dice"),
                             n_pred=int(len(np.unique(lab)) - 1), qc=";".join(sorted(set(qc))),
                             n_base=metrics.get("byType", {}).get("base"), n_nuc=metrics.get("byType", {}).get("nuc")))
with open(out, "w", newline="", encoding="utf-8") as fh:
    w = csv.DictWriter(fh, fieldnames=list(rows[0])); w.writeheader(); w.writerows(rows)
print(len(rows), "rows ->", out)
