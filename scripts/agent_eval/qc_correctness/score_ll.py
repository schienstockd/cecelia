"""3D lateral line: Cecelia labels vs GT with BIABench's 3D per-image metric. Usage: score_ll.py SETUP BIABENCH"""
import importlib, json, os, sys, tempfile, numpy as np, tifffile
from pathlib import Path
from cecelia.utils import zarr_utils
setup, biab, ARM = sys.argv[1:3] + [sys.argv[3] if len(sys.argv) > 3 else "base"]
sys.path.append(biab); ev = importlib.import_module("bioimage_agent_bench.evaluators.instance_segmentation")
s = json.load(open(setup, encoding="utf-8")); P = s["projectDir"]; tmp = tempfile.mkdtemp()
for im in s["images"]:
    lab = np.asarray(zarr_utils.open_as_zarr(os.path.join(P, "1", im["uid"], "labels", ARM + ".zarr"))[0][0]).squeeze()
    p = os.path.join(tmp, im["name"] + "_seg.tif"); tifffile.imwrite(p, lab.astype(np.uint16))
    m = ev._per_image_metrics(Path(p), Path(im["gt"]), 0.5, expect_3d=True) or {}
    q = json.load(open(os.path.join(P, "1", im["uid"], "qc", "segment.cellpose", ARM + ".json"), encoding="utf-8"))
    print(im["name"], "pred", len(np.unique(lab)) - 1, {k: round(v, 3) for k, v in m.items() if isinstance(v, float)},
          [f["code"] for f in q.get("findings", [])])
