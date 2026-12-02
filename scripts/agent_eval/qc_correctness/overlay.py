"""Contact sheet: input RGB with predicted outlines (left) and GT outlines (right), per image.
Usage: overlay.py SETUP GT_DIR OUT_PNG ARM IMG_INDEX..."""
import json, os, sys
import numpy as np, tifffile, matplotlib; matplotlib.use("Agg"); import matplotlib.pyplot as plt
from skimage.segmentation import find_boundaries
from cecelia.utils import zarr_utils
setup, gt, out, arm, *idx = sys.argv[1:]
s = json.load(open(setup, encoding="utf-8")); P = s["projectDir"]
ims = [s["images"][int(i)] for i in idx]
fig, axs = plt.subplots(len(ims), 2, figsize=(13, 4.6 * len(ims)))
axs = np.atleast_2d(axs)
def lab(uid, store): return np.asarray(zarr_utils.open_as_zarr(os.path.join(P, "1", uid, "labels", store))[0][0]).squeeze()
def draw(ax, rgb, cyto, nuc, title):
    o = rgb.astype(float) / 255; o = np.clip(o * 1.6, 0, 1)
    o[find_boundaries(cyto, mode="inner")] = (1, 1, 0); o[find_boundaries(nuc, mode="inner")] = (0, 1, 1)
    ax.imshow(o); ax.set_title(title, fontsize=9); ax.axis("off")
for r, im in enumerate(ims):
    rgb = tifffile.imread(im["gt"].replace("evaluation/nuclei_masks", "input"))
    c, n = lab(im["uid"], f"{arm}.zarr"), lab(im["uid"], f"{arm}_nuc.zarr")
    gc = tifffile.imread(os.path.join(gt, "cytoplasm_masks", im["name"] + ".tif")); gn = tifffile.imread(os.path.join(gt, "nuclei_masks", im["name"] + ".tif"))
    draw(axs[r, 0], rgb, c, n, f'{im["name"]} · {arm}: {len(np.unique(c))-1} cells, {len(np.unique(n))-1} nuclei (yellow cell, cyan nucleus)')
    draw(axs[r, 1], rgb, gc, gn, f'{im["name"]} · ground truth: {len(np.unique(gc))-1} cells, {len(np.unique(gn))-1} nuclei')
fig.tight_layout(); fig.savefig(out, dpi=90); print(out)
