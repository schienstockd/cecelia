"""The cell tables of the made-up study `leads_study.jl` sets up: one h5ad per image, as `measure_labels` writes it.

    python scripts/docshots/leads_study.py <plan.json>      # {"<table path>": {"mouse": 1, "position": 1, "treated": false}, …}

Blue and orange cells in twelve mice. What is planted: orange cells are a little rounder, by less than the mice differ
among themselves, and blue ones a little more compact (solidity), too little to tell from chance. Everything else is drawn alike for
both colours and both groups. Seeded: the same tables every time.
"""
import json
import sys

import anndata as ad
import numpy as np
import pandas as pd

from cecelia.utils.atomic_io import write_h5ad_atomic

SEED = 348                      # one of those that give a lead and a maybe; most give one or neither
CELLS = 120                     # of each colour in each image
MARKERS = ["mean_intensity_2", "mean_intensity_3", "mean_intensity_4"]      # carried alike by both
MEASURES = ["area", "sphericity", "solidity_mesh", "ellipticity_prolate", "mean_intensity_0", "mean_intensity_1", *MARKERS]


def table(mouse: int, position: int, seed: int = SEED) -> ad.AnnData:
    of_mouse = np.random.default_rng([seed, mouse])
    z = of_mouse.standard_normal(9)
    rounder, compact = 0.026 + 0.018 * z[0], 0.0035 + 0.0040 * z[1]
    chance = of_mouse.standard_normal(6)        # a mouse's two colours differ a little by chance, on every measure
    rng = np.random.default_rng([seed, mouse, position])
    n = 2 * CELLS
    orange = np.repeat([True, False], CELLS)
    side = np.where(orange, 0.5, -0.5)
    cell = lambda sd: sd * rng.standard_normal(n)
    x = pd.DataFrame({
        "area": np.exp(5.3 + 0.12 * z[2] + 0.05 * chance[0] * side + cell(0.28)),
        "sphericity": np.clip(0.742 + 0.022 * z[3] + rounder * side + cell(0.05), 0.4, 0.98),
        "solidity_mesh": np.clip(0.86 + 0.01 * z[4] - compact * side + cell(0.02), 0.5, 1),
        "ellipticity_prolate": np.clip(2.4 + 0.2 * z[5] + 0.15 * chance[1] * side + cell(0.5), 1, None),
        "mean_intensity_0": np.where(orange, 900, 120) * np.exp(cell(0.2)),
        "mean_intensity_1": np.where(orange, 120, 900) * np.exp(cell(0.2)),
        **{m: np.exp(5.5 + 0.2 * z[6 + k] + 0.08 * chance[2 + k] * side + cell(0.4)) for k, m in enumerate(MARKERS)}})[MEASURES]
    depth = 23 + 2 * chance[4] + 1.2 * chance[5] * side + cell(9)
    a = ad.AnnData(x.to_numpy(np.float32), obs=pd.DataFrame(index=[str(i + 1) for i in range(n)]), var=pd.DataFrame(index=MEASURES))
    a.obsm["spatial"] = np.column_stack([np.clip(depth, 0, 50), rng.uniform(0, 500, n), rng.uniform(0, 500, n)]).astype(np.float32)
    a.uns.update(spatial_cols=["centroid_z", "centroid_y", "centroid_x"], intensity_measure="mean")
    return a


if __name__ == "__main__":
    for path, im in json.load(open(sys.argv[1], encoding="utf-8")).items():
        write_h5ad_atomic(table(im["mouse"], im["position"]), path)
