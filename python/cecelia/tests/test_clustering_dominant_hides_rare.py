# RESULT-REVIEW: result-29215eb9
"""At a low resolution one cluster holds nearly all cells and hides a real rare group; a higher resolution finds
it. So QC on such a cluster (`clustering.dominant_cluster`, app/src/qc/text.jl) sends the user to a run
with more clusters, not to the heatmap, which draws one mean per cluster."""
import sys
import unittest

import numpy as np

from cecelia.utils import clustering_utils as cu


@unittest.skipIf(sys.platform == "darwin", "scanpy's neighbour graph segfaults on the macOS runner")
class TestDominantClusterHidesARareGroup(unittest.TestCase):
    def test_a_higher_resolution_finds_the_rare_group(self):
        import anndata as ad
        rng = np.random.default_rng(0)
        group = np.repeat([0, 1, 2], [2800, 100, 100])
        X = (rng.normal(size=(3000, 6)) + np.eye(6)[group] * 3 * 2 ** .5).astype(np.float32)

        def rare_in_largest(resolution):
            adata = ad.AnnData(X.copy())
            cu.find_populations(adata, resolution=resolution, create_umap=False, backend="cpu")
            c = adata.obs["clusters"].astype(int).to_numpy()
            largest = np.bincount(c).argmax()
            return (c == largest).mean(), (c[group == 1] == largest).mean()

        share, hidden = rare_in_largest(0.05)
        self.assertGreaterEqual(share, 0.9)          # QC flags it
        self.assertGreater(hidden, 0.9)              # and all of one rare group is inside
        self.assertLess(rare_in_largest(1.0)[1], 0.1)
