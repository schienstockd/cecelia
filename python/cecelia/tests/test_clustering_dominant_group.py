# RESULT-REVIEW: result-f4f71195
"""One planted group holds most of the data and comes back as several (#2834). The clustering forms say so at
every setting (`app/src/tasks/cluster_split_advisory.jl`); this holds the note to the engine. If a case fails
because its split is gone, the note on that form goes too."""
import importlib.util
import sys
import unittest
from pathlib import Path

import numpy as np

from cecelia.utils import clustering_utils as cu
from cecelia.utils.spatial_utils import cluster_composition

MIXES = np.array([[.7, .2, .1, 0, 0, 0], [0, .1, .6, .3, 0, 0], [0, 0, 0, .2, .4, .4]])


def _compositions(share, n=6000, seed=0):
    """Neighbourhood shares of three regions, the first holding `share` of the cells; 4 to 9 neighbours each,
    as on a Delaunay graph."""
    rng = np.random.default_rng(seed)
    region = rng.choice(3, n, p=[share, (1 - share) / 2, (1 - share) / 2])
    k = rng.integers(4, 10, n)
    return np.stack([rng.multinomial(a, MIXES[r]) / a for a, r in zip(k, region)]).astype(np.float32), region


def _largest_piece(clusters, group):
    """The share of the large group that stayed in one cluster."""
    return np.unique(np.asarray(clusters.astype(str))[group == 0], return_counts=True)[1].max() / (group == 0).sum()


@unittest.skipIf(sys.platform == "darwin", "scanpy's neighbour graph segfaults on the macOS runner")
class TestDominantGroup(unittest.TestCase):
    def _regions(self, share, **kwargs):
        X, region = _compositions(share)
        return _largest_piece(cluster_composition(X, range(6), create_umap=False, **kwargs).obs["clusters"], region)

    def test_regions_split_at_the_default_and_at_a_low_resolution(self):
        self.assertLess(self._regions(.9, resolution=1.0), 0.85)
        self.assertLess(self._regions(.98, resolution=0.3), 0.85)

    def test_regions_split_with_the_right_number_of_k_means(self):
        self.assertLess(self._regions(.9, method="kmeans", num_clusters=3), 0.85)

    def _populations(self, X, group):
        import anndata as ad
        adata = ad.AnnData(X)
        cu.find_populations(adata, resolution=1.0, create_umap=False, backend="cpu")
        return _largest_piece(adata.obs["clusters"], group)

    def test_cells_on_continuous_measures_split(self):
        rng = np.random.default_rng(0)
        group = rng.choice(3, 2000, p=[.9, .05, .05])
        X = (rng.normal(size=(2000, 6)) + np.eye(6)[group] * 8).astype(np.float32)
        self.assertLess(self._populations(X, group), 0.85)

    def test_tracks_on_state_shares_split(self):
        self.assertLess(self._populations(*_compositions(.9, n=2000)), 0.85)

    def test_motif_classes_split(self):
        runner = Path(__file__).resolve().parents[3] / "app/src/tasks/behaviour/motif_discovery_run.py"
        spec = importlib.util.spec_from_file_location("motif_discovery_run", runner)
        motif = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(motif)
        rng = np.random.default_rng(0)
        group = np.repeat([0, 1, 2], [900, 50, 50])            # Top K at its maximum
        base = np.array([[0, 0, 1], [3, 0, 2], [0, 3, 3]], dtype=float)      # speed, angle, state
        windows = [base[g] + np.c_[rng.normal(size=(8, 2)) * .5, np.zeros(8)] for g in group]
        codes = motif._leiden_cluster(motif._pairwise_dtw(windows, lambda _m: None), 0.5, 0, lambda _m: None)
        self.assertLess(np.bincount(codes[group == 0]).max() / 900, 0.85)
