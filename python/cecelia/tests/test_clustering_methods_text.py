"""What the *Cluster cells* Methods sentence says the clustering engine does
(`app/src/tasks/clustPops/cluster.json` → `methodsText`), each claim against its definition.
Claims other tests already hold are mapped in `docs/validation/runs/2026-12-24-methods-audit-clust-pops.md`."""
import sys
import unittest
from unittest import mock

import numpy as np
import pandas as pd

from cecelia.utils import clustering_utils as cu

_NO_GRAPH = unittest.skipIf(sys.platform == "darwin", "scanpy's neighbour graph segfaults on the macOS runner")


def _adata(X):
    import anndata as ad
    return ad.AnnData(np.array(X, dtype=np.float32))


def _matrix_at_the_graph(X, **kwargs):
    """The matrix the neighbour graph is built from; the graph steps are stubbed."""
    seen = {}

    def leiden(adata, key_added, **_kw):
        adata.obs[key_added] = pd.Categorical(["0"] * adata.n_obs)

    with mock.patch.object(cu.sc.pp, "neighbors", side_effect=lambda a, **_kw: seen.update(X=np.array(a.X))), \
         mock.patch.object(cu.sc.tl, "leiden", side_effect=leiden), \
         mock.patch.object(cu, "_MIN_GRAPH_ROWS", 0):              # a hand table of 3 rows is enough here
        cu.find_populations(_adata(X), create_umap=False, backend="cpu", **kwargs)
    return seen["X"]


class TestScaling(unittest.TestCase):
    # 0, 1, …, 100: percentile p of the first measure is p itself
    RAMP = np.column_stack([np.arange(101), np.arange(101)[::-1] * 10])

    def test_percentile_rescale_and_clip(self):
        X = _matrix_at_the_graph(self.RAMP, axis="channels", percentile=90, percentile_bottom=20)
        np.testing.assert_allclose(X[:, 0], np.clip((np.arange(101) - 20) / 70, 0, 1), atol=1e-6)
        np.testing.assert_allclose(X[:, 1], X[::-1, 0], atol=1e-6)     # each measure over its own range

    def test_a_constant_measure_does_not_change_the_others(self):
        X = _matrix_at_the_graph(np.column_stack([self.RAMP, np.full(101, 7.0)]))
        self.assertEqual(len(np.unique(X[:, 2])), 1)
        self.assertTrue(np.isfinite(X).all())
        np.testing.assert_array_equal(X[:, :2], _matrix_at_the_graph(self.RAMP))

    def test_per_cell_divides_by_the_sum(self):
        X = _matrix_at_the_graph([[1, 3], [10, 10], [0, 5]], axis="cells")
        np.testing.assert_allclose(X, [[.25, .75], [.5, .5], [0, 1]], atol=1e-6)

    def test_max_fraction_leaves_a_measure_out_of_the_sum_only(self):
        # the third measure is over half of the first cell's sum, and in no other cell
        X = _matrix_at_the_graph([[1, 1, 8], [2, 2, 1], [3, 1, 2]], axis="cells", max_fraction=.5)
        np.testing.assert_allclose(X, [[.5, .5, 4], [.5, .5, .25], [.75, .25, .5]], atol=1e-6)

    def test_none_leaves_the_measures_as_they_are(self):
        np.testing.assert_array_equal(_matrix_at_the_graph(self.RAMP, axis="NONE"), self.RAMP)

    def test_the_log_comes_before_the_scaling(self):
        X = _matrix_at_the_graph([[0, 1], [1, 1], [3, 1]], transformation="log", log_base=2, axis="cells")
        np.testing.assert_allclose(X, [[0, 1], [.5, .5], [2 / 3, 1 / 3]], atol=1e-6)  # log2(1 + x) = 0, 1, 2 | 1

    def test_reversed_log(self):
        # −log2(1 + max − x) = −3, −2, 0 → from 0
        X = _matrix_at_the_graph([[0], [4], [7]], transformation="reversedLog", log_base=2, axis="NONE")
        np.testing.assert_allclose(X[:, 0], [0, 1, 3], atol=1e-6)

    def test_a_positive_median_is_cancelled_by_the_percentile_rescale(self):
        X = self.RAMP + 5.0
        np.testing.assert_allclose(_matrix_at_the_graph(X, to_median=True), _matrix_at_the_graph(X), atol=1e-6)


@_NO_GRAPH
class TestGraphAndLeiden(unittest.TestCase):
    def setUp(self):
        self.a = _adata(np.random.default_rng(0).random((400, 3)))
        cu.find_populations(self.a, resolution=.7, create_umap=False, backend="cpu", random_state=0)

    def test_the_graph_is_the_stated_one(self):
        from scipy.spatial.distance import cdist
        p = self.a.uns["neighbors"]["params"]
        self.assertEqual((p["n_neighbors"], p["metric"], p["method"]), (15, "euclidean", "umap"))
        # scanpy counts the cell itself: 14 others, the nearest by Euclidean distance
        want = np.sort(cdist(self.a.X, self.a.X), axis=1)[:, 1:15]
        D = self.a.obsp["distances"]
        got = np.array([np.sort(D[i].data) for i in range(D.shape[0])])
        np.testing.assert_allclose(got, want, atol=1e-5)

    def test_leiden_is_weighted_modularity_on_that_graph(self):
        import igraph as ig
        import leidenalg
        C = self.a.obsp["connectivities"].tocoo()
        g = ig.Graph(n=C.shape[0], edges=list(zip(C.row.tolist(), C.col.tolist())), directed=True)
        part = leidenalg.find_partition(g, leidenalg.RBConfigurationVertexPartition,
                                        weights=C.data.astype(float), resolution_parameter=.7,
                                        n_iterations=-1, seed=0)
        got = self.a.obs["clusters"].astype(int).to_numpy()
        self.assertGreater(len(set(got)), 1)
        np.testing.assert_array_equal(got, part.membership)      # same graph, objective and seed


if __name__ == "__main__":
    unittest.main()
