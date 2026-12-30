"""What the *Cluster cells*, *Cluster tracks* and *Cluster regions* Methods sentences say the clustering
does (`app/src/tasks/clust*/cluster.json` → `methodsText`), each claim against its definition. Claims other
tests already hold are mapped in `docs/validation/runs/*-methods-audit-clust-*.md`."""
import sys
import unittest
from unittest import mock

import numpy as np
import pandas as pd

from cecelia.utils import clustering_utils as cu
from cecelia.utils import spatial_utils as su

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


@_NO_GRAPH
class TestDiffusionPseudotime(unittest.TestCase):
    """The behaviour path of a track run (Haghverdi et al. 2016)."""

    def test_the_path_is_the_diffusion_pseudotime_from_the_low_end(self):
        X = np.random.default_rng(3).random((200, 2))
        X[:, 0] *= 6                                                 # one long axis: a single continuum
        a = _adata(X)
        cu.find_populations(a, axis="NONE", create_umap=False, backend="cpu", random_state=0)
        cu.behaviour_axes(a)
        # by hand: density-normalised transition matrix, its ten leading eigenvectors, then
        # dpt²(i, j) = Σ (λ / (1 − λ))² (ψ(i) − ψ(j))² over λ < 1, scaled to end at 1
        K = a.obsp["connectivities"].toarray().astype(float)
        q = K.sum(axis=1)
        K = K / np.outer(q, q)
        z = np.sqrt(K.sum(axis=1))
        lam, psi = np.linalg.eigh(K / np.outer(z, z))
        lam, psi = lam[::-1][:10], psi[:, ::-1][:, :10]
        low = int(np.argmin(a.obsm["X_diffmap_axes"][:, 0]))
        w = np.where(lam < .9994, lam / np.where(lam < .9994, 1 - lam, 1), 1.0)
        want = np.sqrt((((psi - psi[low]) * w) ** 2).sum(axis=1))
        np.testing.assert_allclose(a.obs["path"], want / want.max(), atol=1e-3)
        self.assertLess(a.X[low, 0], 1)                              # the end where the leading value is low

    def test_tracks_not_linked_to_the_start_have_no_path(self):
        rng = np.random.default_rng(1)
        a = _adata(np.vstack([rng.random((60, 3)), rng.random((80, 3)) + 8]))
        cu.find_populations(a, axis="NONE", create_umap=False, backend="cpu", random_state=0)
        cu.behaviour_axes(a)
        path = a.obs["path"].to_numpy()
        start, other = (path[:60], path[60:]) if np.isfinite(path[0]) else (path[60:], path[:60])
        self.assertTrue(np.isfinite(start).all() and np.isnan(other).all())
        self.assertEqual((start.min(), start.max()), (0.0, 1.0))


class TestRegions(unittest.TestCase):
    A, B, MIX, NONE = [1, 0], [0, 1], [.5, .5], [0, 0]

    @_NO_GRAPH
    def test_how_often_a_neighbourhood_occurs_does_not_change_its_region(self):
        X = np.random.default_rng(0).dirichlet([.5] * 3, 120).astype(np.float32)
        once = su.cluster_composition(X, "abc", create_umap=False).obs["clusters"].to_numpy()
        often = su.cluster_composition(np.vstack([X, np.repeat(X[:5], 400, axis=0)]), "abc", create_umap=False)
        self.assertGreater(len(set(once)), 1)
        np.testing.assert_array_equal(often.obs["clusters"].to_numpy()[:120], once)

    def test_cells_without_neighbours_get_no_region(self):             # #3431
        X = np.repeat([self.A, self.B, self.MIX, self.NONE], [50, 50, 50, 5], axis=0)
        r = su.cluster_composition(X, "ab", method="kmeans", num_clusters=3, create_umap=False)
        a, b, mix, none = r.obs["clusters"].astype(object).to_numpy()[[0, 50, 100, 150]]
        self.assertEqual(len({a, b, mix}), 3)
        self.assertTrue(none != none)                                  # missing

    def test_a_linked_neighbourhood_leaves_the_cell_itself_out(self):
        import anndata as ad
        g = ad.AnnData(np.zeros((4, 1), np.float32))
        g.obsm["spatial"] = np.array([[0, 0], [5, 0], [0, 5], [5, 6]], float)
        su.build_spatial_graph(g, method="radius", radius=20.0)
        counts = su.neighbourhood_counts(g.obsp["spatial_connectivities"], [0, 1, 1, 1], 2)
        np.testing.assert_array_equal(counts, [[0, 3], [1, 2], [1, 2], [1, 2]])

    def test_a_blended_cell_is_voted_by_15_windows_weighted_by_inverse_distance(self):
        rng = np.random.default_rng(2)
        counts = rng.integers(1, 30, (60, 3)).astype(float)
        cells = rng.integers(1, 30, (40, 3)).astype(float) + .5
        scale = su.window_density_scale(counts)
        self.assertEqual(scale, counts.sum(axis=1).max())
        by_hand = lambda c: np.column_stack([c / c.sum(axis=1, keepdims=True), c.sum(axis=1) / scale])
        W, C = by_hand(counts), by_hand(cells)
        labels = np.array(list("pqr"))[rng.integers(0, 3, 60)]
        want = []
        for c in C:
            d = np.linalg.norm(W - c, axis=1)
            near = np.argsort(d)[:15]
            want.append(max("pqr", key=lambda s: (1 / d[near])[labels[near] == s].sum()))
        got = su.vote_regions(su.window_features(counts, scale), labels, su.window_features(cells, scale))
        np.testing.assert_array_equal(got, want)


if __name__ == "__main__":
    unittest.main()
