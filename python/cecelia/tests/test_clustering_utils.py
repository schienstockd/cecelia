"""Unit tests for cecelia.utils.clustering_utils.

`cluster_seg_stats` (pure) pins the per-segment cluster distribution the QC sidecar banks: point
count, distinct clusters occupied, and the largest-cluster fraction (dominance). See qc.jl
cluster_qc_findings + COHORT_METRICS. `find_populations` gets one small end-to-end run."""
import sys
import unittest

import numpy as np
import pandas as pd

from cecelia.utils.clustering_utils import cluster_seg_stats


class TestClusterSegStats(unittest.TestCase):
    def test_even_spread(self):
        codes = np.array([0, 0, 1, 1, 2, 2])
        s = cluster_seg_stats(codes)
        self.assertEqual(s["n"], 6)
        self.assertEqual(s["nClusters"], 3)
        self.assertAlmostEqual(s["largestClusterFrac"], 2 / 6)

    def test_single_cluster(self):
        s = cluster_seg_stats(np.zeros(10, dtype=int))
        self.assertEqual(s["nClusters"], 1)
        self.assertAlmostEqual(s["largestClusterFrac"], 1.0)

    def test_dominant_cluster(self):
        codes = np.array([0] * 9 + [1])          # 90% in cluster 0
        s = cluster_seg_stats(codes)
        self.assertEqual(s["nClusters"], 2)
        self.assertAlmostEqual(s["largestClusterFrac"], 0.9)

    def test_empty(self):
        s = cluster_seg_stats(np.array([], dtype=int))
        self.assertEqual(s, {"n": 0, "nClusters": 0, "largestClusterFrac": 0.0})

    def test_non_contiguous_codes(self):
        # cluster ids need not be 0..N — count distinct
        s = cluster_seg_stats(np.array([3, 3, 7, 7, 7]))
        self.assertEqual(s["nClusters"], 2)
        self.assertAlmostEqual(s["largestClusterFrac"], 3 / 5)


class TestSplitBackExtraObs(unittest.TestCase):
    """split_back_and_write persists the region code + the composition columns (extra_obs), sliced
    per segment and aligned by label — the enabler for the region-composition heatmap (Decision 16)."""
    def test_regions_and_composition_written_per_segment(self):
        import os, tempfile
        import anndata as ad
        import pandas as pd
        from cecelia.utils.clustering_utils import split_back_and_write
        from cecelia.utils.label_props_utils import LabelPropsView

        tmp = tempfile.mkdtemp()
        # two segmentations (B, T), 2 cells each; minimal label-props h5ad per segment
        paths = {}
        for vn, labels in (("B", [1, 2]), ("T", [1, 2])):
            p = os.path.join(tmp, f"{vn}.h5ad")
            a = ad.AnnData(X=np.zeros((2, 1), dtype=np.float64),
                           obs=pd.DataFrame(index=[str(l) for l in labels]))
            a.var_names = ["f0"]; a.write_h5ad(p); paths[vn] = p
        segments = [{"uID": "img1", "valueName": vn, "propsPath": paths[vn]} for vn in ("B", "T")]

        # pooled clustered adata: 4 cells, composition over 2 basis pops, region codes
        X = np.array([[0.8, 0.2], [0.1, 0.9], [0.7, 0.3], [0.0, 1.0]], dtype=np.float32)
        adata = ad.AnnData(X)
        adata.obs["uID"] = ["img1"] * 4
        adata.obs["valueName"] = ["B", "B", "T", "T"]
        adata.obs["label"] = [1, 2, 1, 2]
        adata.obs["clusters"] = pd.Categorical(["0", "1", "0", "1"])
        comp = {f"spatial.comp.{b}.default": X[:, j] for j, b in enumerate(["Bqc", "Tqc"])}

        qc = split_back_and_write(adata, segments, "default", col_prefix="regions", extra_obs=comp)
        self.assertEqual(qc["nClusters"], 2)

        # read back segment B: region code + BOTH composition columns present, values aligned by label
        df = LabelPropsView(paths["B"]).as_df()
        self.assertIn("regions.default", df.columns)
        self.assertIn("spatial.comp.Bqc.default", df.columns)
        self.assertIn("spatial.comp.Tqc.default", df.columns)
        row1 = df[df["label"] == 1].iloc[0]
        self.assertAlmostEqual(float(row1["spatial.comp.Bqc.default"]), 0.8, places=5)
        self.assertAlmostEqual(float(row1["spatial.comp.Tqc.default"]), 0.2, places=5)

        # re-run under the same name with another basis: the previous run's own columns that this
        # write does not rewrite go; a column the run never owned stays, whatever its name
        LabelPropsView(paths["B"]).add_obs(pd.DataFrame({"label": [1, 2],
                                                         "spatial.comp.Bqc.t2.default": [1., 2.]})).save()
        owned = ["spatial.comp.Bqc.default", "spatial.comp.Tqc.default", "spatial.comp.effective_types.default"]
        segs2 = [dict(s, ownedCols=owned) for s in segments]
        comp2 = {"spatial.comp.Mqc.default": X[:, 0], "spatial.comp.Tqc.default": X[:, 1]}
        split_back_and_write(adata, segs2, "default", col_prefix="regions", extra_obs=comp2)
        cols = set(LabelPropsView(paths["B"]).as_df().columns)
        self.assertNotIn("spatial.comp.Bqc.default", cols)
        self.assertIn("spatial.comp.Tqc.default", cols)
        self.assertIn("spatial.comp.Mqc.default", cols)
        self.assertIn("spatial.comp.Bqc.t2.default", cols)


class TestFindPopulationsReadOnlyMatrix(unittest.TestCase):
    """A feature matrix built from a DataFrame (as clustPops' runner does) is read-only under
    pandas copy-on-write; the in-place transform/normalise steps must not fail writing into it.

    The graph steps are stubbed: they don't write X, and scanpy's neighbour graph segfaults on the
    macOS CI runner."""

    def test_matrix_from_dataframe(self):
        from unittest import mock

        import anndata as ad
        from cecelia.utils import clustering_utils

        def fake_leiden(adata, key_added, **_kw):
            adata.obs[key_added] = pd.Categorical(["0"] * adata.n_obs)

        rng = np.random.default_rng(0)
        df = pd.DataFrame(rng.random((60, 3)), columns=["a", "b", "c"])
        X = df[["a", "b", "c"]].to_numpy(dtype=np.float32)
        self.assertFalse(X.flags.writeable)              # the precondition the bug needs
        adata = ad.AnnData(X)
        with mock.patch.object(clustering_utils.sc.pp, "neighbors"), \
             mock.patch.object(clustering_utils.sc.tl, "leiden", side_effect=fake_leiden):
            clustering_utils.find_populations(adata, transformation="log", create_umap=False,
                                              backend="cpu")
        self.assertEqual(len(adata.obs["clusters"]), 60)
        self.assertLessEqual(float(adata.X.max()), 1.0)  # normalised in place

    def test_run_env_names_the_path_that_ran(self):
        """`run_env` is filled only once a path has succeeded — the GPU path falls back to CPU
        silently, so the run log must record which one actually clustered."""
        from unittest import mock

        import anndata as ad
        from cecelia.utils import clustering_utils

        def fake_leiden(adata, key_added, **_kw):
            adata.obs[key_added] = pd.Categorical(["0"] * adata.n_obs)

        adata = ad.AnnData(np.random.default_rng(0).random((30, 3)).astype(np.float32))
        env = {}
        with mock.patch.object(clustering_utils, "_find_gpu", side_effect=RuntimeError("no CUDA")), \
             mock.patch.object(clustering_utils.sc.pp, "neighbors"), \
             mock.patch.object(clustering_utils.sc.tl, "leiden", side_effect=fake_leiden):
            clustering_utils.find_populations(adata, create_umap=False, backend="gpu", run_env=env)
        self.assertEqual(env, {"device": "cpu"})                 # the fallback, not the request


def _continuum_adata(n=150, k=10, seed=0):
    """A 1-D behaviour continuum (t: slow → fast) with a kNN graph built WITHOUT `sc.pp.neighbors`
    (it segfaults on the macOS CI runner). `speed` = t exactly, so it is DC1's strongest feature."""
    import anndata as ad
    from scipy.sparse import csr_matrix
    from sklearn.neighbors import kneighbors_graph

    rng = np.random.default_rng(seed)
    t = np.sort(rng.random(n))
    X = np.column_stack([t, 1 - t + rng.normal(0, .15, n), rng.normal(0, 1, n)]).astype(np.float32)
    adata = ad.AnnData(X)
    adata.var_names = ["speed", "state1", "noise"]
    adata.obs["clusters"] = pd.Categorical(np.digitize(t, [1 / 3, 2 / 3]).astype(str))
    dist = kneighbors_graph(t[:, None], k, mode="distance")   # the graph IS the continuum
    conn = (dist > 0).astype(float)
    adata.obsp["distances"] = csr_matrix(dist)
    adata.obsp["connectivities"] = csr_matrix(conn.maximum(conn.T))
    adata.uns["neighbors"] = {"connectivities_key": "connectivities", "distances_key": "distances",
                              "params": {"n_neighbors": k, "method": "umap"}}
    return adata, t


class TestFindPopulationsOnDistinctRows(unittest.TestCase):
    """Neighbourhood compositions over ~6 neighbours repeat exactly (fractions in steps of 1/6). Leiden's
    15-neighbour kNN graph then splits into one island per repeated row, and Leiden returns hundreds
    of clusters for a handful of real regions. The truth here is the region each cell was drawn from."""

    @staticmethod
    def _compositions(n=6000, k=6, seed=0):
        rng = np.random.default_rng(seed)
        mixes = np.array([[.7, .2, .1, 0, 0, 0], [0, .1, .6, .3, 0, 0], [0, 0, 0, .2, .4, .4]])
        region = rng.integers(0, 3, n)
        X = np.stack([rng.multinomial(k, mixes[r]) / k for r in region]).astype(np.float32)
        return X, region

    @unittest.skipIf(sys.platform == "darwin", "scanpy's neighbour graph segfaults on the macOS runner")
    def test_repeated_compositions_give_the_real_regions(self):
        import anndata as ad
        from sklearn.metrics import adjusted_rand_score
        from cecelia.utils import clustering_utils
        X, region = self._compositions()
        adata = ad.AnnData(X)
        clustering_utils.find_populations_on_distinct_rows(
            adata, resolution=0.6, axis="NONE", transformation="NONE", create_umap=False,
            backend="cpu", random_state=0)
        clusters = adata.obs["clusters"].to_numpy()
        self.assertLessEqual(len(set(clusters)), 10)
        self.assertGreater(adjusted_rand_score(region, clusters), 0.8)
        # identical compositions always share a cluster
        _, inverse = np.unique(X, axis=0, return_inverse=True)
        per_row = pd.Series(clusters).groupby(np.asarray(inverse).ravel()).nunique()
        self.assertEqual(int(per_row.max()), 1)

    def test_umap_position_follows_the_row(self):
        from unittest import mock
        import anndata as ad
        from cecelia.utils import clustering_utils

        def fake_find(sub, **_kw):     # each distinct row its own cluster, UMAP = the row's first value
            sub.obs["clusters"] = pd.Categorical([str(i) for i in range(sub.n_obs)])
            sub.obsm["X_umap"] = np.stack([sub.X[:, 0], sub.X[:, 0]], axis=1)

        X = np.array([[1, 0], [0, 1], [1, 0], [.5, .5], [0, 1]], dtype=np.float32)
        adata = ad.AnnData(X)
        with mock.patch.object(clustering_utils, "_MIN_GRAPH_ROWS", 3), \
             mock.patch.object(clustering_utils, "_cluster_rows", side_effect=fake_find):
            clustering_utils.find_populations_on_distinct_rows(adata, axis="NONE")
        c = adata.obs["clusters"].to_numpy()
        self.assertEqual(c[0], c[2]); self.assertEqual(c[1], c[4])
        self.assertEqual(len(set(c)), 3)
        np.testing.assert_array_equal(adata.obsm["X_umap"][:, 0], X[:, 0])


class TestBehaviourAxes(unittest.TestCase):
    """`behaviour_axes` names its own axes (sign-aligned to the top feature) and roots the path at
    the low end of DC1 — docs/todo/TRACK_BEHAVIOUR_AXES_PLAN.md, Decisions 2–3."""

    def test_path_follows_the_continuum_from_the_slow_end(self):
        from scipy.stats import spearmanr
        from cecelia.utils.clustering_utils import behaviour_axes

        adata, t = _continuum_adata()
        meta = behaviour_axes(adata)
        self.assertEqual(meta["axes"][0]["top"][0]["feature"], "speed")
        self.assertGreater(meta["axes"][0]["top"][0]["rho"], 0)      # sign-aligned: top feature positive
        self.assertEqual(adata.obsm["X_diffmap_axes"].shape, (adata.n_obs, 2))
        path = adata.obs["path"].to_numpy()
        self.assertGreater(spearmanr(path, t)[0], 0.9)
        self.assertEqual(meta["root"], {"end": "low", "cluster": "0"})
        self.assertAlmostEqual(float(np.nanmin(path)), 0.0, places=6)

    def test_reverse_roots_at_the_other_end(self):
        from scipy.stats import spearmanr
        from cecelia.utils.clustering_utils import behaviour_axes

        adata, t = _continuum_adata()
        meta = behaviour_axes(adata, reverse=True)
        self.assertLess(spearmanr(adata.obs["path"], t)[0], -0.9)
        self.assertEqual(meta["root"], {"end": "high", "cluster": "2"})

    def test_names_use_the_raw_features_when_given(self):
        from cecelia.utils.clustering_utils import behaviour_axes

        adata, _t = _continuum_adata()
        raw = np.asarray(adata.X).copy()
        adata.X = np.zeros_like(adata.X)                              # stand-in for a normalised matrix
        meta = behaviour_axes(adata, features=raw)
        self.assertEqual(meta["axes"][0]["top"][0]["feature"], "speed")

    def test_too_small_or_no_graph_is_skipped(self):
        import anndata as ad
        from cecelia.utils.clustering_utils import behaviour_axes

        self.assertIsNone(behaviour_axes(ad.AnnData(np.zeros((8, 2), dtype=np.float32))))
        adata, _t = _continuum_adata()
        del adata.uns["neighbors"]
        self.assertIsNone(behaviour_axes(adata))
        self.assertNotIn("path", adata.obs)


class TestSplitBackExtraObsm(unittest.TestCase):
    """`extra_obsm` lands per segment, aligned by label (track runs: `X_diffmap.{suffix}`)."""

    def test_embedding_written_per_segment(self):
        import os, tempfile
        import anndata as ad
        from cecelia.utils.clustering_utils import split_back_and_write
        from cecelia.utils.label_props_utils import LabelPropsView

        tmp = tempfile.mkdtemp()
        paths = {}
        for vn in ("B", "T"):
            p = os.path.join(tmp, f"{vn}__tracks.h5ad")
            a = ad.AnnData(X=np.zeros((2, 1)), obs=pd.DataFrame(index=["1", "2"]))
            a.var_names = ["f0"]; a.write_h5ad(p); paths[vn] = p
        segments = [{"uID": "img1", "valueName": vn, "propsPath": paths[vn]} for vn in ("B", "T")]
        adata = ad.AnnData(np.zeros((4, 1), dtype=np.float32))
        adata.obs["uID"] = ["img1"] * 4
        adata.obs["valueName"] = ["B", "B", "T", "T"]
        adata.obs["label"] = [1, 2, 1, 2]
        adata.obs["clusters"] = pd.Categorical(["0", "1", "0", "1"])
        emb = np.array([[0.1, 1.1], [0.2, 1.2], [0.3, 1.3], [0.4, 1.4]], dtype=np.float32)

        split_back_and_write(adata, segments, "mv", extra_obs={"path.mv": np.array([0., .5, .7, 1.])},
                             extra_obsm={"X_diffmap.mv": emb})
        view = LabelPropsView(paths["T"])
        np.testing.assert_allclose(view.obsm("X_diffmap.mv"), emb[2:], rtol=1e-6)
        df = view.as_df()
        self.assertAlmostEqual(float(df.loc[df["label"] == 2, "path.mv"].iloc[0]), 1.0)
        view.close()


class TestApplyTransformColumns(unittest.TestCase):
    """`apply_transform(cols=…)` logs only the named features; the others keep their values."""

    def _adata(self):
        import anndata as ad
        X = np.array([[0.0, 0.5, 90.0], [9.0, 0.2, 180.0], [99.0, 1.0, 10.0]], dtype=np.float32)
        a = ad.AnnData(X.copy())
        a.var_names = ["displacement", "straightness", "angle"]
        return a, X

    def test_only_the_named_columns_are_logged(self):
        from cecelia.utils.clustering_utils import apply_transform
        a, X = self._adata()
        apply_transform(a, "log", log_base=10, cols=["displacement"])
        np.testing.assert_allclose(a.X[:, 0], [0.0, 1.0, 2.0], rtol=1e-6)   # log10(1 + x) of 0, 9, 99
        np.testing.assert_array_equal(a.X[:, 1:], X[:, 1:])

    def test_no_columns_named_logs_every_column(self):
        from cecelia.utils.clustering_utils import apply_transform
        a, X = self._adata()
        apply_transform(a, "log", log_base=0, cols=None)
        np.testing.assert_allclose(a.X, np.log1p(X), rtol=1e-6)

    def test_reversed_log_on_a_subset_matches_the_whole_matrix_column(self):
        from cecelia.utils.clustering_utils import apply_transform
        whole, _ = self._adata(); part, X = self._adata()
        apply_transform(whole, "reversedLog", log_base=2)
        apply_transform(part, "reversedLog", log_base=2, cols=["angle"])
        np.testing.assert_allclose(part.X[:, 2], whole.X[:, 2], rtol=1e-6)
        np.testing.assert_array_equal(part.X[:, :2], X[:, :2])

    def test_an_unknown_column_is_an_error(self):
        from cecelia.utils.clustering_utils import apply_transform
        a, _ = self._adata()
        with self.assertRaises(ValueError):
            apply_transform(a, "log", cols=["speed"])


class TestCantComputeIsNotAValue(unittest.TestCase):
    """A measure that could not be computed (a track's first turn angle, a still cell's straightness) is
    NaN. It must not enter the clustering as a real value: it used to be set to 0, so a NaN angle read
    as a perfectly persistent turn and joined the 0-valued cluster. The row is left out instead — no
    cluster, no UMAP position, no graph edges — as the HMM fit leaves non-finite rows out.

    The graph steps are stubbed (scanpy's neighbour graph segfaults on the macOS CI runner); the stub
    Leiden splits on the first feature, so a NaN read as 0 lands in cluster "0"."""

    @staticmethod
    def _stubs():
        from unittest import mock
        from scipy.sparse import identity
        from cecelia.utils import clustering_utils as cu

        seen = {}

        def fake_neighbors(adata, **_kw):
            seen["X"] = np.asarray(adata.X).copy()
            adata.obsp["connectivities"] = identity(adata.n_obs, format="csr")
            adata.uns["neighbors"] = {"connectivities_key": "connectivities"}

        def fake_leiden(adata, key_added, **_kw):
            adata.obs[key_added] = pd.Categorical(np.where(np.asarray(adata.X)[:, 0] < .5, "0", "1"))

        def fake_umap(adata, **_kw):
            adata.obsm["X_umap"] = np.asarray(adata.X)[:, :2].astype(float)

        return seen, (mock.patch.object(cu.sc.pp, "neighbors", side_effect=fake_neighbors),
                      mock.patch.object(cu.sc.tl, "leiden", side_effect=fake_leiden),
                      mock.patch.object(cu.sc.tl, "umap", side_effect=fake_umap))

    def _adata(self):
        import anndata as ad
        rng = np.random.default_rng(0)
        low = np.column_stack([rng.uniform(.0, .1, 20), rng.uniform(0, 1, 20)])
        high = np.column_stack([rng.uniform(.9, 1., 20), rng.uniform(0, 1, 20)])
        nan = np.column_stack([np.full(3, np.nan), rng.uniform(0, 1, 3)])
        X = np.vstack([low, high, nan]).astype(np.float32)
        a = ad.AnnData(X)
        a.var_names = ["angle", "speed"]
        return a

    def test_nan_row_gets_no_cluster_instead_of_the_zero_cluster(self):
        from cecelia.utils import clustering_utils as cu
        a, logs = self._adata(), []
        seen, (p1, p2, p3) = self._stubs()
        with p1, p2, p3:
            cu.find_populations(a, axis="channels", create_umap=True, backend="cpu", log=logs.append)
        clusters = a.obs["clusters"]
        self.assertTrue(clusters.iloc[40:].isna().all())             # left out, not cluster "0"
        self.assertEqual(set(clusters.iloc[:20]), {"0"})
        self.assertEqual(set(clusters.iloc[20:40]), {"1"})
        self.assertEqual(seen["X"].shape[0], 40)                     # never reached the graph
        self.assertTrue(np.isfinite(seen["X"]).all())
        self.assertTrue(np.isnan(a.obsm["X_umap"][40:]).all())
        self.assertTrue(np.isfinite(a.obsm["X_umap"][:40]).all())
        self.assertEqual(a.obsp["connectivities"].shape, (43, 43))
        self.assertEqual(a.obsp["connectivities"][40:].nnz, 0)       # no edges for the left-out rows
        self.assertTrue(any("3 of 43 rows" in m for m in logs))

    @unittest.skipIf(sys.platform == "darwin", "scanpy's neighbour graph segfaults on the macOS runner")
    def test_real_graph_umap_paga_and_axes_with_left_out_rows(self):
        """The whole track pipeline on scanpy's real graph: Leiden, UMAP (plain and PAGA-initialised)
        and the behaviour axes all run with left-out rows, which get nothing."""
        import anndata as ad
        from cecelia.utils import clustering_utils as cu
        rng = np.random.default_rng(0)
        X = np.vstack([rng.normal(0, .1, (150, 3)), rng.normal(3, .1, (150, 3))]).astype(np.float32)
        X[:10, 0] = np.nan
        for paga in (False, True):
            a = ad.AnnData(X.copy()); a.var_names = ["a", "b", "c"]
            cu.find_populations(a, create_umap=True, use_paga=paga, transformation="reversedLog",
                                backend="cpu", random_state=0)
            self.assertTrue(a.obs["clusters"].iloc[:10].isna().all())
            self.assertFalse(a.obs["clusters"].iloc[10:].isna().any())
            self.assertTrue(np.isnan(a.obsm["X_umap"][:10]).all())
            self.assertTrue(np.isfinite(a.obsm["X_umap"][10:]).all())
            self.assertIsNotNone(cu.behaviour_axes(a, features=X))
            self.assertTrue(np.isnan(a.obs["path"].to_numpy()[:10]).all())

    def test_normalisation_range_ignores_the_left_out_rows(self):
        """The percentile range comes from the measured values: the lowest real angle maps to 0, not a
        made-up 0 below it."""
        from cecelia.utils import clustering_utils as cu
        a = self._adata()
        row = int(np.argmin(np.asarray(a.X)[:40, 0]))
        self.assertGreater(float(a.X[row, 0]), 0.0)                  # the real minimum is above 0
        seen, (p1, p2, p3) = self._stubs()
        with p1, p2, p3:
            cu.find_populations(a, axis="channels", percentile=100, create_umap=False, backend="cpu")
        self.assertAlmostEqual(float(seen["X"][row, 0]), 0.0, places=6)

    def test_every_row_unmeasurable_is_an_error(self):
        import anndata as ad
        from cecelia.utils import clustering_utils as cu
        a = ad.AnnData(np.array([[np.nan, 1.], [2., np.nan]], dtype=np.float32))
        with self.assertRaises(ValueError):
            cu.find_populations(a, create_umap=False, backend="cpu")

    def test_reversed_log_keeps_nan_to_its_own_cell(self):
        """reversedLog subtracts from the column max: a NaN in the column must not make the whole
        column NaN (every row would then be left out)."""
        import anndata as ad
        from cecelia.utils.clustering_utils import apply_transform
        a = ad.AnnData(np.array([[1.], [np.nan], [10.]], dtype=np.float32))
        apply_transform(a, "reversedLog", log_base=10)
        self.assertTrue(np.isnan(a.X[1, 0]))
        self.assertTrue(np.isfinite(a.X[[0, 2], 0]).all())

    def test_behaviour_axes_leave_out_the_unclustered_points(self):
        from scipy.stats import spearmanr
        from cecelia.utils.clustering_utils import behaviour_axes
        adata, t = _continuum_adata()
        out = np.zeros(adata.n_obs, dtype=bool); out[[5, 70, 140]] = True
        codes = np.array(adata.obs["clusters"], dtype=object); codes[out] = np.nan
        adata.obs["clusters"] = pd.Categorical(codes)
        for k in ("connectivities", "distances"):                  # as `find_populations` leaves them
            m = adata.obsp[k].tolil(); m[out, :] = 0; m[:, out] = 0
            adata.obsp[k] = m.tocsr()
        raw = np.asarray(adata.X).copy(); raw[out, 0] = np.nan
        meta = behaviour_axes(adata, features=raw)
        self.assertEqual(meta["axes"][0]["top"][0]["feature"], "speed")
        path = adata.obs["path"].to_numpy()
        self.assertTrue(np.isnan(path[out]).all())
        self.assertTrue(np.isnan(adata.obsm["X_diffmap_axes"][out]).all())
        self.assertGreater(spearmanr(path[~out], t[~out])[0], 0.9)

    def test_split_back_writes_no_code_for_an_unclustered_row(self):
        import os, tempfile
        import anndata as ad
        from cecelia.utils.clustering_utils import split_back_and_write
        from cecelia.utils.label_props_utils import LabelPropsView

        p = os.path.join(tempfile.mkdtemp(), "T__tracks.h5ad")
        f = ad.AnnData(X=np.zeros((3, 1)), obs=pd.DataFrame(index=["1", "2", "3"]))
        f.var_names = ["f0"]; f.write_h5ad(p)
        adata = ad.AnnData(np.zeros((3, 1), dtype=np.float32))
        adata.obs["uID"] = ["img1"] * 3
        adata.obs["valueName"] = ["T"] * 3
        adata.obs["label"] = [1, 2, 3]
        adata.obs["clusters"] = pd.Categorical(["0", np.nan, "1"], categories=["0", "1"])
        adata.obsm["X_umap"] = np.array([[0., 1.], [np.nan, np.nan], [2., 3.]])
        qc = split_back_and_write(adata, [{"uID": "img1", "valueName": "T", "propsPath": p}], "mv")
        self.assertEqual((qc["nTotal"], qc["nUnclustered"], qc["nClusters"]), (2, 1, 2))
        self.assertEqual(qc["perSegment"][0]["n"], 2)
        view = LabelPropsView(p)
        df = view.as_df().set_index("label")
        self.assertEqual(float(df.loc[1, "clusters.mv"]), 0.0)
        self.assertTrue(np.isnan(df.loc[2, "clusters.mv"]))
        self.assertEqual(float(df.loc[3, "clusters.mv"]), 1.0)
        view.close()


@unittest.skipIf(sys.platform == "darwin", "scanpy's neighbour graph segfaults on the macOS runner")
class TestRepeatedRows(unittest.TestCase):
    """Few-valued features repeat rows exactly, which splits Leiden's kNN graph into islands."""

    def _most_clusters_per_row(self, X, clusters):
        _, inverse = np.unique(X, axis=0, return_inverse=True)
        return int(pd.Series(np.asarray(clusters)).groupby(np.asarray(inverse).ravel()).nunique().max())

    def _state_shares(self, n=600):
        """Share of time in 3 HMM states over tracks of 5-10 frames, most of them in one state."""
        rng = np.random.default_rng(0)
        mixes = np.array([[.97, .02, .01], [.02, .96, .02], [.4, .3, .3]])[rng.integers(0, 3, n)]
        frames = rng.integers(5, 11, n)
        return np.stack([rng.multinomial(k, p) / k for k, p in zip(frames, mixes)]).astype(np.float32)

    def test_cells_with_the_same_flags_share_a_cluster(self):
        import anndata as ad
        from cecelia.utils import clustering_utils as cu
        X = np.random.default_rng(0).integers(0, 2, (20000, 3)).astype(np.float32)
        a = ad.AnnData(X.copy())
        cu.find_populations(a, resolution=1.0, create_umap=False, backend="cpu")
        self.assertEqual(self._most_clusters_per_row(X, a.obs["clusters"]), 1)
        self.assertEqual(a.obs["clusters"].nunique(), 8)      # and no two combinations are merged

    def test_flags_get_a_umap_position_with_paga_on(self):
        import anndata as ad
        from cecelia.utils import clustering_utils as cu
        X = np.random.default_rng(0).integers(0, 2, (400, 3)).astype(np.float32)
        a = ad.AnnData(X.copy())
        cu.find_populations(a, create_umap=True, use_paga=True, backend="cpu")
        self.assertTrue(np.isfinite(a.obsm["X_umap"]).all())

    def test_paga_with_no_linked_clusters_still_gives_a_umap(self):
        """One cluster, and two groups too far apart to share an edge: PAGA has nothing to lay out."""
        import anndata as ad
        from cecelia.utils import clustering_utils as cu
        rng = np.random.default_rng(0)
        one = rng.normal(size=(300, 3))
        apart = np.vstack([rng.normal(0, .1, (20, 3)), rng.normal(9, .1, (20, 3))])
        for X, n in ((one, 1), (apart, 2)):
            a = ad.AnnData(X.astype(np.float32))
            cu.find_populations(a, resolution=.05, create_umap=True, use_paga=True, backend="cpu")
            self.assertEqual(a.obs["clusters"].nunique(), n)
            self.assertTrue(np.isfinite(a.obsm["X_umap"]).all())

    def test_one_flag_gives_two_clusters(self):
        import anndata as ad
        from cecelia.utils import clustering_utils as cu
        X = np.repeat([[0.], [1.]], 6000, axis=0).astype(np.float32)
        a = ad.AnnData(X.copy())
        cu.find_populations(a, create_umap=True, backend="cpu")
        self.assertEqual(a.obs["clusters"].nunique(), 2)
        self.assertEqual(self._most_clusters_per_row(X, a.obs["clusters"]), 1)
        self.assertEqual(a.obsm["X_umap"].shape, (12000, 2))

    def test_short_track_state_shares_get_a_path(self):
        import anndata as ad
        from cecelia.utils import clustering_utils as cu
        X = self._state_shares()
        X[:4, 0] = np.nan                                  # left out, on top of the repeats
        a = ad.AnnData(X.copy()); a.var_names = ["s1", "s2", "s3"]
        cu.find_populations(a, resolution=.5, create_umap=False, backend="cpu")
        meta = cu.behaviour_axes(a, features=X)
        self.assertIsNotNone(meta)
        path = a.obs["path"].to_numpy()
        self.assertTrue(np.isnan(path[:4]).all())
        self.assertTrue(np.isfinite(path[4:]).all())       # one connected graph: the root reaches all
        self.assertEqual(self._most_clusters_per_row(X[4:], a.obs["clusters"].iloc[4:]), 1)
        self.assertEqual(self._most_clusters_per_row(X[4:], path[4:]), 1)
        dc1 = a.obsm["X_diffmap_axes"][4:, 0]
        top = meta["axes"][0]["top"][0]
        self.assertAlmostEqual(
            pd.Series(dc1).corr(pd.Series(X[4:, a.var_names.get_loc(top["feature"])]), method="spearman"),
            top["rho"], places=2)
        self.assertAlmostEqual(float(path[4:][np.argmin(dc1)]), 0.0, places=6)

    def test_percentiles_are_those_of_all_the_points(self):
        """99 % of the cells are 0 or 1, so the 98th percentile is 1 and the few 10s clip to it; over
        the distinct rows it would sit near 10 and squash 0 and 1 together."""
        from unittest import mock
        import anndata as ad
        from cecelia.utils import clustering_utils as cu
        x = np.r_[np.zeros(500), np.ones(490), np.full(10, 10.)]
        a = ad.AnnData(np.column_stack([x, np.arange(1000) % 5]).astype(np.float32))
        seen = {}

        def fake(sub, **_kw):
            seen["X"] = np.asarray(sub.X).copy()
            sub.obs["clusters"] = pd.Categorical(["0"] * sub.n_obs)

        with mock.patch.object(cu, "_cluster_rows", side_effect=fake):
            cu.find_populations(a, percentile=98, create_umap=False, backend="cpu")
        self.assertEqual(sorted(set(seen["X"][:, 0].tolist())), [0.0, 1.0])
        self.assertEqual(len(seen["X"]), 10)               # 2 values x 5

    def test_collapse_starts_at_the_neighbour_count(self):
        """14 copies still link out of their row; 15 do not."""
        from unittest import mock
        import anndata as ad
        from cecelia.utils import clustering_utils as cu
        rows = np.random.default_rng(0).normal(size=(20, 2)).astype(np.float32)
        for copies, clustered in ((14, 280), (15, 20)):
            seen = {}

            def fake(sub, **_kw):
                seen["n"] = sub.n_obs
                sub.obs["clusters"] = pd.Categorical(["0"] * sub.n_obs)

            with mock.patch.object(cu, "_cluster_rows", side_effect=fake):
                cu.find_populations(ad.AnnData(np.repeat(rows, copies, axis=0)), axis="NONE",
                                    create_umap=False, backend="cpu")
            self.assertEqual(seen["n"], clustered)

    def test_low_resolution_merges_repeated_rows(self):
        """The rows stay linked, so a low resolution can merge states (split islands could not)."""
        import anndata as ad
        from cecelia.utils import clustering_utils as cu
        rows = np.array([[0, 0], [0, .1], [1, 1], [1, .9]], dtype=np.float32)

        def n_clusters(resolution):
            a = ad.AnnData(np.repeat(rows, 500, axis=0))
            cu.find_populations(a, resolution=resolution, axis="NONE", create_umap=False, backend="cpu")
            return a.obs["clusters"].nunique()

        self.assertEqual(n_clusters(1.0), 4)
        self.assertLess(n_clusters(.05), 4)

    def test_copy_weights_give_the_modularity_of_all_the_points(self):
        """Contracting the copies leaves modularity as it is on the graph of every point."""
        from cecelia.utils.clustering_utils import _copy_weights

        def modularity(A, c):
            k = A.sum(axis=1)
            return ((A - np.outer(k, k) / k.sum()) * (c[:, None] == c[None])).sum() / k.sum()

        # rows held by 3, 3 and 1 points: copies fully linked, and copy i of a row to copy i of the next
        conn = np.array([[0, .5, 0], [.5, 0, .25], [0, .25, 0]])
        node = np.array([0, 0, 0, 1, 1, 1, 2])
        copy = np.array([0, 1, 2, 0, 1, 2, 0])
        full = np.where(node[:, None] == node[None], 1. - np.eye(7),
                        conn[np.ix_(node, node)] * (copy[:, None] == copy[None]))
        small = _copy_weights(conn, [3, 3, 1]).toarray()
        for c in ([0, 1, 2], [0, 0, 1], [0, 1, 1]):
            c = np.array(c)
            self.assertAlmostEqual(modularity(small, c), modularity(full, c[node]))

    def test_three_points_are_too_few_for_a_umap_not_a_crash(self):
        import anndata as ad
        from cecelia.utils import clustering_utils as cu
        from cecelia.utils.spatial_utils import cluster_composition
        X = np.array([[0, 1], [1, 0], [.5, .5]], dtype=np.float32)
        a = ad.AnnData(X.copy())
        cu.find_populations(a, create_umap=True, backend="cpu")
        self.assertEqual(a.obs["clusters"].nunique(), 3)
        self.assertTrue(np.isnan(a.obsm["X_umap"]).all())
        k = cluster_composition(X, ["a", "b"], method="kmeans", num_clusters=2)
        self.assertEqual(k.obsm["X_umap"].shape, (3, 2))
        self.assertTrue(np.isnan(k.obsm["X_umap"]).all())

    def test_kmeans_regions_umap_puts_identical_rows_together(self):
        from cecelia.utils.spatial_utils import cluster_composition
        rows = np.random.default_rng(0).dirichlet([1, 1, 1], 20)
        a = cluster_composition(np.repeat(rows, 30, axis=0), ["a", "b", "c"], method="kmeans", num_clusters=3)
        um = np.asarray(a.obsm["X_umap"]).reshape(20, 30, 2)
        np.testing.assert_array_equal(um, np.repeat(um[:, :1], 30, axis=1))
        self.assertEqual(len(np.unique(um[:, 0], axis=0)), 20)


if __name__ == '__main__':
    unittest.main()
