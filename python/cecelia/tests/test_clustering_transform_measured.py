"""RESULT-REVIEW: result-f424b11b

A log transform over a fully measured feature that can be negative (orientation, radians) makes NaN
from every value below -1. Those cells were measured, so they must not be left out of the clustering
as if their measure could not be computed — a silent, biased subset. The run stops instead and names
the column; a NaN that was already in the input is still left out.

The graph steps are stubbed (scanpy's neighbour graph segfaults on the macOS CI runner)."""
import unittest
from unittest import mock

import numpy as np
import pandas as pd


def _fake_leiden(adata, key_added, **_kw):
    adata.obs[key_added] = pd.Categorical(["0"] * adata.n_obs)


class TestTransformOfMeasuredValues(unittest.TestCase):
    def _adata(self):
        import anndata as ad
        rng = np.random.default_rng(0)
        X = np.column_stack([rng.uniform(-np.pi / 2, np.pi / 2, 400),     # orientation, measured
                             rng.uniform(1, 100, 400)]).astype(np.float32)
        a = ad.AnnData(X)
        a.var_names = ["orientation", "area"]
        return a

    def test_measured_rows_are_never_dropped_by_the_transform(self):
        from cecelia.utils import clustering_utils as cu
        a, logs = self._adata(), []
        self.assertTrue(np.isfinite(a.X).all())
        self.assertTrue((a.X[:, 0] < -1).any())                          # the trigger
        with mock.patch.object(cu.sc.pp, "neighbors"), \
             mock.patch.object(cu.sc.tl, "leiden", side_effect=_fake_leiden):
            with self.assertRaisesRegex(ValueError, "orientation"):
                cu.find_populations(a, transformation="log", create_umap=False, backend="cpu",
                                    log=logs.append)
        self.assertFalse(any("left out" in m for m in logs))

    def test_logging_only_the_positive_measure_clusters_every_cell(self):
        from cecelia.utils import clustering_utils as cu
        a = self._adata()
        with mock.patch.object(cu.sc.pp, "neighbors"), \
             mock.patch.object(cu.sc.tl, "leiden", side_effect=_fake_leiden):
            cu.find_populations(a, transformation="log", transform_cols=["area"], create_umap=False,
                                backend="cpu")
        self.assertFalse(a.obs["clusters"].isna().any())

    def test_a_missing_input_value_is_still_left_out_under_a_transform(self):
        from cecelia.utils import clustering_utils as cu
        a = self._adata()
        a.X[0, 1] = np.nan
        with mock.patch.object(cu.sc.pp, "neighbors"), \
             mock.patch.object(cu.sc.tl, "leiden", side_effect=_fake_leiden):
            cu.find_populations(a, transformation="log", transform_cols=["area"], create_umap=False,
                                backend="cpu")
        self.assertTrue(pd.isna(a.obs["clusters"].iloc[0]))
        self.assertFalse(a.obs["clusters"].iloc[1:].isna().any())


if __name__ == "__main__":
    unittest.main()
