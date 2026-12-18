"""A `measured` agent-run copy keeps the obs columns measuring writes.

RESULT-REVIEW: result-420eef0f

`scripts/agent_eval/app_project.py` `strip_to_measured` leaves a copied cell table as segmenting +
measuring wrote it. Measuring writes `obs['pass']` (the model group that found each cell,
`measure_utils._to_anndata`); gating splits cells from fragments on it, so dropping it would put every
cell in one population with no error. Columns added later (clusters) go.
"""
from __future__ import annotations

import importlib.util
import pathlib
import sys
import tempfile
import unittest

import anndata as ad   # file creation for the fixture table (CLAUDE.md: the sanctioned exception)
import numpy as np
import pandas as pd

_REPO = pathlib.Path(__file__).resolve().parents[3]
sys.path.insert(0, str(_REPO / "scripts" / "agent_eval"))


def _app_project():
    spec = importlib.util.spec_from_file_location("agent_eval_app_project_pass",
                                                  _REPO / "scripts" / "agent_eval" / "app_project.py")
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


class TestMeasuredCopyKeepsPass(unittest.TestCase):
    def test_pass_stays_and_later_columns_go(self):
        from cecelia.utils.label_props_utils import LabelPropsView
        with tempfile.TemporaryDirectory() as d:
            p = pathlib.Path(d) / "cells.h5ad"
            t = ad.AnnData(X=np.ones((3, 1)), obs=pd.DataFrame(
                {"pass": pd.Categorical(["1", "2", "1"]), "clusters.run": ["a", "b", "a"]}, index=["1", "2", "3"]))
            t.var_names = ["mean_intensity_0"]
            t.write_h5ad(p)
            _app_project().strip_to_measured(p)
            obs = LabelPropsView(str(p)).adata.obs
            self.assertEqual(list(obs.columns), ["pass"])
            self.assertEqual([str(x) for x in obs["pass"]], ["1", "2", "1"])


if __name__ == "__main__":
    unittest.main()
