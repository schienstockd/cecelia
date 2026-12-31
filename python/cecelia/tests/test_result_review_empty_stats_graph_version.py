# RESULT-REVIEW: result-95615e52
"""Interaction matrix on a graph that holds none of the picked cells exits early. Its QC must carry the
edge-count version of the graph it loaded, as a normal run on that graph does. With the code's current
version instead, on a set of older graphs, the cohort check took the empty image as the newest and left
every correct one out as 'measured by an older version'."""
import importlib.util
import json
import os
import pathlib
import tempfile
import unittest

import numpy as np

from cecelia.utils import spatial_utils

_RUNNER = (pathlib.Path(__file__).resolve().parents[3] / "app" / "src" / "tasks" / "spatialAnalysis"
           / "cell_neighbour_stats_run.py")


@unittest.skipUnless(_RUNNER.is_file(), f"runner not present at {_RUNNER}")
class EmptyStatsGraphVersionTest(unittest.TestCase):
    def _version(self, built_at, picked_from):
        """The version banked for a 6-cell graph of segmentation "B", built at version `built_at`
        (None = before graphs recorded one), with the populations picked from `picked_from`."""
        import anndata as ad
        import pandas as pd

        spec = importlib.util.spec_from_file_location("cell_neighbour_stats_run", _RUNNER)
        runner = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(runner)
        a = ad.AnnData(np.zeros((6, 1), np.float32))
        a.obsm["spatial"] = np.random.default_rng(0).uniform(0, 20, (6, 2))
        spatial_utils.build_spatial_graph(a, method="radius", radius=30.0)
        if built_at is not None:
            a.uns["edgeCountVersion"] = built_at
        with tempfile.TemporaryDirectory() as d:
            graph, qc = os.path.join(d, "g.h5ad"), os.path.join(d, "qc.json")
            spatial_utils.save_graph(a, pd.DataFrame({"valueName": "B", "label": range(1, 7)}), graph)
            runner.run({"graphPath": graph, "basis": ["x", "y"], "nPermutations": 0, "qcOutPath": qc,
                        "statsPath": os.path.join(d, "stats.json"),
                        "segments": [{"valueName": picked_from, "labels": list(range(1, 7)),
                                      "popCodes": [0, 0, 0, 1, 1, 1]}]})
            with open(qc, encoding="utf-8") as f:
                m = json.load(f)
        self.assertEqual(m["coverage"], 1.0 if picked_from == "B" else 0.0)
        self.assertEqual(m["nEdges"] > 0, picked_from == "B")
        return m["edgeCountVersion"]

    def test_no_picked_cell_in_the_graph_banks_the_graphs_own_version(self):
        for built_at, want in ((None, 2), (3, 3)):
            for picked_from in ("B", "other"):
                self.assertEqual(self._version(built_at, picked_from), want, (built_at, picked_from))


if __name__ == "__main__":
    unittest.main()
