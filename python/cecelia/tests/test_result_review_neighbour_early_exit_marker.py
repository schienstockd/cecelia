# RESULT-REVIEW: result-62f712ab
"""A neighbour-graph or neighbour-stats run that exits early (no cells, a window graph, no coverage)
still runs on the current code, so its QC must carry the current edge-count marker. Without it,
Julia reads the missing key as the legacy count (`_edge_count_version`, neighbour_graph_qc.jl). The
cohort check would then leave out its zero-edge numbers and flag it 'stale', and re-running could
not clear that flag. The expected value is the definition's constant, `spatial_utils.EDGE_COUNT_VERSION`."""
import importlib.util
import json
import os
import pathlib
import tempfile
import unittest

from cecelia.utils import spatial_utils

_TASKS = pathlib.Path(__file__).resolve().parents[3] / "app" / "src" / "tasks" / "spatialAnalysis"


def _load(name):
    spec = importlib.util.spec_from_file_location(name, _TASKS / f"{name}.py")
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


@unittest.skipUnless(_TASKS.is_dir(), f"runners not present at {_TASKS}")
class EarlyExitMarkerTest(unittest.TestCase):
    def _qc(self, runner, params):
        with tempfile.TemporaryDirectory() as d:
            qc = os.path.join(d, "qc.json")
            _load(runner).run({**params, "qcOutPath": qc})
            with open(qc, encoding="utf-8") as f:
                return json.load(f)

    def test_graph_runner_with_no_segments(self):
        m = self._qc("cell_neighbours_run", {"segments": [], "graphPath": None})
        self.assertEqual(m["nEdges"], 0)
        self.assertEqual(m["edgeCountVersion"], spatial_utils.EDGE_COUNT_VERSION)

    def test_stats_runner_with_no_graph(self):
        m = self._qc("cell_neighbour_stats_run", {"graphPath": None, "segments": [], "basis": []})
        self.assertEqual(m["nEdges"], 0)
        self.assertEqual(m["edgeCountVersion"], spatial_utils.EDGE_COUNT_VERSION)


if __name__ == "__main__":
    unittest.main()
