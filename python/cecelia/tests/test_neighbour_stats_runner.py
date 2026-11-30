"""End-to-end test of the neighbour-stats RUNNER — `app/src/tasks/spatialAnalysis/cell_neighbour_stats_run.py`.

The runner is executed by path (`run_py`), never imported, so it is loaded the same way here. Pins the
QC contract Julia reads back (`neighbourStats.jl` → `_neighbour_stats_graph_findings`): `nEdges` is the
basis-pair contact count while `graphEdges` / `meanDegree` / `isolatedFrac` describe the graph as loaded.

Skipped when `app/` is absent — an external `pip install cecelia` consumer gets the IO library only.
"""
import importlib.util
import json
import os
import tempfile
import unittest
from pathlib import Path

import numpy as np

_RUNNER = (Path(__file__).resolve().parents[3]
           / 'app' / 'src' / 'tasks' / 'spatialAnalysis' / 'cell_neighbour_stats_run.py')


def _load_runner():
    spec = importlib.util.spec_from_file_location('cell_neighbour_stats_run', _RUNNER)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


@unittest.skipUnless(_RUNNER.is_file(), f'runner not present at {_RUNNER}')
class NeighbourStatsRunnerQcTest(unittest.TestCase):
    def test_qc_keeps_graph_edges_apart_from_pair_contacts(self):
        import anndata as ad
        import pandas as pd
        import scipy.sparse as sp
        from cecelia.utils.spatial_utils import save_graph

        n = 8
        labels = list(range(1, n + 1))
        with tempfile.TemporaryDirectory() as td:
            # a CHAIN graph (7 edges, mean degree 1.75); only the first 4 cells are in the basis, so the
            # basis-pair contacts (3) differ from the graph's edge count
            rows = list(range(n - 1)) + list(range(1, n))
            cols = list(range(1, n)) + list(range(n - 1))
            g = ad.AnnData(np.zeros((n, 2), dtype=np.float32))
            g.obsp['spatial_connectivities'] = sp.csr_matrix((np.ones(len(rows)), (rows, cols)), shape=(n, n))
            graph_path = os.path.join(td, 'spatialGraph', 'default.h5ad')
            save_graph(g, pd.DataFrame({'valueName': ['B'] * n, 'label': labels}), graph_path)

            qc_path = os.path.join(td, 'qc.json')
            _load_runner().run({
                'graphPath': graph_path, 'graphSuffix': 'default', 'basis': ['A', 'C'],
                'segments': [{'valueName': 'B', 'labels': labels[:4], 'popCodes': [0, 1, 0, 1]}],
                'statsPath': os.path.join(td, 'stats.json'), 'nPermutations': 0,
                'randomState': 0, 'qcOutPath': qc_path})

            with open(qc_path, encoding='utf-8') as f:
                qc = json.load(f)
            self.assertEqual(qc['graphEdges'], n - 1)
            self.assertEqual(qc['nEdges'], 3)
            self.assertAlmostEqual(qc['meanDegree'], 2 * (n - 1) / n)
            self.assertEqual(qc['isolatedFrac'], 0.0)

    def test_shuffle_pops_fixes_the_rest_and_lands_in_the_sidecar(self):
        import anndata as ad
        import pandas as pd
        import scipy.sparse as sp
        from cecelia.utils.spatial_utils import save_graph

        # star: label 9 (target) touches labels 1 and 2; labels 1-4 'pos', 5-8 'neg'
        n = 9
        labels = list(range(1, n + 1))
        with tempfile.TemporaryDirectory() as td:
            g = ad.AnnData(np.zeros((n, 2), dtype=np.float32))
            g.obsp['spatial_connectivities'] = sp.csr_matrix(
                (np.ones(4), ([0, 8, 1, 8], [8, 0, 8, 1])), shape=(n, n))
            graph_path = os.path.join(td, 'spatialGraph', 'default.h5ad')
            save_graph(g, pd.DataFrame({'valueName': ['B'] * n, 'label': labels}), graph_path)
            stats_path = os.path.join(td, 'stats.json')
            _load_runner().run({
                'graphPath': graph_path, 'graphSuffix': 'default', 'basis': ['neg', 'pos', 'tgt'],
                'segments': [{'valueName': 'B', 'labels': labels,
                              'popCodes': [1, 1, 1, 1, 0, 0, 0, 0, 2]}],
                'statsPath': stats_path, 'nPermutations': 0, 'randomState': 0,
                'shufflePops': ['pos', 'neg'], 'qcOutPath': os.path.join(td, 'qc.json')})
            with open(stats_path, encoding='utf-8') as f:
                out = json.load(f)
            self.assertEqual(out['shufflePops'], ['neg', 'pos'])          # basis order
            rec = {(r['popA'], r['popB']): r for r in out['records']}
            self.assertEqual(rec[('pos', 'tgt')]['observed'], 2.0)
            self.assertAlmostEqual(rec[('pos', 'tgt')]['expected'], 1.0)   # hypergeometric mean, not CODEX

    def test_stratified_null_lands_in_the_sidecar_and_qc(self):
        """Keep position along: the runner reads the column per node from the cell table, signs a
        regionEdge distance by its inside flag, shuffles within bins, and records which null it used."""
        import anndata as ad
        import pandas as pd
        import scipy.sparse as sp
        from cecelia.utils.spatial_utils import save_graph

        # two 4-cliques joined by one edge; band 1 (labels 1-4, inside, 2-8 µm from the edge) holds
        # A A B B, band 2 (labels 5-8, outside, 32-38 µm) only 'other' — nothing there to swap
        n = 8
        labels = list(range(1, n + 1))
        rows, cols = [], []
        for grp in (range(4), range(4, 8)):
            for a in grp:
                for b in grp:
                    if a != b:
                        rows.append(a); cols.append(b)
        rows += [3, 4]; cols += [4, 3]
        with tempfile.TemporaryDirectory() as td:
            g = ad.AnnData(np.zeros((n, 2), dtype=np.float32))
            g.obsp['spatial_connectivities'] = sp.csr_matrix((np.ones(len(rows)), (rows, cols)), shape=(n, n))
            graph_path = os.path.join(td, 'spatialGraph', 'default.h5ad')
            save_graph(g, pd.DataFrame({'valueName': ['B'] * n, 'label': labels}), graph_path)
            props = os.path.join(td, 'B.h5ad')
            cells = ad.AnnData(X=np.zeros((n, 1)), obs=pd.DataFrame({
                'live.cell.edge_dist#fol': [2.0, 4.0, 6.0, 8.0, 32.0, 34.0, 36.0, 38.0],
                'live.cell.inside#fol': [1, 1, 1, 1, 0, 0, 0, 0]}, index=[str(l) for l in labels]))
            cells.var_names = ['area']
            cells.write_h5ad(props)
            base = {'graphPath': graph_path, 'graphSuffix': 'default', 'basis': ['A', 'B', 'other'],
                    'segments': [{'valueName': 'B', 'labels': labels, 'popCodes': [0, 0, 1, 1, 2, 2, 2, 2]}],
                    'nPermutations': 50, 'randomState': 0}
            plain_path, strat_path = os.path.join(td, 'plain.json'), os.path.join(td, 'strat.json')
            qc_path = os.path.join(td, 'qc.json')
            runner = _load_runner()
            runner.run({**base, 'statsPath': plain_path, 'qcOutPath': qc_path})
            runner.run({**base, 'statsPath': strat_path, 'qcOutPath': qc_path, 'propsPaths': {'B': props},
                        'stratify': {'column': 'live.cell.edge_dist#fol', 'binWidth': 20.0,
                                     'columns': {'B': 'live.cell.edge_dist#fol'}}})
            with open(plain_path, encoding='utf-8') as f:
                plain = json.load(f)
            with open(strat_path, encoding='utf-8') as f:
                strat = json.load(f)
            with open(qc_path, encoding='utf-8') as f:
                qc = json.load(f)
            self.assertNotIn('stratify', plain)                    # the plain null's sidecar is unchanged
            info = strat['stratify']
            self.assertEqual(info['column'], 'live.cell.edge_dist#fol')
            self.assertTrue(info['signed'])                        # inside → negative, outside → positive
            self.assertEqual(info['nStrata'], 2)                   # [-20, 0) and [20, 40)
            self.assertEqual(info['nNoValue'], 0)
            self.assertAlmostEqual(info['fixedShare'], 0.5)        # band 2 is all 'other'
            self.assertEqual(qc['nStrata'], 2)
            self.assertAlmostEqual(qc['fixedShare'], 0.5)
            rec = {(r['popA'], r['popB']): r for r in strat['records']}
            # A–B within the band-1 clique: every relabelling of A A B B over a 4-clique gives 4 A–B
            # edges, so the stratified expected is exactly 4 and A–B is no association at all
            self.assertEqual(rec[('A', 'B')]['observed'], 4.0)
            self.assertAlmostEqual(rec[('A', 'B')]['expected'], 4.0)
            self.assertEqual(rec[('A', 'B')]['pValue'], 1.0)


if __name__ == '__main__':
    unittest.main()
