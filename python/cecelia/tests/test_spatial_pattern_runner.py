"""End-to-end test of the spatial-pattern RUNNER — `app/src/tasks/spatialAnalysis/spatial_pattern_run.py`,
loaded by path the way `run_py` runs it. Pins the stratified null's provenance: a run with "Keep position
along" writes its `stratify` block and each population's `fixedShare`; a plain run writes neither.

Skipped when `app/` is absent — an external `pip install cecelia` consumer gets the IO library only."""
import importlib.util
import json
import os
import tempfile
import unittest
from pathlib import Path

import numpy as np

_RUNNER = (Path(__file__).resolve().parents[3]
           / 'app' / 'src' / 'tasks' / 'spatialAnalysis' / 'spatial_pattern_run.py')


def _load_runner():
    spec = importlib.util.spec_from_file_location('spatial_pattern_run', _RUNNER)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


@unittest.skipUnless(_RUNNER.is_file(), f'runner not present at {_RUNNER}')
class SpatialPatternRunnerStratifyTest(unittest.TestCase):
    def test_stratify_block_and_fixed_share(self):
        import anndata as ad
        import pandas as pd
        import scipy.sparse as sp
        from cecelia.utils.spatial_utils import save_graph

        # 40 cells on a line; region label 'a' for the first 20, 'b' for the rest. The target is the
        # first 10 cells: half of region a, none of region b — so region b leaves nothing to swap, but
        # no target cell sits there → fixedShare (over target cells) = 0
        n = 40
        labels = list(range(1, n + 1))
        with tempfile.TemporaryDirectory() as td:
            g = ad.AnnData(np.zeros((n, 2), dtype=np.float32))
            g.obsm['spatial'] = np.c_[np.arange(n) * 10.0, np.zeros(n)]
            g.obsp['spatial_connectivities'] = sp.csr_matrix((n, n))
            graph_path = os.path.join(td, 'spatialGraph', 'default.h5ad')
            save_graph(g, pd.DataFrame({'valueName': ['B'] * n, 'label': labels}), graph_path)
            props = os.path.join(td, 'B.h5ad')
            cells = ad.AnnData(X=np.zeros((n, 1)), obs=pd.DataFrame(
                {'regions.r': ['a'] * 20 + ['b'] * 20}, index=[str(l) for l in labels]))
            cells.var_names = ['area']
            cells.write_h5ad(props)
            base = {'graphPath': graph_path, 'graphSuffix': 'default', 'rMax': 50.0, 'nRadii': 5,
                    'nPermutations': 20, 'randomState': 0, 'propsPaths': {'B': props},
                    'targets': [{'pop': 'T', 'segments': [{'valueName': 'B', 'labels': labels[:10]}]}]}
            runner = _load_runner()
            plain, strat = os.path.join(td, 'plain.json'), os.path.join(td, 'strat.json')
            runner.run({**base, 'outPath': plain, 'qcOutPath': os.path.join(td, 'qc0.json')})
            runner.run({**base, 'outPath': strat, 'qcOutPath': os.path.join(td, 'qc1.json'),
                        'stratify': {'column': 'regions.r', 'binWidth': 0, 'columns': {'B': 'regions.r'}}})
            with open(plain, encoding='utf-8') as f:
                p0 = json.load(f)
            with open(strat, encoding='utf-8') as f:
                p1 = json.load(f)
            with open(os.path.join(td, 'qc1.json'), encoding='utf-8') as f:
                qc = json.load(f)
            self.assertNotIn('stratify', p0)
            self.assertNotIn('fixedShare', p0['records'][0])
            self.assertEqual(p1['stratify']['column'], 'regions.r')
            self.assertEqual(p1['stratify']['nStrata'], 2)
            self.assertFalse(p1['stratify']['signed'])
            self.assertEqual(p1['records'][0]['fixedShare'], 0.0)
            self.assertEqual(qc['nStrata'], 2)
            # the target fills half its region: within region a it is clustered, against the whole
            # line it is more clustered still — the stratified pair ratio is smaller than the plain one
            self.assertLess(p1['records'][0]['pairRatio'][0], p0['records'][0]['pairRatio'][0])


if __name__ == '__main__':
    unittest.main()
