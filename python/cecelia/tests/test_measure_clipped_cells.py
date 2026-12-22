"""Per-cell clipping: `measure_from_zarr` counts each cell's voxels at the import probe's ceiling.

`clipCeilings` ({channel: ceiling}) comes from the Julia handler (`measure_clip_ceilings`,
app/src/qc/clipped_cells.jl) for the channels the import flagged. The count lands in obs
`clipped_voxels_<c>` — never X, where it would join every shape and clustering list — and is taken on
the RAW values, so a Gaussian pre-smooth cannot pull a clipped voxel under the ceiling.

Fixture: synthetic, two 4x4 cells in one timepoint; cell 1 holds exactly 3 voxels at 4095 in channel
1, cell 2 none; channel 0 is never flagged. Expected counts follow from the construction.

Part of the Python (analysis-env) suite — run with `pixi run test-py`.
"""
import tempfile
import unittest

import numpy as np

from cecelia.utils.measure_utils import (MeasureUtils, clipped_obs_column, is_clipped_obs_column,
                                         is_measure_obs_column)
from cecelia.tests.test_measure_pass_column import MeasureFromZarrStampsThePassTest

CEIL = 4095


class _Log:
    def log(self, *_a, **_k): pass
    def progress(self, *_a, **_k): pass


def _fixture():
    labels = np.zeros((2, 10, 8), dtype=np.uint32)
    labels[0, 1:5, 1:5] = 1
    labels[0, 6:10, 4:8] = 2
    image = np.full((2, 2, 10, 8), 100, dtype=np.uint16)
    image[0, 1, 1, 1:4] = CEIL           # 3 clipped voxels inside cell 1, channel 1
    image[0, 1, 0, 0] = CEIL             # clipped background: belongs to no cell
    image[0, 0, 7, 5] = CEIL             # channel 0 at the value, but channel 0 is not flagged
    return labels, image


def _measure(params=None, n_workers=1):
    import anndata as ad
    labels, image = _fixture()
    du = MeasureFromZarrStampsThePassTest._dim_utils((2, 1, 2, 10, 8))
    with tempfile.TemporaryDirectory() as tmp:
        mu = MeasureUtils({'taskDir': tmp, 'outputValueName': 'seg', **(params or {})}, du)
        out = mu.measure_from_zarr({'base': [labels]}, [image], _Log(), n_workers=n_workers)
        return ad.read_h5ad(out)


def _by_cell(a, col):
    """{label: value}; the obs index is the label id."""
    return {int(k): float(v) for k, v in zip(a.obs.index, a.obs[col])}


class ClippedCellsTest(unittest.TestCase):
    def test_counts_each_cells_voxels_at_the_ceiling(self):
        a = _measure({'clipCeilings': {'1': CEIL}})
        self.assertEqual(_by_cell(a, 'clipped_voxels_1'), {1: 3.0, 2: 0.0})

    def test_only_flagged_channels_get_a_column(self):
        a = _measure({'clipCeilings': {'1': CEIL}})
        self.assertNotIn('clipped_voxels_0', a.obs.columns)

    def test_count_is_obs_never_x(self):
        a = _measure({'clipCeilings': {'1': CEIL}})
        self.assertNotIn('clipped_voxels_1', list(a.var.index))
        self.assertIn('mean_intensity_1', list(a.var.index))

    def test_no_ceilings_no_columns(self):
        a = _measure()
        self.assertEqual([c for c in a.obs.columns if is_clipped_obs_column(c)], [])

    def test_gaussian_counts_raw_values(self):
        """Smoothing spreads the three clipped voxels into their neighbours below 4095; the count
        must still be 3 — clipping is a property of the acquired value."""
        a = _measure({'clipCeilings': {'1': CEIL}, 'gaussianFilter': 1.0})
        self.assertEqual(_by_cell(a, 'clipped_voxels_1'), {1: 3.0, 2: 0.0})
        self.assertLess(a[a.obs.index == '1', 'mean_intensity_1'].X.max(), CEIL)

    def test_median_measure_counts_too(self):
        a = _measure({'clipCeilings': {'1': CEIL}, 'intensityMeasure': 'median'})
        self.assertEqual(_by_cell(a, 'clipped_voxels_1'), {1: 3.0, 2: 0.0})

    def test_a_ceiling_below_the_top_counts_everything_at_or_above_it(self):
        """`>=` the ceiling, as `saturation_stats` puts the pile-up AT `topValue`."""
        a = _measure({'clipCeilings': {'1': 100}})
        self.assertEqual(_by_cell(a, 'clipped_voxels_1'), {1: 16.0, 2: 16.0})

    def test_workers_match_serial(self):
        s = _measure({'clipCeilings': {'1': CEIL}})
        p = _measure({'clipCeilings': {'1': CEIL}}, n_workers=2)
        self.assertEqual(_by_cell(s, 'clipped_voxels_1'), _by_cell(p, 'clipped_voxels_1'))


class ColumnNamesTest(unittest.TestCase):
    def test_predicates(self):
        self.assertEqual(clipped_obs_column(2), 'clipped_voxels_2')
        self.assertTrue(is_clipped_obs_column('clipped_voxels_12'))
        self.assertFalse(is_clipped_obs_column('clipped_voxels_x'))
        self.assertFalse(is_clipped_obs_column('clipped_voxels_'))
        self.assertTrue(is_measure_obs_column('pass'))
        self.assertTrue(is_measure_obs_column('clipped_voxels_0'))
        self.assertFalse(is_measure_obs_column('clusters.run'))



class MeasuredCopyKeepsClippedTest(unittest.TestCase):
    """`strip_to_measured` (agent-eval copies) keeps what measuring wrote — the counts included."""

    def test_clipped_count_stays(self):
        import importlib.util
        import pathlib
        import sys
        import anndata as ad   # file creation for the fixture table (the sanctioned exception)
        import pandas as pd
        from cecelia.utils.label_props_utils import LabelPropsView
        repo = pathlib.Path(__file__).resolve().parents[3]
        sys.path.insert(0, str(repo / 'scripts' / 'agent_eval'))
        spec = importlib.util.spec_from_file_location(
            'agent_eval_app_project_clip', repo / 'scripts' / 'agent_eval' / 'app_project.py')
        mod = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(mod)
        with tempfile.TemporaryDirectory() as d:
            p = pathlib.Path(d) / 'cells.h5ad'
            t = ad.AnnData(X=np.ones((2, 1)), obs=pd.DataFrame(
                {'clipped_voxels_1': [3.0, 0.0], 'clusters.run': ['a', 'b']}, index=['1', '2']))
            t.var_names = ['mean_intensity_0']
            t.write_h5ad(p)
            mod.strip_to_measured(p)
            obs = LabelPropsView(str(p)).adata.obs
            self.assertEqual(list(obs.columns), ['clipped_voxels_1'])


if __name__ == '__main__':
    unittest.main()
