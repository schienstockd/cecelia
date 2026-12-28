"""`label_update_utils`: drawn edits into a mask's pyramid, and the old table's columns onto the new one."""

import os
import tempfile
import unittest

import anndata as ad
import numpy as np
import pandas as pd
import zarr

from cecelia.utils import zarr_utils
from cecelia.utils.label_props_utils import LabelPropsView
from cecelia.utils.label_update_utils import (
    OtherMaskError, apply_edit_runs, carry_table, carry_track_table, table_is_of_mask)
from cecelia.utils.measure_utils import MeasureUtils, splice_timepoints


class TestApplyEditRuns(unittest.TestCase):
    def test_every_level_shows_the_edited_mask(self):
        # a coarser level holds every second pixel of the one below, so the right answer is the edited
        # level 0, subsampled
        rng = np.random.default_rng(1)
        full = np.zeros((2, 3, 20, 26), np.uint32)
        full[:, :, 4:12, 5:15] = 7
        levels = [full.copy(), full[..., ::2, ::2].copy(), full[..., ::4, ::4].copy()]
        want, planes = full.copy(), []
        for t, z in ((0, 0), (1, 2)):
            runs = []
            for _ in range(40):
                y, x = int(rng.integers(20)), int(rng.integers(26))
                n, after = int(rng.integers(1, 27 - x)), int(rng.integers(0, 9))
                runs.append([x, y, n, 0, after])
                want[t, z, y, x:x + n] = after
            planes.append({'t': t, 'z': z, 'runs': runs})
        apply_edit_runs(levels, ['T', 'Z', 'Y', 'X'], planes)
        for k, lv in enumerate(levels):
            np.testing.assert_array_equal(lv, want[..., ::2 ** k, ::2 ** k])

    def test_a_mask_without_time_or_planes(self):
        lv = np.zeros((6, 8), np.uint32)
        apply_edit_runs([lv], ['Y', 'X'], [{'t': 0, 'z': 0, 'runs': [[2, 3, 4, 0, 5]]}])
        self.assertEqual(np.argwhere(lv == 5).tolist(), [[3, 2], [3, 3], [3, 4], [3, 5]])

    def test_the_mark_keeps_what_the_store_says_already(self):
        with tempfile.TemporaryDirectory() as d:
            p = os.path.join(d, 'a.zarr')
            zarr.open_group(p, mode='w', zarr_format=2)
            zarr_utils.write_label_passes(p, [{'group': '0', 'from': 1, 'to': 9}])
            zarr_utils.write_label_edits_mark(p, 'log1', 4)
            self.assertEqual(len(zarr_utils.read_label_passes(p)), 1)


def _table(path, labels, columns, **parts):
    adata = ad.AnnData(X=np.column_stack(list(columns.values())).astype(np.float32),
                       obs=pd.DataFrame(index=[str(i) for i in labels]),
                       var=pd.DataFrame(index=list(columns)))
    for c, v in parts.get('obs', {}).items():
        adata.obs[c] = v
    for k, v in parts.get('obsm', {}).items():
        adata.obsm[k] = v
    adata.uns.update(parts.get('uns', {}))
    adata.write_h5ad(path)
    return LabelPropsView(path)


class TestCarryTable(unittest.TestCase):
    def setUp(self):
        self._dir = tempfile.TemporaryDirectory()
        self.addCleanup(self._dir.cleanup)
        self.old = _table(self.p('old'), [1, 2, 3], {'area': [10, 20, 30], 'af_mean_intensity_0': [1, 2, 3]},
                          obs={'track_id': [5.0, np.nan, 7.0], 'clusters.a': pd.Categorical(['x', None, 'y']),
                               'n': pd.array([1, None, 3], dtype='Int64'), 'clipped_voxels_0': [1., 1., 1.]},
                          obsm={'X_umap': np.array([[1., 2.], [3., 4.], [5., 6.]])},
                          uns={'intensity_measure': 'mean', 'hmm': 'record'})

    def p(self, name):
        return os.path.join(self._dir.name, f'{name}.h5ad')

    def test_everything_only_the_old_table_has(self):
        # cell 1 is gone, 4 is new, 2 was redrawn
        new = _table(self.p('new'), [2, 3, 4], {'area': [25, 30, 40]}, uns={'intensity_measure': 'median'})
        r = carry_table(self.old, new, touched=[1, 2, 4])
        new.save()
        got = LabelPropsView(self.p('new')).adata
        np.testing.assert_array_equal(got.obs['track_id'], [np.nan, 7, np.nan])
        np.testing.assert_array_equal(got.obs['n'], [np.nan, 3, np.nan])
        self.assertEqual([None if pd.isna(v) else v for v in got.obs['clusters.a']], [None, 'y', None])
        np.testing.assert_array_equal(got.obsm['X_umap'], [[3, 4], [5, 6], [np.nan, np.nan]])
        self.assertEqual((got.uns['intensity_measure'], got.uns['hmm']), ('median', 'record'))   # the new one's own stays
        self.assertNotIn('clipped_voxels_0', got.obs.columns)      # counted by the measure, or not at all
        self.assertEqual({k: r[k] for k in ('nBefore', 'nAfter', 'nAdded', 'nRemoved', 'nOtherChanged')},
                         {'nBefore': 3, 'nAfter': 3, 'nAdded': 1, 'nRemoved': 1, 'nOtherChanged': 0})

    def test_a_cell_nobody_edited_that_moved_is_counted(self):
        new = _table(self.p('new'), [2, 3], {'area': [25, 31]})
        self.assertEqual(carry_table(self.old, new, touched=[1])['nOtherChanged'], 2)

    def test_a_measure_the_new_table_lacks_stops_it(self):
        new = _table(self.p('new'), [1, 2, 3], {'volume': [1, 2, 3]})
        with self.assertRaisesRegex(ValueError, 'area'):
            carry_table(self.old, new, touched=[])


    def test_another_mask_is_told_apart_from_a_lost_measure(self):
        with self.assertRaises(OtherMaskError):
            carry_table(self.old, _table(self.p('new'), [1, 2], {'area': [10, 20]}), touched=[])
        with self.assertRaises(ValueError) as e:
            carry_table(self.old, _table(self.p('new2'), [1, 2, 3], {'volume': [1, 2, 3]}), touched=[])
        self.assertNotIsInstance(e.exception, OtherMaskError)

    def test_the_tracks_table_keeps_clusters_not_measures(self):
        old = _table(self.p('t_old'), [4, 9], {'speed': [1, 2]}, obsm={'X_umap.a': np.eye(2)},
                     obs={'clusters.a': pd.Categorical(['0', '1']), 'track_root': [4., 9.]})
        new = _table(self.p('t_new'), [9, 4], {'speed': [3, 5]}, obs={'track_root': [8., 4.]})
        self.assertEqual(carry_track_table(old, new), 1)
        new.save()
        got = LabelPropsView(self.p('t_new')).adata
        self.assertEqual(list(got.obs['clusters.a']), ['1', '0'])           # by track, not by row
        np.testing.assert_array_equal(got.obsm['X_umap.a'], [[0, 1], [1, 0]])
        np.testing.assert_array_equal(got.obs['track_root'], [8, 4])
        np.testing.assert_array_equal(got.X[:, 0], [3, 5])


class _Dims:
    im_dim_order = ['T', 'C', 'Z', 'Y', 'X']
    im_dim = [4, 2, 3, 40, 40]

    def is_3D(self):
        return True

    def im_physical_size_um(self, axis, default=1.0):
        return {'z': 2.0, 'y': 0.5, 'x': 0.5}[axis]


class _Log:
    def log(self, *_): pass
    def progress(self, *_): pass


class TestSpliceTimepoints(unittest.TestCase):
    """The answer is always the table of a full re-measure of the edited mask."""

    def setUp(self):
        self._dir = tempfile.TemporaryDirectory()
        self.addCleanup(self._dir.cleanup)
        rng = np.random.default_rng(3)
        self.im = rng.integers(0, 1000, (4, 2, 3, 40, 40)).astype(np.uint16)
        self.mask = np.zeros((4, 3, 40, 40), np.uint32)
        for t in range(4):
            for i, (y, x) in enumerate(((3, 3), (3, 20), (22, 10))):
                # ids run against time, so (t, label) order is not label order
                self.mask[t, i % 2:i % 2 + 2, y:y + 6 + t, x:x + 8 + i] = 3 * (3 - t) + i + 1
        self.old = self.measure('old', self.mask)

    def measure(self, name, mask, **params):
        p = dict(taskDir=os.path.join(self._dir.name, name), outputValueName='A', clipCeilings={'1': 900}, **params)
        passes = [{'group': '0', 'from': 1, 'to': 6}, {'group': '1', 'from': 7, 'to': 12}]
        MeasureUtils(p, _Dims()).measure_from_zarr({'base': [mask]}, [self.im], _Log(), label_passes=passes)
        return os.path.join(p['taskDir'], 'labelProps', 'A.h5ad')

    def splice(self, mask, timepoints, touched, **params):
        out = os.path.join(self._dir.name, 'out.h5ad')
        ok = splice_timepoints(self.old, self.measure('part', mask, timepoints=timepoints, **params), out,
                               timepoints, touched)
        self.assertEqual(ok, os.path.exists(out))
        return ad.read_h5ad(out) if ok else None

    def assert_full(self, got, mask):
        want = ad.read_h5ad(self.measure('full', mask))
        self.assertEqual(list(got.obs_names), list(want.obs_names))
        self.assertEqual(list(got.var_names), list(want.var_names))
        np.testing.assert_array_equal(got.X, want.X)
        self.assertEqual(set(got.obs), {'pass', 'clipped_voxels_1'})
        for c in want.obs:
            self.assertEqual(list(got.obs[c]), list(want.obs[c]))
        for k in ('spatial', 'temporal'):
            np.testing.assert_array_equal(got.obsm[k], want.obsm[k])
        self.assertEqual({k: list(v) if np.ndim(v) else v for k, v in got.uns.items()},
                         {k: list(v) if np.ndim(v) else v for k, v in want.uns.items()})

    def test_a_cell_redrawn_one_new_and_one_gone(self):
        mask = self.mask.copy()
        mask[1, 0, 9:12, 3:9] = 7                   # t 1 holds 7, 8, 9; t 3 holds 1, 2, 3
        mask[1, 2, 34:38, 30:36] = 13
        mask[3][mask[3] == 2] = 0
        self.assert_full(self.splice(mask, [1, 3], [7, 13, 2]), mask)

    def test_a_timepoint_left_with_no_cell(self):
        mask = self.mask.copy()
        mask[2] = 0
        self.assert_full(self.splice(mask, [2], [4, 5, 6]), mask)

    def test_not_when_the_rest_was_measured_another_way(self):
        mask = self.mask.copy()
        mask[1, 0, 9:12, 3:9] = 7
        self.assertIsNone(self.splice(mask, [1], [7], gaussianFilter=2.0))             # other values
        self.assertIsNone(self.splice(mask, [1], [7], intensityMeasure='median'))      # other columns
        self.assertIsNone(self.splice(mask, [1], [7, 8, 9]))                           # nothing to compare
        self.assertIsNotNone(self.splice(mask, [1], [7]))

    def test_not_onto_a_table_in_other_units(self):
        old = ad.read_h5ad(self.old)
        del old.uns['shape_units']
        old.write_h5ad(self.old)
        self.assertIsNone(self.splice(self.mask, [1], []))

    def test_not_when_an_id_is_at_another_timepoint_too(self):
        mask = self.mask.copy()
        mask[1, 0, 34:38, 30:36] = 1                # 1 is a cell of t 3
        self.assertIsNone(self.splice(mask, [1], [1]))

    def test_whose_mask_a_table_is(self):
        axes, table = ['T', 'Z', 'Y', 'X'], LabelPropsView(self.old)
        self.assertTrue(table_is_of_mask(self.mask, axes, table))
        moved, gone, extra = self.mask.copy(), self.mask.copy(), self.mask.copy()
        moved[2] = np.roll(self.mask[2], 1, axis=-1)                # the same ids, one pixel over
        gone[3][gone[3] == 2] = 0
        extra[0, 0, 39, 39] = 50
        for mask, t in ((moved, 2), (gone, 3), (extra, 0)):
            self.assertFalse(table_is_of_mask(mask, axes, table))
            self.assertFalse(table_is_of_mask(mask, axes, table, [t]))
            self.assertTrue(table_is_of_mask(mask, axes, table, [1]))
        swapped = self.mask.copy()                                  # the same ids on each other's cells
        swapped[1][self.mask[1] == 7], swapped[1][self.mask[1] == 8] = 8, 7
        self.assertFalse(table_is_of_mask(swapped, axes, table))
        self.assertFalse(table_is_of_mask(self.mask[:3], axes, table))   # cells after its last timepoint

    def test_whose_mask_across_blocks_and_with_a_single_plane(self):
        mask = np.zeros((2, 1, 1200, 1100), np.uint32)
        mask[0, 0, 500:530, 1000:1040] = 1                         # over both edges of a 512 or 1024 block
        mask[1, 0, 1010:1040, 20:30] = 2
        at = np.array([[514.5, 1019.5], [1024.5, 24.5]])
        table = _table(os.path.join(self._dir.name, 'plane.h5ad'), [1, 2], {'area': [1, 1]},
                       obsm={'spatial': at, 'temporal': np.array([[0.], [1.]])},
                       uns={'spatial_cols': ['centroid_y', 'centroid_x'], 'temporal_cols': ['centroid_t']})
        self.assertTrue(table_is_of_mask(mask, ['T', 'Z', 'Y', 'X'], table))


if __name__ == '__main__':
    unittest.main()
