"""RESULT-REVIEW: result-2ad03449

A 3D image calibrated in XY (0.5 µm) but with no Z size: the Z axis fell back to 1 µm beside the
real XY size, so every cell read as stretched along Z (a voxel sphere came out 2:1:1, oblate 0.5) and
the table was still stamped `shape_units = 'um'`. All axes calibrated or none: otherwise measure on
the voxel grid and say so in the stamp ('px', as the population unit stamp).
"""
import tempfile
import unittest

import anndata as ad
import numpy as np

from cecelia.utils.measure_utils import MeasureUtils


class _Log:
    def __init__(self):
        self.lines = []

    def log(self, m):
        self.lines.append(m)

    def progress(self, n, total):
        pass


class _Dims:
    im_dim_order = ['C', 'Z', 'Y', 'X']

    def __init__(self, shape, sizes):
        self.im_dim = [1] + list(shape)
        self.sizes = sizes

    def is_3D(self):
        return True

    def im_physical_size_um(self, axis, default=1.0):
        v = self.sizes.get(axis)
        return default if v is None else v


def _sphere(r=8):
    n = 2 * r + 3
    z, y, x = np.ogrid[:n, :n, :n]
    c = (n - 1) / 2
    return (((z - c) ** 2 + (y - c) ** 2 + (x - c) ** 2) <= r ** 2).astype(np.uint32)


def _measure(vol, sizes):
    log = _Log()
    mu = MeasureUtils(dict(taskDir=tempfile.mkdtemp(), outputValueName='p'), _Dims(vol.shape, sizes))
    a = ad.read_h5ad(mu.measure_from_zarr({'base': [vol]}, [np.ones((1,) + vol.shape, np.uint16)], log))
    return a, dict(zip(a.var_names, a.X[0].astype(float))), log


class PartialCalibrationTest(unittest.TestCase):

    def test_missing_z_size_measures_on_the_voxel_grid_and_says_so(self):
        a, row, log = _measure(_sphere(), {'x': 0.5, 'y': 0.5, 'z': None})
        self.assertEqual(a.uns['shape_units'], 'px')
        self.assertGreater(row['ellipticity_oblate'], 0.95)          # a voxel sphere stays round
        self.assertTrue(any('Z' in m and 'voxels' in m for m in log.lines))

    def test_fully_calibrated_is_microns(self):
        a, row, _ = _measure(_sphere(), {'x': 0.5, 'y': 0.5, 'z': 0.5})
        self.assertEqual(a.uns['shape_units'], 'um')
        self.assertGreater(row['ellipticity_oblate'], 0.95)
        self.assertAlmostEqual(row['major_axis_length'], 8.5, delta=0.6)   # 17 voxels × 0.5 µm


if __name__ == '__main__':
    unittest.main()
