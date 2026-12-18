"""3D shape measures are taken in µm, not on the voxel grid.

A 3D voxel is rarely a cube — two-photon stacks are ~0.5 µm in XY and 2-5 µm in Z — and an axis RATIO
cannot be rescaled after the fact, because it depends on how each axis tilts against the grid. Measured
on the voxel grid, a cell stretched along Z by the PSF is SHORT along Z, so the PSF axis lands in the
MINOR slot instead of the major one, and `ellipticity_interm_oblate` (minor / interm) — the measure that
exists to leave the PSF axis out — reports the PSF stretch as flattening. Old R built its mesh in µm
(`mesh_from_label_volume(…, im_scale)`), so this restores its behaviour.

Pinned here:
- the axis lengths equal skimage's own `axis_*_length` measured with `spacing=` (an independent oracle
  for both the µm conversion and the 2·√(5λ) full-length factor the moments path once dropped);
- a Z-stretched cell comes out with the PSF axis as major and a round cross-section;
- the basic and the extended (mesh) path agree on the axes — one fit, not two;
- the mesh is in µm (its volume matches voxel count × voxel volume);
- `measure_from_zarr` takes the spacing from the image and stamps `uns['shape_units']`.

Part of the Python (analysis-env) suite — run with `pixi run test-py`.
"""
import tempfile
import unittest

import anndata as ad
import numpy as np
import skimage.measure as skmeas

from cecelia.utils import measure_utils
from cecelia.utils.measure_utils import MeasureUtils

#: µm per voxel (Z, Y, X) — a typical two-photon stack.
SPACING = (2.0, 0.5, 0.5)


class _Log:
    def log(self, _m):
        pass

    def progress(self, n, total):
        pass


def _psf_cell(shape=(21, 61, 61), semi_um=(10.0, 5.0, 5.0), spacing=SPACING):
    """One solid ellipsoid with the given semi-axes in µm (Z, Y, X): 20 µm long in Z, 10 µm round in XY."""
    c = [(n - 1) / 2 for n in shape]
    z, y, x = np.ogrid[tuple(slice(0, n) for n in shape)]
    r2 = sum((((g - ci) * s) / a) ** 2 for g, ci, s, a in zip((z, y, x), c, spacing, semi_um))
    return (r2 <= 1).astype(np.uint32)


def _morph(vol, extended, spacing=SPACING):
    mu = MeasureUtils({'taskDir': tempfile.mkdtemp(), 'extendedMeasures': extended}, dim_utils=None)
    return mu._measure_morphology(vol, True, _Log(), spacing=spacing)


class AxesInMicronsTest(unittest.TestCase):

    def test_axes_equal_skimage_with_spacing(self):
        vol = _psf_cell()
        got = _morph(vol, extended=False).iloc[0]
        ref = skmeas.regionprops_table(vol, properties=['axis_major_length', 'axis_minor_length'],
                                       spacing=SPACING)
        self.assertAlmostEqual(got['major_axis_length'], ref['axis_major_length'][0], places=4)
        self.assertAlmostEqual(got['minor_axis_length'], ref['axis_minor_length'][0], places=4)

    def test_small_cell_axes_equal_skimage_with_spacing(self):
        # Axes under 2·√5 ≈ 4.47 µm: every second-moment eigenvalue is below 1 µm², so a floor on
        # the eigenvalues (anything but clip-at-0) would inflate them. Same oracle as above.
        # Triaxial (three distinct semi-axes), so the interm slot cannot borrow the minor axis.
        spacing = (0.25, 0.1, 0.1)
        vol = _psf_cell(shape=(15, 25, 25), semi_um=(1.5, 1.0, 0.7), spacing=spacing)
        got = _morph(vol, extended=False, spacing=spacing).iloc[0]
        ref = skmeas.regionprops_table(vol, properties=['axis_major_length', 'axis_minor_length'],
                                       spacing=spacing)
        self.assertLess(ref['axis_major_length'][0], 4.0)
        self.assertAlmostEqual(got['major_axis_length'], ref['axis_major_length'][0], places=4)
        self.assertAlmostEqual(got['minor_axis_length'], ref['axis_minor_length'][0], places=4)
        # a solid ellipsoid's full axes are twice its semi-axes: 3, 2 and 1.4 µm (voxelised, so loose)
        self.assertAlmostEqual(got['major_axis_length'], 3.0, delta=0.3)
        self.assertAlmostEqual(got['interm_axis_length'], 2.0, delta=0.15)
        self.assertAlmostEqual(got['minor_axis_length'], 1.4, delta=0.15)
        self.assertAlmostEqual(got['ellipticity_interm_oblate'], 0.7, delta=0.07)

    def test_lines_of_voxels_have_zero_thickness_not_nan(self):
        # A one-voxel-wide straight line has no extent across it: its second moments there are 0, and
        # eigvalsh returns them as ±rounding (the sign depends on the BLAS, hence several lines).
        # Those axes are 0, never NaN from √(negative).
        for n in (7, 11, 17, 23, 29):                       # 3D diagonals of several lengths
            for dz, dy, dx in ((1, 1, 1), (1, 1, -1), (1, -1, 1)):
                vol = np.zeros((40, 40, 40), np.uint32)
                z0, y0, x0 = 5, (5 if dy > 0 else 35), (5 if dx > 0 else 35)
                for i in range(n):
                    vol[z0 + dz * i, y0 + dy * i, x0 + dx * i] = 1
                df = _morph(vol, extended=False)
                axes = df[['major_axis_length', 'interm_axis_length', 'minor_axis_length']]
                self.assertFalse(np.isnan(axes.to_numpy(float)).any(), msg=(n, dz, dy, dx))
                self.assertAlmostEqual(float(axes['minor_axis_length'].iloc[0]), 0.0, delta=1e-5)

    def test_raw_inertia_tensor_is_not_left_in_the_table(self):
        # The inertia tensor is in voxel units and only an intermediate for the µm axes.
        df = _morph(_psf_cell(), extended=False)
        self.assertEqual([c for c in df.columns if c.startswith('inertia_tensor')], [])

    def test_psf_axis_is_major_and_cross_section_round(self):
        row = _morph(_psf_cell(), extended=False).iloc[0]
        self.assertAlmostEqual(row['major_axis_length'], 20.0, delta=1.0)
        self.assertAlmostEqual(row['interm_axis_length'], 10.0, delta=0.6)
        self.assertAlmostEqual(row['minor_axis_length'], 10.0, delta=0.6)
        # minor / interm leaves the PSF axis out: the XY cross-section is round
        self.assertGreater(row['ellipticity_interm_oblate'], 0.95)
        self.assertAlmostEqual(row['ellipticity_oblate'], 0.5, delta=0.05)

    @unittest.skipUnless(measure_utils._HAS_TRIMESH, 'trimesh not installed')
    def test_extended_path_uses_the_same_axes_and_a_micron_mesh(self):
        vol = _psf_cell()
        basic = _morph(vol, extended=False).iloc[0]
        ext = _morph(vol, extended=True).iloc[0]
        for col in ('major_axis_length', 'interm_axis_length', 'minor_axis_length',
                    'ellipticity_oblate', 'ellipticity_interm_oblate'):
            self.assertAlmostEqual(ext[col], basic[col], places=6, msg=col)
        voxel_um3 = float(np.prod(SPACING))
        self.assertAlmostEqual(ext['volume_mesh'] / (vol.sum() * voxel_um3), 1.0, delta=0.1)
        # prolate spheroid a=10, b=5 µm: S = 2πb²(1 + a·asin(e)/(b·e)) ≈ 537 µm². Marching cubes on
        # 2 µm Z steps over-counts the staircase, so loose; in voxel² it would be ~4x off.
        a_, b_ = 10.0, 5.0
        e = np.sqrt(1 - b_ ** 2 / a_ ** 2)
        s_true = 2 * np.pi * b_ ** 2 * (1 + a_ * np.arcsin(e) / (b_ * e))
        self.assertAlmostEqual(ext['surface_area'] / s_true, 1.0, delta=0.2)


class _Dims:
    im_dim_order = ['C', 'Z', 'Y', 'X']

    def __init__(self, shape):
        self.im_dim = [1] + list(shape)

    def is_3D(self):
        return True

    def im_physical_size_um(self, axis, default=1.0):
        return dict(zip('zyx', SPACING))[axis]


class MeasureFromZarrUsesImageSpacingTest(unittest.TestCase):

    def test_spacing_comes_from_the_image_and_the_table_is_stamped(self):
        vol = _psf_cell()
        im = np.ones((1,) + vol.shape, np.uint16)
        mu = MeasureUtils(dict(taskDir=tempfile.mkdtemp(), outputValueName='u'), _Dims(vol.shape))
        a = ad.read_h5ad(mu.measure_from_zarr({'base': [vol]}, [im], _Log()))
        self.assertEqual(a.uns['shape_units'], 'um')
        row = dict(zip(a.var_names, a.X[0]))
        self.assertAlmostEqual(float(row['major_axis_length']), 20.0, delta=1.0)
        self.assertGreater(float(row['ellipticity_interm_oblate']), 0.95)
        # counts and positions stay in voxels
        self.assertEqual(float(row['area']), float(vol.sum()))
        np.testing.assert_allclose(a.obsm['spatial'][0], [(n - 1) / 2 for n in vol.shape], atol=1e-4)


if __name__ == '__main__':
    unittest.main()
