"""result-93b0d68f — a label correction carries a segmentation's halo / nuc stores onto the new ids.

The correction rewrote only the base `<vn>.zarr`, so the halo kept rings around deleted / merged cells
(drawn by the viewer, read by the re-measure) and a split cell's parts had no halo values. The
expected halo is the one re-grown from the corrected base with the segmentation's own growth
(`SegmentationUtils.halo_labels` = `skimage.segmentation.expand_labels` minus the base) — the
definition, not the helper's output. Skipped (runner part) when `app/` is absent.
"""
import importlib.util
import json
import os
import shutil
import tempfile
import unittest
from pathlib import Path

import numpy as np
import ome_types
from skimage.segmentation import expand_labels

import cecelia.utils.ome_xml_utils as ome_xml_utils
import cecelia.utils.zarr_utils as zarr_utils
from cecelia.utils.dim_utils import DimUtils
from cecelia.utils.label_sibling_utils import carry_label_rewrite

_RUNNER = (Path(__file__).resolve().parents[3]
           / 'app' / 'src' / 'tasks' / 'segment' / 'correct_run.py')

_T, _Y, _X = 2, 24, 40
_HALO = 2


def _ring(base, whole=False):
    """The halo the segmentation grows (`halo_labels`): the base grown by `_HALO` px, minus the base
    unless whole-cell."""
    grown = expand_labels(base, _HALO)
    if not whole:
        grown[base > 0] = 0
    return grown.astype(base.dtype)


def _cells():
    """Three separated rectangles (ids 1, 2, 3) in a 24x40 frame — cell 2 wide enough to split."""
    b = np.zeros((_Y, _X), dtype=np.uint32)
    b[6:18, 3:11] = 1
    b[6:18, 14:28] = 2
    b[6:18, 31:37] = 3
    return b


def _split_2(b):
    """Split cell 2 down column 20 the way the runner does: the larger part keeps the id."""
    out = b.copy()
    out[6:18, 21:28] = 4            # the smaller part (7 cols) gets a fresh id; cols 14..20 keep 2
    return out


class CarryLabelRewriteTest(unittest.TestCase):

    def test_halo_follows_a_merge_as_if_regrown(self):
        old = _cells()
        new = old.copy(); new[new == 2] = 1
        for whole in (False, True):
            got = carry_label_rewrite(old, new, _ring(old, whole), derived=True)
            np.testing.assert_array_equal(got, _ring(new, whole))

    def test_halo_follows_a_split_as_if_regrown(self):
        old = _cells()
        new = _split_2(old)
        for whole in (False, True):
            got = carry_label_rewrite(old, new, _ring(old, whole), derived=True)
            np.testing.assert_array_equal(got, _ring(new, whole))
            self.assertIn(4, set(np.unique(got)))          # the new part has a ring

    def test_a_removed_cell_loses_its_ring(self):
        old = _cells()
        new = old.copy(); new[new == 3] = 0
        got = carry_label_rewrite(old, new, _ring(old), derived=True)
        self.assertNotIn(3, set(np.unique(got)))
        np.testing.assert_array_equal(got[_ring(old) != 3], _ring(old)[_ring(old) != 3])

    def test_frames_of_another_shape_are_refused(self):
        b = _cells()
        with self.assertRaisesRegex(ValueError, 'differ in shape'):
            carry_label_rewrite(b, b, b[:, :10], derived=True)

    def test_nucleus_goes_whole_to_the_part_holding_most_of_it(self):
        old = _cells()
        nuc = np.zeros_like(old)
        nuc[9:15, 5:9] = 1
        nuc[9:15, 22:26] = 2           # cell 2's nucleus sits in the part that becomes 4
        nuc[9:15, 32:36] = 3
        new = _split_2(old)
        new[new == 1] = 0              # …and cell 1 removed, cell 3 merged into 4
        new[new == 3] = 4
        got = carry_label_rewrite(old, new, nuc, derived=False)
        expect = np.zeros_like(nuc)
        expect[9:15, 22:26] = 4
        expect[9:15, 32:36] = 4
        np.testing.assert_array_equal(got, expect)


def _ome_xml():
    return f"""<?xml version="1.0" encoding="UTF-8"?>
<OME xmlns="http://www.openmicroscopy.org/Schemas/OME/2016-06">
  <Image ID="Image:0" Name="t">
    <Pixels ID="Pixels:0" DimensionOrder="XYZCT" Type="uint16"
            SizeT="{_T}" SizeC="1" SizeZ="1" SizeY="{_Y}" SizeX="{_X}"
            PhysicalSizeX="0.5" PhysicalSizeY="0.5" PhysicalSizeZ="1.0"
            PhysicalSizeXUnit="µm" PhysicalSizeYUnit="µm" PhysicalSizeZUnit="µm">
      <Channel ID="Channel:0:0" Name="CH1" SamplesPerPixel="1"/>
    </Pixels>
  </Image>
</OME>"""


@unittest.skipUnless(_RUNNER.is_file(), f'runner not present at {_RUNNER}')
class CorrectRunnerSiblingsTest(unittest.TestCase):
    NSCALES = 2

    def setUp(self):
        self.dir = tempfile.mkdtemp()
        self.addCleanup(shutil.rmtree, self.dir, ignore_errors=True)
        spec = importlib.util.spec_from_file_location('correct_run', _RUNNER)
        self.runner = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(self.runner)

        omexml = ome_types.from_xml(_ome_xml())
        du = DimUtils(omexml, use_channel_axis=True)
        shape = (_T, 1, 1, _Y, _X)
        du.calc_image_dimensions(list(shape))
        self.im_path = os.path.join(self.dir, 'im.ome.zarr')
        g, lv0, pchunks = zarr_utils.open_multiscales_for_writing(
            self.im_path, shape, np.uint16, du, nscales=self.NSCALES)
        lv0[:] = 1
        zarr_utils.write_multiscale_pyramid(g, lv0, du, self.NSCALES, list(pchunks))
        ome_xml_utils.save_meta_in_zarr(self.im_path, omexml=omexml)
        self.du = du

        self.base = np.stack([_cells()] * _T)
        self.halo = np.stack([_ring(f) for f in self.base])

    def _write(self, name, arr):
        path = os.path.join(self.dir, name)
        g, lv0, chunks = zarr_utils.open_multiscales_for_writing(
            path, arr.shape, arr.dtype, self.du, axes=['T', 'Y', 'X'], nscales=self.NSCALES,
            kind='labels')
        lv0[:] = arr
        zarr_utils.write_label_pyramid(g, lv0, ['T', 'Y', 'X'], self.NSCALES, chunks)
        return path

    def test_the_halo_store_is_rewritten_with_the_base(self):
        base_path = self._write('cells.zarr', self.base)
        halo_path = self._write('cells_halo.zarr', self.halo)
        self.runner.run(dict(
            labelsPath=base_path, imPath=self.im_path,
            resultFile=os.path.join(self.dir, 'result.json'),
            siblings=[{'path': halo_path, 'derived': True}],
            ops=[{'op': 'label.remove', 't': 0, 'ids': [3]},
                 {'op': 'label.merge', 't': 1, 'ids': [3], 'into': 2}]))
        with open(os.path.join(self.dir, 'result.json'), encoding='utf-8') as fh:
            self.assertEqual(json.load(fh)['nLabelsAfter'], 2)

        base, _ = zarr_utils.open_as_zarr(base_path, as_dask=False)
        halo, _ = zarr_utils.open_as_zarr(halo_path, as_dask=False)
        self.assertEqual(len(halo), self.NSCALES)
        for t in range(_T):
            np.testing.assert_array_equal(np.asarray(halo[0][t]), _ring(np.asarray(base[0][t])),
                                          err_msg=f't={t}: halo not on the corrected ids')
        np.testing.assert_array_equal(np.asarray(halo[1][:]), np.asarray(halo[0][:])[:, ::2, ::2])

    def test_a_split_mints_an_id_no_timepoint_or_store_holds(self):
        base = self.base.copy()
        base[1][base[1] == 3] = 9                  # t=1 already holds 9: ids are unique across time
        base_path = self._write('cells.zarr', base)
        halo_path = self._write('cells_halo.zarr', np.stack([_ring(f) for f in base]))
        self.runner.run(dict(
            labelsPath=base_path, imPath=self.im_path,
            resultFile=os.path.join(self.dir, 'result.json'),
            siblings=[{'path': halo_path, 'derived': True}],
            ops=[{'op': 'label.split', 't': 0, 'id': 2, 'xs': [21, 21], 'ys': [0, _Y - 1]}]))
        t0 = np.asarray(zarr_utils.open_as_zarr(base_path, as_dask=False)[0][0][0])
        self.assertEqual(sorted(set(np.unique(t0)) - {0}), [1, 2, 3, 10])

    def test_a_sibling_of_another_shape_fails_before_anything_is_written(self):
        base_path = self._write('cells.zarr', self.base)
        halo_path = self._write('cells_halo.zarr', self.halo[:1])
        with self.assertRaisesRegex(RuntimeError, 'cannot carry'):
            self.runner.run(dict(
                labelsPath=base_path, imPath=self.im_path,
                resultFile=os.path.join(self.dir, 'result.json'),
                siblings=[{'path': halo_path, 'derived': True}],
                ops=[{'op': 'label.remove', 't': 0, 'ids': [3]}]))
        base, _ = zarr_utils.open_as_zarr(base_path, as_dask=False)
        np.testing.assert_array_equal(np.asarray(base[0][:]), self.base)


if __name__ == '__main__':
    unittest.main()
