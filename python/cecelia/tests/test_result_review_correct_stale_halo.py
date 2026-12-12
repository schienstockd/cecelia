# RESULT-REVIEW: result-52f68c31
"""A ring left in the halo by an earlier correction (one that rewrote only the base) must not join the
cell a later split mints. Cell 3, the frame's highest id, was removed from the base but its ring stayed
in `cells_halo.zarr`; a split then gave its new part frame max + 1 = 3, and the carried halo merged the
leftover ring into the new cell's (102 halo px against 38 re-grown, intensities read around the deleted
cell). Expected: the halo re-grown from the corrected base — the segmentation's own growth."""
import importlib.util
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

_RUNNER = (Path(__file__).resolve().parents[3]
           / 'app' / 'src' / 'tasks' / 'segment' / 'correct_run.py')
_Y, _X, _HALO = 24, 40, 2


def _ring(base):
    grown = expand_labels(base, _HALO)
    grown[base > 0] = 0
    return grown.astype(base.dtype)


@unittest.skipUnless(_RUNNER.is_file(), f'runner not present at {_RUNNER}')
class StaleHaloRingTest(unittest.TestCase):

    def setUp(self):
        self.dir = tempfile.mkdtemp()
        self.addCleanup(shutil.rmtree, self.dir, ignore_errors=True)
        spec = importlib.util.spec_from_file_location('correct_run', _RUNNER)
        self.runner = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(self.runner)
        omexml = ome_types.from_xml(f"""<?xml version="1.0" encoding="UTF-8"?>
<OME xmlns="http://www.openmicroscopy.org/Schemas/OME/2016-06">
  <Image ID="Image:0" Name="t">
    <Pixels ID="Pixels:0" DimensionOrder="XYZCT" Type="uint16" SizeT="1" SizeC="1" SizeZ="1"
            SizeY="{_Y}" SizeX="{_X}" PhysicalSizeX="0.5" PhysicalSizeY="0.5"
            PhysicalSizeXUnit="µm" PhysicalSizeYUnit="µm">
      <Channel ID="Channel:0:0" Name="CH1" SamplesPerPixel="1"/>
    </Pixels>
  </Image>
</OME>""")
        self.du = DimUtils(omexml, use_channel_axis=True)
        self.du.calc_image_dimensions([1, 1, 1, _Y, _X])
        self.im_path = os.path.join(self.dir, 'im.ome.zarr')
        g, lv0, pchunks = zarr_utils.open_multiscales_for_writing(
            self.im_path, (1, 1, 1, _Y, _X), np.uint16, self.du, nscales=1)
        lv0[:] = 1
        zarr_utils.write_multiscale_pyramid(g, lv0, self.du, 1, list(pchunks))
        ome_xml_utils.save_meta_in_zarr(self.im_path, omexml=omexml)

    def _write(self, name, arr):
        path = os.path.join(self.dir, name)
        g, lv0, chunks = zarr_utils.open_multiscales_for_writing(
            path, arr.shape, arr.dtype, self.du, axes=['T', 'Y', 'X'], nscales=1, kind='labels')
        lv0[:] = arr
        zarr_utils.write_label_pyramid(g, lv0, ['T', 'Y', 'X'], 1, chunks)
        return path

    def test_a_leftover_ring_never_joins_a_split_part(self):
        before = np.zeros((_Y, _X), dtype=np.uint32)
        before[6:18, 3:11], before[6:18, 14:28], before[6:18, 31:37] = 1, 2, 3
        halo = _ring(before)                       # grown while cell 3 was there
        base = before.copy(); base[base == 3] = 0  # …then 3 removed from the base only
        base_path = self._write('cells.zarr', base[None])
        halo_path = self._write('cells_halo.zarr', halo[None])

        self.runner.run(dict(
            labelsPath=base_path, imPath=self.im_path,
            resultFile=os.path.join(self.dir, 'result.json'),
            siblings=[{'path': halo_path, 'derived': True}],
            ops=[{'op': 'label.split', 't': 0, 'id': 2, 'xs': [21, 21], 'ys': [0, _Y - 1]}]))

        new_base = np.asarray(zarr_utils.open_as_zarr(base_path, as_dask=False)[0][0][0])
        new_halo = np.asarray(zarr_utils.open_as_zarr(halo_path, as_dask=False)[0][0][0])
        self.assertEqual(len(set(np.unique(new_base)) - {0}), 3)   # 1, 2 and the split-off part
        np.testing.assert_array_equal(new_halo, _ring(new_base))


if __name__ == '__main__':
    unittest.main()
