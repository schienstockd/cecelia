"""RESULT-REVIEW: result-a3da4e33

The metadata editor corrects a pixel size in place, at the same path, while the preview worker holds the
image. The next preview must use the corrected size: 1.0 -> 0.25 µm turns the 11.28 µm equivalent
diameter of a 100 px cell into 2.82 µm."""
import importlib.util
import os
import shutil
import tempfile
import unittest
from pathlib import Path

import numpy as np
import ome_types

import cecelia.utils.ome_xml_utils as ome_xml_utils
import cecelia.utils.zarr_utils as zarr_utils
from cecelia.utils import label_compare
from cecelia.utils.dim_utils import DimUtils

_WORKER = Path(__file__).resolve().parents[3] / 'preview' / 'preview_worker.py'


def _meta(um):
    return ome_types.from_xml(
        '<?xml version="1.0" encoding="UTF-8"?><OME xmlns="http://www.openmicroscopy.org/Schemas/OME/2016-06">'
        '<Image ID="Image:0"><Pixels ID="Pixels:0" DimensionOrder="XYZCT" Type="uint16" SizeT="1" SizeZ="1" '
        f'SizeC="1" SizeY="30" SizeX="40" PhysicalSizeX="{um}" PhysicalSizeXUnit="µm" PhysicalSizeY="{um}" '
        'PhysicalSizeYUnit="µm"><Channel ID="Channel:0:0" SamplesPerPixel="1"/></Pixels></Image></OME>')


class RecalibratedImageTest(unittest.TestCase):
    def test_a_corrected_pixel_size_reaches_the_next_preview(self):
        spec = importlib.util.spec_from_file_location('preview_worker', _WORKER)
        worker = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(worker)
        tmp = tempfile.mkdtemp()
        self.addCleanup(shutil.rmtree, tmp, ignore_errors=True)
        path = os.path.join(tmp, 'in.ome.zarr')
        du = DimUtils(_meta(1.0), use_channel_axis=True)
        du.calc_image_dimensions((1, 1, 1, 30, 40))
        zarr_utils.open_multiscales_for_writing(path, (1, 1, 1, 30, 40), np.uint16, du, nscales=1)
        ome_xml_utils.save_meta_in_zarr(path, omexml=_meta(1.0))
        cell = np.zeros((30, 40), np.uint32)
        cell[5:15, 5:15] = 1

        def diameter():
            _, dims = worker.STATE.image(path)
            return label_compare.median_diameter(
                cell, tuple(dims.im_physical_size_um(a, default=None) for a in ('x', 'y')))[0]

        self.assertAlmostEqual(diameter(), 2 * np.sqrt(100 / np.pi))
        ome_xml_utils.save_meta_in_zarr(path, omexml=_meta(0.25))
        for root, _, files in os.walk(path):      # a later write, whatever the clock's resolution
            for f in files:
                if f.endswith('.xml'):
                    st = os.stat(os.path.join(root, f))
                    os.utime(os.path.join(root, f), (st.st_atime, st.st_mtime + 5))
        self.assertAlmostEqual(diameter(), 2 * np.sqrt(100 / np.pi) * 0.25)


if __name__ == '__main__':
    unittest.main()
