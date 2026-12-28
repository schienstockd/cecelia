"""The flow registration RUNNER — `app/src/tasks/cleanupImages/flow_register_run.py` — on a dim movie.

Farneback's flow is damped by a fixed term, so raw counts of a dim reference channel gave no motion and the
frames were written back as they came. Executed by path, like `test_smooth_runner`.
"""
import importlib.util
import os
import shutil
import tempfile
import unittest
from pathlib import Path

import numpy as np
import ome_types
from scipy.ndimage import map_coordinates

import cecelia.utils.ome_xml_utils as ome_xml_utils
import cecelia.utils.zarr_utils as zarr_utils
from cecelia.tests.test_smooth_runner import _ome_xml
from cecelia.utils.dim_utils import DimUtils

_RUNNER = (Path(__file__).resolve().parents[3]
           / 'app' / 'src' / 'tasks' / 'cleanupImages' / 'flow_register_run.py')


@unittest.skipUnless(_RUNNER.is_file(), f'runner not present at {_RUNNER}')
class FlowRegisterRunnerTest(unittest.TestCase):
    def setUp(self):
        self.dir = tempfile.mkdtemp()
        self.addCleanup(shutil.rmtree, self.dir, ignore_errors=True)
        spec = importlib.util.spec_from_file_location('flow_register_run', _RUNNER)
        self.runner = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(self.runner)

    def _residual(self, peak):
        """What is left of a smooth, 3 px, non-rigid shift after registration: 1 = nothing corrected."""
        n = 128
        y, x = np.mgrid[:n, :n].astype(float)
        still = sum(peak * np.exp(-((y - cy) ** 2 + (x - cx) ** 2) / 32)
                    for cy in range(16, n, 24) for cx in range(16, n, 24))
        moved = map_coordinates(still, [y, x - 3 * np.sin(2 * np.pi * y / n)], order=1, mode='nearest')
        movie = np.stack([still, moved]).reshape(2, 1, 1, n, n).astype(np.float32)
        omexml = ome_types.from_xml(_ome_xml(2, 1, 1, n, n))
        du = DimUtils(omexml, use_channel_axis=True)
        du.calc_image_dimensions(movie.shape)
        src, out = (os.path.join(self.dir, f'{name}{peak}.ome.zarr') for name in ('in', 'out'))
        _, level0, _ = zarr_utils.open_multiscales_for_writing(src, movie.shape, np.float32, du, nscales=1)
        level0[:] = movie
        ome_xml_utils.save_meta_in_zarr(src, omexml=omexml)
        self.runner.run(dict(imPath=src, imOutPath=out, registerChannel=0, structuralChannels=[],
                             winsize=25, pyrLevels=5, maxShiftPx=16.0))
        got = np.asarray(zarr_utils.open_as_zarr(out, as_dask=False)[0][0][:])
        self.assertLessEqual(got.max(), peak * 1.05)         # the pixels themselves are not scaled
        return np.abs(got[1, 0, 0] - still).mean() / np.abs(moved - still).mean()

    def test_a_dim_reference_is_registered_like_a_bright_one(self):
        self.assertLess(self._residual(200.0), 0.4)
        self.assertLess(self._residual(2.0), 0.6)


if __name__ == '__main__':
    unittest.main()
