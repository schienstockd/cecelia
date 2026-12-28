"""RESULT-REVIEW: result-078623bf

Flow-based registration on a dim integer movie cut the fraction off every interpolated pixel, so all frames
but the first lost most of their signal.

Part of the Python (analysis-env) suite — run with `pixi run test-py`.
"""
import importlib.util
import os
import shutil
import tempfile
import unittest

import numpy as np
import ome_types

import cecelia.utils.ome_xml_utils as ome_xml_utils
import cecelia.utils.zarr_utils as zarr_utils
from cecelia.tests.test_flow_register_runner import _RUNNER
from cecelia.tests.test_smooth_runner import _ome_xml
from cecelia.utils.dim_utils import DimUtils


@unittest.skipUnless(_RUNNER.is_file(), f'runner not present at {_RUNNER}')
class FlowRegisterTruncationTest(unittest.TestCase):
    def test_a_dim_integer_movie_keeps_its_mean_intensity(self):
        d = tempfile.mkdtemp()
        self.addCleanup(shutil.rmtree, d, ignore_errors=True)
        spec = importlib.util.spec_from_file_location('flow_register_run', _RUNNER)
        runner = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(runner)

        rng = np.random.default_rng(0)
        y, x = np.mgrid[:128, :128].astype(float)
        frames = [rng.poisson(0.2 + sum(
            3.0 * np.exp(-((y - cy) ** 2 + (x - cx - 3 * np.sin(t)) ** 2) / 32)
            for cy in range(16, 128, 24) for cx in range(16, 128, 24))) for t in range(4)]
        movie = np.stack(frames).reshape(4, 1, 1, 128, 128).astype(np.uint16)
        omexml = ome_types.from_xml(_ome_xml(4, 1, 1, 128, 128))
        du = DimUtils(omexml, use_channel_axis=True)
        du.calc_image_dimensions(movie.shape)
        src, out = os.path.join(d, 'in.ome.zarr'), os.path.join(d, 'out.ome.zarr')
        _, level0, _ = zarr_utils.open_multiscales_for_writing(src, movie.shape, np.uint16, du, nscales=1)
        level0[:] = movie
        ome_xml_utils.save_meta_in_zarr(src, omexml=omexml)
        runner.run(dict(imPath=src, imOutPath=out, registerChannel=0, structuralChannels=[],
                        winsize=25, pyrLevels=5, maxShiftPx=16.0))
        got = np.asarray(zarr_utils.open_as_zarr(out, as_dask=False)[0][0][:])
        for t in range(4):
            self.assertAlmostEqual(got[t].mean() / movie[t].mean(), 1.0, delta=0.1, msg=f'frame {t}')


if __name__ == '__main__':
    unittest.main()
