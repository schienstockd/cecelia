# RESULT-REVIEW: result-94375060
"""A plane with one value over the whole movie, in a floating-point image, keeps that value when
denoised. The network's scaling divides by its standard deviation (0), and a float store has no
integer cast to hide the NaN."""
import os
import unittest

import numpy as np
import zarr

import cecelia.utils.ome_xml_utils as ome_xml_utils
import cecelia.utils.zarr_utils as zarr_utils
from cecelia.tests.test_denoise_runner import DenoiseRunnerTest as _Runner, _HAS_TORCH, _RUNNER


@unittest.skipUnless(_RUNNER.is_file() and _HAS_TORCH, 'runner + torch + coastal.support required')
class DenoiseFloatConstantPlaneTest(unittest.TestCase):
    def test_a_constant_plane_of_a_float_image_is_not_nan(self):
        r = _Runner('test_empty_channels_errors')
        r.setUp()
        self.addCleanup(r.doCleanups)
        path = os.path.join(r.dir, 'float.ome.zarr')
        data = zarr.open_group(r.in_path, mode='r')['0'][:].astype(np.float32)
        data[:, 0] = 7.0
        _, level0, _ = zarr_utils.open_multiscales_for_writing(path, data.shape, np.float32, r.du, nscales=1)
        level0[:] = data
        ome_xml_utils.save_meta_in_zarr(path, r.in_path)
        r.in_path = path
        out_path, _ = r._run(channels=[0])
        out = zarr.open_group(out_path, mode='r')['0'][:, 0]
        np.testing.assert_array_equal(out, np.full_like(out, 7.0))


if __name__ == '__main__':
    unittest.main()
