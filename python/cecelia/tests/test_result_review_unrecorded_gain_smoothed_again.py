# RESULT-REVIEW: result-cd750623
"""An image smoothed before its brightness factor was recorded, then smoothed again: the first factor is
still in the pixels, so the second store must not pass for fully recorded. The warning this leads to is
tested in `app/test/suite/result_review_unrecorded_gain.jl`.

Part of the Python (analysis-env) suite — run with `pixi run test-py`.
"""
import unittest

import cecelia.utils.zarr_utils as zarr_utils
from cecelia.tests import test_intensity_gain as tig


@unittest.skipUnless(tig._TASKS.is_dir(), 'task tree not present')
class UnrecordedGainSmoothedAgainTest(unittest.TestCase):
    setUp = tig.IntensityGainTest.setUp
    _p, _image = tig.IntensityGainTest._p, tig.IntensityGainTest._image
    _photons, _smooth = tig.IntensityGainTest._photons, tig.IntensityGainTest._smooth

    def test_every_channel_is_listed_and_the_new_factor_kept(self):
        # `_photons` leaves no record on the store, as an earlier version did
        out = self._smooth(self._photons('old', 5.5, 1), channels=[1], sourceGainUnrecorded=True)
        self.assertEqual(zarr_utils.read_unknown_gain(out), {0, 1})
        self.assertGreater(zarr_utils.read_intensity_gain(out)[1], 1.2)
        crop = self._p('crop.ome.zarr')
        tig._runner('editImages/cropImage_run.py').run(dict(imPath=out, imOutPath=crop, x0=0, x1=40, y0=0, y1=40))
        self.assertEqual(zarr_utils.read_unknown_gain(crop), {0, 1})
        # a third pass reads the list off the store
        self.assertEqual(zarr_utils.read_unknown_gain(self._smooth(out)), {0, 1})

    def test_an_image_never_smoothed_before_lists_none(self):
        out = self._smooth(self._photons('new', 5.5, 1), sourceGainUnrecorded=False)
        self.assertEqual(zarr_utils.read_unknown_gain(out), set())


if __name__ == '__main__':
    unittest.main()
