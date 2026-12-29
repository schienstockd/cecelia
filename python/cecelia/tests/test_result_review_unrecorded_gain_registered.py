# RESULT-REVIEW: result-dd0712df
"""Registering a cycle smoothed before its brightness factor was recorded with one smoothed after: the old
cycle's channels must be listed as unknown in the stack, not recorded as unscaled.

Part of the Python (analysis-env) suite — run with `pixi run test-py`.
"""
import unittest

import cecelia.utils.zarr_utils as zarr_utils
from cecelia.tests import test_intensity_gain as tig


@unittest.skipUnless(tig._TASKS.is_dir(), 'task tree not present')
class UnrecordedGainRegisteredTest(unittest.TestCase):
    setUp = tig.IntensityGainTest.setUp
    _p, _image, _flat = tig.IntensityGainTest._p, tig.IntensityGainTest._image, tig.IntensityGainTest._flat

    def _stack(self, ref_gain, mov_gain, unrecorded):
        run = tig._runner('editImages/register_run.py')
        ref, mov = self._flat(ref_gain, 'ref'), self._flat(mov_gain, 'mov')
        out = self._flat(None, 'stack')
        run._write_intensity_gain(out, [ref, mov], run.output_plan([2, 2], [0, 0], False), unrecorded)
        return zarr_utils.read_intensity_gain(out), zarr_utils.read_unknown_gain(out)

    def test_an_old_reference_with_a_new_cycle(self):
        self.assertEqual(self._stack(None, {0: 5.0, 1: 7.0}, [True, False]),
                         ({0: 1.0, 1: 1.0, 2: 7.0}, {0, 1}))

    def test_a_new_reference_with_an_old_cycle(self):
        self.assertEqual(self._stack({0: 3.0}, None, [False, True]), ({0: 3.0, 1: 1.0, 2: 1.0}, {2}))

    def test_only_old_cycles(self):
        self.assertEqual(self._stack(None, None, [True, True])[1], {0, 1, 2})

    def test_cycles_never_smoothed_get_no_record(self):
        self.assertEqual(self._stack(None, None, [False, False]), ({}, set()))


if __name__ == '__main__':
    unittest.main()
