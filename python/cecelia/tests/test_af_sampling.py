"""AF correction: where the bleedthrough sample is taken.

Expected values come from how the scene was built, never from the code's own output.

Part of the Python (analysis-env) suite — run with `pixi run test-py`.
"""
import unittest

import numpy as np

import cecelia.utils.correction_utils as cu
from cecelia.tests.test_correction_utils import _dim_utils


class AfBleedthroughSampleTest(unittest.TestCase):
    def test_a_leak_is_found_wherever_in_z_it_sits(self):
        """A frame of 1.9× the sample quota, the leaking cells in the first or in the last planes. The
        coefficient is a property of the optics, so the stack and its Z-flip have the same one."""
        sizes = dict(size_t=2, size_z=15, size_c=2, size_y=64, size_x=60)
        du = _dim_utils(**sizes)
        rng = np.random.default_rng(3)
        src = rng.normal(100, 5, (15, 64, 60))
        src[9:, 10:40, 10:40] += rng.uniform(500, 3000, (6, 30, 30))
        dst = rng.normal(100, 5, src.shape) + 0.2 * (src - 100)

        def stack(a, b):
            im = np.stack([np.stack([a, b])] * 2)                              # T C Z Y X
            return np.transpose(im, ['TCZYX'.index(x) for x in du.im_dim_order]).astype(np.uint16)

        old, cu.AF_ALPHA_MAX_SAMPLES = cu.AF_ALPHA_MAX_SAMPLES, int(2 * src.size / 1.9)
        self.addCleanup(setattr, cu, 'AF_ALPHA_MAX_SAMPLES', old)
        late = cu.af_weight_stats(stack(dst, src), du, [0, 1]).alphas
        early = cu.af_weight_stats(stack(dst[::-1], src[::-1]), du, [0, 1]).alphas
        self.assertAlmostEqual(late.get((1, 0), 0.0), 0.2, delta=0.02)
        self.assertAlmostEqual(early.get((1, 0), 0.0), late[(1, 0)], delta=0.01)


if __name__ == '__main__':
    unittest.main()
