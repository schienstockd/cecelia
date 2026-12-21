"""RESULT-REVIEW: result-dcb5e59e

"Small piece max" (µm²) converts to a pixel count, and coastal reads `None` as no cap. On coarse
pixels a small cap rounded to 0 px, which turned into `None`: a TIGHTER cap joined MORE, stacking a
large piece onto the cell next to it. Only the spec's own 0 means no cap; a set cap is at least 1 px.
"""
import unittest

import numpy as np

from cecelia.tests.spec_entries import spec_entry


class _CoarseDimUtils:
    """1.5 µm pixels (2.25 µm² each), so a 1 µm² cap is under half a pixel."""
    im_dim_order = list('TCZYX')

    def is_timeseries(self):
        return True

    def is_3D(self):
        return True

    def dim_val(self, ax):
        return dict(zip('TCZYX', (30, 1, 4, 64, 64)))[ax]

    def dim_idx(self, ax):
        return 'TCZYX'.index(ax)

    def im_physical_size_um(self, axis, default=1.0):
        return 1.5

    def im_physical_size(self, ax, default=1.0):
        return 1.5

    def im_time_increment(self, default=None):
        return default

    def im_time_increment_unit(self, default='s'):
        return default


class StitchCapRoundingTest(unittest.TestCase):

    def setUp(self):
        try:
            import coastal.utils  # noqa: F401
        except ImportError:
            self.skipTest('coastal not installed')
        from cecelia.utils.coastal_utils import CoastalUtils
        mp = spec_entry('coastal', {'model': 'm.pt', 'cellChannels': [0]})
        self.cu = CoastalUtils({'taskDir': '/tmp', 'models': {'0': mp}}, _CoarseDimUtils())

    def _planes(self):
        """A 100 px cell, and on the next plane a 30 px piece wholly inside it (IoU 0.3 < 0.5)."""
        p = np.zeros((2, 16, 16), np.uint32)
        p[0, 2:12, 2:12] = 1
        p[1, 3:8, 3:9] = 1
        return p

    def _joined(self, cap_um2):
        mp = spec_entry('coastal', {'model': 'm.pt', 'cellChannels': [0], 'stitchThreshold': 0.5,
                                    'stitchCover': 0.5, 'stitchCoverMaxArea': cap_um2})
        out = self.cu._match_3d(self._planes(), mp)
        return out[1, 4, 4] == out[0, 4, 4]

    def test_a_cap_below_one_pixel_still_caps(self):
        self.assertFalse(self._joined(1.0))

    def test_zero_is_no_cap(self):
        self.assertTrue(self._joined(0.0))
