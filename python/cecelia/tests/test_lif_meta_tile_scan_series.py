"""RESULT-REVIEW: result-7a153c3d

`meta.ori_series` goes to `bioformats2raw --series`, which counts Bio-Formats series, and Bio-Formats'
LIF reader gives each tile of a tile scan (DimID 10) its own series where readlif lists the scan once
(`LIFReader`: `core` holds each image `tileCount` times). With a 4-tile scan first, the image readlif
lists second is Bio-Formats series 4: the picker must record 4 for it, and series 4 must read ITS
settings, not series 1's (a tile of the scan). The header is the real LAS X fixture with one
`DimensionDescription DimID="10"` added to Image001.
"""
import importlib.util
import os
import sys
import tempfile
import unittest

from cecelia.tests.test_lif_meta import HEADER, write_lif
from cecelia.utils import lif_meta

_REPO = os.path.abspath(os.path.join(os.path.dirname(__file__), '..', '..', '..'))
_PROBE = os.path.join(_REPO, 'app', 'src', 'tasks', 'importImages', 'probe_series_run.py')
_spec = importlib.util.spec_from_file_location('probe_series_run', _PROBE)
probe = importlib.util.module_from_spec(_spec)
sys.modules['probe_series_run'] = probe
_spec.loader.exec_module(probe)

_TILES = 4


def _tile_scan_first():
    with open(HEADER, encoding='utf-8') as f:
        xml = f.read()
    head, tail = xml.split('<Element Name="Image002"', 1)
    y = head.index('<DimensionDescription DimID="2"')
    tile = f'<DimensionDescription DimID="10" NumberOfElements="{_TILES}" Origin="0" Length="0" Unit="" BitInc="0" BytesInc="0" />'
    return head[:y] + tile + head[y:] + '<Element Name="Image002"' + tail


class _Log:
    def log(self, _):
        pass


class TestTileScanSeries(unittest.TestCase):
    def setUp(self):
        fd, self.path = tempfile.mkstemp(suffix='.lif')
        os.close(fd)
        self.addCleanup(os.remove, self.path)
        write_lif(_tile_scan_first(), self.path)

    def test_picker_records_the_bioformats_series(self):
        res = probe._probe_lif(self.path, 16, _Log())
        self.assertEqual([(s['index'], s['name']) for s in res['series'] if not s['name'].startswith('Image001')],
                         [(_TILES, 'Image002'), (_TILES + 1, 'Image007')])

    def test_settings_are_the_converted_series(self):
        names = [lif_meta.acquisition_settings(self.path, series=s).get('imageName') for s in range(_TILES + 2)]
        self.assertEqual(names, ['Image001'] * _TILES + ['Image002', 'Image007'])
        self.assertIn('reason', lif_meta.acquisition_settings(self.path, series=_TILES + 2))


if __name__ == '__main__':
    unittest.main()
