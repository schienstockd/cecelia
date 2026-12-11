"""RESULT-REVIEW: result-26d9244b

`bioformats2raw --series N` converts ONE Bio-Formats series, and Bio-Formats makes each tile of a `.lif`
tile scan its own series. A picker card for the whole scan imported only its first tile under the
scan's name, with nothing saying it was partial. Each tile is now its own card, numbered as Bio-Formats
numbers it, so every card is exactly what gets converted. The header is the real LAS X fixture with one
`DimensionDescription DimID="10"` added to Image001 (`test_lif_meta_tile_scan_series`).
"""
import os
import tempfile
import unittest

from cecelia.tests.test_lif_meta import write_lif
from cecelia.tests.test_lif_meta_tile_scan_series import _TILES, _Log, _tile_scan_first, probe


class TestTileCards(unittest.TestCase):
    def test_one_card_per_tile(self):
        fd, path = tempfile.mkstemp(suffix='.lif')
        os.close(fd)
        self.addCleanup(os.remove, path)
        cards = probe._probe_lif(write_lif(_tile_scan_first(), path), 16, _Log())['series']
        tiles = [(c['index'], c['name']) for c in cards[:_TILES]]
        self.assertEqual(tiles, [(m, f'Image001 tile {m + 1} of {_TILES}') for m in range(_TILES)])
        self.assertEqual([(c['index'], c['name']) for c in cards[_TILES:]],
                         [(_TILES, 'Image002'), (_TILES + 1, 'Image007')])


if __name__ == '__main__':
    unittest.main()
