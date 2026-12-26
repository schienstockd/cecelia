"""RESULT-REVIEW: result-6a6bd8d3

`series` is Bio-Formats' series index (`meta.ori_series`: what the picker records and `bioformats2raw
--series` gets); `lif_meta.image_index` maps it to a readlif `image_list` entry, and `lif_meta` must read
THAT entry's element. An image element whose `Memory Size` is 0 is still listed by readlif; a reader that
skipped it read the NEXT image's settings for every later series — and when the neighbour has the same
shape, the store's channel/z/t check cannot catch it. The header is the real LAS X fixture with only that
one attribute changed (and, in the second case, two images moved into a sub-folder). It has no tile scan,
so here each image is one series; a tile scan takes one series per tile:
test_lif_meta_tile_scan_series.py.
"""
import os
import re
import tempfile
import unittest

from cecelia.tests.test_lif_meta import HEADER, write_lif
from cecelia.utils import lif_meta


def _xml():
    with open(HEADER, encoding='utf-8') as f:
        return f.read()


class TestSeriesIsThePickersIndex(unittest.TestCase):
    def _settings(self, xml, series):
        fd, path = tempfile.mkstemp(suffix='.lif')
        os.close(fd)
        self.addCleanup(os.remove, path)
        return lif_meta.acquisition_settings(write_lif(xml, path), series=series)

    def test_zero_size_image_still_counts(self):
        # Image001's own <Memory Size="..."> (its last Memory element before Image002's Element) set to 0
        head, tail = _xml().split('<Element Name="Image002"', 1)
        head = re.sub(r'<Memory Size="\d+"([^>]*)>(?!.*<Memory )', r'<Memory Size="0"\1>', head, flags=re.S)
        xml = head + '<Element Name="Image002"' + tail
        self.assertIn('<Memory Size="0"', xml)
        names = [self._settings(xml, i).get('imageName') for i in range(3)]
        self.assertEqual(names, ['Image001', 'Image002', 'Image007'])

    def test_images_in_a_sub_folder(self):
        from readlif.reader import LifFile
        xml = _xml()
        i002 = xml.index('<Element Name="Image002"')
        end = xml.rindex('</Children></Element></LMSDataContainerHeader>')
        moved = xml[i002:end]
        folder = ('<Element Name="Folder" Visibility="1" CopyOption="1"><Data><Collection/></Data>'
                  '<Memory Size="0" MemoryBlockID=""/><Children>' + moved + '</Children></Element>')
        xml = xml[:i002] + folder + xml[end:]
        fd, path = tempfile.mkstemp(suffix='.lif')
        os.close(fd)
        self.addCleanup(os.remove, path)
        lf = LifFile(write_lif(xml, path))
        self.assertEqual([e['name'] for e in lf.image_list], ['Image001', 'Folder/Image002', 'Folder/Image007'])
        self.assertEqual([self._settings(xml, i).get('imageName') for i in range(3)], ['Image001', 'Image002', 'Image007'])


_REPO = os.path.abspath(os.path.join(os.path.dirname(__file__), '..', '..', '..'))
# The retired contract: `series` as a position in readlif's list (its index, its image list, a test
# named after it). Wrong once a tile scan takes one Bio-Formats series per tile. This file is scanned too.
_RETIRED = re.compile(r"readlif's[ `]+(?:image_list|index)|readlifs?[ _]index", re.I)
_SKIP_DIRS = {'archive', 'node_modules', '.pixi', '__pycache__'}
_SKIP_FILES = {os.path.join('docs', 'ai-assist', 'EFFECTIVENESS.md')}   # a log of past findings


class TestNoDocStatesTheRetiredContract(unittest.TestCase):
    def test_series_is_never_called_the_readlif_position(self):
        hits = []
        for top in ('python', 'app', 'docs'):
            for d, dirs, files in os.walk(os.path.join(_REPO, top)):
                dirs[:] = [x for x in dirs if x not in _SKIP_DIRS]
                for name in files:
                    path = os.path.join(d, name)
                    rel = os.path.relpath(path, _REPO)
                    if not name.endswith(('.py', '.jl', '.md')) or rel in _SKIP_FILES:
                        continue
                    with open(path, encoding='utf-8', errors='replace') as f:
                        hits += [f'{rel}:{i}' for i, line in enumerate(f, 1) if _RETIRED.search(line)]
        self.assertEqual(hits, [], '`series` is Bio-Formats\' series index (lif_meta.image_index maps it)')


if __name__ == '__main__':
    unittest.main()
