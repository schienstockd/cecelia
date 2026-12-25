import re
import unittest

import numpy as np

from cecelia.utils import label_compare as lc


def _squares(*boxes, shape=(40, 40)):
    out = np.zeros(shape, np.uint32)
    for i, (y, x, s) in enumerate(boxes, 1):
        out[y:y + s, x:x + s] = i
    return out


class MatchTest(unittest.TestCase):
    def test_same_extra_and_missing(self):
        ref = _squares((2, 2, 8), (20, 20, 8))
        # the first cell shifted by one px (IoU 56/72), the second gone, a new one elsewhere
        other = _squares((30, 2, 5), (2, 3, 8))
        out = lc.compare_to(ref, other)
        self.assertEqual((out['cells'], out['extra'], out['missing']), (2, 1, 1))
        self.assertEqual(lc.match_labels(ref, other), ({1}, {2}))
        self.assertEqual([out['paths'][k].count('M') for k in ('same', 'extra', 'missing')], [1, 1, 1])

    def test_a_merged_cell_is_one_extra_and_two_missing(self):
        ref = _squares((2, 2, 8), (2, 10, 8))
        merged = (ref > 0).astype(np.uint32)
        out = lc.compare_to(ref, merged)      # IoU is exactly 0.5 with each half: not the same cell
        self.assertEqual((out['extra'], out['missing']), (1, 2))

    def test_empty_masks(self):
        z = np.zeros((10, 10), np.uint32)
        self.assertEqual(lc.compare_to(z, z)['cells'], 0)
        self.assertEqual(lc.compare_to(_squares((1, 1, 4)), np.zeros((40, 40), int))['missing'], 1)
        self.assertIsNone(lc.median_diameter(z)[0])

    def test_shapes_must_agree(self):
        with self.assertRaises(ValueError):
            lc.match_labels(np.zeros((4, 4), int), np.zeros((5, 4), int))


class OutlineTest(unittest.TestCase):
    def test_outline_sits_on_the_pixel_edges(self):
        # rows 5..12, columns 0..7: touching the region's left edge
        d = lc.outline_path(_squares((5, 0, 8)))
        pts = np.array([[float(v) for v in p.split()] for p in re.findall(r'[ML]([^MLZ]+)', d)])
        self.assertEqual(pts.min(axis=0).tolist(), [0.0, 5.0])
        self.assertEqual(pts.max(axis=0).tolist(), [8.0, 13.0])
        self.assertTrue(d.startswith('M') and d.endswith('Z'))

    def test_two_cells_are_one_path(self):
        # SVG path data: only commands and numbers, one closed subpath per cell
        d = lc.outline_path(_squares((2, 2, 8), (20, 20, 8)))
        self.assertRegex(d, r'^(M[\d. L-]+Z){2}$')

    def test_the_reference_itself_has_no_differences(self):
        lab = _squares((2, 2, 8))
        self.assertEqual(lc.compare_to(None, lab), {
            'cells': 1, 'extra': 0, 'missing': 0,
            'paths': {'same': lc.outline_path(lab), 'extra': '', 'missing': ''}})

    def test_diameter_in_um(self):
        lab = _squares((2, 2, 10))
        d, unit = lc.median_diameter(lab, (0.5, 0.5))
        self.assertAlmostEqual(d, 2 * np.sqrt(100 / np.pi) * 0.5)
        self.assertEqual(unit, 'µm')


if __name__ == '__main__':
    unittest.main()
