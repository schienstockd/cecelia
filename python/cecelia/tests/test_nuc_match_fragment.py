"""RESULT-REVIEW: result-90dff26b

Cell 1 (400 px) holds its real nucleus (100 px, 90 inside, 10 on background: coverage 0.9) and a 4 px
fragment wholly inside it (coverage 1.0). Ranking by coverage gave the cell the fragment and dropped
the real nucleus. By the definition (one nucleus per cell, then the most shared pixels) the cell keeps
the real nucleus."""
import types
import unittest

import numpy as np

from cecelia.utils.segmentation_utils import SegmentationUtils


class FragmentTest(unittest.TestCase):
    def test_a_real_nucleus_beats_a_fragment_wholly_inside_the_cell(self):
        cyto = np.zeros((30, 30), np.uint32); cyto[0:20, 0:20] = 1
        nuc = np.zeros_like(cyto)
        nuc[5:15, 11:21] = 5                                  # 100 px, 90 inside cell 1 (x 11..19)
        nuc[1:3, 1:3] = 6                                     # 4 px fragment, wholly inside
        me = types.SimpleNamespace(match_threshold=0.5, remove_unmatched=False,
                                   _nuc_match={'cells': 0, 'matched': 0, 'ratios': []})
        _, n = SegmentationUtils._match_nuc_cyto(me, cyto, nuc, None, 1)
        self.assertEqual(int((n == 1).sum()), 100)
        self.assertAlmostEqual(me._nuc_match['ratios'][0], 100 / 400)


if __name__ == '__main__':
    unittest.main()
