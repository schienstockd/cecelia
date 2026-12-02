"""RESULT-REVIEW: result-6cd3098b

At the stored threshold 0.3, nucleus N (100 px) lies 70 px in cell 1 and 30 px in cell 2, and a 4 px
fragment lies wholly inside cell 1. Maximising the number of matched cells gave N to cell 2 (30%) and
the fragment to cell 1. By the rule, N belongs to its home cell (cell 1, which holds most of it); cell 1
keeps N over the fragment; cell 2 gets nothing."""
import types
import unittest

import numpy as np

from cecelia.utils.segmentation_utils import SegmentationUtils


class SplitWithFragmentTest(unittest.TestCase):
    def test_nucleus_stays_with_its_home_cell_over_a_fragment(self):
        cyto = np.zeros((20, 40), np.uint32); cyto[:, 0:20] = 1; cyto[:, 20:40] = 2
        nuc = np.zeros_like(cyto)
        nuc[5:15, 13:23] = 3                                  # 100 px: 70 in cell 1, 30 in cell 2
        nuc[1:3, 1:3] = 4                                     # 4 px fragment inside cell 1
        me = types.SimpleNamespace(match_threshold=0.3, remove_unmatched=False,
                                   _nuc_match={'cells': 0, 'matched': 0, 'ratios': []})
        _, n = SegmentationUtils._match_nuc_cyto(me, cyto, nuc, None, 1)
        self.assertEqual(int((n == 1).sum()), 100)
        self.assertEqual(int((n == 2).sum()), 0)


if __name__ == '__main__':
    unittest.main()
