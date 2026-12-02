"""RESULT-REVIEW: result-0c80c7a7

A nucleus split across two cells (60 px in cell 1, 40 px in cell 2) at a permissive threshold (0.3, the
value saved runs keep) passed the gate for BOTH cells under a per-cell rule, and the later cell won: the
whole nucleus was written to cell 2, the cell holding the smaller part, and cell 1 still counted as
matched. By definition the nucleus belongs to the cell holding most of it, once."""
import types
import unittest

import numpy as np

from cecelia.utils.segmentation_utils import SegmentationUtils


class SplitNucleusTest(unittest.TestCase):
    def test_split_nucleus_goes_once_to_the_cell_holding_most_of_it(self):
        cyto = np.zeros((20, 40), np.uint32); cyto[:, 0:20] = 1; cyto[:, 20:40] = 2
        nuc = np.zeros_like(cyto); nuc[5:15, 14:24] = 7          # 60 px in cell 1, 40 px in cell 2
        me = types.SimpleNamespace(match_threshold=0.3, remove_unmatched=True,
                                   _nuc_match={'cells': 0, 'matched': 0, 'ratios': []})
        c, n = SegmentationUtils._match_nuc_cyto(me, cyto, nuc, None, 1)
        self.assertEqual({int(k): int(v) for k, v in zip(*np.unique(n[n > 0], return_counts=True))}, {1: 100})
        self.assertEqual(set(np.unique(c)) - {0}, {1})            # cell 2 got none and was removed
        self.assertEqual(me._nuc_match['matched'], 1)


if __name__ == '__main__':
    unittest.main()
