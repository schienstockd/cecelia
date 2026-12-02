"""RESULT-REVIEW: result-afb6f0ae

Cell A (id 1) holds its own nucleus n1 (30 px, wholly inside A) and half of a neighbour's nucleus n2
(80 px: 40 in A, 40 in B). A per-cell rule picked n2 for A (40 > 30 shared px), then lost n2 to B, and
n1 was dropped with no warning. By definition n1 lies wholly inside A, so A keeps n1; n2 has no single
home (equal shares), so it is ambiguous and left unmatched rather than guessed."""
import types
import unittest

import numpy as np

from cecelia.utils.segmentation_utils import SegmentationUtils


class OwnNucleusTest(unittest.TestCase):
    def test_a_cell_keeps_its_own_nucleus_when_a_neighbours_overlaps_it_more(self):
        cyto = np.zeros((20, 40), np.uint32); cyto[:, 0:20] = 1; cyto[:, 20:40] = 2
        nuc = np.zeros_like(cyto)
        nuc[0:5, 0:6] = 11                                   # n1: 30 px, inside cell 1
        nuc[10:18, 15:25] = 22                               # n2: 80 px, 40 in cell 1, 40 in cell 2
        me = types.SimpleNamespace(match_threshold=0.5, remove_unmatched=False,
                                   _nuc_match={'cells': 0, 'matched': 0, 'ratios': []})
        _, n = SegmentationUtils._match_nuc_cyto(me, cyto, nuc, None, 1)
        self.assertEqual(int((n == 1).sum()), 30)            # n1 → cell 1
        self.assertEqual(int((n == 2).sum()), 0)             # n2: no single home → unmatched


if __name__ == '__main__':
    unittest.main()
