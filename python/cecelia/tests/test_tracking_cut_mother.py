"""RESULT-REVIEW: result-6e69a402

Daughters never name a mother that is not in the table — `cecelia.utils.tracking_utils.cut_long_steps`.
A mother cut just before it divides leaves a last piece shorter than `minTimepoints`, which is dropped.
"""
import unittest

import pandas as pd

from cecelia.utils.tracking_utils import cut_long_steps


def _table(turn):
    """Mother 1: 20 frames, a 60 µm sideways jump over 3 missed frames, `turn` more frames, then daughters 2
    and 3; 4 is a daughter of 3."""
    rows = [(1, 1, 1, 0, f, 6.0 * f, 0.0) for f in range(20)]
    rows += [(1, 1, 1, 0, 23 + k, 114.0, 60.0) for k in range(turn)]
    rows += [(d, 1, 1, 1, f, 114.0, 60.0 + d) for d in (2, 3) for f in range(23 + turn, 40)]
    rows += [(4, 3, 1, 2, f, 114.0, 64.0) for f in range(40, 46)]
    return pd.DataFrame(rows, columns=["track_id", "parent", "root", "generation", "t", "x", "y"]).assign(z=0.0)


def _lineage(turn):
    got, n = cut_long_steps(_table(turn), 20, min_timepoints=5)
    assert n == 1
    return {r.track_id: (r.parent, r.root, r.generation) for r in got.drop_duplicates("track_id").itertuples()}


class CutMotherTest(unittest.TestCase):
    def test_daughters_of_a_dropped_piece_become_roots(self):
        got = _lineage(turn=3)
        self.assertEqual(got[2], (2, 2, 0))
        self.assertEqual(got[3], (3, 3, 0))
        self.assertEqual(got[4], (3, 3, 1))

    def test_daughters_of_a_kept_piece_follow_it(self):
        got = _lineage(turn=5)
        self.assertEqual(got[2], (5, 5, 1))
        self.assertEqual(got[4], (3, 5, 2))


if __name__ == "__main__":
    unittest.main()
