"""`spatial_utils.window_blend` and the *Blended* cell assignment of a window-graph region run
(docs/todo/REGION_WINDOWS_PLAN.md, Decisions 2, 3 and 5). Expected values come from the definition:
window k's centre sits at (k + 0.5)·tile, a cell a fraction t of the way from centre k to k+1 weighs
them 1 − t and t per axis, clamped to the edge window past the outermost centres."""

import unittest

import numpy as np

from cecelia.utils.spatial_utils import (broadcast_clusters, region_blend_qc, vote_regions, window_blend,
                                         window_features)

TILE = 10.0
GRID = {"tile": TILE, "gridAxisIdx": [0, 1], "gridShape": [3, 4]}   # 3 × 4 windows, 12 rows


def _counts(n_groups=1):
    rng = np.random.default_rng(0)
    return rng.uniform(0, 9, size=(n_groups * 12, 3))


def _row(i, j, g=0):
    return g * 12 + i * 4 + j


class WindowBlendTest(unittest.TestCase):
    def test_a_cell_at_a_window_centre_is_that_window_exactly(self):
        counts = _counts()
        xy = np.array([[(i + 0.5) * TILE, (j + 0.5) * TILE] for i in range(3) for j in range(4)])
        blended, _, _ = window_blend(xy, counts, GRID)
        expect = np.array([counts[_row(i, j)] for i in range(3) for j in range(4)])
        np.testing.assert_array_equal(blended, expect)                     # bit for bit
        np.testing.assert_array_equal(window_features(blended, 7.0), window_features(expect, 7.0))

    def test_between_centres_the_weights_are_bilinear(self):
        counts = _counts()
        # a quarter of the way from centre (1, 1) towards (2, 1), three quarters towards (1, 2)
        y, x = (1.5 + 0.25) * TILE, (1.5 + 0.75) * TILE
        blended, rows, w = window_blend(np.array([[y, x]]), counts, GRID)
        expect = (0.75 * 0.25 * counts[_row(1, 1)] + 0.75 * 0.75 * counts[_row(1, 2)]
                  + 0.25 * 0.25 * counts[_row(2, 1)] + 0.25 * 0.75 * counts[_row(2, 2)])
        np.testing.assert_allclose(blended[0], expect)
        self.assertAlmostEqual(w.sum(), 1.0)
        self.assertEqual(set(rows[0]), {_row(1, 1), _row(1, 2), _row(2, 1), _row(2, 2)})

    def test_continuous_across_a_tile_border(self):
        counts = _counts()
        border = 2 * TILE                                                  # between tiles 1 and 2 in x
        xy = np.array([[15.0, border - 1e-9], [15.0, border]])
        blended, _, _ = window_blend(xy, counts, GRID)
        np.testing.assert_allclose(blended[0], blended[1], atol=1e-6)
        # the nearest window jumps there; the blend is half each of windows 1 and 2
        np.testing.assert_allclose(blended[1], 0.5 * counts[_row(1, 1)] + 0.5 * counts[_row(1, 2)])

    def test_past_the_outermost_centres_it_clamps_to_the_edge_window(self):
        counts = _counts()
        xy = np.array([[1.0, 2.0], [29.9, 39.9], [1.0, 10.0]])            # corners, then an edge
        blended, _, w = window_blend(xy, counts, GRID)
        np.testing.assert_array_equal(blended[0], counts[_row(0, 0)])
        np.testing.assert_array_equal(blended[1], counts[_row(2, 3)])
        np.testing.assert_allclose(blended[2], 0.5 * counts[_row(0, 0)] + 0.5 * counts[_row(0, 1)])
        self.assertTrue(np.all(w >= 0))

    def test_per_frame_rows_never_mix_frames(self):
        counts = _counts(n_groups=2)
        xy = np.array([[17.0, 23.0], [17.0, 23.0]])
        blended, rows, w = window_blend(xy, counts, GRID, groups=np.array([0, 1]))
        self.assertTrue(np.all(rows[0][w[0] > 0] < 12))
        self.assertTrue(np.all(rows[1][w[1] > 0] >= 12))
        alone, _, _ = window_blend(xy[:1], counts[12:], GRID)              # frame 1's rows on their own
        np.testing.assert_allclose(blended[1], alone[0])


class BlendedAssignmentTest(unittest.TestCase):
    def test_vote_gives_an_exact_match_its_rows_label(self):
        """A window at a Leiden border has 14 differently-labelled neighbours among its 15 nearest; a
        cell on its row still gets its label (inverse-distance weighting, Decision 3)."""
        win = np.vstack([np.zeros((1, 2)), np.full((14, 2), 0.01)]).astype(np.float32)
        labels = np.array(["a"] + ["b"] * 14)
        self.assertEqual(vote_regions(win, labels, win[:1])[0], "a")
        self.assertEqual(vote_regions(win, labels, np.full((1, 2), 0.009, np.float32))[0], "b")

    def test_umap_point_sits_on_a_cell_that_agrees_with_its_window(self):
        import anndata as ad
        import pandas as pd
        clustered = ad.AnnData(np.zeros((2, 1), dtype=np.float32))
        clustered.obs["clusters"] = pd.Categorical(["0", "1"])
        clustered.obsm["X_umap"] = np.array([[1.0, 1.0], [2.0, 2.0]])
        obs = {"uID": ["i"] * 4, "valueName": ["T"] * 4, "label": [1, 2, 3, 4]}
        inverse = np.array([0, 0, 1, 1])
        cells = broadcast_clusters(clustered, np.zeros((4, 1)), obs, inverse,
                                   labels=np.array(["1", "0", "0", "0"]))
        self.assertEqual(list(cells.obs["clusters"]), ["1", "0", "0", "0"])
        um = cells.obsm["X_umap"]
        self.assertTrue(np.isnan(um[0]).all())                             # disagrees with window 0
        np.testing.assert_array_equal(um[1], [1.0, 1.0])                   # first agreeing cell
        self.assertTrue(np.isnan(um[2:]).all())                            # window 1: no agreeing cell

    def test_qc_counts_both_labellings(self):
        # four cells in a row, one frame; tiles (own rows) 0 0 1 1; window regions a, b
        coords = np.array([[0.0, 0.0], [0.0, 1.0], [0.0, 2.0], [0.0, 3.0]])
        own = np.array([0, 0, 1, 1])
        rows = np.array([[0, 1], [0, 1], [0, 1], [1, 1]])
        weights = np.array([[1.0, 0.0], [0.6, 0.4], [0.4, 0.6], [1.0, 0.0]])
        labels = np.array(["a", "b"])
        blended = np.array(["a", "b", "b", "b"])                           # cell 1 crosses over
        qc = region_blend_qc(coords, None, own, rows, weights, labels, blended, k=1)
        self.assertEqual(qc["blendChangedFrac"], 0.25)
        self.assertEqual(qc["borderShareNearest"], 1.0)
        # blended: 1-NN pairs (0→1, 1→0 or 2, 2→1 or 3, 3→2); only pairs across a/b differ
        self.assertLess(qc["borderShareBlended"], 1.0)
        self.assertEqual(qc["interiorFlipFrac"], 0.0)                      # cells 0, 3 are interior, kept
        self.assertEqual(qc["windowsWithoutPoint"], 0)
        flipped = region_blend_qc(coords, None, own, rows, weights, labels,
                                  np.array(["b", "b", "b", "b"]), k=1)
        self.assertEqual(flipped["interiorFlipFrac"], 0.5)                 # cell 0, among a only, flipped
        self.assertEqual(flipped["windowsWithoutPoint"], 1)                # window a has no "a" cell left

    def test_qc_speckle_golden(self):
        # tiles 0 0 1 1, spaced so each cell's 1-NN is unique: 0↔1, 2↔3
        coords = np.array([[0.0, 0.0], [0.0, 1.0], [0.0, 2.5], [0.0, 3.0]])
        own = np.array([0, 0, 1, 1])
        rows = np.array([[0, 1]] * 4)
        weights = np.array([[1.0, 0.0], [1.0, 0.0], [0.0, 1.0], [0.0, 1.0]])
        labels = np.array(["a", "b"])
        qc = region_blend_qc(coords, None, own, rows, weights, labels, np.array(["a", "b", "b", "b"]), k=1)
        # blended: cells 0 and 1 each disagree with their only neighbour → 2 of 4 speckled
        self.assertEqual(qc["speckleBlended"], 0.5)
        # the differing pairs (0,1),(1,0) sit in one tile → no change crosses a tile border
        self.assertEqual(qc["borderShareBlended"], 0.0)
        # nearest window: a a b b, every 1-NN pair agrees → no speckle, no differing pair
        self.assertEqual(qc["speckleNearest"], 0.0)
        self.assertIsNone(qc["borderShareNearest"])


if __name__ == "__main__":
    unittest.main()
