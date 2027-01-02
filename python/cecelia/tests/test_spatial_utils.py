"""Unit tests for the pure neighbourhood-composition helper
(cecelia.utils.spatial_utils.neighbourhood_composition).

Pure/headless — no squidpy, no anndata, no I/O. Pins the composition formula: per cell, the
normalised frequency of each population among its graph neighbours (the CODEX "i-niche"
feature; legacy cellRegionsStats `freq = n / sum(n)`). See docs/todo/SPATIAL_REGIONS_PLAN.md."""
import os
import unittest

import numpy as np
import scipy.sparse as sp

from cecelia.utils.spatial_utils import neighbourhood_composition, pairwise_contact_logodds


class TestNeighbourhoodComposition(unittest.TestCase):
    def _chain(self, n):
        # undirected path graph 0-1-2-...-(n-1)
        rows, cols = [], []
        for i in range(n - 1):
            rows += [i, i + 1]
            cols += [i + 1, i]
        return sp.csr_matrix((np.ones(len(rows)), (rows, cols)), shape=(n, n))

    def test_two_populations_fractions(self):
        # 4 cells in a chain; codes alternate pop 0/1. Each interior cell has 2 neighbours.
        conn = self._chain(4)
        codes = np.array([0, 1, 0, 1])
        comp = neighbourhood_composition(conn, codes, 2)
        # cell 1's neighbours are cells 0 (pop0) and 2 (pop0) → all pop0
        np.testing.assert_allclose(comp[1], [1.0, 0.0])
        # cell 2's neighbours are cells 1 (pop1) and 3 (pop1) → all pop1
        np.testing.assert_allclose(comp[2], [0.0, 1.0])
        # rows sum to 1 for non-isolated cells
        self.assertTrue(np.allclose(comp.sum(axis=1), 1.0))

    def test_mixed_neighbourhood(self):
        # star: centre 0 connected to 1(pop0), 2(pop1), 3(pop1)
        conn = sp.csr_matrix(([1, 1, 1, 1, 1, 1],
                              ([0, 1, 0, 2, 0, 3], [1, 0, 2, 0, 3, 0])), shape=(4, 4))
        codes = np.array([0, 0, 1, 1])
        comp = neighbourhood_composition(conn, codes, 2)
        np.testing.assert_allclose(comp[0], [1 / 3, 2 / 3])   # 1 of pop0, 2 of pop1

    def test_isolated_cell_all_zero(self):
        conn = sp.csr_matrix((3, 3))          # no edges
        comp = neighbourhood_composition(conn, np.array([0, 1, 0]), 2)
        self.assertTrue(np.allclose(comp, 0.0))   # isolated → all-zero row, no divide-by-zero
        self.assertEqual(comp.shape, (3, 2))

    def test_other_bin_distinguishes_unlabelled_neighbours(self):
        # star: centre 0 has neighbours 1 (pop0), 2 (UNASSIGNED), 3 (UNASSIGNED).
        conn = sp.csr_matrix(([1] * 6, ([0, 1, 0, 2, 0, 3], [1, 0, 2, 0, 3, 0])), shape=(4, 4))
        codes = np.array([0, 0, -1, -1])
        # WITHOUT the other bin the two unlabelled neighbours vanish and the cell looks purely pop0…
        comp = neighbourhood_composition(conn, codes, 2, include_other=False)
        self.assertEqual(comp.shape, (4, 2))
        np.testing.assert_allclose(comp[0], [1.0, 0.0])
        # …WITH it the row is the true neighbourhood: 1/3 pop0, 2/3 other
        comp_o = neighbourhood_composition(conn, codes, 2, include_other=True)
        self.assertEqual(comp_o.shape, (4, 3))
        np.testing.assert_allclose(comp_o[0], [1 / 3, 0.0, 2 / 3])
        self.assertTrue(np.allclose(comp_o.sum(axis=1)[:1], 1.0))


class TestTrackPooling(unittest.TestCase):
    """Per-track pooling (`clustRegions`, pooling "track"): counts are summed over a track's frames and
    only THEN turned into fractions — the composition of every neighbour the track ever had."""

    def test_counts_are_summed_before_normalising(self):
        from cecelia.utils.spatial_utils import neighbourhood_counts, normalise_counts, sum_rows_by_group
        # frame 1: cell 0 (track 7) has ONE neighbour, pop0. frame 2: cell 4 (track 7) has THREE, all pop1.
        rows, cols = [0, 1], [1, 0]
        rows += [4, 5, 4, 6, 4, 7]; cols += [5, 4, 6, 4, 7, 4]
        conn = sp.csr_matrix((np.ones(len(rows)), (rows, cols)), shape=(8, 8))
        codes = np.array([0, 0, 0, 0, 0, 1, 1, 1])
        counts = neighbourhood_counts(conn, codes, 2)
        np.testing.assert_allclose(counts[0], [1, 0])
        np.testing.assert_allclose(counts[4], [0, 3])
        sums, inverse, keys = sum_rows_by_group(counts[[0, 4]], [("img", "T", 7), ("img", "T", 7)])
        self.assertEqual(keys, [("img", "T", 7)])
        np.testing.assert_array_equal(inverse, [0, 0])
        # 1 pop0 + 3 pop1 neighbours over the track → 1/4 and 3/4. Averaging the two frames'
        # fractions would give 1/2 and 1/2, weighing the one-neighbour frame as much as the other.
        np.testing.assert_allclose(normalise_counts(sums)[0], [0.25, 0.75])

    def test_groups_keep_first_appearance_order(self):
        from cecelia.utils.spatial_utils import sum_rows_by_group
        sums, inverse, keys = sum_rows_by_group(np.eye(3), [("a", 2), ("a", 1), ("a", 2)])
        self.assertEqual(keys, [("a", 2), ("a", 1)])
        np.testing.assert_array_equal(inverse, [0, 1, 0])
        np.testing.assert_allclose(sums, [[1, 0, 1], [0, 1, 0]])

    def test_a_track_shows_as_one_umap_point(self):
        """Every cell takes its track's region; the track's UMAP point sits on its first cell only —
        the cluster map drops non-finite rows, so the map shows one point per track."""
        import anndata as ad
        import pandas as pd
        from cecelia.utils.spatial_utils import broadcast_clusters
        tracks = ad.AnnData(np.zeros((2, 2), dtype=np.float32))
        tracks.obs["clusters"] = pd.Categorical(["1", "0"])
        tracks.obsm["X_umap"] = np.array([[1.0, 2.0], [3.0, 4.0]])
        obs = pd.DataFrame({"uID": ["i"] * 5, "valueName": ["T"] * 5, "label": [1, 2, 3, 4, 5]})
        cells = broadcast_clusters(tracks, np.zeros((5, 2)), obs, inverse=np.array([0, 1, 0, 0, 1]))
        self.assertEqual(list(cells.obs["clusters"]), ["1", "0", "1", "1", "0"])
        finite = np.isfinite(cells.obsm["X_umap"]).all(axis=1)
        np.testing.assert_array_equal(finite, [True, True, False, False, False])
        np.testing.assert_allclose(cells.obsm["X_umap"][1], [3.0, 4.0])


class TestFixedWindows(unittest.TestCase):
    """CytoMAP raster windows: squares of side S on a grid of step S/2. Expected values come from the
    definition — the window centred on tile k spans [(k + 0.5)·t − t, (k + 0.5)·t + t) on each axis."""

    def test_grid_covers_the_cells_and_drops_a_shallow_z(self):
        from cecelia.utils.spatial_utils import window_grid
        coords = np.array([[0.0, 0.0, 0.0], [40.0, 264.0, 266.0]])      # z, y, x µm
        g = window_grid(coords, ["z", "y", "x"], 50.0)
        self.assertEqual(g["tile"], 25.0)
        self.assertEqual(g["gridAxes"], ["y", "x"])                      # 40 µm of Z < two 50 µm windows
        self.assertEqual(g["gridShape"], [11, 11])                       # floor(264/25)+1, floor(266/25)+1
        deep = window_grid(np.array([[0.0, 0, 0], [120.0, 10, 10]]), ["z", "y", "x"], 50.0)
        self.assertEqual(deep["gridAxes"], ["z", "y", "x"])

    def test_each_cell_counts_in_the_windows_that_contain_it(self):
        from cecelia.utils.spatial_utils import window_grid, window_counts
        rng = np.random.default_rng(1)
        coords = rng.uniform(0, 95, size=(60, 2))
        codes = rng.integers(0, 2, size=60)
        g = window_grid(coords, ["y", "x"], 20.0)
        counts, n_win = window_counts(coords, codes, 2, g)
        t, (ny, nx) = g["tile"], g["gridShape"]
        expect = np.zeros((ny * nx, 2))
        for (y, x), c in zip(coords, codes):
            for ky in range(ny):
                for kx in range(nx):
                    cy, cx = (ky + 0.5) * t, (kx + 0.5) * t
                    if cy - t <= y < cy + t and cx - t <= x < cx + t:
                        expect[ky * nx + kx, c] += 1
        np.testing.assert_allclose(counts, expect)
        self.assertEqual(n_win, ny * nx)

    def test_frames_count_apart(self):
        from cecelia.utils.spatial_utils import window_grid, window_counts
        coords = np.array([[5.0, 5.0], [5.0, 5.0]])
        g = window_grid(coords, ["y", "x"], 20.0)
        counts, n_win = window_counts(coords, [0, 1], 2, g, groups=[0, 1])
        self.assertEqual(counts.shape, (2 * n_win, 2))
        np.testing.assert_allclose(counts[0], [1, 0])                    # frame 0, window 0: the pop-0 cell
        np.testing.assert_allclose(counts[n_win], [0, 1])                # frame 1, window 0: the pop-1 cell

    def test_unassigned_cells_land_in_other_only_when_asked(self):
        from cecelia.utils.spatial_utils import window_grid, window_counts
        coords = np.array([[5.0, 5.0], [6.0, 6.0]])
        g = window_grid(coords, ["y", "x"], 20.0)
        np.testing.assert_allclose(window_counts(coords, [0, -1], 1, g)[0][0], [1])
        np.testing.assert_allclose(window_counts(coords, [0, -1], 1, g, include_other=True)[0][0], [1, 1])


class TestPopCodesFor(unittest.TestCase):
    """Attaching a labelling to a LOADED graph — the (valueName, label) join legacy used."""
    def _obs(self):
        import pandas as pd
        return pd.DataFrame({"valueName": ["B", "B", "T", "T"], "label": [10, 11, 10, 12]})

    def test_join_is_on_value_name_and_label(self):
        from cecelia.utils.spatial_utils import pop_codes_for
        # label 10 exists in BOTH segmentations with DIFFERENT codes — keying on label alone would
        # collide, which is why the join carries value_name.
        segs = [{"valueName": "B", "labels": [10, 11], "popCodes": [0, 0]},
                {"valueName": "T", "labels": [10], "popCodes": [1]}]
        codes, coverage = pop_codes_for(self._obs(), segs, 2)
        np.testing.assert_array_equal(codes, [0, 0, 1, -1])
        self.assertAlmostEqual(coverage, 0.75)      # T/12 is in the graph but outside the basis

    def test_out_of_range_codes_are_unassigned(self):
        from cecelia.utils.spatial_utils import pop_codes_for
        segs = [{"valueName": "B", "labels": [10], "popCodes": [5]}]     # code ≥ n_pops
        codes, coverage = pop_codes_for(self._obs(), segs, 2)
        np.testing.assert_array_equal(codes, [-1, -1, -1, -1])
        self.assertEqual(coverage, 0.0)


class TestGraphRoundTrip(unittest.TestCase):
    """Persist → load: identity, coords and obsp survive, and a missing graph fails loudly rather than
    silently falling back to an in-process rebuild. Needs anndata."""
    def test_save_load_round_trip(self):
        import os
        import tempfile
        import anndata as ad
        import pandas as pd
        from cecelia.utils.spatial_utils import save_graph, load_graph, graph_meta

        coords = np.array([[0.0, 0.0], [1.0, 0.0], [0.0, 1.0]])
        a = ad.AnnData(coords.astype(np.float32))
        a.obsm["spatial"] = coords
        a.obsp["spatial_connectivities"] = sp.csr_matrix(
            (np.ones(4), ([0, 1, 1, 2], [1, 0, 2, 1])), shape=(3, 3))
        obs = pd.DataFrame({"valueName": ["B", "B", "T"], "label": [7, 8, 9]})
        with tempfile.TemporaryDirectory() as td:
            p = os.path.join(td, "spatialGraph", "run1.h5ad")     # nested dir is created
            save_graph(a, obs, p, meta={"method": "delaunay", "radius": 30.0})
            self.assertTrue(os.path.isfile(p))
            b, obs_b = load_graph(p)
            self.assertEqual(list(obs_b["valueName"]), ["B", "B", "T"])
            self.assertEqual(list(obs_b["label"]), [7, 8, 9])
            self.assertEqual(b.obsp["spatial_connectivities"].nnz, 4)
            np.testing.assert_allclose(b.obsm["spatial"], coords)
            self.assertEqual(graph_meta(b)["method"], "delaunay")

    def test_missing_graph_raises(self):
        from cecelia.utils.spatial_utils import load_graph
        with self.assertRaises(FileNotFoundError):
            load_graph("/nonexistent/spatialGraph/nope.h5ad")


class TestPairwiseContactLogOdds(unittest.TestCase):
    def _clique(self, nodes):
        rows, cols = [], []
        for a in nodes:
            for b in nodes:
                if a < b:
                    rows += [a, b]; cols += [b, a]
        return rows, cols

    def test_two_cliques_associate_within_avoid_between(self):
        # two disjoint triangles: type 0 = {0,1,2}, type 1 = {3,4,5}, NO cross edges
        r0, c0 = self._clique([0, 1, 2])
        r1, c1 = self._clique([3, 4, 5])
        conn = sp.csr_matrix((np.ones(len(r0 + r1)), (r0 + r1, c0 + c1)), shape=(6, 6))
        codes = np.array([0, 0, 0, 1, 1, 1])
        obs, exp, lor, z, p = pairwise_contact_logodds(conn, codes, 2, n_permutations=0)
        # 3 within-type edges each, 0 cross-type
        self.assertEqual(obs[0, 0], 3); self.assertEqual(obs[1, 1], 3); self.assertEqual(obs[0, 1], 0)
        self.assertTrue(np.allclose(obs, obs.T))                    # symmetric
        # within-type association (>0), cross-type avoidance (<0)
        self.assertGreater(lor[0, 0], 0); self.assertGreater(lor[1, 1], 0)
        self.assertLess(lor[0, 1], 0)
        self.assertTrue(np.allclose(lor, lor.T))
        # n_permutations=0 → the test is skipped, not silently reported as non-significant
        self.assertTrue(np.all(np.isnan(z))); self.assertTrue(np.all(np.isnan(p)))

    def test_bipartite_associates_between(self):
        # complete bipartite: every edge is cross-type → positive off-diagonal, negative within
        rows, cols = [], []
        for a in (0, 1):
            for b in (2, 3):
                rows += [a, b]; cols += [b, a]
        conn = sp.csr_matrix((np.ones(len(rows)), (rows, cols)), shape=(4, 4))
        codes = np.array([0, 0, 1, 1])
        obs, exp, lor, _z, _p = pairwise_contact_logodds(conn, codes, 2, n_permutations=0)
        self.assertEqual(obs[0, 1], 4); self.assertEqual(obs[0, 0], 0)
        self.assertGreater(lor[0, 1], 0); self.assertLess(lor[0, 0], 0)


class TestContactPermutationTest(unittest.TestCase):
    """The label-permutation null (squidpy nhood_enrichment scheme): graph + label counts fixed, only
    the assignment shuffled. `n` is a parameter — these pin the semantics, not a particular n."""
    def _two_cliques(self, k=4):
        """Two disjoint k-cliques, the first all pop0 and the second all pop1 (perfect segregation).
        There are NO edges between the cliques, so a 0–1 contact can only arise if a permutation makes a
        clique non-monochromatic."""
        rows, cols = [], []
        for grp in (range(k), range(k, 2 * k)):
            for a in grp:
                for b in grp:
                    if a < b:
                        rows += [a, b]; cols += [b, a]
        conn = sp.csr_matrix((np.ones(len(rows)), (rows, cols)), shape=(2 * k, 2 * k))
        return conn, np.array([0] * k + [1] * k)

    def test_empirical_p_matches_the_exact_combinatorial_null(self):
        # GOLDEN VALUE for the null itself. With two 4-cliques and 4+4 labels, `observed[0,1] == 0`
        # is reproduced by a random relabelling exactly when BOTH cliques come out monochromatic:
        # 2 of the C(8,4)=70 assignments, i.e. p = 1/35 ≈ 0.0286. The empirical p must converge there —
        # this pins that we shuffle labels over nodes with the counts held fixed, which is the whole
        # definition of the test.
        conn, codes = self._two_cliques(4)
        _o, _e, _l, _z, p = pairwise_contact_logodds(conn, codes, 2, n_permutations=4000, random_state=1)
        self.assertAlmostEqual(p[0, 1], 1.0 / 35.0, delta=0.008)

    def test_perfect_segregation_is_significant(self):
        # 8+8 nodes: the same all-monochromatic coincidence now has probability 2/C(16,8) ≈ 1.6e-4, so no
        # permutation reproduces it and p sits at the floor 1/(n+1).
        conn, codes = self._two_cliques(8)
        _o, _e, _l, z, p = pairwise_contact_logodds(conn, codes, 2, n_permutations=500, random_state=1)
        # within-type contacts far above chance, cross-type far below
        self.assertGreater(z[0, 0], 3.0)
        self.assertLess(z[0, 1], -3.0)
        self.assertAlmostEqual(p[0, 1], 1.0 / 501.0, places=9)
        self.assertTrue(np.allclose(z, z.T))
        self.assertTrue(np.allclose(p, p.T))

    def test_p_is_never_zero_and_is_bounded(self):
        conn, codes = self._two_cliques()
        _o, _e, _l, _z, p = pairwise_contact_logodds(conn, codes, 2, n_permutations=50, random_state=2)
        finite = p[np.isfinite(p)]
        self.assertTrue(np.all(finite >= 1.0 / 51.0)) and self.assertTrue(np.all(finite <= 1.0))

    def test_random_labelling_is_not_significant(self):
        # one big clique, labels assigned at random → no spatial structure to find
        nodes = list(range(12))
        rows, cols = [], []
        for a in nodes:
            for b in nodes:
                if a < b:
                    rows += [a, b]; cols += [b, a]
        conn = sp.csr_matrix((np.ones(len(rows)), (rows, cols)), shape=(12, 12))
        codes = np.array([0, 1] * 6)
        _o, _e, _l, z, p = pairwise_contact_logodds(conn, codes, 2, n_permutations=500, random_state=3)
        # in a clique EVERY labelling gives identical counts → null has zero variance → z undefined, p=1
        self.assertTrue(np.all(np.isnan(z)))
        self.assertTrue(np.allclose(p, 1.0))

    def test_seed_is_reproducible(self):
        conn, codes = self._two_cliques()
        a = pairwise_contact_logodds(conn, codes, 2, n_permutations=100, random_state=7)[3]
        b = pairwise_contact_logodds(conn, codes, 2, n_permutations=100, random_state=7)[3]
        np.testing.assert_allclose(a, b)

    def test_shuffle_stays_within_timepoint(self):
        # two frames, each an isolated pair; frame 0 is all pop0, frame 1 all pop1. A WITHIN-frame
        # shuffle can never produce a 0–1 contact, so the observed 0 cross-contacts is exactly the null.
        rows = [0, 1, 2, 3]; cols = [1, 0, 3, 2]
        conn = sp.csr_matrix((np.ones(4), (rows, cols)), shape=(4, 4))
        codes = np.array([0, 0, 1, 1])
        times = np.array([0, 0, 1, 1])
        _o, _e, _l, _z, p = pairwise_contact_logodds(conn, codes, 2, n_permutations=200,
                                                     random_state=4, times=times)
        self.assertAlmostEqual(p[0, 1], 1.0, places=9)   # nothing to detect once frames are respected
        # …whereas a GLOBAL shuffle mixes the frames and calls the same data significant
        _o2, _e2, _l2, _z2, p2 = pairwise_contact_logodds(conn, codes, 2, n_permutations=200,
                                                          random_state=4, times=None)
        self.assertLess(p2[0, 1], 0.5)

    def test_unassigned_nodes_excluded_from_pairs_but_kept_in_graph(self):
        # a chain 0-1-2 where node 1 is UNASSIGNED: there is then no 0–2 contact (they are not adjacent)
        # and node 1's edges contribute to no pair, so observed is all-zero.
        conn = sp.csr_matrix((np.ones(4), ([0, 1, 1, 2], [1, 0, 2, 1])), shape=(3, 3))
        codes = np.array([0, -1, 1])
        obs, _e, _l, _z, _p = pairwise_contact_logodds(conn, codes, 2, n_permutations=0)
        self.assertTrue(np.allclose(obs, 0.0))


class TestConditionalNull(unittest.TestCase):
    """`shuffle_codes`: labels shuffled only among the named populations, every other node fixed — the
    random-labelling test (e.g. CD69+ vs CD69− among T cells, target cells held in place)."""
    def _star(self):
        # node 8 = the target (code 2, fixed), adjacent to nodes 0 and 1 only. Nodes 0–7 are T cells:
        # 0–3 CD69+ (code 0), 4–7 CD69− (code 1) — so both of the target's neighbours are CD69+.
        conn = sp.csr_matrix((np.ones(4), ([0, 8, 1, 8], [8, 0, 8, 1])), shape=(9, 9))
        return conn, np.array([0, 0, 0, 0, 1, 1, 1, 1, 2])

    def test_empirical_p_matches_the_exact_hypergeometric_null(self):
        # GOLDEN VALUE. The target's 2 neighbours are a random 2 of the 8 T cells, so the CD69+–target
        # count is hypergeometric(8, 4, 2): P(0) = P(2) = C(4,2)/C(8,2) = 6/28, mean 1. Observed 2 →
        # two-sided p = P(|X−1| ≥ 1) = 12/28 ≈ 0.4286; expected = the null mean = 1.
        conn, codes = self._star()
        obs, exp, lor, _z, p = pairwise_contact_logodds(conn, codes, 3, n_permutations=4000,
                                                        random_state=1, shuffle_codes=[0, 1])
        self.assertEqual(obs[0, 2], 2)
        self.assertAlmostEqual(exp[0, 2], 1.0, delta=0.05)
        self.assertAlmostEqual(p[0, 2], 12.0 / 28.0, delta=0.03)
        self.assertAlmostEqual(lor[0, 2], np.log(2.5 / (exp[0, 2] + 0.5)), places=9)

    def test_fixed_population_never_moves(self):
        # a global shuffle moves the target too, so target–target and the CODEX expected change; with the
        # target fixed its pair count is constant across the null → z undefined, p = 1
        conn, codes = self._star()
        _o, _e, _l, z, p = pairwise_contact_logodds(conn, codes, 3, n_permutations=200,
                                                    random_state=2, shuffle_codes=[0, 1])
        self.assertTrue(np.isnan(z[2, 2]))
        self.assertAlmostEqual(p[2, 2], 1.0)

    def test_zoned_target_is_not_an_association_under_the_conditional_null(self):
        # Zoning: the target sits in a T-cell-rich patch, so under the GLOBAL null (target shuffled out
        # into the empty area) target–T contacts look enriched. CD69 is random among T cells, so the
        # conditional null must NOT call CD69+–target significant even though the global one does.
        rng = np.random.default_rng(0)
        n_t, n_far = 40, 40                          # 40 T cells in the patch, 40 unrelated far cells
        tgt = n_t + n_far                            # one target, adjacent to every patch T cell
        rows = list(range(n_t)) + [tgt] * n_t
        cols = [tgt] * n_t + list(range(n_t))
        # far cells form a chain among themselves so they are in the graph but never touch the target
        for a in range(n_t, n_t + n_far - 1):
            rows += [a, a + 1]; cols += [a + 1, a]
        conn = sp.csr_matrix((np.ones(len(rows)), (rows, cols)), shape=(tgt + 1, tgt + 1))
        codes = np.empty(tgt + 1, dtype=np.int64)
        codes[:n_t] = rng.permutation([0] * 20 + [1] * 20)     # CD69± random within the patch
        codes[n_t:tgt] = 3                                      # far cells: a 4th population
        codes[tgt] = 2
        _o, _e, _l, _z, p_glob = pairwise_contact_logodds(conn, codes, 4, n_permutations=500, random_state=3)
        _o, _e, lor, _z, p_cond = pairwise_contact_logodds(conn, codes, 4, n_permutations=500,
                                                           random_state=3, shuffle_codes=[0, 1])
        self.assertLess(p_glob[0, 2], 0.05)
        self.assertGreater(p_cond[0, 2], 0.5)                   # all 20 CD69+ touch it either way
        self.assertAlmostEqual(lor[0, 2], 0.0, places=6)

    def test_effect_size_needs_no_permutations(self):
        # the expected count is the EXACT permutation mean, so the descriptive fast path still works
        conn, codes = self._star()
        _o, exp, _l, z, _p = pairwise_contact_logodds(conn, codes, 3, n_permutations=0, shuffle_codes=[0, 1])
        self.assertAlmostEqual(exp[0, 2], 1.0, places=12)
        self.assertTrue(np.all(np.isnan(z)))


class TestPermutationExpected(unittest.TestCase):
    """`_permutation_expected` is the exact mean of `_contact_counts` over the permutation group —
    checked against brute-force enumeration of every distinct relabelling."""
    def _brute(self, row, col, codes, n_pops, groups):
        from itertools import permutations
        from cecelia.utils.spatial_utils import _contact_counts
        acc, n = np.zeros((n_pops, n_pops)), 0
        perms = [set(permutations(codes[g])) for g in groups]
        from itertools import product
        for combo in product(*perms):
            lab = codes.copy()
            for g, pg in zip(groups, combo):
                lab[g] = pg
            acc += _contact_counts(row, col, lab, n_pops); n += 1
        return acc / n

    def test_matches_enumeration(self):
        from cecelia.utils.spatial_utils import _permutation_expected
        rng = np.random.default_rng(5)
        n = 9
        a = sp.triu(sp.random(n, n, density=0.5, random_state=5), k=1).tocoo()
        row, col = a.row, a.col
        codes = rng.integers(-1, 3, size=n)                      # includes UNASSIGNED nodes
        assigned = np.where(codes >= 0)[0]
        for groups in ([assigned],                               # global shuffle
                       [assigned[codes[assigned] < 2]],          # conditional: pop 2 fixed
                       [assigned[:3], assigned[3:]]):            # two frames
            np.testing.assert_allclose(_permutation_expected(row, col, codes, 3, groups),
                                       self._brute(row, col, codes, 3, groups), atol=1e-12)


class TestMeshUtils(unittest.TestCase):
    def _vol(self):
        v = np.zeros((6, 6, 20), dtype=np.int32)
        v[1:5, 1:5, 0:5] = 1        # cube A
        v[1:5, 1:5, 10:15] = 2      # cube far from A
        v[1:5, 1:5, 5:9] = 3        # cube adjacent to A
        return v

    def test_build_and_nearest_surface(self):
        from cecelia.utils.mesh_utils import build_label_meshes, nearest_surface
        meshes = build_label_meshes(self._vol(), [1, 2, 3], [1.0, 1.0, 1.0], min_voxels=8)
        self.assertEqual(sorted(meshes), [1, 2, 3])
        # nearest B to A is the adjacent cube 3, ~0 µm
        d, nb = nearest_surface({1: meshes[1]}, {2: meshes[2], 3: meshes[3]})[1]
        self.assertEqual(nb, 3)
        self.assertLess(d, 1.0)
        # only the far cube → ~5 µm gap
        self.assertAlmostEqual(nearest_surface({1: meshes[1]}, {2: meshes[2]})[1][0], 5.0, delta=1.0)

    def test_nearest_surface_per_target(self):
        # one result per target, each searched only among its own B (#1734): the far cube 2 is its
        # target's nearest even though cube 3 (the other target) is closer to A
        from cecelia.utils.mesh_utils import build_label_meshes, nearest_surface_per_target
        meshes = build_label_meshes(self._vol(), [1, 2, 3], [1.0, 1.0, 1.0], min_voxels=8)
        out = nearest_surface_per_target({1: meshes[1]}, {2: meshes[2], 3: meshes[3]},
                                         [("far", {2}), ("near", {3}), ("both", {2, 3}), ("none", {9})])
        self.assertEqual(out["far"][1][1], 2)
        self.assertAlmostEqual(out["far"][1][0], 5.0, delta=1.0)
        self.assertEqual(out["near"][1][1], 3)
        self.assertLess(out["near"][1][0], 1.0)
        self.assertEqual(out["both"][1][1], 3)                  # pooled = nearest of any
        self.assertEqual(out["none"][1], (float("inf"), None))  # a target with no meshes

    def test_contacts_within_one_segmentation_leave_the_cell_itself_out(self):
        # #3440: every cell against every cell of the same label image; its own surface is never the nearest
        from cecelia.utils.mesh_utils import build_label_meshes, nearest_surface, nearest_surface_per_target
        v = np.zeros((6, 6, 90), dtype=np.int32)
        for lab, x in ((1, 0), (2, 5), (3, 14), (4, 40)):           # gaps of about 0, 4 and 21 µm
            v[1:5, 1:5, x:x + 5] = lab
        v[1:5, 1:5, 85:88] = 5                                      # 40 µm from the rest
        meshes = build_label_meshes(v, [1, 2, 3, 4, 5], [1.0, 1.0, 1.0], min_voxels=8)
        got = nearest_surface(meshes, meshes, same_labels=True)
        for lab, m in meshes.items():
            # by definition: the smallest vertex-to-vertex distance to any other cell
            want = min((float(np.linalg.norm(m.vertices[:, None] - o.vertices[None], axis=2).min()), b)
                       for b, o in meshes.items() if b != lab)
            self.assertEqual(got[lab][1], want[1])
            self.assertAlmostEqual(got[lab][0], want[0], places=5)
        # alone in its target: no contact partner, not itself at 0
        out = nearest_surface_per_target({1: meshes[1]}, meshes, [("own", {1}), ("pair", {1, 3})], same_labels=True)
        self.assertEqual(out["own"][1], (float("inf"), None))
        self.assertEqual(out["pair"][1][1], 3)
        # in two segmentations the same number is two cells
        self.assertEqual(nearest_surface({1: meshes[1]}, meshes)[1], (0.0, 1))

    def test_empty_b(self):
        from cecelia.utils.mesh_utils import build_label_meshes, nearest_surface
        meshes = build_label_meshes(self._vol(), [1], [1.0, 1.0, 1.0], min_voxels=8)
        self.assertEqual(nearest_surface({1: meshes[1]}, {})[1], (float("inf"), None))

    def test_mesh_aggregates(self):
        from cecelia.utils.mesh_utils import build_label_meshes, mesh_aggregates
        # labels 1 & 3 are adjacent (one aggregate); label 2 is far (alone)
        meshes = build_label_meshes(self._vol(), [1, 2, 3], [1.0, 1.0, 1.0], min_voxels=8)
        # 1 & 3 are face-adjacent (surface dist ~0); 2 sits ~1µm from 3. max_dist=0.5 links only 1–3.
        agg = mesh_aggregates(meshes, max_dist=0.5, min_cells=2)
        self.assertEqual(agg[1], agg[3])          # 1 & 3 in the same aggregate
        self.assertNotEqual(agg[1], 0)            # and it's a real aggregate
        self.assertEqual(agg[2], 0)               # 2 not close enough → not aggregated (min_cells=2)


class TestMeshUtils2D(unittest.TestCase):
    """2D label images: a cell's surface is its outline (mesh_utils.Outline). Expected distances come
    from the geometry — two squares whose facing pixel edges are `g` pixels apart are `g` µm apart at
    1 µm/px, as the 3D cubes in TestMeshUtils are."""

    def _img(self):
        v = np.zeros((6, 20), dtype=np.int32)
        v[1:5, 0:5] = 1        # A: cols 0–4, right edge at x = 4.5
        v[1:5, 10:15] = 2      # far: left edge at x = 9.5 → 5 px gap
        v[1:5, 5:9] = 3        # adjacent to A (shares the x = 4.5 edge)
        return v

    def test_outline_distances(self):
        from cecelia.utils.mesh_utils import build_label_meshes, nearest_surface
        meshes = build_label_meshes(self._img(), [1, 2, 3], [1.0, 1.0])
        self.assertEqual(sorted(meshes), [1, 2, 3])
        d, nb = nearest_surface({1: meshes[1]}, {2: meshes[2], 3: meshes[3]})[1]
        self.assertEqual(nb, 3)
        self.assertAlmostEqual(d, 0.0, places=6)
        self.assertAlmostEqual(nearest_surface({1: meshes[1]}, {2: meshes[2]})[1][0], 5.0, places=6)

    def test_builds_only_the_requested_labels(self):
        # docstring: `labels` are the label ids to build — a label present in the image but not
        # asked for (2 here) gets no surface, in 2D and in 3D
        from cecelia.utils.mesh_utils import build_label_meshes
        self.assertEqual(sorted(build_label_meshes(self._img(), [1, 3], [1.0, 1.0])), [1, 3])
        v = np.zeros((4, 4, 16), dtype=np.int32)
        v[1:3, 1:3, 0:3], v[1:3, 1:3, 6:9], v[1:3, 1:3, 12:15] = 1, 2, 3
        self.assertEqual(sorted(build_label_meshes(v, [1, 3], [1.0] * 3)), [1, 3])

    def test_origin_and_scale_place_the_surface(self):
        """Docstring: vertices are offset by the submask origin plus `origin` (where a crop sits in the
        larger image), THEN scaled. The surface runs along voxel faces, half a voxel out from the
        outermost voxel centres."""
        from cecelia.utils.mesh_utils import build_label_meshes
        # 2D: rows 1–4, cols 0–4 → edges rows 0.5..4.5, cols -0.5..4.5; crop at (10, 20)
        m = build_label_meshes(self._img(), [1], [1.0, 1.0], origin=(10, 20))[1]
        np.testing.assert_allclose(m.vertices.min(axis=0), [10.5, 19.5])
        np.testing.assert_allclose(m.vertices.max(axis=0), [14.5, 24.5])
        # 3D: a 2x2x2 cube (exactly the 8-voxel floor, so it is kept) at z 1–2, y 1–2, x 3–4,
        # crop at (5, 0, 0), 2 µm along z → faces z (5.5..7.5)*2, y 0.5..2.5, x 2.5..4.5
        v = np.zeros((4, 4, 6), dtype=np.int32)
        v[1:3, 1:3, 3:5] = 1
        m = build_label_meshes(v, [1], [2.0, 1.0, 1.0], origin=(5, 0, 0))[1]
        np.testing.assert_allclose(m.bounds, [[11.0, 0.5, 2.5], [15.0, 2.5, 4.5]])

    def test_scale_is_per_axis(self):
        # 0.5 µm/px along x, 3 µm/px along y: the 5 px gap runs along x → 2.5 µm
        from cecelia.utils.mesh_utils import build_label_meshes, nearest_surface
        meshes = build_label_meshes(self._img(), [1, 2], [3.0, 0.5])
        self.assertAlmostEqual(nearest_surface({1: meshes[1]}, {2: meshes[2]})[1][0], 2.5, places=6)

    def test_scale_takes_the_last_two_of_zyx(self):
        # a 2D label set on a Z stack gets [sz, sy, sx]; z must not be read as y
        from cecelia.utils.mesh_utils import build_label_meshes, nearest_surface
        v = np.zeros((20, 6), dtype=np.int32)
        v[0:5, 1:5] = 1
        v[10:15, 1:5] = 2       # 5 px gap along y
        meshes = build_label_meshes(v, [1, 2], [7.0, 2.0, 1.0])
        self.assertAlmostEqual(nearest_surface({1: meshes[1]}, {2: meshes[2]})[1][0], 10.0, places=6)

    def test_single_pixel_object_is_kept(self):
        # a speck of one pixel has an outline; 3D keeps its 8-voxel floor
        from cecelia.utils.mesh_utils import build_label_meshes, nearest_surface
        v = np.zeros((10, 10), dtype=np.int32)
        v[5, 2] = 1                # edge at x = 2.5
        v[2:8, 6:9] = 2            # edge at x = 5.5 → 3 px gap
        meshes = build_label_meshes(v, [1, 2], [1.0, 1.0])
        self.assertIn(1, meshes)
        self.assertAlmostEqual(nearest_surface({1: meshes[1]}, {2: meshes[2]})[1][0], 3.0, places=6)

    def test_nearest_surface_not_nearest_centre(self):
        """The case the surface route exists for: a speck beside a large nucleus' edge is nearer to
        that nucleus' SURFACE, though a small nucleus' CENTRE is nearer than the large one's."""
        from cecelia.utils.mesh_utils import build_label_meshes, nearest_surface
        v = np.zeros((40, 60), dtype=np.int32)
        v[0:40, 0:30] = 1          # large nucleus, edge at x = 29.5, centre x = 14.5
        v[20, 31] = 9              # speck: 1 px from the large edge (x = 30.5 → 29.5)
        v[19:22, 37:40] = 2        # small nucleus, edge at x = 36.5 (6 px), centre x = 38
        meshes = build_label_meshes(v, [1, 2, 9], [1.0, 1.0])
        d, nb = nearest_surface({9: meshes[9]}, {1: meshes[1], 2: meshes[2]})[9]
        self.assertEqual(nb, 1)
        self.assertAlmostEqual(d, 1.0, places=6)

    def test_speck_inside_a_nucleus_is_placed_on_it(self):
        """A speck lying INSIDE nucleus 1 (another segmentation), nearer to nucleus 2's outline than to
        its own host's: it belongs to its host, at distance 0."""
        from cecelia.utils.mesh_utils import build_label_meshes, nearest_surface_per_target
        nuc = np.zeros((20, 40), dtype=np.int32)
        nuc[0:20, 0:20] = 1        # host, right edge at x = 19.5
        nuc[0:20, 21:40] = 2       # neighbour, left edge at x = 20.5
        spc = np.zeros_like(nuc)
        spc[10, 18:20] = 7         # inside 1, its outline ON 1's edge (x = 19.5), 1 px from 2's
        spc[2, 5] = 8              # deep inside 1, 14 px from its edge
        a, b = build_label_meshes(spc, [7, 8], [1.0, 1.0]), build_label_meshes(nuc, [1, 2], [1.0, 1.0])
        out = nearest_surface_per_target(a, b, [("nuc", {1, 2}), ("n2", {2})], a_vol=spc, b_vol=nuc)
        self.assertEqual(out["nuc"][7], (0.0, 1))
        self.assertEqual(out["nuc"][8], (0.0, 1))
        # a target the speck is not inside keeps its surface distance: 8's outline (x = 5.5) to 2's
        # edge (x = 20.5)
        self.assertEqual(out["n2"][8][1], 2)
        self.assertAlmostEqual(out["n2"][8][0], 15.0, places=6)

    def test_overlap_takes_the_larger_share(self):
        from cecelia.utils.mesh_utils import overlap_hosts
        b = np.zeros((4, 10), dtype=np.int32)
        b[:, 0:5], b[:, 5:10] = 1, 2
        a = np.zeros_like(b)
        a[1, 3:9] = 5              # 2 px on B1, 4 px on B2
        self.assertEqual(overlap_hosts(a, [5], b, {1, 2}), {5: 2})
        self.assertEqual(overlap_hosts(a, [5], b, {1}), {5: 1})     # only B1 is a target
        self.assertEqual(overlap_hosts(a, [5], b, {9}), {})
        a[:] = 0
        a[1, 1:7] = 5              # 4 px on B1, 2 px on B2: the lower label has the larger share
        self.assertEqual(overlap_hosts(a, [5], b, {1, 2}), {5: 1})
        a[:] = 0
        a[1, 2:8] = 5              # 3 px each: a tie goes to the lower label
        self.assertEqual(overlap_hosts(a, [5], b, {1, 2}), {5: 1})

    def test_every_surface_in_range(self):
        """One cell among five: two within the distance, one exactly on it, one beyond, one it overlaps."""
        from cecelia.utils.mesh_utils import build_label_meshes, nearest_surface_per_target, surfaces_in_range
        b = np.zeros((40, 40), dtype=np.int32)
        b[18:22, 24:28] = 1        # 2 px right of the cell
        b[12:15, 18:22] = 2        # 3 px above it
        b[26:30, 18:22] = 3        # 4 px below it
        b[18:22, 8:12] = 4         # 6 px left
        b[21:23, 20:22] = 5        # shares two of its pixels
        a = np.zeros_like(b)
        a[18:22, 18:22] = 7
        ma, mb = build_label_meshes(a, [7], [1.0, 1.0]), build_label_meshes(b, range(1, 6), [1.0, 1.0])

        def within(d, vols=True):
            kw = dict(a_vol=a, b_vol=b) if vols else {}
            near = nearest_surface_per_target(ma, mb, [("b", set(mb))], **kw)["b"]
            return {bl for al, bl in surfaces_in_range(ma, mb, near, d, **kw)}
        self.assertEqual(within(4.0), {1, 2, 3, 5})
        self.assertEqual(within(3.5), {1, 2, 5})
        self.assertEqual(within(0.0), {5})          # overlap is contact whatever the outlines' distance
        self.assertEqual(within(100.0), {1, 2, 3, 4, 5})

    def test_everything_inside_a_cell_is_in_range(self):
        """Two cells deep inside another, 4 px from its outline: both are in contact, not only the larger."""
        from cecelia.utils.mesh_utils import build_label_meshes, nearest_surface_per_target, surfaces_in_range
        a, b = np.zeros((20, 20), dtype=np.int32), np.zeros((20, 20), dtype=np.int32)
        a[1:19, 1:19] = 7
        b[5:9, 5:9], b[12:15, 12:15] = 1, 2
        ma, mb = build_label_meshes(a, [7], [1.0, 1.0]), build_label_meshes(b, [1, 2], [1.0, 1.0])
        near = nearest_surface_per_target(ma, mb, [("b", {1, 2})], a_vol=a, b_vol=b)["b"]
        self.assertEqual(surfaces_in_range(ma, mb, near, 1.0, a_vol=a, b_vol=b), {(7, 1), (7, 2)})

    def test_surface_in_range_leaves_the_cell_itself_out(self):
        from cecelia.utils.mesh_utils import build_label_meshes, nearest_surface_per_target, surfaces_in_range
        v = np.zeros((10, 30), dtype=np.int32)
        v[2:6, 0:4], v[2:6, 6:10] = 1, 2
        m = build_label_meshes(v, [1, 2], [1.0, 1.0])
        near = nearest_surface_per_target(m, m, [("b", {1, 2})], same_labels=True)["b"]
        self.assertEqual(surfaces_in_range(m, m, near, 3.0, same_labels=True), {(1, 2), (2, 1)})

    def test_overlap_host_for_label_one(self):
        """Label 1 is a cell like any other, on either side: an A cell 1 lying wholly inside B cell 2
        is hosted by 2, one inside B cell 1 by 1 (docstring: the B covering most of its voxels)."""
        from cecelia.utils.mesh_utils import overlap_hosts
        b = np.zeros((4, 10), dtype=np.int32)
        b[:, 0:5], b[:, 5:10] = 1, 2
        a = np.zeros_like(b)
        a[1:3, 6:9] = 1            # inside B2
        a[1:3, 1:3] = 4            # inside B1
        out = overlap_hosts(a, [1, 4], b, [1, 2])
        self.assertEqual(out, {1: 2, 4: 1})
        # labels are integer ids, keys and values alike (they become contact_id)
        for k, v in out.items():
            self.assertIsInstance(k, int)
            self.assertIsInstance(v, int)

    def test_outline_extents_and_centre(self):
        # a 4 x 5 px block at rows 1–4, cols 0–4: its outline runs along the pixel edges, so it spans
        # 4 px x 5 px and is centred on the block's centre
        from cecelia.utils.mesh_utils import build_label_meshes
        m = build_label_meshes(self._img(), [1], [2.0, 1.0])[1]
        np.testing.assert_allclose(m.extents, [8.0, 5.0])
        np.testing.assert_allclose(m.centroid, [5.0, 2.0])

    def test_overlap_skips_a_b_cell_too_small_to_mesh(self):
        """3D: a B cell under the 8-voxel floor has no surface, so an A cell overlapping it is not
        placed on it — it takes the nearest B that has one, as a nearby A cell would."""
        from cecelia.utils.mesh_utils import build_label_meshes, nearest_surface_per_target
        b = np.zeros((6, 6, 20), dtype=np.int32)
        b[2, 2, 2] = 3                      # one voxel: no mesh
        b[1:5, 1:5, 10:15] = 4              # a real cell
        a = np.zeros_like(b)
        a[1:5, 1:5, 0:5] = 1                # overlaps 3
        am, bm = build_label_meshes(a, [1], [1.0] * 3), build_label_meshes(b, [3, 4], [1.0] * 3)
        self.assertNotIn(3, bm)
        out = nearest_surface_per_target(am, bm, [("t", {3, 4})], a_vol=a, b_vol=b)["t"]
        self.assertEqual(out[1][1], 4)

    def test_aggregates_and_enclosure_on_2d(self):
        from cecelia.utils import mesh_utils
        meshes = mesh_utils.build_label_meshes(self._img(), [1, 2, 3], [1.0, 1.0])
        agg = mesh_utils.mesh_aggregates(meshes, max_dist=0.5, min_cells=2)
        self.assertEqual(agg[1], agg[3])
        self.assertNotEqual(agg[1], 0)
        self.assertEqual(agg[2], 0)
        # a speck inside a ring of host pixels is fully enclosed
        v = np.zeros((9, 9), dtype=np.int32)
        v[1:8, 1:8] = 7
        v[4, 4] = 1
        enc, held = mesh_utils.enclosure_per_target(v, {1}, v, [("host", {7})])["host"]
        self.assertAlmostEqual(enc[1], 1.0)


class TestBlockDiagonalGraph(unittest.TestCase):
    """Per-timepoint (behaviour-region) graph: edges must never cross timepoints, even when frames
    are interleaved in row order (exercises the inverse-permutation scatter-back). Needs squidpy."""
    def test_no_cross_timepoint_edges_contiguous(self):
        from cecelia.utils.spatial_utils import build_block_diagonal_graph
        coords = np.array([[0., 0.], [1., 0.], [0., 1.],          # t=0 triangle
                           [0.1, 0.1], [1.1, 0.0], [0.0, 1.1]])   # t=1 triangle, spatially overlapping
        times = np.array([0, 0, 0, 1, 1, 1])
        conn = build_block_diagonal_graph(coords, times, method="delaunay", radius=100.0).tocoo()
        self.assertGreater(conn.nnz, 0)                            # within-frame edges exist
        for i, j in zip(conn.row, conn.col):
            self.assertEqual(times[i], times[j])                  # none cross a timepoint

    def test_interleaved_row_order_preserved(self):
        from cecelia.utils.spatial_utils import build_block_diagonal_graph
        # rows alternate t=0 (near origin) / t=1 (near (5,5)); result must stay in ORIGINAL order
        coords = np.array([[0., 0.], [5., 5.], [0.1, 0.], [5.1, 5.], [0., 0.2], [5., 5.2]])
        times = np.array([0, 1, 0, 1, 0, 1])
        conn = build_block_diagonal_graph(coords, times, method="delaunay", radius=100.0).tocoo()
        self.assertGreater(conn.nnz, 0)
        for i, j in zip(conn.row, conn.col):
            self.assertEqual(times[i], times[j])                  # 0/2/4 link only to each other, 1/3/5 likewise


class TestPooledImageGraphPerFrame(unittest.TestCase):
    """The persisted neighbour graph is per frame BY DEFAULT: on a real tracked timecourse, no edge links
    two frames unless pooling is asked for. Needs squidpy + the committed KDIeEm fixture."""
    _ROOT = os.environ.get("CECELIA_TEST_DATA") or os.path.normpath(
        os.path.join(os.path.dirname(__file__), "..", "..", "..", "test-data", "projects"))
    _B = os.path.join(_ROOT, "testpr", "1", "KDIeEm", "labelProps", "B.h5ad")

    def _edges_by_frame(self, **kw):
        from cecelia.utils.label_props_utils import LabelPropsView
        from cecelia.utils.spatial_utils import build_pooled_image_graph
        if not os.path.isfile(self._B):
            self.skipTest("KDIeEm fixture missing")
        segs = [{"valueName": "B", "propsPath": self._B, "labels": None}]
        adata, obs = build_pooled_image_graph(segs, [1.0, 1.0, 1.0], method="delaunay", radius=30.0, **kw)
        view = LabelPropsView(self._B).only_centroid_cols()
        d = view.as_df(); tcol = view.temporal_columns()[0]; view.close()
        t_of = dict(zip(d["label"].to_numpy(), d[tcol].to_numpy()))
        t = np.array([t_of[lb] for lb in obs["label"].to_numpy()])
        conn = adata.obsp["spatial_connectivities"].tocoo()
        self.assertGreater(conn.nnz, 0)
        return t[conn.row] == t[conn.col]

    def test_default_graph_has_no_cross_frame_edges(self):
        self.assertTrue(self._edges_by_frame().all())

    def test_pooling_is_opt_in_and_does_cross_frames(self):
        self.assertFalse(self._edges_by_frame(per_timepoint=False).all())

    def test_pooled_graph_recovers_each_nodes_frame(self):
        """graph_node_times reads a pooled graph's frames back from the cell table, and scoring within
        them stops a cell matching itself one frame later (SPATIAL_PATTERN_PLAN Decision 4)."""
        from cecelia.utils.label_props_utils import LabelPropsView
        from cecelia.utils.spatial_pattern_utils import pattern_test
        from cecelia.utils.spatial_utils import build_pooled_image_graph, graph_node_times
        if not os.path.isfile(self._B):
            self.skipTest("KDIeEm fixture missing")
        segs = [{"valueName": "B", "propsPath": self._B, "labels": None}]
        adata, obs = build_pooled_image_graph(segs, [1.0, 1.0, 1.0], per_timepoint=False)
        self.assertNotIn("_t", obs.columns)
        t = graph_node_times(obs, {"B": self._B})
        view = LabelPropsView(self._B).only_centroid_cols()
        d = view.as_df(); tcol = view.temporal_columns()[0]; view.close()
        t_of = dict(zip(d["label"].to_numpy(), d[tcol].to_numpy()))
        np.testing.assert_array_equal(t, [t_of[lb] for lb in obs["label"].to_numpy()])
        self.assertIsNone(graph_node_times(obs, {}))              # no table → no frames, not zeros
        coords = adata.obsm["spatial"]
        mask = np.zeros(len(obs), bool); mask[::3] = True
        pooled = pattern_test(coords, mask, times=None, n_permutations=0)
        framed = pattern_test(coords, mask, times=t, n_permutations=0)
        self.assertGreater(framed["nnObserved"], pooled["nnObserved"])


class TestGraphRadiusIsMicrons(unittest.TestCase):
    """The neighbour graph's prune radius is µm: on a calibrated image (0.5 × 0.5 × 2 µm) no edge is longer
    than the radius in µm, worked out here from the raw pixel centroids, and the graph differs from the one
    built in pixels — so a dropped conversion fails instead of passing on 1 µm/px. Needs squidpy."""
    RADIUS = 30.0

    def _build(self, fx, sizes_zyx, labels):
        from cecelia.utils.spatial_utils import build_pooled_image_graph
        segs = [{"valueName": fx.value_name, "propsPath": fx.table, "labels": labels}]
        adata, obs = build_pooled_image_graph(segs, sizes_zyx, method="delaunay", radius=self.RADIUS)
        conn = adata.obsp["spatial_connectivities"].tocoo()
        lab = obs["label"].to_numpy()
        return {tuple(sorted((int(lab[i]), int(lab[j])))) for i, j in zip(conn.row, conn.col)}

    def test_prune_radius_is_in_microns(self):
        from cecelia.tests.fixture_registry import fixture_for
        from cecelia.utils.label_props_utils import LabelPropsView
        fx = fixture_for("cells", "movie", "calibrated")
        sizes = [float(fx.meta[k]) for k in ("PhysicalSizeZ", "PhysicalSizeY", "PhysicalSizeX")]
        self.assertNotEqual(sizes, [1.0, 1.0, 1.0])
        view = LabelPropsView(fx.table).only_centroid_cols()
        d = view.as_df(); view.close()
        d = d[d["centroid_t"] < 3]                                  # three frames: enough edges, quick
        labels = d["label"].astype(int).tolist()
        um = {int(r.label): np.array([r.centroid_x * sizes[2], r.centroid_y * sizes[1], r.centroid_z * sizes[0]])
              for r in d.itertuples()}
        edges = self._build(fx, sizes, labels)
        self.assertGreater(len(edges), 0)
        self.assertLessEqual(max(np.linalg.norm(um[a] - um[b]) for a, b in edges), self.RADIUS + 1e-6)
        self.assertNotEqual(edges, self._build(fx, [1.0, 1.0, 1.0], labels))


class TestWindowGraphIsMicrons(unittest.TestCase):
    """A fixed-window graph places each cell on a tile of S/2 µm: worked out here from the raw pixel
    centroids × the image's µm per pixel, so a dropped conversion fails. No edges; frames kept."""

    def test_cells_sit_on_micron_tiles(self):
        from cecelia.tests.fixture_registry import fixture_for
        from cecelia.utils.label_props_utils import LabelPropsView
        from cecelia.utils.spatial_utils import build_pooled_image_graph, graph_window_grid, window_tiles
        fx = fixture_for("cells", "movie", "calibrated")
        sizes = [float(fx.meta[k]) for k in ("PhysicalSizeZ", "PhysicalSizeY", "PhysicalSizeX")]
        view = LabelPropsView(fx.table).only_centroid_cols()
        d = view.as_df(); view.close()
        d = d[d["centroid_t"] < 3]
        segs = [{"valueName": fx.value_name, "propsPath": fx.table, "labels": d["label"].astype(int).tolist()}]
        adata, obs = build_pooled_image_graph(segs, sizes, method="windows", window_size=20.0,
                                              per_timepoint=False)
        grid = graph_window_grid(adata)
        self.assertEqual(grid["tile"], 10.0)
        self.assertEqual(adata.obsp["spatial_connectivities"].nnz, 0)
        self.assertIn("_t", obs.columns)                 # kept even with per_timepoint off
        um = {int(r.label): {"x": r.centroid_x * sizes[2], "y": r.centroid_y * sizes[1],
                             "z": r.centroid_z * sizes[0]} for r in d.itertuples()}
        shape = grid["gridShape"]
        got = window_tiles(adata.obsm["spatial"], grid)
        for lab, tile in zip(obs["label"].astype(int), got):
            idx = [min(int(um[lab][ax] // 10.0), n - 1) for ax, n in zip(grid["gridAxes"], shape)]
            self.assertEqual(int(tile), int(np.ravel_multi_index(tuple(idx), tuple(shape))))


class TestEffectiveTypes(unittest.TestCase):
    """Hill number of order 1 = exp(Shannon entropy) (Hill 1973, DOI 10.2307/1934352)."""

    def test_equal_shares_give_the_number_of_types(self):
        from cecelia.utils.spatial_utils import effective_types
        np.testing.assert_allclose(effective_types(np.array([[1, 1, 1, 1], [2, 2, 0, 0]])), [4.0, 2.0], rtol=1e-6)

    def test_uneven_shares_follow_the_definition(self):
        from cecelia.utils.spatial_utils import effective_types
        # shares 1/2, 1/4, 1/4 → H = 1.5 ln 2 → exp(H) = 2 ** 1.5
        np.testing.assert_allclose(effective_types(np.array([[2, 1, 1]])), [2 ** 1.5], rtol=1e-6)

    def test_one_type_is_one_and_no_neighbours_is_zero(self):
        from cecelia.utils.spatial_utils import effective_types
        np.testing.assert_allclose(effective_types(np.array([[0, 5, 0], [0, 0, 0]])), [1.0, 0.0])


if __name__ == "__main__":
    unittest.main()
