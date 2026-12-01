"""The stratified label-shuffle null ("Keep position along"): labels trade places only among cells in
the same frame × stratum (e.g. a distance band from a region edge), shared by the Interaction matrix
(`pairwise_contact_logodds`) and Spatial pattern (`pattern_test`) through `permutation_groups`.

Three things are pinned:
- CALIBRATION, the point of the feature. Two populations placed by distance from an edge alone,
  independently, share a gradient: the plain null calls them associated, the stratified null must not
  (false-positive rate near α). A planted contact on top of the gradient must still be found.
- UNCHANGED DEFAULT: with no strata every number matches the code before strata existed (golden values
  captured from that code on 2026-11-28): counts, expectations and p-values exactly; z-scores to 1e-12
  relative, as their float sums round differently on Windows (2.6e-14 apart in CI).
- The exact expectations under strata (`_permutation_expected`, `_expected_pairs`) against enumeration.

Simulations are small and seeded; expected outcomes come from the construction, not from the code."""
import os
import tempfile
import unittest
from itertools import combinations, permutations, product

import numpy as np
import scipy.sparse as sp

from cecelia.utils.spatial_utils import (fixed_stratum_share, pairwise_contact_logodds,
                                         permutation_groups, stratum_codes)
from cecelia.utils.spatial_pattern_utils import pattern_test


def _delaunay(coords):
    """Symmetric 0/1 Delaunay adjacency (scipy only, no squidpy) — the graph the app builds by default."""
    from scipy.spatial import Delaunay
    tri = Delaunay(coords)
    r, c = [], []
    for s in tri.simplices:
        for a in range(3):
            for b in range(3):
                if a != b:
                    r.append(s[a]); c.append(s[b])
    m = sp.csr_matrix((np.ones(len(r)), (r, c)), shape=(len(coords), len(coords)))
    m.data[:] = 1.0
    return m


# a 200 × 200 µm field whose edge is x = 0; both populations decay away from it with length 40 µm
FIELD, DECAY, N_CELLS, BIN = 200.0, 40.0, 1500, 10.0
A, B, OTHER = 0, 1, 2


def _gradient_tissue(seed, plant=0.0):
    """Cells uniform in the field; each is A with p = 0.45·exp(−d/40), B with the same p, else other —
    INDEPENDENTLY given its distance d to the edge, so by construction A and B do not interact. With
    `plant` > 0, that share of A cells each turn one 'other' neighbour into B: a contact beyond the
    gradient, at the same place along it. Returns (coords, distance, codes, graph)."""
    rng = np.random.default_rng(seed)
    xy = rng.uniform(0.0, FIELD, (N_CELLS, 2))
    d = xy[:, 0]
    p = 0.45 * np.exp(-d / DECAY)
    u = rng.uniform(size=N_CELLS)
    codes = np.full(N_CELLS, OTHER)
    codes[u < p] = A
    codes[(u >= p) & (u < 2 * p)] = B
    conn = _delaunay(xy)
    if plant > 0:
        a_cells = np.where(codes == A)[0]
        for a in rng.choice(a_cells, int(plant * len(a_cells)), replace=False):
            nb = conn.indices[conn.indptr[a]:conn.indptr[a + 1]]
            nb = nb[codes[nb] == OTHER]
            if len(nb):
                codes[rng.choice(nb)] = B
    return xy, d, codes, conn


class TestCalibration(unittest.TestCase):
    REPS = 20
    ALPHA = 0.05
    # 20 replicates at a true rate of 0.05: P(≥ 4 hits) ≈ 0.016, so more than 3 is a broken null
    MAX_FALSE_POSITIVES = 3

    def _ab_pvalues(self, plant):
        plain, strat, lor = [], [], []
        for seed in range(self.REPS):
            _xy, d, codes, conn = _gradient_tissue(seed, plant)
            strata, _ = stratum_codes(d, BIN)
            p0 = pairwise_contact_logodds(conn, codes, 3, n_permutations=199, random_state=seed)[4]
            _o, _e, l1, _z, p1 = pairwise_contact_logodds(conn, codes, 3, n_permutations=199,
                                                          random_state=seed, strata=strata)
            plain.append(p0[A, B]); strat.append(p1[A, B]); lor.append(l1[A, B])
        return np.array(plain), np.array(strat), np.array(lor)

    def test_pure_gradient_reads_as_association_only_under_the_plain_null(self):
        plain, strat, lor = self._ab_pvalues(plant=0.0)
        # the shared gradient puts A next to B far more than a whole-field shuffle expects
        self.assertGreaterEqual(np.mean(plain < self.ALPHA), 0.9)
        # within 10 µm bands A and B are exchangeable by construction → p < .05 at about the α rate
        self.assertLessEqual(int((strat < self.ALPHA).sum()), self.MAX_FALSE_POSITIVES)
        self.assertLess(abs(float(np.mean(lor))), 0.1)        # and the effect size sits at ~0

    def test_planted_interaction_survives_the_stratified_null(self):
        _plain, strat, lor = self._ab_pvalues(plant=0.5)
        self.assertGreaterEqual(np.mean(strat < self.ALPHA), 0.8)
        self.assertTrue(np.all(lor > 0))                       # found as association, not avoidance

    def test_gradient_population_is_not_clustered_under_the_stratified_null(self):
        # Spatial pattern: A follows the gradient, so against the whole field it is clustered; within
        # its distance band it is placed at random (construction)
        hits_plain = hits_strat = 0
        for seed in range(self.REPS):
            xy, d, codes, _conn = _gradient_tissue(seed)
            strata, _ = stratum_codes(d, BIN)
            hits_plain += pattern_test(xy, codes == A, n_permutations=99, random_state=seed)["pValue"] < self.ALPHA
            hits_strat += pattern_test(xy, codes == A, n_permutations=99, random_state=seed,
                                       strata=strata)["pValue"] < self.ALPHA
        self.assertGreaterEqual(hits_plain, 0.8 * self.REPS)
        self.assertLessEqual(hits_strat, self.MAX_FALSE_POSITIVES)


def _golden_scene():
    """The scene the golden values below were captured on (two frames, three pops + unassigned)."""
    rng = np.random.default_rng(11)
    n = 80
    coords = rng.uniform(0, 100, size=(n, 2))
    times = np.repeat([0, 1], n // 2)
    blocks = []
    rows, cols = [], []
    for t in (0, 1):
        idx = np.where(times == t)[0]
        sub = _delaunay(coords[idx]).tocoo()
        rows += idx[sub.row].tolist(); cols += idx[sub.col].tolist()
    conn = sp.csr_matrix((np.ones(len(rows)), (rows, cols)), shape=(n, n)); conn.data[:] = 1
    codes = rng.integers(-1, 3, size=n)
    return coords, times, conn, codes


class TestUnchangedDefault(unittest.TestCase):
    """No strata → bit-identical results to the code before strata existed (values captured from it)."""

    def test_contact_test_is_bit_identical(self):
        _c, times, conn, codes = _golden_scene()
        o, e, l, z, p = pairwise_contact_logodds(conn, codes, 3, n_permutations=99, random_state=5, times=times)
        np.testing.assert_array_equal(o, [[18.0, 40.0, 19.0], [40.0, 22.0, 33.0], [19.0, 33.0, 8.0]])
        np.testing.assert_array_equal(e, [[13.671875, 36.9140625, 23.2421875],
                                          [36.9140625, 24.9169921875, 31.376953125],
                                          [23.2421875, 31.376953125, 9.8779296875]])
        # Float sums round differently across platforms (Windows CI: 2.6e-14 apart); a change to the
        # default path moves these by orders of magnitude more than 1e-12.
        np.testing.assert_allclose(z, [[1.882389969534627, 0.40870738440247745, -1.309949381659416],
                                          [0.40870738440247745, -0.5274537658416155, 0.1588137036724088],
                                          [-1.309949381659416, 0.1588137036724088, -0.4776721957211867]], rtol=1e-12)
        np.testing.assert_array_equal(p, [[0.09, 0.81, 0.23], [0.81, 0.63, 0.87], [0.23, 0.87, 0.65]])
        _o, e2, _l, z2, p2 = pairwise_contact_logodds(conn, codes, 3, n_permutations=99, random_state=5,
                                                      times=times, shuffle_codes=[0, 1])
        np.testing.assert_allclose(e2, [[13.677056277056302, 40.82043290043286, 22.10727272727272],
                                           [40.82043290043286, 25.50251082251083, 29.892727272727292],
                                           [22.10727272727272, 29.892727272727292, 8.0]], rtol=1e-12)
        np.testing.assert_array_equal(p2, [[0.12, 0.9, 0.34], [0.9, 0.2, 0.34], [0.34, 0.34, 1.0]])
        self.assertAlmostEqual(z2[0, 0], 1.6529785155504855, delta=1e-12 * 1.6529785155504855)

    def test_pattern_test_is_bit_identical(self):
        coords, times, _conn, codes = _golden_scene()
        out = pattern_test(coords, codes == 0, times=times, radii=np.array([10., 20., 40.]),
                           n_permutations=49, random_state=3)
        self.assertEqual(out["nnObserved"], 16.339967614811094)
        self.assertEqual(out["nnExpected"], 18.472123062121028)
        self.assertEqual(out["zScore"], -0.9199204969347031)
        self.assertEqual(out["pValue"], 0.4)
        self.assertEqual(out["pairRatio"], [1.5584415584415585, 1.2781170862505586, 1.3011413520632134])
        self.assertEqual(out["envLo"], [0.07792207792207799, 0.580962311932072, 0.7532923617208077])
        self.assertEqual(out["envHi"], [1.5584415584415585, 1.6266944734098019, 1.3148375768217733])

    def test_no_strata_grouping_is_the_frame_grouping(self):
        idx = np.array([0, 2, 3, 5])
        t = np.array([1, 0, 1, 0, 0, 1])
        got = permutation_groups(idx, t)
        self.assertEqual([g.tolist() for g in got], [[3], [0, 2, 5]])
        self.assertEqual([g.tolist() for g in permutation_groups(idx)], [[0, 2, 3, 5]])


class TestStrata(unittest.TestCase):
    def test_groups_are_frame_by_stratum(self):
        idx = np.arange(6)
        t = np.array([0, 0, 0, 1, 1, 1])
        s = np.array([0, 1, 0, 0, 1, 1])
        got = sorted(sorted(g.tolist()) for g in permutation_groups(idx, t, s))
        self.assertEqual(got, [[0, 2], [1], [3], [4, 5]])
        got = sorted(sorted(g.tolist()) for g in permutation_groups(idx, None, s))
        self.assertEqual(got, [[0, 2, 3], [1, 4, 5]])
        # only the shuffled subset is grouped
        got = sorted(sorted(g.tolist()) for g in permutation_groups(np.array([1, 2, 4]), t, s))
        self.assertEqual(got, [[1], [2], [4]])

    def test_bins_split_at_zero_and_missing_is_its_own_stratum(self):
        codes, n_missing = stratum_codes(np.array([-12.0, -3.0, 0.0, 4.0, 9.9, 10.0, np.nan]), 10.0)
        # bins [-20,-10) [-10,0) [0,10) [10,20) + missing
        self.assertEqual(codes.tolist(), [0, 1, 2, 2, 2, 3, 4])
        self.assertEqual(n_missing, 1)

    def test_bin_width_zero_keeps_categories(self):
        codes, n_missing = stratum_codes(np.array(["T zone", "follicle", None, "T zone"], dtype=object), 0)
        self.assertEqual(codes[0], codes[3])
        self.assertEqual(len(set(codes.tolist())), 3)
        self.assertEqual(n_missing, 1)
        codes, _ = stratum_codes(np.array([3, 1, 3, 2]), 0)    # integer region ids as they are
        self.assertEqual(codes.tolist(), [2, 0, 2, 1])

    def test_fixed_share_counts_cells_with_nobody_to_swap_with(self):
        labels = np.array([0, 0, 1, 1, 1, 0])
        groups = [np.array([0, 1]), np.array([2, 3, 5]), np.array([4])]
        self.assertAlmostEqual(fixed_stratum_share(labels, groups), 3 / 6)
        of = labels == 1
        self.assertAlmostEqual(fixed_stratum_share(labels, groups, of), 1 / 3)
        self.assertEqual(fixed_stratum_share(labels, []), 0.0)


class TestExactExpectationsUnderStrata(unittest.TestCase):
    def test_contact_expected_is_the_stratified_permutation_mean(self):
        # enumeration over every within-stratum relabelling of a small random graph
        from cecelia.utils.spatial_utils import _contact_counts
        rng = np.random.default_rng(3)
        n = 8
        a = sp.triu(sp.random(n, n, density=0.6, random_state=3), k=1)
        a = (a + a.T).tocsr(); a.data[:] = 1
        codes = rng.integers(0, 3, size=n)
        strata = np.array([0, 0, 0, 1, 1, 1, 2, 2])
        _o, expected, _l, _z, _p = pairwise_contact_logodds(a, codes, 3, n_permutations=0, strata=strata)
        groups = permutation_groups(np.arange(n), None, strata)
        coo = sp.triu(a, k=1).tocoo()
        acc, cnt = np.zeros((3, 3)), 0
        for combo in product(*[set(permutations(codes[g])) for g in groups]):
            lab = codes.copy()
            for g, pg in zip(groups, combo):
                lab[g] = pg
            acc += _contact_counts(coo.row, coo.col, lab, 3); cnt += 1
        np.testing.assert_allclose(expected, acc / cnt, atol=1e-12)

    def test_pair_ratio_expectation_is_the_stratified_permutation_mean(self):
        from cecelia.utils.spatial_pattern_utils import _expected_pairs, _frame_stats
        rng = np.random.default_rng(4)
        coords = rng.uniform(0, 10, (9, 2))
        strata = np.array([0, 0, 0, 0, 1, 1, 1, 2, 2])
        mask = np.array([1, 1, 0, 0, 1, 0, 0, 1, 0], bool)
        radii = np.array([2.0, 4.0, 8.0])
        frames = [np.arange(9)]
        got = _expected_pairs(frames, coords, mask, radii, strata)
        groups = permutation_groups(np.arange(9), None, strata)
        acc, cnt = np.zeros(3), 0
        for combo in product(*[list(combinations(g.tolist(), int(mask[g].sum()))) for g in groups]):
            m = np.zeros(9, bool)
            for chosen in combo:
                m[list(chosen)] = True
            acc += _frame_stats(frames, coords, m, radii)[2]; cnt += 1
        np.testing.assert_allclose(got, acc / cnt, atol=1e-12)


class TestNodeColumn(unittest.TestCase):
    """`graph_node_column` reads the covariate per graph node from its own segmentation's table, and
    signs a regionEdge distance when its `inside#` flag is there."""

    def _props(self, obs):
        import anndata as ad
        import pandas as pd
        tmp = tempfile.mkdtemp()
        path = os.path.join(tmp, "A.h5ad")
        a = ad.AnnData(X=np.zeros((len(obs["label"]), 1)), obs=pd.DataFrame(
            {k: v for k, v in obs.items() if k != "label"}, index=[str(l) for l in obs["label"]]))
        a.var_names = ["area"]
        a.write_h5ad(path)
        return path

    def test_edge_distance_is_signed_by_inside(self):
        import pandas as pd
        from cecelia.utils.spatial_utils import graph_node_column
        path = self._props({"label": [1, 2, 3], "live.cell.edge_dist#fol": [5.0, 7.0, 2.0],
                            "live.cell.inside#fol": [1, 0, 1]})
        nodes = pd.DataFrame({"valueName": ["A", "A", "A", "B"], "label": [3, 1, 2, 1]})
        vals, signed = graph_node_column(nodes, {"A": path}, {"A": "live.cell.edge_dist#fol"})
        self.assertTrue(signed)
        self.assertEqual(vals[:3].tolist(), [-2.0, -5.0, 7.0])
        self.assertIsNone(vals[3])                              # segmentation B has no table → no value

    def test_other_columns_are_read_as_they_are(self):
        import pandas as pd
        from cecelia.utils.spatial_utils import graph_node_column
        path = self._props({"label": [1, 2], "regions.default": ["1", "2"]})
        nodes = pd.DataFrame({"valueName": ["A", "A"], "label": [2, 1]})
        vals, signed = graph_node_column(nodes, {"A": path}, {"A": "regions.default"})
        self.assertFalse(signed)
        self.assertEqual(vals.tolist(), ["2", "1"])


if __name__ == "__main__":
    unittest.main()
