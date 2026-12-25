"""The neighbour graph against the definition of each method, as the Methods sentence of
`spatialAnalysis.cellNeighbours` states it (docs/validation/runs/2026-12-25-methods-audit-cell-neighbours.md).

Expected links are worked out by brute force from the points: the empty circumcircle (circumsphere in 3D)
for Delaunay, every pair of distances for radius and k nearest neighbours."""
import itertools
import unittest

import numpy as np

from cecelia.utils.spatial_utils import build_block_diagonal_graph, build_spatial_graph


def _links(pts, **kw):
    """Stored links (i, j) of a graph over all points at once."""
    import anndata as ad

    a = ad.AnnData(np.zeros((len(pts), 1), np.float32))
    a.obsm["spatial"] = np.asarray(pts, dtype=float)
    build_spatial_graph(a, **kw)
    c = a.obsp["spatial_connectivities"].tocoo()
    return set(zip(c.row.tolist(), c.col.tolist()))


def _frame_links(pts, **kw):
    """Stored links when the points are ONE frame of a movie."""
    c = build_block_diagonal_graph(np.asarray(pts, dtype=float), np.zeros(len(pts)), **kw).tocoo()
    return set(zip(c.row.tolist(), c.col.tolist()))


def _dist(pts):
    return np.linalg.norm(pts[:, None, :] - pts[None, :, :], axis=2)


def _both(pairs):
    return {(i, j) for i, j in pairs} | {(j, i) for i, j in pairs}


def _delaunay_by_definition(pts):
    """Every pair sharing a simplex whose circumsphere holds no other point."""
    d = pts.shape[1]
    out = set()
    for s in itertools.combinations(range(len(pts)), d + 1):
        p = pts[list(s)]
        centre = np.linalg.solve(2 * (p[1:] - p[0]), (p[1:] ** 2).sum(1) - (p[0] ** 2).sum())
        r = np.linalg.norm(p[0] - centre)
        others = np.delete(pts, s, axis=0)
        if (np.linalg.norm(others - centre, axis=1) > r).all():
            out |= set(itertools.combinations(s, 2))
    return _both(out)


class TestEachMethodIsItsDefinition(unittest.TestCase):
    def _clouds(self):
        rng = np.random.default_rng(4)
        return rng.uniform(0, 60, (16, 2)), rng.uniform(0, 45, (16, 3))

    def test_delaunay_links_no_longer_than_the_radius(self):
        for pts in self._clouds():
            mesh, d = _delaunay_by_definition(pts), _dist(pts)
            want = {(i, j) for i, j in mesh if d[i, j] <= 22.0}
            self.assertLess(len(want), len(mesh))                      # the radius cut something …
            self.assertLess(len(want), (d <= 22.0).sum() - len(pts))   # … and it is not the radius graph
            self.assertEqual(_links(pts, method="delaunay", radius=22.0), want)

    def test_radius_links_every_pair_within_it_the_limit_included(self):
        for pts in self._clouds():
            d = _dist(pts)
            r = float(np.sort(d[np.triu_indices(len(pts), 1)])[20])    # a real distance: the limit itself
            want = {(i, j) for i, j in itertools.permutations(range(len(pts)), 2) if d[i, j] <= r + 1e-9}
            self.assertEqual(_links(pts, method="radius", radius=r + 1e-9), want)
        self.assertEqual(_links([[0, 0], [30, 0], [0, 61]], method="radius", radius=30.0), {(0, 1), (1, 0)})

    def test_knn_links_each_cell_to_its_own_k_nearest_however_far(self):
        for pts in self._clouds():
            pts = np.vstack([pts, np.full(pts.shape[1], 500.0)])       # one cell far from the rest
            d = _dist(pts)
            np.fill_diagonal(d, np.inf)
            want = {(i, int(j)) for i in range(len(pts)) for j in np.argsort(d[i])[:4]}
            got = _links(pts, method="knn", n_neighs=4)
            self.assertEqual(got, want)
            self.assertNotEqual(got, {(j, i) for i, j in got})         # directed


class TestSmallAndDegenerateFrames(unittest.TestCase):
    """What a frame with few cells gets TODAY, as the Methods sentence says. The missing links are #3388:
    when it is fixed, these change with the sentence."""

    def test_a_frame_under_three_cells_has_no_links(self):
        pair = [[0.0, 0.0], [5.0, 0.0]]
        for m in ("delaunay", "radius", "knn"):
            self.assertEqual(_frame_links(pair, method=m, radius=30.0, n_neighs=1), set(), m)
        self.assertEqual(_links(pair, method="radius", radius=30.0), {(0, 1), (1, 0)})

    def test_three_cells_link_except_delaunay_in_a_stack(self):
        flat = np.array([[0.0, 0.0], [5.0, 0.0], [0.0, 6.0]])
        stack = np.column_stack([[0.0, 1.0, 3.0], flat])
        for m in ("delaunay", "radius"):
            self.assertEqual(len(_frame_links(flat, method=m)), 6, m)
        self.assertEqual(len(_frame_links(stack, method="radius")), 6)
        self.assertEqual(_frame_links(stack, method="delaunay"), set())
        four = np.vstack([stack, [9.0, 4.0, 4.0]])
        self.assertEqual(len(_frame_links(four, method="delaunay")), 12)

    def test_a_knn_frame_of_k_cells_has_no_links_and_of_k_plus_one_has_all(self):
        pts = np.random.default_rng(1).uniform(0, 30, (7, 2))
        self.assertEqual(_frame_links(pts[:6], method="knn", n_neighs=6), set())
        self.assertEqual(len(_frame_links(pts, method="knn", n_neighs=6)), 7 * 6)

    def test_a_stack_frame_with_all_cells_in_one_plane_has_no_delaunay_links(self):
        flat = np.random.default_rng(2).uniform(0, 40, (12, 2))
        plane = np.column_stack([np.full(12, 4.0), flat])
        self.assertEqual(_frame_links(plane, method="delaunay"), set())
        self.assertGreater(len(_frame_links(flat, method="delaunay")), 0)
        self.assertEqual(_frame_links(plane, method="radius"), _frame_links(flat, method="radius"))

    def test_two_cells_at_one_position_link_by_radius_but_not_by_delaunay(self):
        pts = np.random.default_rng(3).uniform(0, 25, (12, 2))
        pts[11] = pts[0]
        self.assertIn((0, 11), _links(pts, method="radius", radius=30.0))
        mesh = _links(pts, method="delaunay", radius=30.0)
        linked = {i for i, _ in mesh}
        self.assertEqual(len({0, 11} & linked), 1)                     # one of the two is left out entirely


class TestDelaunayIsolatesWhatRadiusIsolates(unittest.TestCase):
    """The QC advice for a graph without links does not offer Delaunay instead of a radius graph: a cell's
    nearest neighbour is always a Delaunay link, so at one radius both leave the same cells alone."""

    def test_same_isolated_cells(self):
        for seed, dims in itertools.product(range(4), (2, 3)):
            pts = np.random.default_rng(seed).uniform(0, 100, (40, dims))
            nearest = _dist(pts) + np.diag(np.full(40, np.inf))
            # about half the cells isolated; the margin keeps a pair AT the median off the rounding edge
            r = float(np.median(nearest.min(axis=1))) + 1e-6
            linked = [{i for i, _ in _links(pts, method=m, radius=r)} for m in ("delaunay", "radius")]
            self.assertTrue(0 < len(linked[0]) < 40)
            self.assertEqual(linked[0], linked[1])


if __name__ == "__main__":
    unittest.main()
