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
    """A frame with too few cells for the method, or with cells that don't fill the space, links the
    cells it has. The same cells on a still image (`_links`) get the same links."""

    def _check(self, pts, want, **kw):
        self.assertEqual(_frame_links(pts, **kw), want, kw)
        self.assertEqual(_links(pts, **kw), want, kw)

    def test_a_cell_alone_has_no_links(self):
        for m in ("delaunay", "radius", "knn"):
            self._check([[3.0, 4.0]], set(), method=m)

    def test_two_cells_link_within_the_radius(self):
        for far in ([5.0, 0.0], [0.0, 4.0, 3.0]):
            pair = [[0.0] * len(far), far]
            for m in ("delaunay", "radius"):
                self._check(pair, {(0, 1), (1, 0)}, method=m, radius=5.0)    # the limit itself
                self._check(pair, set(), method=m, radius=4.9)
            self._check(pair, {(0, 1), (1, 0)}, method="knn", n_neighs=6)

    def test_three_cells_link_in_a_stack_as_in_2d(self):
        flat = np.array([[0.0, 0.0], [5.0, 0.0], [0.0, 6.0]])
        stack = np.column_stack([[0.0, 1.0, 3.0], flat])
        for m, pts in itertools.product(("delaunay", "radius"), (flat, stack)):
            self._check(pts, set(itertools.permutations(range(3), 2)), method=m)

    def test_a_knn_frame_of_k_cells_or_fewer_links_each_to_all_others(self):
        pts = np.random.default_rng(1).uniform(0, 30, (7, 2))
        for n in range(2, 8):
            self._check(pts[:n], set(itertools.permutations(range(n), 2)), method="knn", n_neighs=6)

    def test_cells_in_one_plane_of_a_stack_link_as_in_2d(self):
        flat = np.random.default_rng(2).uniform(0, 40, (12, 2))
        mesh, d = _delaunay_by_definition(flat), _dist(flat)
        want = {(i, j) for i, j in mesh if d[i, j] <= 14.0}
        self.assertTrue(0 < len(want) < len(mesh))
        level = np.column_stack([np.full(12, 4.0), flat])
        tilt = np.linalg.qr(np.random.default_rng(5).normal(size=(3, 3)))[0]
        for plane in (level, level @ tilt + 700.0):                    # one Z-plane, and an oblique one
            self._check(plane, want, method="delaunay", radius=14.0)

    def test_cells_on_a_line_link_to_the_next_one(self):
        x = np.array([20.0, 0.0, 9.0, 31.0])                           # in order: 1, 2, 0, 3
        for direction in ([0.0, 1.0], [0.6, 0.8], [0.0, 0.0, 1.0], [2 / 3, -2 / 3, 1 / 3]):
            line = x[:, None] * np.array(direction) + 50.0
            self._check(line, _both([(1, 2), (2, 0), (0, 3)]), method="delaunay", radius=30.0)
            self._check(line, _both([(1, 2)]), method="delaunay", radius=10.0)

    def test_two_cells_at_one_position_alone_in_a_frame_link(self):
        for m in ("delaunay", "radius", "knn"):
            self._check([[7.0, 7.0, 2.0]] * 2, {(0, 1), (1, 0)}, method=m)

    def test_a_frame_the_library_refuses_stops_the_run(self):
        """An unreadable position is an error, not a frame of isolated cells."""
        pts = np.random.default_rng(6).uniform(0, 30, (8, 2))
        pts[3, 0] = np.nan
        for m in ("delaunay", "radius", "knn"):
            with self.assertRaises(Exception):
                _frame_links(pts, method=m)

    def test_two_cells_at_one_position_link_by_radius_but_not_by_delaunay(self):
        pts = np.random.default_rng(3).uniform(0, 25, (12, 2))
        pts[11] = pts[0]
        self.assertIn((0, 11), _links(pts, method="radius", radius=30.0))
        mesh = _links(pts, method="delaunay", radius=30.0)
        linked = {i for i, _ in mesh}
        self.assertEqual(len({0, 11} & linked), 1)                     # one of the two is left out entirely


class TestGraphSaysHowItWasLinked(unittest.TestCase):
    """Frames with few cells got no links before version 3, so an older graph's edge count and mean degree
    are not comparable with a new one's, also when a later step loads and recounts it."""

    def _graph(self, path, **kw):
        import anndata as ad   # H5AD-OK: creating a tiny cell table (the sanctioned creation exception)
        from cecelia.utils import spatial_utils as su
        from cecelia.utils.atomic_io import write_h5ad_atomic

        cells = ad.AnnData(np.zeros((3, 1), np.float32))
        cells.obs_names = ["1", "2", "3"]
        cells.obsm["spatial"] = np.array([[0.0, 0.0], [5.0, 0.0], [0.0, 0.0]])
        cells.obsm["temporal"] = np.array([[0.0], [0.0], [1.0]])
        cells.uns["spatial_cols"], cells.uns["temporal_cols"] = ["centroid_y", "centroid_x"], ["centroid_t"]
        write_h5ad_atomic(cells, path + ".cells.h5ad")
        a, obs = su.build_pooled_image_graph(
            [{"valueName": "B", "propsPath": path + ".cells.h5ad", "labels": None}], [1.0, 1.0, 1.0],
            method="knn", **kw)
        su.save_graph(a, obs, path, meta={"method": "knn"})
        return su.load_graph(path)[0]

    def test_a_new_graph_keeps_its_version_on_disk_and_an_old_one_is_not_taken_for_new(self):
        import os
        import tempfile
        from cecelia.utils.spatial_utils import graph_metrics

        for per_t in (True, False):
            with tempfile.TemporaryDirectory() as td:
                g = self._graph(os.path.join(td, "g.h5ad"), per_timepoint=per_t)
            m = graph_metrics(g)
            self.assertEqual((m["nEdges"], m["edgeCountVersion"]), (1 if per_t else 3, 3))
            del g.uns["edgeCountVersion"]                              # as saved before version 3
            self.assertEqual(graph_metrics(g)["edgeCountVersion"], 2)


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
