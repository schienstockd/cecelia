"""What `spatialAnalysis.regionEdge` states about its outline, against the definition of each statement.

`docs/validation/runs/2026-12-25-methods-audit-region-edge.md` (C3). Expected values come from the planted
layout: where the cells are, where the tear is, which part of the canvas holds image.
"""
import importlib.util
import json
import os
import tempfile
import unittest
from pathlib import Path

import numpy as np

from cecelia.utils import region_edge_utils as reu

_RUNNER = Path(__file__).resolve().parents[3] / "app" / "src" / "tasks" / "spatialAnalysis" / "region_edge_run.py"


def _lattice(*axes):
    """Cells on every combination of the given coordinates, µm."""
    return np.stack(np.meshgrid(*axes, indexing="ij"), -1).reshape(-1, len(axes)).astype(float)


def _measure(cells, extent, probe, close_um=75.0, fill_holes=False):
    mask, step = reu.region_mask(cells, extent, close_um, fill_holes)
    return reu.edge_distances(mask, step, np.atleast_2d(np.asarray(probe, float)))


class TestWhatCountsAsInside(unittest.TestCase):
    def test_inside_is_where_no_empty_circle_of_the_radius_reaches(self):
        # the definition by brute force: a point is outside when some circle of the radius covers it and
        # holds no cell. The drawn shape may sit up to two grid steps outside that, never inside it.
        from scipy.spatial import cKDTree
        cells = np.random.default_rng(1).uniform(250, 550, (60, 2))
        r = 75.0
        mask, step = reu.region_mask(cells, (800, 800), r, fill_holes=False)
        pts = (np.indices(mask.shape).reshape(2, -1).T + 0.5) * step
        centres = pts[cKDTree(cells).query(pts)[0] >= r]
        depth = cKDTree(centres).query(pts)[0].reshape(mask.shape) - r     # > 0: no empty circle reaches it
        self.assertTrue(mask[depth > step].all())
        near = cKDTree(np.r_[pts[depth.ravel() > 0], cells]).query(pts)[0].reshape(mask.shape)
        self.assertLessEqual(near[mask].max(), 2 * step + 1e-6)

    def test_two_blocks_join_below_twice_the_radius_two_cells_do_not(self):
        block = _lattice(np.arange(100, 901, 10), np.arange(100, 401, 10))
        for gap, joined in ((140, True), (160, False)):
            with self.subTest(gap=gap):
                inside, _ = _measure(np.r_[block, block + [0, 300 + gap]], (1000, 1200), [500, 400 + gap / 2])
                self.assertEqual(bool(inside[0]), joined)
        # an empty circle slips between two lone cells 120 µm apart, whatever twice the radius is
        inside, _ = _measure([[500, 400], [500, 520]], (1000, 1000), [500, 460])
        self.assertFalse(inside[0])

    def test_the_outline_sits_one_to_two_steps_outside_the_outer_cells(self):
        cells = _lattice(np.arange(200, 801, 10), np.arange(200, 801, 10))
        for r in (30.0, 75.0, 300.0):
            step = reu.grid_step(r)
            _, d = _measure(cells, (1000, 1000), [[500, 900], [500, 100]], r)
            for off in 100 - d:                     # both probes are 100 µm from the outer cells
                self.assertTrue(0.5 * step <= off <= 2.5 * step, (r, off))


class TestHoles(unittest.TestCase):
    def test_a_tear_through_a_stack_and_a_cavity_are_filled(self):
        # cells every 10 µm, none within 100 µm of the axis: open at the first and last plane
        cells = _lattice(np.arange(0, 61, 10), np.arange(0, 501, 10), np.arange(0, 501, 10))
        tear = cells[np.hypot(cells[:, 1] - 250, cells[:, 2] - 250) > 100]
        for fill in (True, False):
            inside, d = _measure(tear, (61, 501, 501), [[30, 250, 250], [30, 250, 145]], 60, fill_holes=fill)
            self.assertEqual(bool(inside[0]), fill)
            # filled, the tissue fills the view and has no edge; left open, a cell on the rim is next to it
            self.assertTrue(np.isnan(d[1]) if fill else d[1] < 20)
        cells = _lattice(np.arange(0, 301, 10), np.arange(0, 301, 10), np.arange(0, 301, 10))
        cavity = cells[np.linalg.norm(cells - 150, axis=1) > 80]
        for fill in (True, False):
            inside, _ = _measure(cavity, (301, 301, 301), [150, 150, 150], 40, fill_holes=fill)
            self.assertEqual(bool(inside[0]), fill)

    def test_a_tear_reaching_the_image_border_stays_open(self):
        cells = _lattice(np.arange(0, 601, 10), np.arange(0, 601, 10))
        notch = cells[~((np.abs(cells[:, 0] - 300) < 100) & (cells[:, 1] < 400))]
        inside, _ = _measure(notch, (601, 601), [300, 200], fill_holes=True)
        self.assertFalse(inside[0])


class TestStackDepth(unittest.TestCase):
    def test_the_top_of_deep_tissue_is_an_edge_the_first_and_last_plane_are_not(self):
        xy = np.arange(0, 401, 10)
        # tissue from 60 µm down to the last plane at 200 µm: its top is the only edge in view
        _, d = _measure(_lattice(np.arange(60, 201, 10), xy, xy), (201, 401, 401), [130, 200, 200])
        self.assertAlmostEqual(d[0], 70, delta=10)
        # tissue in every plane: nothing to measure to
        _, d = _measure(_lattice(np.arange(0, 201, 10), xy, xy), (201, 401, 401), [130, 200, 200])
        self.assertTrue(np.isnan(d[0]))


@unittest.skipUnless(_RUNNER.is_file(), f"runner not present at {_RUNNER}")
class TestRunner(unittest.TestCase):
    """The task's runner on a planted movie: 1 µm/px, so pixels are µm."""

    def _run(self, frames, canvas, region_of, box=None, **params):
        import anndata as ad
        import dask.array as da
        import cecelia.utils.zarr_utils as zu
        from cecelia.utils.atomic_io import write_h5ad_atomic
        from cecelia.utils.label_props_utils import LabelPropsView
        spec = importlib.util.spec_from_file_location("region_edge_run", _RUNNER)
        mod = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(mod)
        yx = np.concatenate(frames)
        t = np.repeat(np.arange(len(frames)), [len(f) for f in frames])
        labels = np.arange(1, len(yx) + 1)
        with tempfile.TemporaryDirectory() as td:
            im, props = os.path.join(td, "im.ome.zarr"), os.path.join(td, "B.h5ad")
            zu.create_multiscales(da.zeros((len(frames), 1, *canvas), dtype=np.uint8), im, axes=list("tcyx"), nscales=1)
            if box is not None:
                zu.write_valid_box(im, ["Y", "X"], box if isinstance(box, dict) else {"Y": box, "X": box})
            a = ad.AnnData(np.zeros((len(yx), 1), np.float32))
            a.obs_names = labels.astype(str)
            a.obsm["spatial"] = yx
            a.uns["spatial_cols"] = ["centroid_y", "centroid_x"]
            a.obsm["temporal"] = t[:, None].astype(float)
            a.uns["temporal_cols"] = ["centroid_t"]
            write_h5ad_atomic(a, props)
            mod.run({"imPath": im, "propsPath": props, "physicalSizes": [1.0, 1.0, 1.0], "closeRadius": 75.0,
                     "regionLabels": region_of(t, labels), "fillHoles": True, "distCol": "d", "insideCol": "i",
                     "edgePath": os.path.join(td, "e.json"), "maskPath": os.path.join(td, "e.h5"),
                     "qcOutPath": os.path.join(td, "qc.json"), **params})
            import h5py                                       # the shape file (a plain grid), not a cell table
            with h5py.File(os.path.join(td, "e.h5"), "r") as f:
                self.shape = dict((k, f[k][()]) for k in f)
            with open(os.path.join(td, "e.json"), encoding="utf-8") as f:
                self.lines = json.load(f)["lines"]
            view = LabelPropsView(props)
            df = view.as_df()
            view.close()
            with open(os.path.join(td, "qc.json"), encoding="utf-8") as f:
                return df["d"].to_numpy(float), df["i"].to_numpy(float), t, json.load(f)

    def test_each_frame_has_its_own_outline(self):
        # one block of cells in frame 0, the same block 300 µm to the right in frame 1, none of it in frame 2
        block = _lattice(np.arange(200, 401, 20), np.arange(100, 301, 20))
        still = np.array([[300.0, 200.0]])
        frames = [np.r_[block, still], np.r_[block + [0, 300], still], np.r_[still, still + 50]]
        d, inside, t, _ = self._run(frames, (600, 800), lambda t, lab: lab[t < 2][
            np.r_[np.arange(len(block)), len(block) + 1 + np.arange(len(block))]].tolist())
        probe = [np.flatnonzero(t == k)[-1 if k < 2 else 0] for k in range(3)]
        self.assertEqual([inside[p] for p in probe], [1, 0, 0])
        self.assertAlmostEqual(d[probe[0]], 100, delta=15)      # 100 µm to the block's nearest side
        self.assertAlmostEqual(d[probe[1]], 200, delta=15)      # the block now starts at x = 400
        self.assertTrue(np.isnan(d[probe[2]]))                  # no region that frame: outside, no distance

    def test_tissue_filling_the_view_has_no_edge_where_drift_padding_starts(self):          # #3433
        # tissue fills the camera's view; drift correction placed it on a canvas 60 µm wider on each side
        view = np.arange(65, 536, 10)
        for canvas, shift, box in (((480, 480), -60, None), ((600, 600), 0, (60, 540))):
            with self.subTest(canvas=canvas):
                d, *_ = self._run([_lattice(view, view) + shift], canvas, lambda t, lab: None, box=box)
                self.assertFalse(np.isfinite(d).any())
                self.assertEqual(self.lines, [])

    def test_a_padded_movie_measures_as_the_same_frames_without_padding(self):
        # a block of cells running off the view's left side, its right side an edge in view; the same frame
        # twice, the view moving 50 µm in x between the two (whole grid steps of 5 µm)
        view = _lattice(np.arange(5, 400, 10), np.arange(5, 200, 10))
        alone, *_ = self._run([view, view], (400, 400), lambda t, lab: None)
        lines = self.lines
        box = dict((t, dict(Y=(50, 450), X=(x, x + 400))) for t, x in enumerate((100, 150)))
        d, *_ = self._run([view + [50, 100], view + [50, 150]], (500, 600), lambda t, lab: None, box=box)
        np.testing.assert_allclose(d, alone)
        self.assertAlmostEqual(np.nanmax(d), 195, delta=15)                  # the far side of the block
        # the boundary is the same line, moved with the frame; nothing along the padding
        self.assertEqual(len(self.lines), len(lines))
        for got, want in zip(self.lines, lines):
            np.testing.assert_allclose(got["x"], np.add(want["x"], 150 if got["t"] == 1 else 100), atol=.02)
            np.testing.assert_allclose(got["y"], np.add(want["y"], 50), atol=.02)
        # the shape file says where each frame's image is, and holds no shape in the padding
        np.testing.assert_allclose(self.shape["box"], [[[50, 450], [100, 500]], [[50, 450], [150, 550]]])
        for k, x0 in enumerate((100, 150)):
            self.assertFalse(self.shape["inside"][k][:, :x0 // 5].any())
            self.assertTrue(np.isnan(self.shape["signed"][k][:, :x0 // 5]).all())

    def test_cells_of_another_kind_at_the_border_are_outside_a_sparse_region(self):
        # region cells 30 µm apart from x = 60 on, other cells 12 µm apart between them and the border
        rng = np.random.default_rng(3)
        region = rng.uniform((0, 60), (600, 600), (360, 2))
        other = rng.uniform((0, 0), (600, 60), (250, 2))
        _, inside, *_ = self._run([np.r_[region, other]], (600, 600), lambda t, lab: lab[:len(region)].tolist())
        self.assertLess(inside[len(region):].mean(), 0.06)

    def test_a_region_of_few_cells_reads_as_scattered(self):
        # nine touching cells are one piece, but no piece can hold ten
        nine = _lattice(np.arange(300, 321, 10), np.arange(300, 321, 10))
        *_, qc = self._run([nine], (600, 600), lambda t, lab: None)
        self.assertEqual((qc["maxPieces"], qc["fracInSmallPieces"]), (1, 1.0))


if __name__ == "__main__":
    unittest.main()
