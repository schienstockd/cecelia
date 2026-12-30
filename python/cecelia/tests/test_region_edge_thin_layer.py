"""A layer of other cells thinner than `FRAME_SNAP_UM` between a region and the image border is outside it.

Expected values come from the planted layout, cells at random in given boxes: cells of the layer are outside
the region but for the 5 to 10 µm its outline reaches past its own cells, and a region that runs off the image
is not cut open by the cells of other kinds among its own.
"""
import unittest

import numpy as np

from cecelia.utils import region_edge_utils as reu


def _cells(rng, spacing, *spans):
    """Cells at random in a box (µm per axis), one per ``spacing`` square, or cube."""
    size = np.array([hi - lo for lo, hi in spans], float)
    return rng.uniform(size=(round(np.prod(size) / spacing ** len(spans)), len(spans))) * size + [lo for lo, _ in spans]


def _inside(region, others, extent, probe):
    mask, step = reu.region_mask(region, extent, 75.0, True, others_um=others)
    return reu.edge_distances(mask, step, probe)


class TestThinLayer(unittest.TestCase):
    def test_a_thin_layer_at_the_border_is_outside(self):
        for thick in (15, 22):
            for spacing in (10, 15, 25):
                with self.subTest(thick=thick, spacing=spacing):
                    rng = np.random.default_rng(thick * spacing)
                    layer = _cells(rng, 10, (0, 1000), (0, thick))
                    region = _cells(rng, spacing, (0, 1000), (thick, 1000))
                    for flip in (False, True):                          # at the near and at the far side
                        at = (lambda c: np.c_[c[:, 0], 1000 - c[:, 1]]) if flip else (lambda c: c)
                        inside, _ = _inside(at(region), at(layer), (1000, 1000), at(layer[layer[:, 1] < thick - 10]))
                        self.assertLess(inside.mean(), 0.08)
                        _, d = _inside(at(region), at(layer), (1000, 1000), at(region[region[:, 1] < thick + 5]))
                        self.assertLess(np.median(d), 15)               # the region's edge is at the layer

    def test_a_thin_layer_in_the_first_planes_of_a_stack_is_outside(self):
        rng = np.random.default_rng(0)
        layer = _cells(rng, 10, (0, 22), (0, 400), (0, 400))
        region = _cells(rng, 12, (22, 60), (0, 400), (0, 400))
        inside, _ = _inside(region, layer, (60, 400, 400), layer[layer[:, 0] < 10])
        self.assertLess(inside.mean(), 0.08)

    def test_cells_between_a_round_patch_and_the_border_are_outside(self):
        for seed in range(5):
            with self.subTest(seed=seed):
                cells = _cells(np.random.default_rng(seed), 10, (0, 1000), (0, 1000))
                patch = np.hypot(cells[:, 0] - 500, cells[:, 1] - 118) < 100        # ends 18 µm from the border
                facing = cells[(cells[:, 1] < 8) & (np.abs(cells[:, 0] - 500) < 33)]
                self.assertEqual(_inside(cells[patch], cells[~patch], (1000, 1000), facing)[0].mean(), 0)


class TestRegionRunsOffTheImage(unittest.TestCase):
    def test_a_population_among_other_cells_everywhere_has_no_edge(self):
        for spacing in (12, 20, 25):
            for seed in range(5):
                with self.subTest(spacing=spacing, seed=seed):
                    rng = np.random.default_rng(seed)
                    region = _cells(rng, spacing, (0, 1000), (0, 1000))
                    _, d = _inside(region, _cells(rng, 12, (0, 1000), (0, 1000)), (1000, 1000), region)
                    self.assertTrue(np.isnan(d).all())

    def test_a_patch_cut_by_the_border_reaches_it(self):
        cells = _cells(np.random.default_rng(0), 10, (0, 1000), (0, 1000))
        patch = np.hypot(cells[:, 0] - 500, cells[:, 1] - 60) < 150
        at_border = cells[(cells[:, 1] < 10) & (np.abs(cells[:, 0] - 500) < 80)]
        self.assertTrue(_inside(cells[patch], cells[~patch], (1000, 1000), at_border)[0].all())


if __name__ == "__main__":
    unittest.main()
