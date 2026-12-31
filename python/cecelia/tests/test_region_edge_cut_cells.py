"""RESULT-REVIEW: result-a466076c

A region gated on cell size leaves out the cells the image border cuts. They are not another tissue: the
region runs off the image there, so it has no edge.

Round cells are planted over more than the image and cut by it, so which cells the gate leaves out and where
their centroids lie follow from the layout.
"""
import unittest

import numpy as np

from cecelia.utils import region_edge_utils as reu


def _cut_cells(rng, spacing, diameter, extent):
    """Cells on a jittered lattice that goes on past the image: the centroid of the part of each that lies in
    the image, and that part's share of the whole cell."""
    extent = np.array(extent, float)
    axes = [np.arange(-spacing, e + spacing, spacing) for e in extent]
    centres = np.stack(np.meshgrid(*axes, indexing="ij"), -1).reshape(-1, len(extent))
    centres = centres + (rng.uniform(-0.25, 0.25, centres.shape) + rng.uniform(0, 1, len(extent))) * spacing
    ball = np.stack(np.meshgrid(*[np.linspace(-1, 1, 9)] * len(extent)), -1).reshape(-1, len(extent))
    points = centres[:, None] + ball[(ball ** 2).sum(axis=1) <= 1] * diameter / 2
    kept = ((points >= 0) & (points <= extent)).all(axis=-1)
    seen = kept.any(axis=1)
    centroid = (points * kept[..., None]).sum(axis=1)[seen] / kept.sum(axis=1)[seen][:, None]
    return centroid, kept.mean(axis=1)[seen]


class TestCellsCutByTheBorder(unittest.TestCase):
    def _assert_no_edge(self, extent, spacing, diameter, gate, seed):
        centroid, share = _cut_cells(np.random.default_rng(seed), spacing, diameter, extent)
        region = share >= gate
        self.assertGreater((~region).sum(), 20)
        mask, _ = reu.region_mask(centroid[region], extent, 75.0, True, others_um=centroid[~region])
        self.assertTrue(mask.all())

    def test_a_size_gate_makes_no_edge_at_the_border(self):
        for extent in ((1000, 1000), (703, 998)):                   # a multiple of the 5 µm grid step, and not
            for spacing, diameter in ((10, 9), (12, 10), (15, 12)):
                for gate in (0.5, 0.7, 0.999):
                    for seed in range(3):
                        with self.subTest(extent=extent, spacing=spacing, gate=gate, seed=seed):
                            self._assert_no_edge(extent, spacing, diameter, gate, seed)

    def test_a_size_gate_makes_no_edge_in_a_stack(self):
        for gate in (0.7, 0.999):
            for seed in range(2):
                with self.subTest(gate=gate, seed=seed):
                    self._assert_no_edge((40, 300, 300), 12, 10, gate, seed)


if __name__ == "__main__":
    unittest.main()
