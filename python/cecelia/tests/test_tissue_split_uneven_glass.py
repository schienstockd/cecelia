"""Glass whose brightness changes across the scan must not come out as a tissue.

One glass level per channel read the bright side of a ramp as tissue: tens to hundreds of mm² beside, or
instead of, a 1 mm² section. Expected values come from how the planes are built: glass 50 plus a ramp or
a bowl of known height, one 100 × 100 px section (1 mm² at 10 µm/px) a fixed step above the glass
under it."""
import unittest

import numpy as np

from cecelia.utils import tissue_split_utils as T

PX = 10.0   # µm per pixel
N = 1400
G = np.linspace(-1.0, 1.0, N)
RAMP = np.broadcast_to((G[None, :] + 1) / 2, (N, N))           # 0 at the left edge, 1 at the right
BOWL = (G[None, :] ** 2 + G[:, None] ** 2) / 2                 # 0 at the centre, 1 in the corners


def _plane(shape, rise, step, sd, edge_section=False):
    m = np.zeros((N, N), bool)
    m[400:500, 900:1000] = True                                # 1 mm²
    if edge_section:
        m[:, :500] = True                                      # 70 mm², touching three edges
    return 50.0 + rise * shape + step * m + np.random.default_rng(0).normal(0.0, sd, (N, N))


def _split(c):
    return T.split_tissue_labels(T.tissue_signal(c[None]), PX, T.SplitParams())


class TestUnevenGlass(unittest.TestCase):

    def test_only_the_section_is_a_tissue(self):
        for name, shape, rise, step, sd in (("ramp", RAMP, 50, 100, 3), ("ramp", RAMP, 100, 100, 3),
                                            ("ramp", RAMP, 100, 1000, 1), ("bowl", BOWL, 50, 100, 3),
                                            ("bowl", BOWL, 100, 1000, 3)):
            msg = f"{name} +{rise}, section +{step}, noise {sd}"
            lab, areas = _split(_plane(shape, rise, step, sd))
            self.assertEqual(len(areas), 1, msg=f"{msg}: {areas}")
            self.assertAlmostEqual(areas[1], 1.0, delta=0.05, msg=msg)
            self.assertEqual(lab[450, 950], 1, msg=msg)

    def test_a_dim_section_along_the_edge_is_not_fitted_as_glass(self):
        lab, areas = _split(_plane(RAMP, 50, 100, 8, edge_section=True))
        self.assertEqual(len(areas), 2, msg=str(areas))
        big, small = sorted(areas.values(), reverse=True)
        self.assertAlmostEqual(big, 70.0, delta=3.5)
        self.assertAlmostEqual(small, 1.0, delta=0.05)
        self.assertEqual(lab[5, -5], 0)                        # the bright side of the glass

    def test_flat_glass_takes_the_ramp_off_and_keeps_the_section(self):
        c = _plane(RAMP, 100, 200, 3)
        flat = T._flat_glass(c, T._glass_frame(c.shape))
        level = 50.0 + 100.0 * 0.5                             # the ramp's median
        for x in (20, 700, 1380):
            self.assertAlmostEqual(float(np.median(flat[600:, x - 10:x + 10])), level, delta=1.0)
        self.assertAlmostEqual(float(np.median(flat[400:500, 900:1000])), level + 200.0, delta=1.0)

    def test_flat_glass_leaves_a_channel_it_cannot_describe(self):
        # level glass; and a step in the glass (half the scan 40 counts up), which no quadratic follows
        for c in (_plane(RAMP, 0, 200, 3), _plane((RAMP > 0.5).astype(float), 40, 200, 3)):
            self.assertIs(T._flat_glass(c, T._glass_frame(c.shape)), c)


if __name__ == '__main__':
    unittest.main()
