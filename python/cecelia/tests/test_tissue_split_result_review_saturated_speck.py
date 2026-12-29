"""A dim section next to one saturated speck must still be found by Split into tissues.

Otsu on the log of the above-floor values split the saturated speck (65535, ~7 log units up) from
everything else, so the cut landed between a section at 2× the glass and the speck. The glass floor
kept it (it was above the floor), the tissue level then saw only the speck, and the split returned the
speck (~0.28 mm²) and lost the section. Expected values come from how the plane is built: glass 50 ± 5,
a square section at 100 (side × side px at 10 µm/px), a disc of radius 30 px at 65535 (0.27% of 1024²,
π·30²·1e-4 ≈ 0.28 mm²), well apart from the section."""
import unittest

import numpy as np

from cecelia.utils import tissue_split_utils as T

PX = 10.0   # µm per pixel
Y0, X0 = 400, 300   # section's top-left corner


def _plane(side, speck=65535.0, seed=0):
    rng = np.random.default_rng(seed)
    c = rng.normal(50.0, 5.0, (1024, 1024))
    c[Y0:Y0 + side, X0:X0 + side] = 100.0 + rng.normal(0.0, 5.0, (side, side))
    yy, xx = np.ogrid[:1024, :1024]
    c[(yy - 850) ** 2 + (xx - 850) ** 2 <= 30 ** 2] = speck
    return c[None]


class TestSaturatedSpeck(unittest.TestCase):

    def _section_found(self, side, msg):
        lab, areas = T.split_tissue_labels(T.tissue_signal(_plane(side)), PX, T.SplitParams())
        want = side * side * (PX / 1000.0) ** 2
        sec = int(lab[Y0 + side // 2, X0 + side // 2])
        self.assertNotEqual(sec, 0, msg=f"{msg}: section lost, got {areas}")
        self.assertAlmostEqual(areas[sec], want, delta=0.1 * want, msg=msg)
        self.assertEqual(lab[5, 5], 0, msg=msg)                            # glass
        # the speck may come out as an extra tissue, but nothing else does
        self.assertLessEqual(len(areas), 2, msg=f"{msg}: {areas}")

    def test_small_section_next_to_a_saturated_speck(self):
        self._section_found(141, "1.99 mm² section")

    def test_large_section_next_to_a_saturated_speck(self):
        self._section_found(443, "19.6 mm² section")

    def test_scale_is_the_section_not_the_speck(self):
        # the section is scaled to its own level (100 − 50 → 1), not to the speck's
        s = T.tissue_signal(_plane(141))
        self.assertAlmostEqual(float(np.median(s[Y0 + 20:Y0 + 120, X0 + 20:X0 + 120])), 1.0, delta=0.05)

    def test_hidden_section_is_clear_of_what_is_saturated(self):
        # `_hidden_section` docstring: mask and median of the sections above the cut that do not touch
        # the saturated pixels and stand well above the glass (10 here); None when there is none
        c = np.full((200, 200), 10.0)
        c[120:180, 120:180] = 100.0                 # saturated
        saturated, scanned = c == 100.0, np.ones(c.shape, bool)
        self.assertIsNone(T._hidden_section(c, scanned, 12.0, saturated, 10.0))
        dim = c.copy()
        dim[20:60, 20:60] = 20.0                    # clear of it, 2x the glass
        dim[110:120, 110:190] = 30.0                # its rim
        mask, level = T._hidden_section(dim, scanned, 12.0, saturated, 10.0)
        self.assertEqual(level, 20.0)
        self.assertTrue(mask[40, 40])
        self.assertFalse(mask[115, 150] or mask[150, 150])
        for v, found in ((17.4, False), (17.5, True)):              # HIDDEN_MIN_GLASS_FRAC x 10 = 7.5
            dim[20:60, 20:60] = v
            self.assertEqual(T._hidden_section(dim, scanned, 12.0, saturated, 10.0) is not None, found)
        dust = c.copy()
        dust[20:27, 20:27] = 20.0                   # 7 x 7, grown by one pixel 81 < DUST_MAX_PX
        self.assertIsNone(T._hidden_section(dust, scanned, 12.0, saturated, 10.0))

    def test_a_bright_small_section_beside_a_larger_speck(self):
        # 50 x 50 px (0.25 mm2) far above the glass, the speck has more pixels: its own level all the same
        for step in (1000.0, 3000.0):
            c = _plane(50)[0]
            c[Y0:Y0 + 50, X0:X0 + 50] += step - 50.0
            _, areas = T.split_tissue_labels(T.tissue_signal(c[None]), PX, T.SplitParams())
            got = sorted(areas.values())
            self.assertEqual(len(got), 2, msg=f"+{step}: {got}")
            self.assertAlmostEqual(got[0], 0.25, delta=0.025)
            self.assertAlmostEqual(got[1], 0.283, delta=0.03)

    def test_bright_section_keeps_its_own_level(self):
        # a section at 1000 with a smooth rim down to the glass: the rim is not a second tissue, so the
        # level stays the section's (its median, ~1000), not one dragged towards the rim
        rng = np.random.default_rng(1)
        m = np.zeros((1024, 1024))
        m[300:600, 300:600] = 1.0
        from scipy import ndimage as ndi
        c = 50.0 + 950.0 * ndi.gaussian_filter(m, 6) + rng.normal(0.0, 5.0, m.shape)
        scanned = np.ones(m.shape, bool)
        _, bg, _, level, hidden = T._channel_cut(c, scanned, c[T._glass_frame(c.shape)])
        self.assertAlmostEqual(bg, 50.0, delta=0.5)
        self.assertAlmostEqual(level, 1000.0, delta=10.0)
        self.assertEqual(hidden, [])

    def test_a_dim_section_does_not_rescale_an_ordinary_bright_one(self):
        # a bright section (9 mm², noise, not saturated) with a faint glow round it, and a dim one apart:
        # the channel stays on the bright one's scale, so its area is the section and not the glow
        from scipy import ndimage as ndi
        rng = np.random.default_rng(0)
        m = np.zeros((1024, 1024))
        m[300:600, 300:600] = 1.0
        dim = np.zeros(m.shape)
        dim[750:850, 750:850] = 60.0
        c = 50.0 + 2000.0 * np.maximum(m, 0.12 * ndi.gaussian_filter(m, 30)) + dim + rng.normal(0.0, 5.0, m.shape)
        lab, areas = T.split_tissue_labels(T.tissue_signal(c[None]), PX, T.SplitParams())
        self.assertAlmostEqual(areas[int(lab[450, 450])], 9.0, delta=0.45)


if __name__ == '__main__':
    unittest.main()
