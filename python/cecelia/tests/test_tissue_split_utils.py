"""Tissue detection for `editImages.splitTissues` (`cecelia.utils.tissue_split_utils`).

Synthetic slides at 10 µm/px, each built so the expected tissue count follows from the rule under
test, not from running the code: interlaced sections, a thin neck vs a dent, crumbs of a torn section,
dust, reading order, and the masks never overlapping."""
import unittest
from unittest import mock

import numpy as np

from cecelia.utils import tissue_split_utils as T

PX = 10.0   # µm per pixel


def _params(**kw):
    p = T.SplitParams()
    for k, v in kw.items():
        setattr(p, k, v)
    return p


def _split(img, **kw):
    return T.split_tissue_labels(img.astype(np.float32), PX, _params(**kw))


class TestSplitTissueLabels(unittest.TestCase):

    def test_two_separate_sections(self):
        img = np.zeros((300, 400))
        img[20:120, 20:150] = 1
        img[150:280, 220:380] = 1
        lab, areas = _split(img)
        self.assertEqual(len(areas), 2)

    def test_interlaced_sections_have_disjoint_masks(self):
        # two L-shapes whose bounding boxes overlap, 200 µm apart: the masks must not share a pixel,
        # and each must cover its own L
        img = np.zeros((300, 300))
        img[20:260, 20:80] = 1;  img[200:260, 20:200] = 1        # L
        img[20:80, 100:280] = 1; img[20:180, 220:280] = 1        # rotated L, 20 px from the first
        lab, areas = _split(img)
        self.assertEqual(len(areas), 2)
        a, b = lab[50, 50], lab[50, 250]
        self.assertNotEqual(a, b)
        self.assertNotEqual(a, 0)
        self.assertTrue((lab[200:260, 20:200] == a).all())
        self.assertTrue((lab[20:180, 220:280] == b).all())

    def test_thin_neck_splits_but_a_dent_does_not(self):
        neck = np.zeros((200, 400))
        neck[40:160, 20:180] = 1
        neck[40:160, 220:380] = 1
        neck[95:105, 180:220] = 1                                 # 10 px bridge, sides 120 px tall
        _, areas = _split(neck)
        self.assertEqual(len(areas), 2)

        dent = np.zeros((200, 400))
        dent[40:160, 20:380] = 1
        dent[40:80, 190:210] = 0                                  # notch a third of the way in
        _, areas = _split(dent)
        self.assertEqual(len(areas), 1)

    def test_split_neck_zero_never_splits(self):
        neck = np.zeros((200, 400))
        neck[40:160, 20:180] = 1
        neck[40:160, 220:380] = 1
        neck[95:105, 180:220] = 1
        _, areas = _split(neck, splitNeck=0)
        self.assertEqual(len(areas), 1)

    def test_crumbs_join_their_section_within_the_gap(self):
        img = np.zeros((300, 400))
        img[50:250, 50:250] = 1                                   # 4 mm² section
        img[100:110, 270:280] = 1                                 # crumbs 200 µm off its edge
        img[150:160, 270:280] = 1
        _, areas = _split(img, mergeGapUm=300, minAreaMm2=0.001)
        self.assertEqual(len(areas), 1)
        _, areas = _split(img, mergeGapUm=100, minAreaMm2=0.001)  # gap too small: crumbs stand alone
        self.assertEqual(len(areas), 3)

    def test_two_close_sections_of_similar_size_stay_apart(self):
        # 200 µm apart, inside the join gap — but neither is a crumb of the other
        img = np.zeros((200, 400))
        img[40:160, 20:180] = 1
        img[40:160, 200:380] = 1
        _, areas = _split(img, mergeGapUm=300)
        self.assertEqual(len(areas), 2)

    def test_dust_and_small_pieces_are_dropped(self):
        img = np.zeros((300, 300))
        img[20:180, 20:180] = 1
        img[10:12, 280:282] = 1                                   # 0.0004 mm²: dust
        img[260:280, 260:280] = 1                                 # 0.04 mm², 800 µm from the section
        _, areas = _split(img, minAreaMm2=0.1)
        self.assertEqual(len(areas), 1)
        _, areas = _split(img, minAreaMm2=0.01)                   # small piece kept, dust still not
        self.assertEqual(len(areas), 2)

    def test_reading_order(self):
        img = np.zeros((400, 400))
        img[20:150, 220:380] = 1                                  # top right
        img[30:160, 20:180] = 1                                   # top left, a little lower
        img[230:380, 120:280] = 1                                 # bottom
        lab, _ = _split(img)
        self.assertEqual([lab[80, 100], lab[80, 300], lab[300, 200]], [1, 2, 3])

    def test_blank_image_finds_nothing(self):
        lab, areas = _split(np.zeros((100, 100)))
        self.assertEqual(areas, {})
        self.assertFalse(lab.any())
        self.assertEqual(lab.dtype, np.uint16)                     # same type as a slide with tissue

    def test_nothing_left_after_dust_or_the_size_floor_is_uint16(self):
        # dust only: with the speck size at 0.05 mm², the 0.0004 mm² speck's smoothed blob (~0.015 mm²)
        # is dust — nothing survives the speck removal
        img = np.zeros((100, 100))
        img[50:52, 50:52] = 1
        with mock.patch.object(T, 'SPECK_MM2', 0.05):
            lab, areas = _split(img)
        self.assertEqual(areas, {})
        self.assertEqual(lab.dtype, np.uint16)
        # a 0.04 mm² piece is not dust, but under a 0.1 mm² floor: nothing kept
        img = np.zeros((100, 100))
        img[40:60, 40:60] = 1
        lab, areas = _split(img, minAreaMm2=0.1)
        self.assertEqual(areas, {})
        self.assertEqual(lab.dtype, np.uint16)

    def test_gap_closing_bridges_a_crack_under_100_um(self):
        # module docstring: the smoothing and gap closing bridge gaps under ~100 µm. A 100 µm crack
        # 800 µm into a 1.2 × 2.2 mm section is inside its outline; a 200 µm one is not
        for width_px, inside in ((10, True), (20, False)):
            img = np.zeros((200, 300))
            img[40:160, 40:260] = 1
            img[40:120, 146:146 + width_px] = 0
            lab, _ = _split(img, marginUm=0)
            self.assertEqual(bool(lab[80, 146 + width_px // 2]), inside, msg=f"{width_px} px")

    def test_section_running_off_the_edge_reaches_the_edge(self):
        # past the image border is unknown, not glass: a section filling the left 1.5 mm from top to
        # bottom is tissue up to the border, not shaved by the gap closing
        img = np.zeros((200, 300))
        img[:, :150] = 1
        lab, areas = _split(img, marginUm=0)
        self.assertEqual(len(areas), 1)
        self.assertTrue((lab[:, :140] == 1).all())

    def test_margin_grows_the_mask_but_not_into_a_neighbour(self):
        img = np.zeros((200, 320))
        img[50:150, 20:140] = 1
        img[50:150, 160:300] = 1                                  # 200 µm apart
        lab, _ = _split(img, marginUm=100, mergeGapUm=0)
        self.assertNotEqual(lab[100, 15], 0)                       # 50 µm outside: grown into
        self.assertEqual(lab[100, 145], lab[100, 100])             # each grows into the gap
        self.assertEqual(lab[100, 155], lab[100, 200])
        self.assertNotEqual(lab[100, 100], lab[100, 200])


class TestGeometry(unittest.TestCase):

    def test_detection_level_is_the_finest_at_least_the_target(self):
        shapes = [(8000, 8000), (4000, 4000), (2000, 2000), (1000, 1000)]
        # level pixels 0.5, 1, 2, 4 µm — none reaches 10, so the coarsest
        self.assertEqual(T.detection_level(shapes, 0.5, target_um=10), 3)
        # level pixels 3, 6, 12, 24 µm — level 2 is the first at least 10
        self.assertEqual(T.detection_level(shapes, 3.0, target_um=10), 2)
        # the ratio is read from the shapes, even for a 1-row level: 20 rows → 1 row is 20 µm at 1 µm
        self.assertEqual(T.detection_level([(20, 20), (1, 1), (1, 1)], 1.0, target_um=15), 1)

    def test_detection_level_reads_the_pixel_size_from_y(self):
        # a non-square slide: level k's pixel is px × (full Y / level-k Y). 1000 × 4000 rows × cols at
        # 4 µm: levels at 4, 8, 16, 32 µm → level 2 is the first at least 10 µm
        shapes = [(1000, 4000), (500, 2000), (250, 1000), (125, 500)]
        self.assertEqual(T.detection_level(shapes, 4.0, target_um=10), 2)

    def test_detection_level_exactly_at_the_target(self):
        # "at least the target": a level whose pixel is exactly 10 µm is the one picked
        shapes = [(8000, 8000), (4000, 4000), (2000, 2000), (1000, 1000)]
        self.assertEqual(T.detection_level(shapes, 2.5, target_um=10), 2)   # 2.5, 5, 10, 20 µm

    def test_labels_block_maps_full_resolution_to_detection_pixels(self):
        lab = np.array([[1, 2], [3, 4]], np.uint16)
        out = T.labels_block(lab, (10.0, 10.0), np.array([0, 9, 10, 19]), np.array([5, 15]))
        self.assertEqual(out.tolist(), [[1, 2], [1, 2], [3, 4], [3, 4]])
        # a full-resolution row past the detection grid's last row maps to that last row
        out = T.labels_block(lab, (10.0, 10.0), np.array([25]), np.array([0]))
        self.assertEqual(out.tolist(), [[3]])

    def test_largest_share_of_the_image(self):
        # a 100 × 200 detection grid at 10 µm/px = 2 mm²; a 0.5 mm² tissue is a quarter of it
        det = T.Detection(np.zeros((100, 200), np.uint16), 0, (2.0, 2.0), (200, 400), 10.0,
                          [T.Tissue(1, 0.5, (0, 1, 0, 1)), T.Tissue(2, 0.1, (0, 1, 0, 1))])
        self.assertAlmostEqual(det.largest_share(), 0.25)

    def test_boxes_in_full_resolution(self):
        lab = np.zeros((10, 10), np.uint16)
        lab[2:5, 3:7] = 1
        (t,) = T.tissues_from_labels(lab, {1: 0.5}, (4.0, 4.0), (40, 40))
        self.assertEqual(t.box, (8, 20, 12, 28))
        self.assertEqual(t.area_mm2, 0.5)                          # the area passed in for label 1
        self.assertEqual(t.centroid, (3 * 4.0, 4.5 * 4.0))         # rows 2–4, cols 3–6, × 4 px

    def test_boxes_of_two_tissues_on_a_non_square_scan_clamp_to_their_own_axis(self):
        # 10 × 20 detection grid at (4, 3) full-res px per px: 40 × 60, but the scan is 38 × 59 px
        # (its last tile is partial), so a box reaching the grid's edge clamps to the scan's own Y / X
        lab = np.zeros((10, 20), np.uint16)
        lab[0:3, 15:20] = 1                                        # top right, touches the right edge
        lab[7:10, 0:4] = 2                                         # bottom left, touches the bottom
        t1, t2 = T.tissues_from_labels(lab, {1: 0.3, 2: 0.7}, (4.0, 3.0), (38, 59))
        # 1: y 0·4 … 3·4 = 12; x 15·3 = 45 … 20·3 = 60 → the scan's 59 columns
        self.assertEqual((t1.label, t1.area_mm2, t1.box), (1, 0.3, (0, 12, 45, 59)))
        # 2: y 7·4 = 28 … 10·4 = 40 → the scan's 38 rows; x 0 … 4·3 = 12
        self.assertEqual((t2.label, t2.area_mm2, t2.box), (2, 0.7, (28, 38, 0, 12)))
        # centroids: rows 0–2 / cols 15–19 → (1·4, 17·3); rows 7–9 / cols 0–3 → (8·4, 1.5·3)
        self.assertEqual(t1.centroid, (4.0, 51.0))
        self.assertEqual(t2.centroid, (32.0, 4.5))

    def test_tissue_too_small_for_an_interior_is_its_outline(self):
        # `_tissue_areas` docstring: a tissue too small to have an interior is its outline — the
        # outline's pixel count, whatever its signal
        own = np.zeros((20, 20), np.int32)
        own[5:8, 5:8] = 1
        signal = np.where(own > 0, 0.5, 0.0)
        self.assertEqual(T._tissue_areas(own, signal, inset_px=5)[1], 9)

    def _dusty_plane(self):
        """80 × 80 glass at 0 with 300 isolated dust pixels at 1000, 4 px apart (grown by a pixel, each
        is a 9-px region), all below row 20."""
        c = np.zeros((80, 80))
        c[20:80:4, 2:80:4] = 1000.0
        return c

    def test_tissue_level_is_the_section_not_the_dust(self):
        # `_tissue_level` docstring: the median of the above-cut pixels in regions of at least
        # DUST_MAX_PX (100) once grown by a pixel. A solid 8 × 8 section grows to 10 × 10 = 100 px:
        # tissue, at 10, though the dust outnumbers it
        self.assertEqual(T.DUST_MAX_PX, 100)
        scanned = np.ones((80, 80), bool)
        c = self._dusty_plane()
        c[2:10, 2:10] = 10.0
        self.assertEqual(T._tissue_level(c, scanned, 5.0), 10.0)
        # speckled: every other pixel of a 20 × 20 patch (200 px) — one region once grown
        c = self._dusty_plane()
        c[0:20:2, 30:50] = 10.0
        c[1:20:2, 31:50:2] = 10.0
        c[0:20:2, 31:50:2] = 0.0
        self.assertEqual(T._tissue_level(c, scanned, 5.0), 10.0)

    def test_tissue_level_counts_only_pixels_above_the_cut(self):
        # a 20 × 20 region AT the cut (10) is not above it; the 8 × 8 one at 20 is the tissue
        c = np.zeros((80, 80))
        c[2:22, 2:22] = 10.0
        c[40:48, 40:48] = 20.0
        self.assertEqual(T._tissue_level(c, np.ones((80, 80), bool), 10.0), 20.0)

    def test_tissue_level_without_a_section_is_the_995th_percentile(self):
        # a 7 × 7 section grows to 81 px, under DUST_MAX_PX: no tissue region → the 99.5th percentile
        # of the scanned pixels, here the dust (300 of 6400 pixels)
        scanned = np.ones((80, 80), bool)
        c = self._dusty_plane()
        c[2:9, 2:9] = 10.0
        self.assertEqual(T._tissue_level(c, scanned, 5.0), 1000.0)
        # only the scanned pixels count: with the dust unscanned the percentile is the glass
        self.assertEqual(T._tissue_level(c, c < 100, 5.0), 10.0)

    def test_a_flat_channel_has_no_signal(self):
        # one value everywhere: no contrast against the glass, so nothing is tissue
        self.assertFalse(T.tissue_signal(np.full((1, 40, 40), 7.0)).any())

    def test_tissue_signal_ignores_blank_channels(self):
        planes = np.ones((3, 40, 40))                              # glass at 1 in every channel
        planes[0, 10:20, 10:20] = 100
        planes[2, 25:30, 25:30] = 7
        sig = T.tissue_signal(planes)
        self.assertAlmostEqual(float(sig[15, 15]), 0.5)            # 1 of the 2 channels with contrast
        self.assertAlmostEqual(float(sig[27, 27]), 0.5)
        self.assertEqual(float(sig[0, 0]), 0.0)                    # glass


class TestAgglomerate(unittest.TestCase):
    """`_agglomerate` on hand-built pieces: `dist` is a hand-set map, the saddles and peaks follow
    from its docstring (saddle = highest value on the shared border; peak = a piece's largest)."""

    LAB = np.array([[1, 1, 2, 2],
                    [3, 3, 3, 3],
                    [3, 3, 3, 3]])
    # 1|2 border: min(9, 9) = 9. 1|3: max(min(10, 6), min(9, 6)) = 6. 2|3: max(min(9, 1), min(10, 1))
    # = 1. Every peak is 10.
    DIST = np.array([[10., 9., 9., 10.],
                     [6., 6., 1., 1.],
                     [10., 10., 10., 10.]])

    def test_merged_pieces_meet_a_neighbour_at_their_widest_neck(self):
        # neck ratio 0.5: 1+2 join first (9/10). Their shared border with 3 is the union of 1|3 and
        # 2|3, whose highest value is 6 → 6/10 ≥ 0.5, so 3 joins too: one tissue
        out = T._agglomerate(self.LAB, self.DIST, 0.5, 0)
        self.assertEqual(len(np.unique(out)), 1)

    def test_the_neck_test_is_scale_free(self):
        # the ratio saddle / peak does not change when every distance is scaled
        for scale in (0.1, 1.0, 10.0):
            out = T._agglomerate(self.LAB, self.DIST * scale, 0.5, 0)
            self.assertEqual(len(np.unique(out)), 1, msg=f"scale {scale}")
        # 2 alone against 3 (the right half of the pieces above): neck 1 / peak 10 = 0.1 < 0.5, at
        # any scale
        for scale in (0.1, 1.0):
            out = T._agglomerate(self.LAB[:, 2:], self.DIST[:, 2:] * scale, 0.5, 0)
            self.assertEqual(len(np.unique(out)), 2, msg=f"scale {scale}")


if __name__ == '__main__':
    unittest.main()
