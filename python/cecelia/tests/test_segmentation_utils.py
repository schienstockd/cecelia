"""Unit tests for the pure segment-count helper (cecelia.utils.segmentation_utils.count_labels).

Pure/headless — no zarr, no cellpose. Pins that the objective cell count = distinct non-zero label
IDs (background 0 ignored, repeats collapsed, non-contiguous IDs handled), which is what the QC
sidecar banks for segmentation."""
import unittest

import numpy as np


class TimeStepsTest(unittest.TestCase):
    """`_time_steps` — the preview's frame budget for the whole-image normalisation statistic.

    The statistic costs ~30 s on a single-level timelapse, which is the entire latency of a preview
    whose inference is 0.35 s. Striding time is safe in a specific way worth pinning: it trades only
    TEMPORAL coverage, so it is an **identity** on a single-timepoint image — a large tiled mosaic,
    which is exactly the case that most needs a global window (per-tile normalisation there makes the
    segmentation visibly patchy).

    It returns `steps` for `intensity_utils.channel_histograms`, so a frame is counted when its index
    is in `range(0, n_t, stride)`.
    """

    class _Seg:
        def __init__(self, t_idx):
            self.dim_utils = type("D", (), {"dim_idx": lambda _s, ax: t_idx if ax == "T" else None})()
        _time_steps = None      # bound below

    def _seg(self, t_idx):
        from cecelia.utils.segmentation_utils import SegmentationUtils
        s = self._Seg(t_idx)
        s._time_steps = SegmentationUtils._time_steps.__get__(s)
        return s

    @staticmethod
    def _kept(n_t, steps, t_idx=0):
        return len(range(0, n_t, steps.get(t_idx, 1)))

    def test_no_budget_is_exact(self):
        for budget in (None, 0):
            self.assertEqual(self._seg(0)._time_steps((201, 2, 8, 8), budget), {})

    def test_strides_down_to_at_most_the_budget(self):
        for budget in (50, 20, 10, 5, 2):
            got = self._kept(201, self._seg(0)._time_steps((201, 2, 8, 8), budget))
            self.assertLessEqual(got, budget, f"budget {budget} exceeded ({got} frames)")
            self.assertGreater(got, 0)

    def test_identity_when_there_are_fewer_frames_than_the_budget(self):
        self.assertEqual(self._seg(0)._time_steps((5, 2, 8, 8), 20), {})

    def test_identity_for_a_single_timepoint_mosaic(self):
        # the large-tiled-image case: nothing is given up, so a global window stays global
        self.assertEqual(self._seg(0)._time_steps((1, 2, 4096, 4096), 20), {})

    def test_identity_when_the_image_has_no_time_axis(self):
        self.assertEqual(self._seg(None)._time_steps((2, 64, 64), 20), {})

    def test_spatial_coverage_is_never_reduced(self):
        # only the time axis is strided, and every frame it keeps is counted WHOLE — that is what
        # makes this safe for tiled images
        from cecelia.utils import intensity_utils
        arr = np.arange(201 * 4 * 6, dtype=np.uint16).reshape(201, 1, 4, 6)
        steps = self._seg(0)._time_steps(arr.shape, 10)
        self.assertEqual(set(steps), {0})
        hist = intensity_utils.channel_histograms(arr, 1, steps=steps)[0]
        np.testing.assert_array_equal(
            hist, np.bincount(arr[::steps[0]].ravel(), minlength=2 ** 16))

import numpy as np

from cecelia.utils.segmentation_utils import count_labels


class TestCountLabels(unittest.TestCase):
    def test_counts_distinct_nonzero(self):
        arr = np.array([[0, 1, 1], [2, 2, 0], [3, 0, 3]], dtype=np.uint32)
        self.assertEqual(count_labels(arr), 3)          # ids 1,2,3

    def test_background_only_is_zero(self):
        self.assertEqual(count_labels(np.zeros((4, 4), dtype=np.uint32)), 0)

    def test_non_contiguous_ids(self):
        # ids need not be 1..N (post-processing removes objects → gaps); count the distinct ones
        arr = np.array([10, 10, 500, 0, 7], dtype=np.uint32)
        self.assertEqual(count_labels(arr), 3)          # ids 7,10,500

    def test_3d_timecourse_like(self):
        # globally-unique ids across a stack → total object instances
        arr = np.zeros((2, 3, 3), dtype=np.uint32)
        arr[0, 0, 0] = 1
        arr[0, 1, 1] = 2
        arr[1, 2, 2] = 3
        self.assertEqual(count_labels(arr), 3)


class TestObjectStats(unittest.TestCase):
    """`label_sizes` + `object_stats` — the raw numbers the `seg.*` QC findings are computed from
    (thresholds live in Julia, `segmentation.jl`)."""

    def test_label_sizes_matches_count_labels(self):
        from cecelia.utils.segmentation_utils import label_sizes
        arr = np.array([[0, 1, 1], [2, 2, 2], [0, 0, 9]], dtype=np.uint32)
        self.assertEqual(list(label_sizes(arr)), [2, 3, 1])     # ids 1, 2, 9 in id order
        self.assertEqual(label_sizes(arr).size, count_labels(arr))
        self.assertEqual(label_sizes(np.zeros((3, 3), dtype=np.uint32)).size, 0)

    def test_2d_equivalent_diameter_is_the_equal_area_circle(self):
        from cecelia.utils.segmentation_utils import object_stats
        # a 10 um circle at 0.5 um/px covers pi*25/0.25 = 314.16 px
        area_px = np.pi * 25 / 0.25
        s = object_stats([np.array([area_px] * 3), np.array([area_px])], (0.5, 0.5, 1.0), False)
        self.assertEqual(s['frameCounts'], [3, 1])
        self.assertEqual(s['nObjects'], 4)
        self.assertEqual(len(s['eqDiameterUm']), 101)
        self.assertAlmostEqual(s['eqDiameterUm'][50], 10.0, places=6)

    def test_3d_equivalent_diameter_is_the_equal_volume_sphere(self):
        from cecelia.utils.segmentation_utils import object_stats
        # a 10 um sphere at 0.5 x 0.5 x 2 um voxels holds (pi/6 * 1000) / 0.5 voxels
        vox = (np.pi / 6 * 1000) / (0.5 * 0.5 * 2.0)
        s = object_stats([np.array([vox])], (0.5, 0.5, 2.0), True)
        self.assertAlmostEqual(s['eqDiameterUm'][50], 10.0, places=6)
        self.assertTrue(s['is3D'])

    def test_no_objects_has_counts_but_no_sizes(self):
        from cecelia.utils.segmentation_utils import object_stats
        s = object_stats([np.zeros(0), np.zeros(0)], (1.0, 1.0, 1.0), False)
        self.assertEqual(s['frameCounts'], [0, 0])
        self.assertNotIn('eqDiameterUm', s)
        self.assertEqual(object_stats([], (1.0, 1.0, 1.0), False)['nObjects'], 0)

    def test_partial_calibration_leaves_the_diameter_out(self):
        # XY calibrated, no Z size: a 1 µm stand-in for Z gives a diameter in no unit, which the
        # QC would judge against `cellDiameter`. Leave it out; the size findings then skip.
        from cecelia.utils.segmentation_utils import object_stats
        s = object_stats([np.array([1000.0])], (0.5, 0.5, None), True)
        self.assertEqual(s['nObjects'], 1)
        self.assertNotIn('eqDiameterUm', s)
        # 2D never spans Z, so a missing Z size does not matter there
        self.assertIn('eqDiameterUm', object_stats([np.array([100.0])], (0.5, 0.5, None), False))
        # no calibration at all: voxels, as the runner reads `cellDiameter` on such an image
        s = object_stats([np.array([np.pi / 6 * 1000])], (None, None, None), True)
        self.assertAlmostEqual(s['eqDiameterUm'][50], 10.0, places=6)


class PostProcessOnACropTest(unittest.TestCase):
    """`post_process` on a CROP — the task preview's case.

    The preview runs the run's own label modifications over the visible region, so tuning
    `minCellSize`/`labelExpansion` shows something. Two of those steps read the array edge as the
    IMAGE edge, which on a crop it usually isn't, and both errors point the same way: fewer cells than
    the run produces. `real_border` is what tells them apart, and `None` must reproduce the run's
    behaviour exactly — that is the part a regression would break silently.

    Headless: `post_process` needs only the params it reads off `self`, so it is driven against a stub.
    """

    @staticmethod
    def _seg(**params):
        from cecelia.utils.segmentation_utils import SegmentationUtils
        seg = SegmentationUtils.__new__(SegmentationUtils)     # no zarr/taskDir needed
        for k, v in dict(label_erosion=0, label_expansion=0, label_smoothing=0.0,
                         min_cell_size=0, cell_size_max=0,
                         clear_depth=False, clear_touching_border=False).items():
            setattr(seg, k, params.get(k, v))
        return seg

    @staticmethod
    def _mask():
        """A 10×10 plane: one label per interesting position."""
        a = np.zeros((10, 10), dtype=np.uint32)
        a[4:6, 0:2] = 1        # touches X-lo only
        a[0:2, 4:6] = 2        # touches Y-lo only
        a[4:6, 4:6] = 3        # interior
        a[4:6, 8:10] = 4       # touches X-hi only
        return a

    def _run(self, seg, arr, real_border=None):
        out = seg.post_process(arr, ['Y', 'X'], None, 1, False, real_border=real_border)
        return set(int(x) for x in np.unique(out) if x > 0)

    # ── the run's behaviour must be untouched ────────────────────────────────
    def test_no_real_border_clears_every_edge_as_before(self):
        seg = self._seg(clear_touching_border=True)
        self.assertEqual(self._run(seg, self._mask()), {3})     # only the interior label survives

    def test_no_real_border_judges_every_label_on_its_own_size(self):
        seg = self._seg(min_cell_size=5)                        # every label is 4 px
        self.assertEqual(self._run(seg, self._mask()), set())

    # ── the crop's behaviour ─────────────────────────────────────────────────
    def test_only_a_real_image_edge_is_cleared(self):
        # the crop sits at the image's top edge; its left/right/bottom are interior
        seg = self._seg(clear_touching_border=True)
        real = {'Y': (True, False), 'X': (False, False)}
        self.assertEqual(self._run(seg, self._mask(), real), {1, 3, 4})   # 2 (at Y-lo) cleared

    def test_no_real_edge_at_all_clears_nothing(self):
        # fully zoomed in: every edge is just where the user stopped looking
        seg = self._seg(clear_touching_border=True)
        real = {'Y': (False, False), 'X': (False, False)}
        self.assertEqual(self._run(seg, self._mask(), real), {1, 2, 3, 4})

    def test_a_clipped_label_is_exempt_from_the_size_filter(self):
        # THE artefact: a cell is small only because the crop cut it, and would be dropped for it
        seg = self._seg(min_cell_size=5)
        real = {'Y': (False, False), 'X': (False, False)}
        self.assertEqual(self._run(seg, self._mask(), real), {1, 2, 4})   # 3, interior, is really small

    def test_a_clipped_label_at_a_REAL_edge_is_still_judged(self):
        # not an artefact: the run sees the same clipping at the image edge, so the filter applies
        seg = self._seg(min_cell_size=5)
        real = {'Y': (True, False), 'X': (False, False)}
        self.assertEqual(self._run(seg, self._mask(), real), {1, 4})      # 2 at Y-lo now dropped too

    def test_the_max_size_filter_exempts_clipped_labels_too(self):
        # symmetric, and the direction that matters: a clipped cell reads SMALLER, so cellSizeMax
        # would wrongly KEEP one the run drops. Exempting is the honest answer either way — the
        # preview must not claim to know a size the crop hid.
        arr = np.zeros((10, 10), dtype=np.uint32)
        arr[0:9, 0:2] = 1       # 18 px, clipped by X-lo
        arr[4:6, 4:6] = 2       # 4 px, interior
        seg = self._seg(cell_size_max=10)
        real = {'Y': (False, False), 'X': (False, False)}
        self.assertEqual(self._run(seg, arr, real), {1, 2})
        self.assertEqual(self._run(seg, arr), {2})        # as the run: 1 is over the max, dropped

    def test_erosion_is_unaffected_by_the_crop(self):
        # purely local, so it needs no edge awareness — pinned so nobody "fixes" it into the mask
        arr = np.zeros((10, 10), dtype=np.uint32)
        arr[3:8, 3:8] = 7
        seg = self._seg(label_erosion=1)
        for real in (None, {'Y': (False, False), 'X': (False, False)}):
            out = seg.post_process(arr.copy(), ['Y', 'X'], None, 1, False, real_border=real)
            self.assertEqual(int((out == 7).sum()), 9)   # 5×5 eroded by 1 → 3×3

    def test_a_partial_real_border_dict_defaults_to_image_edge(self):
        # a caller naming only one axis must not silently get "interior" for the other — defaulting to
        # the image edge keeps the run's meaning when in doubt
        seg = self._seg(clear_touching_border=True)
        self.assertEqual(self._run(seg, self._mask(), {'X': (False, False)}), {1, 3, 4})


class ModelOrderTest(unittest.TestCase):
    """Ascending key order IS run order.

    Which entries run, and in which order, is settled before Python sees it: `_apply_group_order`
    (task.jl) rebuilds the group from the form's `<group>Order`, dropping what will not run and
    renumbering the rest. So the only thing left here is to walk the keys the way the renumbering
    wrote them — numerically, which is the one thing a plain `sorted` gets wrong past nine entries.
    """

    def _order(self, models):
        from cecelia.utils.segmentation_utils import SegmentationUtils
        return SegmentationUtils.model_order(models)

    def test_every_group_runs_ascending(self):
        self.assertEqual(self._order({'1': {}, '0': {}, '2': {}}), ['0', '1', '2'])

    def test_ten_or_more_groups_stay_in_numeric_order(self):
        """`sorted` alone puts '10' before '2', which would silently reorder the passes."""
        self.assertEqual(self._order({str(i): {} for i in range(12)}),
                         [str(i) for i in range(12)])

    def test_a_single_group_is_unchanged(self):
        self.assertEqual(self._order({'0': {}}), ['0'])


class StackedModelGroupsFillTest(unittest.TestCase):
    """Stacking model groups is how multi-pass segmentation is expressed — a second group with a
    smaller diameter picks up what the first missed. Every group's labels are offset by the running
    `max_labels[match_as]`, so a later group's IDs are always numerically larger; merging with
    `np.maximum` therefore let the later group win every overlapping pixel and eat the first pass's
    cells. The merge must fill only unlabelled pixels instead."""

    def _seg(self):
        from cecelia.utils.segmentation_utils import SegmentationUtils
        return SegmentationUtils.__new__(SegmentationUtils)   # no zarr/taskDir needed

    def _write(self, arr, masks):
        self._seg()._write_tile_to_arr(
            arr, masks, 0, None, 0, 1, (slice(0, arr.shape[0]), slice(0, arr.shape[1])))
        return arr

    def test_later_group_does_not_overwrite_an_earlier_one(self):
        first = np.zeros((4, 4), dtype=np.uint32)
        first[:, :2] = 3                      # pass 1 found a cell, label 3
        second = np.zeros((4, 4), dtype=np.uint32)
        second[:, :3] = 9                     # pass 2 overlaps it AND extends right, label 9 > 3

        out = self._write(first.copy(), second)

        self.assertTrue((out[:, :2] == 3).all(), 'pass 1 labels were overwritten by pass 2')
        self.assertTrue((out[:, 2] == 9).all(), 'pass 2 did not fill the unlabelled gap')
        self.assertTrue((out[:, 3] == 0).all())

    def test_writing_into_empty_is_unchanged(self):
        """Within one group the write regions are disjoint, so the destination is always 0 and the
        behaviour must be identical to the previous np.maximum merge."""
        masks = np.array([[0, 1], [2, 2]], dtype=np.uint32)
        out = self._write(np.zeros((2, 2), dtype=np.uint32), masks)
        np.testing.assert_array_equal(out, masks)

    def test_zero_in_the_later_group_never_erases(self):
        """A later group predicting background must not delete an earlier group's cell."""
        first = np.full((3, 3), 5, dtype=np.uint32)
        out = self._write(first.copy(), np.zeros((3, 3), dtype=np.uint32))
        self.assertTrue((out == 5).all())


class WindowFramesTest(unittest.TestCase):
    """`_window_frames` carries the previous temporal window's frames into the next one.

    Consecutive windows of a tile share all but one frame, so only the new ones are read. What must
    not change is the window itself — and a frame read under a different tile, z span or channel
    set is a different frame, however equal its timepoint."""

    # T=7, radius 2: the windows the base builds, truncated at both ends
    SPANS = [(0, 2), (0, 3), (0, 4), (1, 5), (2, 6), (3, 6), (4, 6)]

    def setUp(self):
        from cecelia.utils.segmentation_utils import SegmentationUtils
        self.seg = SegmentationUtils.__new__(SegmentationUtils)
        self.seg._prev_window = None
        self.movie = np.random.default_rng(1).integers(0, 4000, (7, 2, 3, 5, 6), dtype=np.uint16)
        self.reads = []

    def _read(self, t2):
        self.reads.append(t2)
        return self.movie[t2].copy()

    def test_every_window_equals_a_fresh_read(self):
        for lo, hi in self.SPANS:
            out = self.seg._window_frames(('tile', (0, 3), (0, 1)), lo, hi, self._read)
            np.testing.assert_array_equal(out, self.movie[lo:hi + 1])

    def test_each_frame_is_read_once(self):
        for lo, hi in self.SPANS:
            self.seg._window_frames(('tile', (0, 3), (0, 1)), lo, hi, self._read)
        self.assertEqual(self.reads, list(range(7)))

    def test_a_different_tile_z_span_or_channel_set_reads_afresh(self):
        self.seg._window_frames(('tile', (0, 3), (0, 1)), 0, 4, self._read)
        for key in (('other', (0, 3), (0, 1)), ('tile', (1, 3), (0, 1)), ('tile', (0, 3), (1,))):
            self.seg._prev_window = None
            self.seg._window_frames(('tile', (0, 3), (0, 1)), 0, 4, self._read)
            self.reads.clear()
            self.seg._window_frames(key, 1, 5, self._read)
            self.assertEqual(self.reads, [1, 2, 3, 4, 5], f'{key} was served from another region')


class LabelSmoothingTest(unittest.TestCase):
    """`labelSmoothing` rounds a wrinkled outline. The constraints are what make it safe to run over
    a whole label image rather than one mask at a time."""

    def _seg(self, sigma):
        from cecelia.utils.segmentation_utils import SegmentationUtils

        class _Stub(SegmentationUtils):
            def predict_slice(self, tile, model_params, norm_params=None, window=None):
                raise NotImplementedError

        return _Stub({'taskDir': '/tmp', 'labelSmoothing': sigma}, None)

    @staticmethod
    def _wrinkled(n=60, r=16, teeth=3):
        """A disc with a comb of one-pixel teeth — pure boundary noise, no shape."""
        yy, xx = np.ogrid[:n, :n]
        vol = np.where((yy - n // 2) ** 2 + (xx - n // 2) ** 2 <= r ** 2, 1, 0).astype(np.uint32)
        vol[::2, n // 2 - r - teeth: n // 2 - r + 1] = 1        # teeth sticking out to the left
        return vol

    @staticmethod
    def _perimeter(mask):
        m = mask.astype(bool)
        return int((m[:, 1:] != m[:, :-1]).sum() + (m[1:] != m[:-1]).sum())

    def test_default_is_a_no_op(self):
        """Off by default — it changes every shape descriptor, so it must never happen silently."""
        vol = self._wrinkled()
        np.testing.assert_array_equal(self._seg(0.0)._smooth_labels(vol, 0.0, False), vol)

    def test_it_shortens_a_wrinkled_boundary(self):
        vol = self._wrinkled()
        out = self._seg(1.5)._smooth_labels(vol, 1.5, False)
        self.assertLess(self._perimeter(out == 1), self._perimeter(vol == 1))
        # …without gutting it: this is cosmetic, not a size filter
        self.assertGreater((out == 1).sum(), 0.8 * (vol == 1).sum())

    def test_a_label_never_takes_a_neighbours_pixels(self):
        """Two touching labels: smoothing must not move area across the shared boundary.

        On a cytoplasmic reporter cells touch constantly, so a label bulging into its neighbour is a
        measurement error, not a cosmetic one.
        """
        vol = np.zeros((40, 40), np.uint32)
        vol[5:35, 5:20] = 1
        vol[5:35, 20:35] = 2
        vol[5:35:2, 19] = 2          # ragged shared edge
        out = self._seg(2.0)._smooth_labels(vol, 2.0, False)
        # no pixel that belonged to one label may end up owned by the other
        self.assertEqual(int(((vol == 1) & (out == 2)).sum()), 0)
        self.assertEqual(int(((vol == 2) & (out == 1)).sum()), 0)

    def test_result_does_not_depend_on_label_numbering(self):
        """The guard reads the ORIGINAL volume, so processing order cannot matter."""
        vol = np.zeros((40, 40), np.uint32)
        vol[5:20, 5:20] = 7
        vol[22:35, 22:35] = 3
        swapped = np.where(vol == 7, 3, np.where(vol == 3, 7, 0)).astype(np.uint32)
        a = self._seg(1.5)._smooth_labels(vol, 1.5, False)
        b = self._seg(1.5)._smooth_labels(swapped, 1.5, False)
        np.testing.assert_array_equal(a == 7, b == 3)
        np.testing.assert_array_equal(a == 3, b == 7)

    def test_a_tiny_label_survives(self):
        """Smoothing must never delete an object — that is `minCellSize`, which says so."""
        vol = np.zeros((30, 30), np.uint32)
        vol[15, 15] = 1                     # a single pixel; any blur wipes it
        out = self._seg(3.0)._smooth_labels(vol, 3.0, False)
        self.assertIn(1, np.unique(out))

    def test_3d_smooths_in_plane_only(self):
        """Voxels are ~6x anisotropic; blurring across z would move the object between planes."""
        vol = np.zeros((5, 40, 40), np.uint32)
        vol[2, 10:30, 10:30] = 1            # present on ONE plane only
        out = self._seg(2.0)._smooth_labels(vol, 2.0, True)
        for z in (0, 1, 3, 4):
            self.assertEqual(int((out[z] == 1).sum()), 0, f'label leaked onto plane {z}')
        self.assertGreater(int((out[2] == 1).sum()), 0)


class PhysicalUnitsTest(unittest.TestCase):
    """Every spatial param is MICRONS. A pixel value silently means something else the moment the
    zoom changes, which defeats the one-value-per-set rule the parameter design rests on."""

    class _Dim:
        def __init__(self, x=0.5, y=0.5):
            self._x, self._y = x, y

        def im_physical_size_um(self, axis, default=1.0):  # the fakes' sizes are already µm
            return self.im_physical_size(axis)
        def im_physical_size(self, ax, default=1.0):
            return self._x if ax == 'x' else self._y

    def _seg(self, params, px=0.5):
        from cecelia.utils.segmentation_utils import SegmentationUtils

        class _Stub(SegmentationUtils):
            def predict_slice(self, *a, **k):
                raise NotImplementedError

        return _Stub({'taskDir': '/tmp', **params}, self._Dim(px, px))

    def test_lengths_convert_by_pixel_size(self):
        seg = self._seg({'labelSmoothing': 2.0}, px=0.5)     # 0.5 um/px → 2 um = 4 px
        self.assertAlmostEqual(seg.label_smoothing, 4.0)

    def test_areas_convert_by_pixel_AREA_not_by_length(self):
        """The mistake this catches: dividing an area by the pixel SIZE instead of the pixel area,
        which is silently 2x off at 0.5 um/px and worse elsewhere."""
        seg = self._seg({'minCellSize': 10.0}, px=0.5)       # 10 um^2 / 0.25 um^2 per px = 40 px
        self.assertEqual(seg.min_cell_size, 40)
        self.assertNotEqual(seg.min_cell_size, 20)           # what a length conversion would give

    def test_off_stays_off(self):
        seg = self._seg({'minCellSize': 0, 'cellSizeMax': 0,
                         'labelExpansion': 0, 'labelErosion': 0, 'labelSmoothing': 0}, px=0.5)
        self.assertEqual((seg.min_cell_size, seg.cell_size_max), (0, 0))
        self.assertEqual((seg.label_expansion, seg.label_erosion), (0, 0))
        self.assertEqual(seg.label_smoothing, 0.0)

    def test_a_set_radius_never_rounds_away_to_off(self):
        """A control the user moved must do something; rounding 0.3 px to 0 reads as broken."""
        seg = self._seg({'labelExpansion': 0.1}, px=1.0)      # 0.1 px
        self.assertEqual(seg.label_expansion, 1)

    def test_missing_calibration_falls_back_to_one_um_per_px(self):
        """An uncalibrated image must not crash or silently scale by zero — um and px coincide."""
        from cecelia.utils.segmentation_utils import SegmentationUtils

        class _Stub(SegmentationUtils):
            def predict_slice(self, *a, **k):
                raise NotImplementedError

        seg = _Stub({'taskDir': '/tmp', 'labelExpansion': 3.0}, None)
        self.assertEqual(seg.label_expansion, 3)


class IouMatrixOracleTest(unittest.TestCase):
    """`_compute_iou_matrix` — the O(pixels) histogram must agree EXACTLY with the O(labels²)
    pairwise form it replaced.

    The rewrite is a pure performance change (the old form spent ~27 s on one 590×590 plane at
    400×400 labels, once per timepoint), so the thing worth pinning is that nothing about the RESULT
    moved: identical IoU values mean identical seam joins (`_stitch_tile_seams`). The previous implementation is kept here
    verbatim as the oracle — that is the entire point of this testset, so do not "simplify" it to
    call the new code.
    """

    @staticmethod
    def _oracle(a, b):
        """The previous pairwise implementation, verbatim. The reference, not a reimplementation."""
        labels_a = np.unique(a[a > 0])
        labels_b = np.unique(b[b > 0])
        if len(labels_a) == 0 or len(labels_b) == 0:
            return np.zeros((len(labels_a), len(labels_b))), labels_a, labels_b

        a_counts = {int(la): int(np.sum(a == la)) for la in labels_a}
        b_counts = {int(lb): int(np.sum(b == lb)) for lb in labels_b}
        iou_mat = np.zeros((len(labels_a), len(labels_b)), dtype=np.float32)

        for i, la in enumerate(labels_a):
            a_mask = a == la
            for j, lb in enumerate(labels_b):
                inter = int(np.sum(a_mask & (b == lb)))
                if inter > 0:
                    union = a_counts[int(la)] + b_counts[int(lb)] - inter
                    iou_mat[i, j] = inter / union

        return iou_mat, labels_a, labels_b

    @staticmethod
    def _actual(a, b):
        from cecelia.utils.segmentation_utils import SegmentationUtils
        # Reads nothing off self, so bind it to nothing rather than build a whole SegmentationUtils.
        return SegmentationUtils._compute_iou_matrix(None, a, b)

    def _assert_matches_oracle(self, a, b, msg=''):
        exp, la_e, lb_e = self._oracle(a, b)
        got, la_g, lb_g = self._actual(a, b)
        np.testing.assert_array_equal(la_g, la_e, err_msg=f'labels_a differ {msg}')
        np.testing.assert_array_equal(lb_g, lb_e, err_msg=f'labels_b differ {msg}')
        self.assertEqual(got.shape, exp.shape, msg)
        np.testing.assert_allclose(got, exp, rtol=0, atol=1e-6, err_msg=f'IoU differ {msg}')
        return got

    @staticmethod
    def _blobs(shape, n_side, first_label=1, step=1):
        """A grid of square blobs — n_side² compact labels, the shape a segmented field really has.

        `first_label`/`step` make the ids non-contiguous on purpose: cellpose leaves gaps, and an
        implementation that indexes by raw label value instead of by rank breaks on exactly that.
        """
        h, w = shape
        yy, xx = np.mgrid[0:h, 0:w]
        cell = (yy * n_side // h) * n_side + (xx * n_side // w)
        return (first_label + cell * step).astype(np.int32)

    def test_partial_overlap_is_identical(self):
        """The real case: cyto and nuc labels covering the same field at a small offset."""
        a = self._blobs((64, 64), 4)
        b = np.roll(a, (3, 5), axis=(0, 1))
        self._assert_matches_oracle(a, b, 'partial overlap')

    def test_non_contiguous_label_ids(self):
        """Label ids with gaps (5, 12, 19, …) must index by rank, not by value."""
        a = self._blobs((48, 48), 4, first_label=5, step=7)
        b = np.roll(self._blobs((48, 48), 4, first_label=101, step=13), 2, axis=0)
        got = self._assert_matches_oracle(a, b, 'non-contiguous ids')
        self.assertTrue((got > 0).any(), 'fixture should overlap, else it proves nothing')

    def test_background_is_excluded_from_both_maps(self):
        """Zero is background in both maps, never a label — and it is most of a real plane."""
        a = self._blobs((40, 40), 4)
        b = np.roll(a, 4, axis=1)
        a[:, :12] = 0
        b[20:, :] = 0
        self._assert_matches_oracle(a, b, 'with background')

    def test_identical_maps_give_a_unit_diagonal(self):
        """A label against itself is IoU 1.0 exactly — no floating-point drift from the new form."""
        a = self._blobs((32, 32), 4)
        got = self._assert_matches_oracle(a, a, 'identity')
        np.testing.assert_array_equal(np.diag(got), np.ones(16, dtype=np.float32))

    def test_disjoint_maps_are_all_zero(self):
        """Nothing co-occurs — every pair must be 0, not NaN from a zero union."""
        a = np.zeros((20, 20), dtype=np.int32)
        b = np.zeros((20, 20), dtype=np.int32)
        a[:8, :8] = 1
        a[:8, 12:] = 2
        b[12:, :8] = 3
        got = self._assert_matches_oracle(a, b, 'disjoint')
        self.assertEqual(got.shape, (2, 1))
        self.assertFalse(np.isnan(got).any())
        self.assertEqual(got.sum(), 0.0)

    def test_empty_maps(self):
        """No labels on one or both sides — shape must still be (na, nb) so the caller can index."""
        empty = np.zeros((10, 10), dtype=np.int32)
        full = self._blobs((10, 10), 2)
        for a, b, shape in ((empty, full, (0, 4)), (full, empty, (4, 0)), (empty, empty, (0, 0))):
            got, la, lb = self._actual(a, b)
            self.assertEqual(got.shape, shape)
            self.assertEqual((len(la), len(lb)), shape)

    def test_three_dimensional_volume(self):
        """`_match_nuc_cyto` hands whole z-stacks in, not planes."""
        a = np.stack([self._blobs((24, 24), 3) for _ in range(5)])
        b = np.roll(a, (1, 2), axis=(1, 2))
        self._assert_matches_oracle(a, b, '3D')

    def test_is_not_quadratic_in_label_count(self):
        """The complexity itself, which is the whole point of the change.

        400×400 labels took ~27 s pairwise. The budget below is ~250× the expected runtime and
        ~5× under the OLD one, so it flags a regression to quadratic without being a timing race.
        """
        import time
        a = self._blobs((512, 512), 20)          # 400 labels
        b = np.roll(a, (3, 5), axis=(0, 1))      # 400 labels, partial overlap
        t0 = time.perf_counter()
        got, la, lb = self._actual(a, b)
        elapsed = time.perf_counter() - t0
        self.assertEqual(got.shape, (400, 400))
        self.assertLess(elapsed, 5.0, f'400x400 labels took {elapsed:.2f}s — quadratic again?')


class NucleusMatchingTest(unittest.TestCase):
    """`_match_nuc_cyto` / `match_nuclei_to_cells`: one-to-one over the pairs where at least
    `match_threshold` of the nucleus lies in the cell; as many cells matched as possible, then the most
    shared pixels. Expected values come from that definition: a nucleus wholly inside its cell has
    coverage 1.0, whatever fraction of the cell it covers."""

    def _match(self, cyto, nuc, threshold=0.5, remove_unmatched=False):
        from types import SimpleNamespace
        from cecelia.utils.segmentation_utils import SegmentationUtils
        me = SimpleNamespace(match_threshold=threshold, remove_unmatched=remove_unmatched,
                             _nuc_match={'cells': 0, 'matched': 0, 'ratios': []})
        c, n = SegmentationUtils._match_nuc_cyto(me, cyto, nuc, None, 1)
        return c, n, me._nuc_match

    def test_small_nucleus_inside_a_large_cell_is_kept(self):
        """The HeLa case: nucleus = 100 px inside a 3600 px cell (IoU 0.028, coverage 1.0)."""
        cyto = np.zeros((80, 80), np.uint32); cyto[10:70, 10:70] = 7
        nuc = np.zeros_like(cyto); nuc[35:45, 35:45] = 3
        _, n, tally = self._match(cyto, nuc, threshold=0.3)
        self.assertEqual(set(np.unique(n)) - {0}, {7})
        self.assertEqual((n == 7).sum(), 100)
        self.assertEqual((tally['cells'], tally['matched']), (1, 1))
        self.assertAlmostEqual(tally['ratios'][0], 100 / 3600)

    def test_nucleus_mostly_outside_its_cell_is_dropped(self):
        """40 of 100 nucleus pixels inside the cell, the rest on background → coverage 0.4 < 0.5."""
        cyto = np.zeros((40, 40), np.uint32); cyto[0:20, 0:20] = 1
        nuc = np.zeros_like(cyto); nuc[10:20, 16:26] = 2
        _, n, tally = self._match(cyto, nuc)
        self.assertEqual(n.sum(), 0)
        self.assertEqual((tally['cells'], tally['matched']), (1, 0))

    def test_cell_with_two_nuclei_keeps_the_larger(self):
        cyto = np.zeros((40, 40), np.uint32); cyto[0:30, 0:30] = 5
        nuc = np.zeros_like(cyto); nuc[2:6, 2:6] = 1; nuc[10:20, 10:20] = 2   # 16 px vs 100 px
        _, n, _ = self._match(cyto, nuc)
        self.assertEqual((n == 5).sum(), 100)

    def test_a_cell_with_no_overlap_gets_no_nucleus_even_at_threshold_zero(self):
        """Threshold 0 still needs shared pixels: cell 2 touches no nucleus."""
        cyto = np.zeros((40, 40), np.uint32); cyto[0:10, 0:10] = 1; cyto[30:40, 30:40] = 2
        nuc = np.zeros_like(cyto); nuc[2:6, 2:6] = 9
        _, n, _ = self._match(cyto, nuc, threshold=0.0)
        self.assertEqual(set(np.unique(n)) - {0}, {1})

    def test_remove_unmatched_still_tallies_the_dropped_cells(self):
        cyto = np.zeros((40, 40), np.uint32); cyto[0:10, 0:10] = 1; cyto[20:30, 20:30] = 2
        nuc = np.zeros_like(cyto); nuc[2:6, 2:6] = 9
        c, _, tally = self._match(cyto, nuc, remove_unmatched=True)
        self.assertEqual(set(np.unique(c)) - {0}, {1})
        self.assertEqual((tally['cells'], tally['matched']), (2, 1))

    def test_the_tally_adds_up_across_timepoints(self):
        from types import SimpleNamespace
        from cecelia.utils.segmentation_utils import SegmentationUtils
        cyto = np.zeros((2, 20, 20), np.uint32); cyto[:, 0:10, 0:10] = 1; cyto[:, 10:20, 10:20] = 2
        nuc = np.zeros_like(cyto); nuc[:, 2:5, 2:5] = 7                  # one nucleus per frame
        me = SimpleNamespace(match_threshold=0.5, remove_unmatched=False,
                             _nuc_match={'cells': 0, 'matched': 0, 'ratios': []})
        SegmentationUtils._match_nuc_cyto(me, cyto, nuc, 0, 2)
        self.assertEqual((me._nuc_match['cells'], me._nuc_match['matched']), (4, 2))

    def test_nuclei_as_large_as_cells_report_a_ratio_near_one(self):
        """Swapped channels: the 'nuclei' are the cells themselves."""
        cyto = np.zeros((40, 40), np.uint32); cyto[0:20, 0:20] = 1; cyto[20:40, 20:40] = 2
        _, _, tally = self._match(cyto, cyto.copy())
        self.assertEqual(tally['ratios'], [1.0, 1.0])


if __name__ == '__main__':
    unittest.main()
