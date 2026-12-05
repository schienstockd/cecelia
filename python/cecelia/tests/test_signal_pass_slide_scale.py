"""The import probe on slide-scale planes (`data_path.measure_signal`, `intensity_utils.channel_histograms`):
memory bounded by patch / row-block reads, not by the plane, and the same answers.

A slide scan's plane is gigapixels per channel; reading it whole (and the photon fit's float copies)
ran a four-channel scan out of memory. The limits are shrunk here so a small array stands in for one.
"""
import unittest
from unittest import mock

import numpy as np
from scipy import ndimage as ndi

from cecelia.utils import data_path, intensity_utils


class _Reads:
    """An array that records the size of every read — what a zarr level would load."""

    def __init__(self, arr):
        self.arr, self.shape, self.dtype, self.ndim = arr, arr.shape, arr.dtype, arr.ndim
        self.largest = 0

    def __getitem__(self, sl):
        out = self.arr[sl]
        self.largest = max(self.largest, out.size)
        return out


def _slide(rng, gain, offset, size=1200, n_c=2):
    """`n_c` channels of Gaussian-blob cells, photons x `gain` + `offset` + read noise, as uint16 (C, Y, X)."""
    out = np.zeros((n_c, size, size), np.uint16)
    for c in range(n_c):
        im = np.zeros((size, size))
        ys, xs = rng.integers(0, size, 600), rng.integers(0, size, 600)
        im[ys, xs] = rng.uniform(20, 200, 600)
        lam = ndi.gaussian_filter(im, 3.0) * 60.0 + 0.3
        out[c] = np.clip(np.round(gain * rng.poisson(lam) + offset + rng.normal(0, 5, lam.shape)), 0, 65535)
    return out


def _channels(arr):
    return [{'saturated': False, 'topValue': int(arr[c].max()), 'noise': {'bgMedian': 100.0}}
            for c in range(arr.shape[0])]


_SMALL = dict(SIGNAL_WHOLE_PLANE_PX=256 * 256, SIGNAL_PATCH_PX=96)


class SignalPassPatches(unittest.TestCase):
    def test_a_large_plane_is_read_in_patches_and_still_finds_the_gain(self):
        arr = _slide(np.random.default_rng(0), gain=10, offset=100)
        reads = _Reads(arr)
        with mock.patch.multiple(data_path, **_SMALL):
            chans = _channels(arr)
            out = data_path.measure_signal(reads, {'C': 0, 'T': None, 'Z': None}, chans)
        side = 96 + 2 * data_path.SIGNAL_PATCH_MARGIN_PX
        self.assertLessEqual(reads.largest, side * side)          # never the 1200 x 1200 plane
        for ch in chans:
            g = ch['photons']['fit']['greyPerPhoton']
            self.assertLess(abs(g - 10) / 10, 0.15, g)
        self.assertEqual(len(out['sharedStructure']), 1)

    def test_a_microscope_frame_is_still_read_whole(self):
        self.assertEqual(data_path._signal_regions(512, 512), [((slice(0, 512), slice(0, 512)),) * 2])

    def test_patches_cover_the_plane_evenly_and_stay_inside_it(self):
        with mock.patch.multiple(data_path, **_SMALL):
            regions = data_path._signal_regions(1000, 3000)
        self.assertEqual(len(regions), data_path.SIGNAL_PATCH_GRID ** 2)
        for (ry, rx), (iy, ix) in regions:
            self.assertTrue(0 <= ry.start < ry.stop <= 1000 and 0 <= rx.start < rx.stop <= 3000)
            self.assertEqual((iy.stop - iy.start, ix.stop - ix.start), (96, 96))
        self.assertEqual(min(r[0][1].start for r in regions), 0)
        self.assertEqual(max(r[0][1].stop for r in regions), 3000)


class PhotonsUntestable(unittest.TestCase):
    def test_a_processed_channel_gets_the_reason_not_a_fit_and_still_shares_structure(self):
        arr = _slide(np.random.default_rng(1), gain=10, offset=100, size=300)
        chans = _channels(arr)
        out = data_path.measure_signal(arr, {'C': 0, 'T': None, 'Z': None}, chans,
                                       photons_untestable={'1': 'autofluorescence subtracted by the scanner'})
        self.assertIsNotNone(chans[0]['photons']['fit']['greyPerPhoton'])
        self.assertEqual(chans[1]['photons']['fit']['greyPerPhoton'], None)
        self.assertEqual(chans[1]['photons']['fit']['untestable'], 'autofluorescence subtracted by the scanner')
        self.assertIsNone(chans[1]['photons']['objects'])
        self.assertEqual(chans[1]['photons']['notMeasured'], 'autofluorescence subtracted by the scanner')
        self.assertNotIn('notMeasured', chans[0]['photons'])
        self.assertEqual(len(out['sharedStructure']), 1)


class ProcessedFloor(unittest.TestCase):
    def test_a_processed_channel_with_a_photon_counted_looking_floor_gives_no_photon_count(self):
        # a resolved photon comb (step 32, cut at 15) as `test_floor_low_discriminator` makes it: on an
        # unprocessed channel `floor_stats` reads it photon-counted
        rng = np.random.default_rng(9)
        k = rng.poisson(0.6, (2, 1, 400, 1000))
        v = np.round(k * 32 + rng.normal(0, 6, k.shape) * np.sqrt(k))
        v[v < 15] = 0
        ch = v.astype(np.uint16)
        with mock.patch.object(data_path.ome_xml_utils, 'load_ome_xml', return_value=None), \
             mock.patch.object(data_path, 'DimUtils') as du, \
             mock.patch.object(data_path.zarr_utils, 'open_as_zarr', return_value=([ch], None)), \
             mock.patch.object(data_path.zarr_utils, 'read_axes', return_value=['c', 'z', 'y', 'x']):
            du.return_value.im_dim_order = 'CZYX'
            du.return_value.dim_idx.side_effect = lambda d: 'CZYX'.index(d)
            out = data_path.measure_store('unused', photons_untestable={'1': 'autofluorescence subtracted by the scanner'})
        fl0, fl1 = out['channels'][0]['floor'], out['channels'][1]['floor']
        self.assertEqual(fl0['kind'], 'photon-counted')             # the unprocessed channel keeps its reading
        self.assertEqual((fl1['kind'], fl1['photons'], fl1['photonStep']), ('indeterminate', None, None))
        self.assertIn('autofluorescence subtracted', fl1['evidence'])
        # and the signal pass is told: no photon fit on that channel
        self.assertEqual(out['channels'][1]['photons']['notMeasured'], 'autofluorescence subtracted by the scanner')
        self.assertNotIn('notMeasured', out['channels'][0]['photons'])

    def test_a_camera_image_reads_no_photon_counted_floor_and_fits_no_zeros(self):
        # the same comb on a camera (`not_photon_counting`, from `acquisition.camera`): a camera does
        # not count photons, so the zeros are not photon-free voxels — no floor photon count, and the
        # photon fit neither keeps the zeros as data nor pins the zero-photon level at 0
        rng = np.random.default_rng(9)
        k = rng.poisson(0.6, (2, 1, 400, 1000))
        v = np.round(k * 32 + rng.normal(0, 6, k.shape) * np.sqrt(k))
        v[v < 15] = 0
        ch = v.astype(np.uint16)
        why = 'a camera does not count photons (DFC365FX)'
        with mock.patch.object(data_path.ome_xml_utils, 'load_ome_xml', return_value=None), \
             mock.patch.object(data_path, 'DimUtils') as du, \
             mock.patch.object(data_path.zarr_utils, 'open_as_zarr', return_value=([ch], None)), \
             mock.patch.object(data_path.zarr_utils, 'read_axes', return_value=['c', 'z', 'y', 'x']):
            du.return_value.im_dim_order = 'CZYX'
            du.return_value.dim_idx.side_effect = lambda d: 'CZYX'.index(d)
            # channel 1 is a laser-scanning channel of a mixed-mode image: it keeps its reading
            out = data_path.measure_store('unused', not_photon_counting={'0': why})
        self.assertEqual(out['channels'][1]['floor']['kind'], 'photon-counted')
        self.assertEqual(out['channels'][1]['photons']['fit']['offset'], 0.0)
        for c in out['channels'][:1]:
            fl, fit = c['floor'], c['photons']['fit']
            self.assertEqual((fl['kind'], fl['photons'], fl['photonStep']), ('indeterminate', None, None))
            self.assertIn(why, fl['evidence'])
            self.assertNotEqual(fit['offset'], 0.0)
            self.assertIsNone(fit['greyPerPhoton'])     # the comb's step was the only "gain" in it
        # an all-camera image (`'*'`): every store channel, whether its settings list it or not
        with mock.patch.object(data_path.ome_xml_utils, 'load_ome_xml', return_value=None), \
             mock.patch.object(data_path, 'DimUtils') as du, \
             mock.patch.object(data_path.zarr_utils, 'open_as_zarr', return_value=([ch], None)), \
             mock.patch.object(data_path.zarr_utils, 'read_axes', return_value=['c', 'z', 'y', 'x']):
            du.return_value.im_dim_order = 'CZYX'
            du.return_value.dim_idx.side_effect = lambda d: 'CZYX'.index(d)
            out = data_path.measure_store('unused', not_photon_counting={'*': why})
        self.assertEqual([c['floor']['kind'] for c in out['channels']], ['indeterminate'] * 2)


class HistogramPassProgress(unittest.TestCase):
    def _measure(self, arr, axes):
        lines, ticks = [], []
        order = ''.join(a.upper() for a in axes)
        with mock.patch.object(data_path.ome_xml_utils, 'load_ome_xml', return_value=None), \
             mock.patch.object(data_path, 'DimUtils') as du, \
             mock.patch.object(data_path.zarr_utils, 'open_as_zarr', return_value=([arr], None)), \
             mock.patch.object(data_path.zarr_utils, 'read_axes', return_value=axes):
            du.return_value.im_dim_order = order
            du.return_value.dim_idx.side_effect = order.index
            data_path.measure_store('unused', log=lines.append, on_progress=lambda n, t: ticks.append((n, t)))
        return lines, ticks

    def test_the_full_pass_ticks_once_per_channel_and_logs_each_tenth(self):
        # a 60-channel slide scan spent minutes in this pass with no output: it read as a hang
        import math
        for n_c in (10, 25):
            with self.subTest(n_c=n_c):
                arr = np.random.default_rng(3).integers(0, 255, (n_c, 3, 16, 16)).astype(np.uint8)
                lines, ticks = self._measure(arr, ['c', 'z', 'y', 'x'])
                self.assertEqual(ticks, [(i, n_c) for i in range(n_c + 1)])
                tenths = [l.split()[1] for l in lines if l.strip().startswith('histograms:')]
                # the first channel count to reach each tenth, 1/10 … 9/10 (10/10 is the pass ending)
                self.assertEqual(tenths, [f'{math.ceil(k * n_c / 10)}/{n_c}' for k in range(1, 10)])

    def test_a_store_without_a_channel_axis_is_one_channel(self):
        arr = np.random.default_rng(4).integers(0, 255, (1, 32, 32)).astype(np.uint8)   # a single plane: first is last
        _, ticks = self._measure(arr, ['z', 'y', 'x'])
        self.assertEqual(ticks, [(0, 1), (1, 1)])


class HistogramRowBlocks(unittest.TestCase):
    def test_a_large_plane_is_read_in_row_blocks_with_the_same_histogram(self):
        arr = np.random.default_rng(2).integers(0, 4096, (2, 300, 257)).astype(np.uint16)
        reads = _Reads(arr)
        per_plane = []
        with mock.patch.object(intensity_utils, 'HIST_BLOCK_PX', 257 * 40):
            hists = intensity_utils.channel_histograms(reads, 0, on_plane=lambda c, ix, h: per_plane.append(h))
        self.assertLessEqual(reads.largest, 257 * 40)
        for c in range(2):
            np.testing.assert_array_equal(hists[c], np.bincount(arr[c].ravel(), minlength=65536))
            np.testing.assert_array_equal(per_plane[c], hists[c])   # one plane each: its own histogram, whole


class SlideTissue(unittest.TestCase):
    """`measure_store` on a slide-sized plane with a pyramid: the tissue is found and the signal pass
    reads its patches there. The store is glass (~60) with one bright section of known size, in
    channel 1 only (the mask combines every channel), on a (C, Z=1, Y, X) store that is not square."""

    H, W = 480, 600
    # the section is rows 140:340, cols 180:540 of level 0 = 200 * 360 / (480 * 600) = 0.25 of the
    # plane. At level 1 (240 x 300) that is rows 70:170, cols 90:270: on a 4 x 4 grid of 60 x 75-px
    # cells it lies in grid rows 1-2 and grid cols 1-3, so 2 * 3 = 6 cells hold tissue, one patch each
    # (`_tissue_starts`).
    FRACTION, PATCHES = 200 * 360 / (480 * 600), 2 * 3

    @classmethod
    def _levels(cls):
        rng = np.random.default_rng(5)
        lv0 = (60 + rng.normal(0, 4, (2, 1, cls.H, cls.W))).clip(0)
        lv0[1, :, 140:340, 180:540] += 400
        lv0 = lv0.round().astype(np.uint16)
        lv1 = lv0.reshape(2, 1, cls.H // 2, 2, cls.W // 2, 2).mean(axis=(3, 5)).round().astype(np.uint16)
        return [lv0, lv1]

    def _measure(self, levels, whole_plane_px):
        lines = []
        with mock.patch.object(data_path.ome_xml_utils, 'load_ome_xml', return_value=None), \
             mock.patch.object(data_path, 'DimUtils') as du, \
             mock.patch.object(data_path.zarr_utils, 'open_as_zarr', return_value=(levels, None)), \
             mock.patch.object(data_path.zarr_utils, 'read_axes', return_value=['c', 'z', 'y', 'x']), \
             mock.patch.object(data_path.tissue_utils, 'TISSUE_LEVEL_MAX_PX', (self.H // 2) * (self.W // 2)), \
             mock.patch.multiple(data_path, SIGNAL_WHOLE_PLANE_PX=whole_plane_px, SIGNAL_PATCH_PX=48):
            du.return_value.im_dim_order = 'CZYX'
            du.return_value.dim_idx.side_effect = 'CZYX'.index
            return data_path.measure_store('unused', log=lines.append), lines

    def test_a_slide_plane_with_a_pyramid_reports_its_tissue(self):
        # one pixel past the whole-plane limit: read as a slide
        out, lines = self._measure(self._levels(), self.H * self.W - 1)
        self.assertEqual(out['sampling'], 'full pass')
        tissue = out['tissue']
        self.assertAlmostEqual(tissue['fraction'], self.FRACTION, delta=0.01)
        self.assertEqual(tissue['level'], 1)                     # the finest level within 240 x 300
        self.assertEqual(tissue['patches'], self.PATCHES)
        self.assertNotIn('patchesOnTissue', out)
        said = [l for l in lines if l.startswith('>> tissue:')]
        self.assertEqual(len(said), 1)
        self.assertEqual(said[0].split()[2], f'{tissue["fraction"] * 100:.1f}%')   # the log says the same share
        self.assertTrue(said[0].endswith('(pyramid level 1)'), said[0])
        self.assertTrue(any(f'{self.PATCHES} patches per plane on the tissue' in l for l in lines), lines)

    def test_a_plane_at_the_threshold_or_without_a_pyramid_has_no_tissue(self):
        levels = self._levels()
        self.assertNotIn('tissue', self._measure(levels, self.H * self.W)[0])     # not past the limit
        self.assertNotIn('tissue', self._measure(levels[:1], self.H * self.W - 1)[0])

if __name__ == '__main__':
    unittest.main()
