"""Characterisation + streaming-equivalence test for SegmentationUtils.predict_from_zarr.

predict_from_zarr used to hold the whole T×Z×Y×X label stack (per label type) in RAM. It now
processes ONE TIMEPOINT end-to-end (fill tiles → seam-stitch → post-process → nuc/base match →
write frame to disk) — a byte-identical reordering (every post-fill step already looped per
timepoint; the only cross-frame state is the monotonic max_labels counter). This test pins the
label output (base + nuc) with a deterministic stub predict_slice so no cellpose is needed, and
exercises seam stitching, post-processing, and nuc/base matching across multiple timepoints.

The golden fingerprints below were captured from the pre-refactor whole-stack implementation.
Run with `pixi run test-py`.
"""
import hashlib
import os
import shutil
import tempfile
import unittest

import numpy as np
import dask.array as da
import ome_types
import zarr

import cecelia.utils.zarr_utils as zarr_utils
from cecelia.utils.dim_utils import DimUtils
from cecelia.utils.segmentation_utils import SegmentationUtils, count_labels


def _ome_xml(size_t, size_z, size_c, size_y, size_x):
    return f"""<?xml version="1.0" encoding="UTF-8"?>
<OME xmlns="http://www.openmicroscopy.org/Schemas/OME/2016-06">
  <Image ID="Image:0" Name="t">
    <Pixels ID="Pixels:0" DimensionOrder="XYZCT" Type="uint16"
            SizeT="{size_t}" SizeZ="{size_z}" SizeC="{size_c}" SizeY="{size_y}" SizeX="{size_x}"
            PhysicalSizeX="0.5" PhysicalSizeXUnit="µm" PhysicalSizeY="0.5" PhysicalSizeYUnit="µm"
            PhysicalSizeZ="2.0" PhysicalSizeZUnit="µm">
      {''.join(f'<Channel ID="Channel:0:{c}" SamplesPerPixel="1"/>' for c in range(size_c))}
    </Pixels>
  </Image>
</OME>"""


class _StubSeg(SegmentationUtils):
    """Deterministic predict_slice for a 2D ([C,Y,X]) tile: a Y-split label pattern (top half = 1,
    bottom half = 2) depending only on the tile footprint, so cells straddle tile seams (exercises
    seam stitching) and are reproducible. 2D only — the real predict_slice transposes to cellpose's
    axis order via dim_utils; a stub that mirrored that for arbitrary 3D orders would be more test
    machinery than it's worth. The 3D-specific paths (Z post-processing, 3D stitch) are covered by
    the production cellpose path, not here."""

    def predict_slice(self, tile, model_params, norm_params=None):
        yx = tile.shape[-2:]                 # (Y, X)
        masks = np.zeros(yx, dtype=np.uint32)
        half = yx[0] // 2
        masks[:half, :] = 1
        masks[half:, :] = 2
        return masks


class _FailingSeg(_StubSeg):
    """Same stub, but dies partway through the run — a task that fails mid-stream."""

    fail_after = 2

    def predict_slice(self, tile, model_params, norm_params=None):
        self._n = getattr(self, '_n', 0) + 1
        if self._n > self.fail_after:
            raise RuntimeError('segmentation died mid-run')
        return super().predict_slice(tile, model_params, norm_params)


def _run(tmp, sizes, arr_shape, cls=_StubSeg):
    du = DimUtils(ome_types.from_xml(_ome_xml(*sizes)), use_channel_axis=True)
    du.calc_image_dimensions(arr_shape)
    shape = tuple(du.im_dim)
    rng = np.random.default_rng(0)
    im0 = rng.integers(0, 4000, size=shape, dtype=np.uint16)

    params = {
        'taskDir': tmp,
        'outputValueName': 'stub',
        'blockSize': 12, 'overlap': 4,        # 20/12 → 2 tiles in X, 24/12 → 2 in Y (seams present)
        'labelOverlap': 0.1,                   # enable seam stitching
        'matchThreshold': 0.1, 'removeUnmatched': False,
        'minCellSize': 0, 'cellSizeMax': 0,
        'labelExpansion': 0, 'labelErosion': 0,
        'clearTouchingBorder': False, 'clearDepth': False,
        'normaliseToWhole': False,
        'models': {
            '0': {'matchAs': 'base', 'cellChannels': [0], 'normalise': 99.9},
            '1': {'matchAs': 'nuc',  'nucChannels': [1], 'normalise': 99.9},
        },
    }
    seg = cls(params, du)
    counts = seg.predict_from_zarr([im0])
    _run.last_seg = seg                    # for the object-stats test below; the return stays as is

    labels_dir = os.path.join(tmp, 'labels')
    base = zarr.open_group(os.path.join(labels_dir, 'stub.zarr'), mode='r')['0'][:]
    nuc = zarr.open_group(os.path.join(labels_dir, 'stub_nuc.zarr'), mode='r')['0'][:]
    return counts, base, nuc


def _fingerprint(arr):
    return (tuple(arr.shape), int(arr.sum()), count_labels(arr),
            hashlib.sha1(np.ascontiguousarray(arr).tobytes()).hexdigest())


# (sizes T,Z,C,Y,X) and the array shape to feed calc_image_dimensions (size-1 axes dropped).
# 2D timeseries, channel NOT last (resolves to [T,C,Y,X]) so it exercises the input-frame vs
# label-frame axis-index distinction in read-frame-once tiling.
_CASE_2D = ((3, 1, 2, 24, 20), (3, 2, 24, 20))


class PredictFromZarrTest(unittest.TestCase):
    """base == nuc: the stub emits the same pattern on both channels, so nucleus matching (each
    nucleus wholly inside its cell, coverage 1.0) makes nuc adopt the base IDs verbatim. Golden captured from the pre-refactor whole-stack implementation
    (verified to survive the per-frame streaming refactor AND the read-frame-once change), and
    re-captured when the seam stitch started actually joining labels across seams."""

    def test_2d_timeseries_matches_golden(self):
        d = tempfile.mkdtemp()
        try:
            counts, base, nuc = _run(d, *_CASE_2D)
        finally:
            shutil.rmtree(d, ignore_errors=True)
        # Three bands per frame (y 0-8, 8-16, 16-24), each ONE id across both seams. The previous
        # golden (24 labels) was every tile's two bands unjoined: the old seam stitch could not merge.
        gold = ((3, 24, 20), 15840, 9, '21fc2b2a87017dfe3c284267863d5c335aec3594')
        self.assertEqual(counts, {'base': 9, 'nuc': 9})
        self.assertEqual(_fingerprint(base), gold)
        self.assertEqual(_fingerprint(nuc), gold)

    def test_object_stats_ride_along_with_the_counts(self):
        # The `seg.*` QC inputs come from the same per-frame `np.unique` that counts the labels:
        # per-frame counts of the PRIMARY (base) type summing to its count, one size per object.
        d = tempfile.mkdtemp()
        try:
            counts, _, _ = _run(d, *_CASE_2D)
        finally:
            shutil.rmtree(d, ignore_errors=True)
        stats = _run.last_seg.object_stats
        self.assertEqual(stats['frameCounts'], [3, 3, 3])
        self.assertEqual(sum(stats['frameCounts']), counts['base'])
        self.assertEqual(stats['nObjects'], counts['base'])
        self.assertEqual(len(stats['eqDiameterUm']), 101)
        self.assertFalse(stats['is3D'])


class FailedRerunTest(unittest.TestCase):
    """Re-running a value_name that is ALREADY registered and then failing must leave the existing
    labels exactly as they were (docs/SEGMENTATION.md → *Stores are written staged*).

    Before staging, the writer `rmtree`d the target and streamed into it, so this left ccid.json
    advertising a store with most of its frames missing. These stores are SINGLE-LEVEL — the case
    with no error at all: the missing frames read as zeros, and measurement/tracking silently
    produced numbers from a partial segmentation.
    """

    def test_registered_labels_survive_a_failed_rerun(self):
        d = tempfile.mkdtemp()
        try:
            _, base, nuc = _run(d, *_CASE_2D)
            before = (_fingerprint(base), _fingerprint(nuc))

            with self.assertRaises(RuntimeError):
                _run(d, *_CASE_2D, cls=_FailingSeg)

            labels_dir = os.path.join(d, 'labels')
            again = tuple(_fingerprint(zarr.open_group(os.path.join(labels_dir, name), mode='r')['0'][:])
                          for name in ('stub.zarr', 'stub_nuc.zarr'))
            self.assertEqual(again, before, 'a failed re-run damaged the registered labels')

            leftover = [n for n in os.listdir(labels_dir)
                        if n.endswith((zarr_utils.STAGING_SUFFIX, zarr_utils.SUPERSEDED_SUFFIX))]
            self.assertEqual(leftover, [], 'staging debris left behind after an unwound failure')
        finally:
            shutil.rmtree(d, ignore_errors=True)


class ComputeNormParamsStreamingTest(unittest.TestCase):
    """Scale-to-whole normalisation on a SINGLE-LEVEL store (drift/AF/cellpose-corrected output)
    must derive its global percentile from a streamed histogram, not by materialising the whole
    level (the second OOM vector). For integer data that matches np.percentile over nonzero values
    to within one intensity bin (histogram CDF vs linear interpolation)."""

    def test_single_level_matches_numpy_percentile(self):
        du = DimUtils(ome_types.from_xml(_ome_xml(1, 1, 2, 41, 29)), use_channel_axis=True)
        du.calc_image_dimensions((2, 41, 29))          # C,Y,X (size-1 T,Z dropped)
        c_idx = du.dim_idx('C')
        rng = np.random.default_rng(3)
        im0 = rng.integers(0, 5000, size=tuple(du.im_dim), dtype=np.uint16)
        im0[im0 < 500] = 0                              # sprinkle background zeros

        seg = SegmentationUtils({'taskDir': tempfile.gettempdir()}, du)
        mp = {'cellChannels': [1], 'nucChannels': [], 'normalise': 99.9}
        # single-level store -> streaming histogram path
        got = seg._compute_norm_params([da.from_array(im0)], mp)

        idx = [slice(None)] * im0.ndim
        idx[c_idx] = 1
        valid = im0[tuple(idx)].ravel()
        valid = valid[valid > 0]
        lo_ref = np.percentile(valid, 0.1)
        hi_ref = np.percentile(valid, 99.9)

        self.assertIn(1, got)
        self.assertLessEqual(abs(got[1][0] - lo_ref), 1.0)
        self.assertLessEqual(abs(got[1][1] - hi_ref), 1.0)


if __name__ == "__main__":
    import json
    d = tempfile.mkdtemp()
    try:
        counts, base, nuc = _run(d, *_CASE_2D)
        print(json.dumps({'counts': counts, 'base': _fingerprint(base),
                          'nuc': _fingerprint(nuc)}, default=str))
    finally:
        shutil.rmtree(d, ignore_errors=True)


class MidRunReadabilityTest(unittest.TestCase):
    """A label store must be READABLE while the run that writes it is still going — that is what the
    napari live preview shows (`show_labels(preview=True)`).

    Two properties hold it up, and both are pinned here because the preview silently breaks if either
    changes:

    1. The store exists at its FULL final shape from before the first frame, so a viewer's dask view
       stays valid for the whole run and every refresh is a like-for-like re-read.
    2. Only level 0 is on disk until `_finalize_label_pyramid` runs, even though `.zattrs` already
       declares the whole pyramid. Asking for the declared depth therefore RAISES, and the preview
       must ask for level 0 alone.
    """

    def _store(self, tmp, nscales):
        du = DimUtils(ome_types.from_xml(_ome_xml(*_CASE_2D[0])), use_channel_axis=True)
        du.calc_image_dimensions(_CASE_2D[1])
        seg = _StubSeg({'taskDir': tmp, 'outputValueName': 'stub'}, du)
        label_axes = [ax for ax in du.im_dim_order if ax != 'C']
        label_shape = [du.im_dim[i] for i, ax in enumerate(du.im_dim_order) if ax != 'C']
        path = os.path.join(tmp, 'labels', 'stub.zarr')
        os.makedirs(os.path.dirname(path), exist_ok=True)
        _, level0, _ = seg._open_label_store(path, label_shape, label_axes, nscales)
        return path, level0, tuple(label_shape)

    def test_level0_is_full_shape_before_any_frame_is_written(self):
        d = tempfile.mkdtemp()
        try:
            path, level0, label_shape = self._store(d, 1)
            # allocated up front: the shape a preview layer binds to never changes mid-run
            self.assertEqual(tuple(level0.shape), label_shape)
            arrays, _ = zarr_utils.open_zarr(path, multiscales=1, as_dask=True)
            self.assertEqual(len(arrays), 1)
            self.assertEqual(tuple(arrays[0].shape), label_shape)
            # unwritten frames read as background, not as an error
            self.assertEqual(int(np.asarray(arrays[0][0]).sum()), 0)

            # write ONE frame and see it through a FRESH open, as a refresh does
            level0[0] = np.ones(label_shape[1:], dtype=np.uint32)
            arrays, _ = zarr_utils.open_zarr(path, multiscales=1, as_dask=True)
            self.assertEqual(int(np.asarray(arrays[0][0]).sum()), int(np.prod(label_shape[1:])))
            self.assertEqual(int(np.asarray(arrays[0][1]).sum()), 0)   # later frames still pending
        finally:
            shutil.rmtree(d, ignore_errors=True)

    def test_declared_pyramid_depth_is_unreadable_until_finalised(self):
        d = tempfile.mkdtemp()
        try:
            path, _, _ = self._store(d, 4)
            declared = zarr_utils.read_multiscales_meta(path)['datasets']
            self.assertEqual([x['path'] for x in declared], ['0', '1', '2', '3'])
            # asking for the declared depth (what a normal show_labels does) cannot work yet
            with self.assertRaises(KeyError):
                zarr_utils.open_zarr(path, multiscales=4, as_dask=True)
            # ...nor can the default "every declared level"
            with self.assertRaises(KeyError):
                zarr_utils.open_zarr(path, as_dask=True)
            # level 0 alone is fine — this is what preview=True asks for
            arrays, _ = zarr_utils.open_zarr(path, multiscales=1, as_dask=True)
            self.assertEqual(len(arrays), 1)
        finally:
            shutil.rmtree(d, ignore_errors=True)


class LabelStoreCalibrationTest(unittest.TestCase):
    """Every streaming writer stamps `unit` on every calibrated axis via `calibration_for_axes`.
    `_open_label_store` used to be a hand-rolled twin of `open_multiscales_for_writing` that called
    `multiscales_metadata(...)` with a plain `scale_for_axis` and NO `unit_for_axis`, so cellpose /
    coastal label stores shipped scale numbers with no physical unit stamped on any axis. Collapsing
    the twin into a delegator fixed it; this test pins the invariant so it can't drift back."""

    def test_label_store_axes_carry_units(self):
        with tempfile.TemporaryDirectory() as d:
            du = DimUtils(ome_types.from_xml(_ome_xml(*_CASE_2D[0])), use_channel_axis=True)
            du.calc_image_dimensions(_CASE_2D[1])
            seg = _StubSeg({'taskDir': d, 'outputValueName': 'stub'}, du)
            label_axes = [ax for ax in du.im_dim_order if ax != 'C']
            label_shape = [du.im_dim[i] for i, ax in enumerate(du.im_dim_order) if ax != 'C']
            path = os.path.join(d, 'labels', 'stub.zarr')
            os.makedirs(os.path.dirname(path), exist_ok=True)
            seg._open_label_store(path, label_shape, label_axes, 1)
            axes_meta = zarr_utils.read_multiscales_meta(path)['axes']
            # Every spatial axis carries a µm unit — no silent unit-less label store.
            by_name = {a['name'].upper(): a for a in axes_meta}
            self.assertEqual(by_name['Y'].get('unit'), 'micrometer')
            self.assertEqual(by_name['X'].get('unit'), 'micrometer')


class _TemporalStub(_StubSeg):
    """Declares a temporal requirement and records what the base handed it."""

    TEMPORAL_RADIUS = 2

    def predict_slice(self, tile, model_params, norm_params=None, window=None):
        self.seen = getattr(self, 'seen', [])
        self.seen.append((None if window is None else window.frames.shape,
                          None if window is None else window.index,
                          None if window is None else
                          np.array_equal(window.frames[window.index], tile)))
        return super().predict_slice(tile, model_params, norm_params)


class TemporalContextTest(unittest.TestCase):
    """TEMPORAL_RADIUS lets an algorithm whose prediction for t depends on t±r (optical flow) use
    the base's tiling and streaming instead of overriding predict_from_zarr and re-implementing
    them. See docs/todo/COASTAL_SEGMENTATION_PLAN.md Phase 1."""

    SIZES = (7, 1, 2, 24, 20)          # T,Z,C,Y,X
    SHAPE = (7, 2, 24, 20)

    def test_default_radius_leaves_the_call_untouched(self):
        """The load-bearing one: every tuned parameter set and every existing subclass was built
        against a predict_slice that takes no window, so radius 0 must not even PASS the kwarg."""
        with tempfile.TemporaryDirectory() as a, tempfile.TemporaryDirectory() as b:
            c1, base1, nuc1 = _run(a, self.SIZES, self.SHAPE, cls=_StubSeg)
            c2, base2, nuc2 = _run(b, self.SIZES, self.SHAPE, cls=_StubSeg)
        self.assertEqual(_fingerprint(base1), _fingerprint(base2))
        self.assertEqual(c1, c2)
        # _StubSeg.predict_slice has NO window kwarg — that it runs at all is the assertion
        self.assertEqual(SegmentationUtils.TEMPORAL_RADIUS, 0)

    def test_subclass_receives_the_window_centred_on_its_own_tile(self):
        with tempfile.TemporaryDirectory() as tmp:
            du = DimUtils(ome_types.from_xml(_ome_xml(*self.SIZES)), use_channel_axis=True)
            du.calc_image_dimensions(self.SHAPE)
            rng = np.random.default_rng(0)
            im0 = rng.integers(0, 4000, size=tuple(du.im_dim), dtype=np.uint16)
            seg = _TemporalStub({'taskDir': tmp, 'outputValueName': 'stub',
                                 'blockSize': 12, 'overlap': 4, 'normaliseToWhole': False,
                                 'models': {'0': {'matchAs': 'base', 'cellChannels': [0], 'normalise': 99.9}}}, du)
            seg.predict_from_zarr([im0])

        shapes = [s for s, _, _ in seg.seen]
        idxs = [i for _, i, _ in seg.seen]
        matches = [m for _, _, m in seg.seen]

        self.assertTrue(all(m for m in matches),
                        'window.frames[window.index] must be the tile the call is about')
        # T=7, radius 2: windows are 3,4,5,5,5,4,3 — TRUNCATED at the ends, never padded, because
        # repeating a frame invents zero motion and mirroring invents motion outright.
        self.assertEqual(sorted({s[0] for s in shapes}), [3, 4, 5])
        self.assertEqual(max(idxs), 2)
        self.assertEqual(min(idxs), 0)

    def test_carried_windows_are_the_movie_through_the_real_run(self):
        """One tile, so each window carries the last one's frames: every window must still be
        exactly the store's pixels at its timepoints, and each frame read from the store once."""
        class _Recording(_TemporalStub):
            def predict_slice(self, tile, model_params, norm_params=None, window=None):
                self.windows = getattr(self, 'windows', [])
                self.windows.append((window.start, window.z_span, window.frames.copy()))
                return super().predict_slice(tile, model_params, norm_params, window)

        with tempfile.TemporaryDirectory() as tmp:
            du = DimUtils(ome_types.from_xml(_ome_xml(*self.SIZES)), use_channel_axis=True)
            du.calc_image_dimensions(self.SHAPE)
            im0 = np.random.default_rng(2).integers(0, 4000, size=tuple(du.im_dim), dtype=np.uint16)
            seg = _Recording({'taskDir': tmp, 'outputValueName': 'stub', 'normaliseToWhole': False,
                              'models': {'0': {'matchAs': 'base', 'cellChannels': [0], 'normalise': 99.9}}}, du)
            reads = []
            real = seg._extract_tile

            def counting(im_data, t, *a, **k):
                if im_data is im0:
                    reads.append(t)
                return real(im_data, t, *a, **k)

            seg._extract_tile = counting
            seg.predict_from_zarr([im0])

        t_axis = du.im_dim_order.index('T')
        for start, z_span, frames in seg.windows:
            expect = np.take(im0, range(start, start + len(frames)), axis=t_axis)
            self.assertEqual(expect.shape, frames.shape)
            np.testing.assert_array_equal(frames, expect)
            self.assertIsNotNone(z_span)
        self.assertEqual(sorted(reads), list(range(self.SIZES[0])), 'a frame was read twice')

    def test_window_is_tile_extent_not_whole_frames(self):
        """The memory decision: the window must be the TILE through time, not full frames."""
        with tempfile.TemporaryDirectory() as tmp:
            du = DimUtils(ome_types.from_xml(_ome_xml(*self.SIZES)), use_channel_axis=True)
            du.calc_image_dimensions(self.SHAPE)
            im0 = np.zeros(tuple(du.im_dim), dtype=np.uint16)
            seg = _TemporalStub({'taskDir': tmp, 'outputValueName': 'stub',
                                 'blockSize': 12, 'overlap': 4, 'normaliseToWhole': False,
                                 'models': {'0': {'matchAs': 'base', 'cellChannels': [0], 'normalise': 99.9}}}, du)
            seg.predict_from_zarr([im0])
        full_y, full_x = self.SIZES[3], self.SIZES[4]
        for shp, _, _ in seg.seen:
            self.assertLess(shp[-2] * shp[-1], full_y * full_x,
                            f'window {shp} is whole-frame sized, not tile-extent')

class PassProvenanceTest(unittest.TestCase):
    """Which PASS produced each label, through the real run — tiling, seam stitching and all.

    A stacked run writes ONE store, and the merged labels cannot answer "did the cell pass or the
    fragment pass find this object" — the reason for running two passes in the first place. It is
    recorded as label-id RANGES rather than a per-pixel plane or a per-label map, which is only
    sound because of what the post-processing does to ids: seam stitching merges a label INTO an
    existing one and the size filters delete outright, so neither invents an id outside a recorded
    block. This runs with stitching enabled (`labelOverlap`) and two tiles per axis, and asserts
    exactly that.
    """

    # Second group offset in Y so it lands where the first left background — the fill-only-unlabelled
    # merge is what makes a second pass additive, and a pattern that fully overlapped would be
    # entirely discarded and prove nothing.
    class _TwoPassSeg(SegmentationUtils):
        def predict_slice(self, tile, model_params, norm_params=None):
            yx = tile.shape[-2:]
            masks = np.zeros(yx, dtype=np.uint32)
            if model_params.get('pass') == 'cells':
                masks[: yx[0] // 3, :] = 1
            else:
                masks[yx[0] - 2:, :] = 1
            return masks

    def _run_two_pass(self, tmp):
        sizes, arr_shape = (2, 1, 2, 24, 20), (2, 2, 24, 20)
        du = DimUtils(ome_types.from_xml(_ome_xml(*sizes)), use_channel_axis=True)
        du.calc_image_dimensions(arr_shape)
        rng = np.random.default_rng(0)
        im0 = rng.integers(0, 4000, size=tuple(du.im_dim), dtype=np.uint16)
        params = {
            'taskDir': tmp, 'outputValueName': 'twopass',
            'blockSize': 12, 'overlap': 4,     # two tiles per axis: seams present
            'labelOverlap': 0.1,               # and stitching ON, which MERGES ids
            'matchThreshold': 0.1, 'removeUnmatched': False,
            'minCellSize': 0, 'cellSizeMax': 0,
            'labelExpansion': 0, 'labelErosion': 0,
            'clearTouchingBorder': False, 'clearDepth': False,
            'normaliseToWhole': False,
            'models': {'0': {'matchAs': 'base', 'cellChannels': [0], 'normalise': 99.9, 'pass': 'cells'},
                       '1': {'matchAs': 'base', 'cellChannels': [0], 'normalise': 99.9, 'pass': 'fragments'}},
        }
        seg = self._TwoPassSeg(params, du)
        seg.predict_from_zarr([im0])
        path = os.path.join(tmp, 'labels', 'twopass.zarr')
        return zarr_utils.read_label_passes(path), zarr.open_group(path, mode='r')['0'][:]

    def test_both_passes_are_recorded_and_disjoint(self):
        with tempfile.TemporaryDirectory() as d:
            entries, _ = self._run_two_pass(d)
            self.assertEqual({e['group'] for e in entries}, {'0', '1'},
                             'a stacked run must record which pass wrote what')
            spans = sorted((e['from'], e['to']) for e in entries)
            for (_, a_hi), (b_lo, _) in zip(spans, spans[1:]):
                self.assertLess(a_hi, b_lo, f'ranges must be disjoint: {spans}')

    def test_every_label_in_the_store_is_attributable(self):
        """The claim that makes ranges sufficient: stitching and the filters never mint a new id."""
        with tempfile.TemporaryDirectory() as d:
            entries, arr = self._run_two_pass(d)
            lookup = zarr_utils.label_pass_lookup(entries)
            present = [int(v) for v in np.unique(arr) if v > 0]
            self.assertTrue(present, 'the stub produced no labels at all')
            self.assertEqual([v for v in present if lookup(v) is None], [],
                             'a label in the store that no recorded pass claims')

    def test_both_passes_actually_survive_into_the_store(self):
        """Otherwise the test above would pass on a store where one pass wrote nothing."""
        with tempfile.TemporaryDirectory() as d:
            entries, arr = self._run_two_pass(d)
            lookup = zarr_utils.label_pass_lookup(entries)
            groups = {lookup(int(v)) for v in np.unique(arr) if v > 0}
            self.assertEqual(groups, {'0', '1'})

    def test_a_single_pass_run_records_nothing(self):
        """One range covering everything says nothing, and "no passes recorded" has to stay
        distinguishable from "one pass". The nuc/base pair in `_run` is also one pass PER STORE."""
        with tempfile.TemporaryDirectory() as d:
            _run(d, (2, 1, 2, 24, 20), (2, 2, 24, 20))
            for name in ('stub.zarr', 'stub_nuc.zarr'):
                self.assertEqual(
                    zarr_utils.read_label_passes(os.path.join(d, 'labels', name)), [],
                    f'{name} holds one group\'s labels, so there is nothing to tell apart')



class MergePrimitivesTest(unittest.TestCase):
    """`fill_unlabelled` + `offset_pass` — the two rules that make stacking passes work.

    Extracted from `_write_tile_to_arr` and the run loop specifically so the PREVIEW can reuse them.
    It could not before, and reimplemented the loop without either: it reassigned its output block
    per group, so a two-group config previewed as the last group ALONE — full-frame and unclipped,
    because nothing had claimed pixels ahead of it. Tested here rather than only through a run so the
    rules are pinned independently of the tiling machinery that applies them.
    """

    def test_fill_unlabelled_keeps_the_earlier_pass(self):
        dst = np.array([[0, 5], [0, 0]], dtype=np.uint32)
        src = np.array([[7, 7], [7, 0]], dtype=np.uint32)
        got = SegmentationUtils.fill_unlabelled(dst, src)
        # 5 survives where it sits; 7 fills only the three background pixels.
        np.testing.assert_array_equal(got, np.array([[7, 5], [7, 0]], dtype=np.uint32))

    def test_fill_unlabelled_is_not_maximum(self):
        """It used to be `np.maximum`, which let a later pass win every overlapping pixel — a
        small-diameter second pass silently ate the first pass's cells."""
        dst = np.array([[3]], dtype=np.uint32)
        src = np.array([[9]], dtype=np.uint32)
        self.assertEqual(int(SegmentationUtils.fill_unlabelled(dst, src)[0, 0]), 3)

    def test_offset_pass_lifts_ids_above_the_running_max(self):
        masks = np.array([[0, 1], [2, 2]], dtype=np.uint32)
        got, top = SegmentationUtils.offset_pass(masks, 10)
        np.testing.assert_array_equal(got, np.array([[0, 11], [12, 12]], dtype=np.uint32))
        self.assertEqual(top, 12)
        # background must NOT be lifted — a shifted 0 would relabel the whole background
        self.assertEqual(int(got[0, 0]), 0)

    def test_offset_pass_leaves_the_counter_alone_for_an_empty_pass(self):
        """A pass that finds nothing must consume no ids, or it leaves an empty range behind and
        every later pass's range is off by the gap."""
        masks = np.zeros((2, 2), dtype=np.uint32)
        got, top = SegmentationUtils.offset_pass(masks, 7)
        self.assertEqual(top, 7)
        np.testing.assert_array_equal(got, masks)

    def test_offset_pass_does_not_mutate_its_input(self):
        masks = np.array([[1]], dtype=np.uint32)
        SegmentationUtils.offset_pass(masks, 4)
        self.assertEqual(int(masks[0, 0]), 1, 'caller-visible mutation')

    def test_model_order_is_numeric_not_lexicographic(self):
        """Past nine groups a plain `sorted` puts '10' before '2' and runs the passes in an order
        nobody chose. Both the run and the preview order through this."""
        models = {str(i): {} for i in range(12)}
        self.assertEqual(SegmentationUtils.model_order(models),
                         [str(i) for i in range(12)])
