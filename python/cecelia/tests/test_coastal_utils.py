"""`CoastalUtils` — the parts that fail SILENTLY if they are wrong.

Coastal itself is not exercised here: it is a commit-pinned dependency whose inference path needs a
trained checkpoint and a GPU, and the pinned revision may lag what this file targets. What IS tested
is the glue, and specifically the three ways this glue can produce a plausible wrong answer with no
error at all:

  1. a temporal radius one too small, so the truncated window at t=0 drops the largest scale's
     metric plane and shifts every later channel;
  2. per-tile photometric scaling, so the same cell normalises differently depending on which tile
     read it;
  3. a metric set that does not match the model's manifest.

Coastal's own contract for (1) and (3) is asserted in coastal's `test_flow_metric_count.py`; these
tests pin the cecelia side that has to respect it.
"""
import json
import os
import tempfile
import unittest

import numpy as np

from cecelia.tests.spec_entries import spec_entry


def _window(frames, index, wid=0, start=0, tile=(0, 16, 0, 16), channels=None):
    """A `TemporalWindow` for a test, with everything but the frames defaulted.

    The point of the object is that a test says only what it is about — a stack of frames and which
    one is the tile — instead of restating six positional facts at every call site.
    """
    from cecelia.utils.segmentation_utils import TemporalWindow
    return TemporalWindow(frames=frames, index=index, start=start, tile=tile,
                          channels=channels, id=wid)


class _DimUtils:
    """Enough of DimUtils for the base's __init__ and the temporal guard."""

    def __init__(self, n_t=30, order='TCZYX', shape=(30, 2, 4, 64, 64), frame_interval=None,
                 frame_interval_unit='s'):
        self.im_dim_order = list(order)
        self._shape = shape
        self._n_t = n_t
        # None = the OME file carried no TimeIncrement, which is a real and common case and the one
        # that must NOT be filled with an invented 1.0 — see `manifest_frame_interval`.
        self._dt = frame_interval
        self._dt_unit = frame_interval_unit

    def is_timeseries(self):
        return 'T' in self.im_dim_order

    def is_3D(self):
        return 'Z' in self.im_dim_order

    def dim_val(self, ax):
        return self._shape[self.im_dim_order.index(ax)]

    def dim_idx(self, ax):
        return self.im_dim_order.index(ax)

    def im_physical_size_um(self, axis, default=1.0):  # the fakes' sizes are already µm
        return self.im_physical_size(axis)
    def im_physical_size(self, ax, default=1.0):
        return default

    def im_time_increment(self, default=None):
        return self._dt if self._dt is not None else default

    def im_time_increment_unit(self, default='s'):
        return self._dt_unit or default


class _StubInference:
    """Records what it was handed; returns two labelled quadrants."""

    def __init__(self):
        self.calls = []

    def predict_frame(self, frame, metrics):
        self.calls.append((np.asarray(frame).copy(), dict(metrics)))
        h, w = frame.shape
        inst = np.zeros((h, w), np.uint32)
        inst[: h // 2, : w // 2] = 1
        inst[h // 2:, w // 2:] = 2
        return None, inst, None


class _PlaneIdInference:
    """Labels the whole plane with the value carried in `mag_1` — i.e. its z index."""

    def predict_frame(self, frame, metrics):
        value = int(np.asarray(metrics['mag_1']).flat[0])
        return None, np.full(frame.shape, value, np.uint32), None


def _utils(model_params=None, dim_utils=None, task_dir='/tmp', params_extra=None,
           manifest=None):
    """A CoastalUtils with the coastal calls stubbed out.

    `manifest`, when given, is returned by `_manifest` via a subclass — it has to be in place BEFORE
    construction, because `__init__` resolves the temporal config from it and that is what sets
    `TEMPORAL_RADIUS`. Assigning to `_manifest_cache` after the fact arrives too late (and `__init__`
    clears it anyway).
    """
    from cecelia.utils.coastal_utils import CoastalUtils

    mp = spec_entry('coastal', {'model': '/nonexistent/model.pt', 'cellChannels': [0]})
    mp.update(model_params or {})
    params = {'taskDir': task_dir, 'models': {'0': mp}}
    params.update(params_extra or {})

    if manifest is not None:
        class _WithManifest(CoastalUtils):
            def _manifest(self, _model_params):
                return manifest
        cu = _WithManifest(params, dim_utils or _DimUtils())
    else:
        cu = CoastalUtils(params, dim_utils or _DimUtils())
    stub = _StubInference()
    cu._get_inference = lambda _mp: stub
    cu._stub = stub
    # `flow_metrics_for_frame` stands in for coastal: return the centre frame plus one plane, and
    # record the window it was given.
    cu._seen = []

    def _metrics(window, center, scales, cumulative, **_):
        cu._seen.append((np.asarray(window).copy(), center, tuple(scales), cumulative))
        return np.asarray(window)[center], {'mag_1': np.zeros_like(window[center]),
                                            'divergence': np.zeros_like(window[center])}

    cu._flow_metrics = _metrics
    return cu


class ManifestTest(unittest.TestCase):

    def test_missing_manifest_falls_back_to_coastal_training_defaults(self):
        from cecelia.utils import coastal_utils

        scales, cumulative, dropped = coastal_utils.temporal_config(
            coastal_utils.read_manifest('/nonexistent/model.pt'))
        self.assertEqual(scales, coastal_utils.DEFAULT_TEMPORAL_SCALES)
        self.assertEqual(cumulative, coastal_utils.DEFAULT_CUMULATIVE_WINDOW)
        self.assertEqual(dropped, ())

    def test_manifest_is_read_from_the_sidecar_beside_the_checkpoint(self):
        from cecelia.utils import coastal_utils

        with tempfile.TemporaryDirectory() as d:
            pt = os.path.join(d, 'gc_memtom.pt')
            with open(coastal_utils.manifest_path(pt), 'w', encoding='utf-8') as f:
                json.dump({'temporalScales': [1, 2, 4], 'cumulativeWindow': 3,
                           'droppedMetrics': ['divergence', 'vorticity']}, f)

            scales, cumulative, dropped = coastal_utils.temporal_config(
                coastal_utils.read_manifest(pt))
            self.assertEqual(scales, [1, 2, 4])
            self.assertEqual(cumulative, 3)
            self.assertEqual(dropped, ('divergence', 'vorticity'))

    def test_a_group_with_no_model_configures_the_feature_set_itself(self):
        """The flow-metrics contact sheet has no checkpoint to read scales from.

        It computes the metric planes so the user can decide which are worth training on, so it must
        honour the scales they picked rather than falling back to coastal's defaults.
        """
        cu = _utils(model_params=spec_entry('coastal', {'model': '', 'temporalScales': [1, 3],
                                  'cumulativeWindow': 7, 'droppedMetrics': ['strain']}))
        self.assertEqual(cu._manifest(spec_entry('coastal', {'model': '', 'temporalScales': [1, 3],
                                       'cumulativeWindow': 7, 'droppedMetrics': ['strain']})),
                         {'temporalScales': [1, 3], 'cumulativeWindow': 7,
                          'droppedMetrics': ['strain']})
        self.assertEqual(cu.TEMPORAL_RADIUS, 3)

    def test_a_real_manifest_beats_whatever_the_caller_sent(self):
        """Inference must match TRAINING. A task param that could override the manifest is exactly
        the silent channel shift the manifest exists to prevent."""
        from cecelia.utils.coastal_utils import CoastalUtils, manifest_path

        with tempfile.TemporaryDirectory() as d:
            pt = os.path.join(d, 'trained.pt')
            with open(manifest_path(pt), 'w', encoding='utf-8') as f:
                json.dump({'temporalScales': [1, 2], 'droppedMetrics': ['vorticity']}, f)

            mp = spec_entry('coastal', {'model': pt, 'cellChannels': [0],
                  'temporalScales': [16], 'droppedMetrics': ['strain']})
            cu = CoastalUtils({'taskDir': d, 'models': {'0': mp}}, _DimUtils())
            self.assertEqual(cu._manifest(mp),
                             {'temporalScales': [1, 2], 'droppedMetrics': ['vorticity']})
            self.assertEqual(cu.TEMPORAL_RADIUS, 2)


class EntryParamTest(unittest.TestCase):
    """No literal fallbacks for a `models` entry's sub-params: `resolve_run_params` fills every one
    from the spec, a later pass from its own `entryDefaults` seed (seedSize 2.65, not the first
    pass's 4.0) and a length at the image's scale, neither of which a literal here could know."""

    def test_a_group_missing_a_sub_param_is_refused_not_defaulted(self):
        cu = _utils()
        for key in ('seedSize', 'mergeMaxDistance', 'seedBlurSigma', 'minComponentSize',
                    'affinityThreshold', 'maxIter', 'stitchThreshold'):
            mp = {k: v for k, v in spec_entry('coastal', pos=1).items() if k != key}
            with self.subTest(key=key), self.assertRaisesRegex(ValueError, f'{key} missing.*resolve_run_params'):
                cu._object_size_um(mp) if key == 'seedSize' else cu.entry_param(mp, key)

    def test_a_filled_group_reads_its_own_values(self):
        cu = _utils()
        self.assertEqual(cu._object_size_um(spec_entry('coastal', pos=1)), 2.65)


class TemporalRadiusTest(unittest.TestCase):
    """The radius must be max(scales), NOT max(scales)-1.

    A window truncated at t=0 is r+1 frames long, and coastal needs scale+1 frames to produce
    `mag_{scale}`. At r = max(scales)-1 that is one frame short at both ends, the plane vanishes, and
    every metric sorting after it shifts down a channel — with no error raised.
    """

    def test_radius_is_the_largest_scale(self):
        cu = _utils()
        self.assertEqual(cu.TEMPORAL_RADIUS, 8)

    def test_truncated_start_window_is_still_long_enough_for_the_largest_scale(self):
        cu = _utils()
        largest = cu.TEMPORAL_RADIUS
        # what the base builds at t=0: range(max(0, 0-r), min(T-1, 0+r) + 1)
        window_len = len(range(max(0, 0 - cu.TEMPORAL_RADIUS), min(29, 0 + cu.TEMPORAL_RADIUS) + 1))
        self.assertGreaterEqual(window_len, largest + 1,
                                'truncated start window would drop the largest scale')

    def test_stacked_groups_take_the_widest_window(self):
        """One window serves every group, so a narrow-scale group must not shrink it."""
        from cecelia.utils.coastal_utils import CoastalUtils

        with tempfile.TemporaryDirectory() as d:
            small = os.path.join(d, 'small.pt')
            with open(os.path.splitext(small)[0] + '.json', 'w', encoding='utf-8') as f:
                json.dump({'temporalScales': [1, 2]}, f)
            params = {'taskDir': d, 'models': {
                '0': spec_entry('coastal', {'model': small, 'cellChannels': [0]}),
                '1': spec_entry('coastal', {'model': os.path.join(d, 'big.pt'), 'cellChannels': [0]}),   # no manifest → [1,2,4,8]
            }}
            cu = CoastalUtils(params, _DimUtils())
            self.assertEqual(cu.TEMPORAL_RADIUS, 8)

    def test_a_movie_shorter_than_the_largest_scale_raises(self):
        from cecelia.utils.coastal_utils import CoastalUtils

        params = {'taskDir': '/tmp', 'models': {'0': spec_entry('coastal', {'model': '/nope.pt', 'cellChannels': [0]})}}
        with self.assertRaises(ValueError) as ctx:
            CoastalUtils(params, _DimUtils(shape=(6, 2, 4, 64, 64)))
        self.assertIn('timepoints', str(ctx.exception))

    def test_a_still_image_raises_rather_than_segmenting_nothing(self):
        from cecelia.utils.coastal_utils import CoastalUtils

        params = {'taskDir': '/tmp', 'models': {'0': spec_entry('coastal', {'model': '/nope.pt', 'cellChannels': [0]})}}
        with self.assertRaises(ValueError) as ctx:
            CoastalUtils(params, _DimUtils(order='CZYX', shape=(2, 4, 64, 64)))
        self.assertIn('time series', str(ctx.exception))


class ProjectionTest(unittest.TestCase):

    @staticmethod
    def _overlapping_tiles():
        """Two OVERLAPPING tile windows of one image whose halves differ in brightness.

        The overlap is the same pixels read twice, so it is exactly where a tile-dependent
        normalisation shows up — and the tiles must differ in composition (tile A is mostly bright,
        tile B mostly dim) or their local percentiles coincide and the test proves nothing.
        """
        rng = np.random.default_rng(0)
        image = rng.random((5, 1, 16, 32)).astype(np.float32) * 4000
        image[..., 16:] *= 0.1
        return image[..., 0:24], image[..., 8:32]        # overlap = image cols 8:24

    def test_global_norm_params_make_the_projection_tile_independent(self):
        """The same pixels must project identically whichever tile's window they arrive in."""
        cu = _utils()
        a_tile, b_tile = self._overlapping_tiles()
        norm = {0: (0.0, 4000.0)}

        a = cu._project_window(a_tile, {'cellChannels': [0]}, norm)
        b = cu._project_window(b_tile, {'cellChannels': [0]}, norm)
        np.testing.assert_allclose(a[:, :, 8:24], b[:, :, 0:16], rtol=0, atol=0)

    def test_without_global_norm_params_a_channel_with_signal_raises(self):
        """The per-tile fallback would give each tile its own scale with no error, so a caller that
        leaves a channel with signal out of `norm_params` (None, or a partial dict) must stop."""
        cu = _utils()
        a_tile, _ = self._overlapping_tiles()
        for norm in (None, {}, {1: (0.0, 4000.0)}):
            with self.assertRaisesRegex(ValueError, 'no frame/image intensity window'):
                cu._project_window(a_tile, {'cellChannels': [0]}, norm)

    def test_the_limit_is_per_frame_not_per_window(self):
        """A window spans several frames, and the base drops a channel's entry only when a FRAME is
        too empty for a window; a sparse channel's window must still project."""
        cu = _utils()
        limit = cu.MAX_UNWINDOWED_VOXELS
        window = np.zeros((5, 1, 16, 32), np.float32)
        window[:, 0, 0, :limit // 2] = 50.0     # 5 * limit/2 > limit over the window, not per frame
        out = cu._project_window(window, {'cellChannels': [0]}, None)
        self.assertEqual(out.shape, (5, 16, 32))
        window[2, 0, 1:5, :] = 50.0             # one frame now holds more than the limit
        with self.assertRaises(ValueError):
            cu._project_window(window, {'cellChannels': [0]}, None)

    def test_channels_merge_by_maximum_and_land_in_0_255(self):
        cu = _utils()
        ctx = np.zeros((3, 2, 8, 8), np.float32)
        ctx[:, 0, :4] = 1000.0
        ctx[:, 1, 4:] = 1000.0
        out = cu._project_window(ctx, {'cellChannels': [0, 1]}, {0: (0.0, 1000.0),
                                                                 1: (0.0, 1000.0)})
        self.assertEqual(out.shape, (3, 8, 8))
        self.assertAlmostEqual(float(out.max()), 255.0, places=3)
        self.assertTrue(np.all(out > 254.0), 'max-merge should fill the whole frame')


class ProjectionInPlaceTest(unittest.TestCase):
    """The projection was rewritten to work in place. Two things must not have changed."""

    def _reference(self, context, channels, norm):
        """The expression form the in-place version replaced, verbatim."""
        from cecelia.utils.coastal_utils import PROJECTION_MAX
        projected = None
        for ch in channels:
            arr = np.asarray(context[:, ch], dtype=np.float32)
            lo, hi = norm[ch]
            arr = np.clip((arr - lo) / (hi - lo + 1e-8), 0.0, 1.0)
            projected = arr if projected is None else np.maximum(projected, arr)
        return (projected * PROJECTION_MAX).astype(np.float32)

    def test_bit_identical_to_the_expression_form(self):
        """`assert_array_equal`, not `allclose`: this was a performance change and the output is
        somebody's segmentation. Folding the 255 into the scale before the clip is 1.5e-5 different,
        which is why the operations are in the order they are."""
        cu = _utils()
        rng = np.random.default_rng(3)
        ctx = (rng.random((4, 3, 6, 7)) * 5000).astype(np.uint16)
        norm = {0: (12.0, 3771.0), 1: (0.0, 4999.0), 2: (100.0, 200.0)}
        for channels in ([0], [0, 1], [2, 0, 1]):
            np.testing.assert_array_equal(
                cu._project_window(ctx, {'cellChannels': list(channels)}, norm),
                self._reference(ctx, channels, norm), f'channels {channels}')

    def test_a_float32_input_is_not_mutated(self):
        """`np.asarray` on a float32 store returns the input itself, and in-place arithmetic would
        then rewrite the caller's pixels. Today's stores are uint16, which is what would have made
        this silent."""
        cu = _utils()
        rng = np.random.default_rng(4)
        ctx = (rng.random((3, 2, 5, 5)) * 1000).astype(np.float32)
        before = ctx.copy()
        cu._project_window(ctx, {'cellChannels': [0, 1]}, {0: (0.0, 1000.0), 1: (0.0, 1000.0)})
        np.testing.assert_array_equal(ctx, before)


class SharedProjectionBetweenGroupsTest(unittest.TestCase):
    """One window, several model groups: the projection must be computed once.

    It sat outside `_feature_key`'s cache, so on a two-group run it was the largest repeated line in
    the timepoint — and the two arrays were `np.array_equal`.
    """

    def _cu(self, groups, shape=(30, 3, 4, 8, 8)):
        from cecelia.utils.coastal_utils import CoastalUtils
        cu = CoastalUtils({'taskDir': '/tmp', 'models': groups},
                          _DimUtils(shape=shape))
        cu.calls = []
        real = cu._carried_projection

        # One call per projection of a WINDOW — what the per-window cache saves — counted above the
        # per-frame carry, which projects a fresh window frame by frame.
        def counting(window, model_params, norm_params):
            cu.calls.append(tuple(cu._model_channels(model_params)))
            return real(window, model_params, norm_params)

        cu._carried_projection = counting
        return cu

    @staticmethod
    def _frames(shape=(4, 3, 4, 8, 8)):
        rng = np.random.default_rng(7)
        return (rng.random(shape) * 4000).astype(np.uint16)

    def test_two_groups_on_the_same_channels_project_once(self):
        g = {'0': spec_entry('coastal', {'model': 'm.pt', 'cellChannels': [1]}),
             '1': spec_entry('coastal', {'model': 'm.pt', 'cellChannels': [1]})}
        cu = self._cu(g)
        w = _window(self._frames(), 2, wid=1)
        norm = {1: (0.0, 4000.0)}
        a = cu._cached_projection(w, g['0'], norm)
        b = cu._cached_projection(w, g['1'], norm)
        self.assertEqual(len(cu.calls), 1)
        self.assertIs(a, b)

    def test_groups_on_different_channels_do_not_share(self):
        g = {'0': spec_entry('coastal', {'model': 'm.pt', 'cellChannels': [1]}),
             '1': spec_entry('coastal', {'model': 'm.pt', 'cellChannels': [2]})}
        cu = self._cu(g)
        w = _window(self._frames(), 2, wid=1)
        norm = {1: (0.0, 4000.0), 2: (0.0, 4000.0)}
        a = cu._cached_projection(w, g['0'], norm)
        b = cu._cached_projection(w, g['1'], norm)
        self.assertEqual(len(cu.calls), 2)
        self.assertFalse(np.array_equal(a, b))

    def test_the_same_channels_at_different_clip_ranges_do_not_share(self):
        """The bounds reach the pixels, so two groups that disagree about them are not looking at
        the same frame."""
        g = {'0': spec_entry('coastal', {'model': 'm.pt', 'cellChannels': [1]}),
             '1': spec_entry('coastal', {'model': 'm.pt', 'cellChannels': [1]})}
        cu = self._cu(g)
        w = _window(self._frames(), 2, wid=1)
        a = cu._cached_projection(w, g['0'], {1: (0.0, 4000.0)})
        b = cu._cached_projection(w, g['1'], {1: (500.0, 2000.0)})
        self.assertEqual(len(cu.calls), 2)
        self.assertFalse(np.array_equal(a, b))

    def test_a_new_window_drops_the_previous_projection(self):
        """The largest single allocation this class makes; holding two windows of it is the bug."""
        g = {'0': spec_entry('coastal', {'model': 'm.pt', 'cellChannels': [1]}),
             '1': spec_entry('coastal', {'model': 'm.pt', 'cellChannels': [1]})}
        cu = self._cu(g)
        norm = {1: (0.0, 4000.0)}
        for wid in (1, 2, 3):
            cu._cached_projection(_window(self._frames(), 2, wid=wid), g['0'], norm)
            self.assertEqual(len(cu._projection_cache), 1, 'one window at a time')
        self.assertEqual(len(cu.calls), 3)

    def test_a_single_group_caches_nothing(self):
        """The common case must not carry the memory — the same rule `_feature_key` follows."""
        g = {'0': spec_entry('coastal', {'model': 'm.pt', 'cellChannels': [1]})}
        cu = self._cu(g)
        w = _window(self._frames(), 2, wid=1)
        norm = {1: (0.0, 4000.0)}
        cu._cached_projection(w, g['0'], norm)
        cu._cached_projection(w, g['0'], norm)
        self.assertEqual(len(cu.calls), 2)
        self.assertEqual(cu._projection_cache, {})

    def test_the_shared_array_is_what_the_uncached_path_returns(self):
        """Sharing must not change the pixels — only how often they are computed."""
        g = {'0': spec_entry('coastal', {'model': 'm.pt', 'cellChannels': [1, 2]}),
             '1': spec_entry('coastal', {'model': 'm.pt', 'cellChannels': [1, 2]})}
        cu = self._cu(g)
        frames = self._frames()
        w = _window(frames, 2, wid=1)
        norm = {1: (10.0, 3000.0), 2: (0.0, 4000.0)}
        shared = cu._cached_projection(w, g['1'], norm)
        direct = cu._project_window(frames, g['1'], norm, None)
        np.testing.assert_array_equal(shared, direct)


class CarriedProjectionTest(unittest.TestCase):
    """The projection carried between TIMEPOINTS — consecutive windows share all but one frame.

    Performance only: every window's projection must be `assert_array_equal` to projecting the
    whole window, through the truncated start, the steady state and the truncated end."""

    R, T = 2, 9
    NORM = {1: (10.0, 3000.0), 2: (0.0, 4000.0)}

    def _cu(self):
        from cecelia.utils.coastal_utils import CoastalUtils
        g = {'0': spec_entry('coastal', {'model': 'm.pt', 'cellChannels': [1, 2]})}
        cu = CoastalUtils({'taskDir': '/tmp', 'models': g}, _DimUtils(shape=(30, 3, 4, 8, 8)))
        cu.TEMPORAL_RADIUS = self.R
        cu.frames_projected = 0
        real = cu._project_window

        def counting(context, model_params, norm_params, context_channels=None):
            cu.frames_projected += len(context)
            return real(context, model_params, norm_params, context_channels)

        cu._project_window = counting
        return cu, g['0']

    def _movie(self, seed=5):
        return (np.random.default_rng(seed).random((self.T, 3, 4, 8, 8)) * 4000).astype(np.uint16)

    def _window_at(self, movie, t, wid, tile=(0, 8, 0, 8), z_span=(0, 4)):
        from cecelia.utils.segmentation_utils import TemporalWindow
        lo, hi = max(0, t - self.R), min(self.T - 1, t + self.R)
        return TemporalWindow(frames=movie[lo:hi + 1], index=t - lo, start=lo, tile=tile, id=wid,
                              z_span=z_span)

    def test_every_window_equals_projecting_it_whole(self):
        cu, mp = self._cu()
        movie = self._movie()
        for t in range(self.T):
            w = self._window_at(movie, t, wid=t + 1)
            got = np.array(cu._cached_projection(w, mp, self.NORM))
            np.testing.assert_array_equal(got, cu._project_window(w.frames, mp, self.NORM, None),
                                          f't={t}')

    def test_each_frame_is_projected_once(self):
        cu, mp = self._cu()
        movie = self._movie()
        for t in range(self.T):
            cu._cached_projection(self._window_at(movie, t, wid=t + 1), mp, self.NORM)
        self.assertEqual(cu.frames_projected, self.T)

    def test_a_moved_tile_or_z_span_projects_afresh(self):
        cu, mp = self._cu()
        movie = self._movie()
        cu._cached_projection(self._window_at(movie, 4, wid=1), mp, self.NORM)
        for i, kw in enumerate(({'tile': (8, 16, 0, 8)}, {'z_span': (1, 5)})):
            cu.frames_projected = 0
            w = self._window_at(movie, 5, wid=10 + i, **kw)
            cu._cached_projection(w, mp, self.NORM)
            self.assertEqual(cu.frames_projected, len(w.frames), f'{kw} reused another region')

    def test_without_a_global_clip_range_every_window_is_projected_whole(self):
        """Per-window percentiles project the same frame differently in the next window. Only a
        near-empty channel reaches that path (a channel with signal raises), so the movie is sparse."""
        cu, mp = self._cu()
        movie = np.zeros_like(self._movie())
        movie[:, 1:, 0, 0, :] = self._movie()[:, 1:, 0, 0, :]   # 8 voxels per frame per channel
        for t in (4, 5):
            cu.frames_projected = 0
            w = self._window_at(movie, t, wid=t)
            cu._cached_projection(w, mp, None)
            self.assertEqual(cu.frames_projected, len(w.frames))

    def test_a_window_without_a_z_span_is_not_carried(self):
        """The preview builds its own windows over a store that may change between requests."""
        cu, mp = self._cu()
        movie = self._movie()
        for t in (4, 5):
            cu.frames_projected = 0
            w = self._window_at(movie, t, wid=t, z_span=None)
            cu._cached_projection(w, mp, self.NORM)
            self.assertEqual(cu.frames_projected, len(w.frames))

    def test_one_buffer_per_group_however_long_the_run(self):
        """The memory rule: the carry holds one window's projection per group, never two."""
        cu, mp = self._cu()
        movie = self._movie()
        buffers = set()
        for t in range(self.T):
            cu._cached_projection(self._window_at(movie, t, wid=t + 1), mp, self.NORM)
            (entry,) = cu._projection_carry.values()
            buffers.add(id(entry[1]))
            self.assertEqual(entry[1].shape[0], 2 * self.R + 1)
        self.assertEqual(len(buffers), 1)

    def _per_frame_norm(self, t):
        """What `normaliseToWhole` off hands the engine: the CURRENT frame's clip range."""
        return {1: (10.0 + t, 3000.0 - 7 * t), 2: (float(t), 4000.0)}

    def test_a_per_frame_clip_range_still_equals_projecting_it_whole(self):
        """The same frame projects differently once the bounds move — nothing may be carried."""
        cu, mp = self._cu()
        movie = self._movie()
        for t in range(self.T):
            w = self._window_at(movie, t, wid=t + 1)
            norm = self._per_frame_norm(t)
            got = np.array(cu._cached_projection(w, mp, norm))
            np.testing.assert_array_equal(got, cu._project_window(w.frames, mp, norm, None),
                                          f't={t}')

    def test_a_per_frame_clip_range_holds_one_buffer_not_one_per_timepoint(self):
        cu, mp = self._cu()
        movie = self._movie()
        buffers = set()
        for t in range(self.T):
            cu._cached_projection(self._window_at(movie, t, wid=t + 1), mp, self._per_frame_norm(t))
            self.assertEqual(len(cu._projection_carry), 1)
            buffers.add(id(next(iter(cu._projection_carry.values()))[1]))
        self.assertEqual(len(buffers), 1)


class ContextChannelsTest(unittest.TestCase):
    """Reading fewer channels renumbers the window's channel axis — the failure mode is silent.

    Dropping the channels coastal never projects is most of the biggest read in the task, but it
    means `context[:, 2]` no longer means image channel 2. These pin that the narrowing asks for
    the right set and that the projection lands on the SAME pixels either way.
    """

    def _utils_for(self, groups):
        from cecelia.utils.coastal_utils import CoastalUtils
        params = {'taskDir': '/tmp', 'models': groups}
        return CoastalUtils(params, _DimUtils(shape=(30, 4, 4, 16, 16)))

    def test_the_union_across_groups_is_requested(self):
        cu = self._utils_for({'0': spec_entry('coastal', {'model': 'm.pt', 'cellChannels': [2]}),
                              '1': spec_entry('coastal', {'model': 'm.pt', 'cellChannels': [0, 2]})})
        self.assertEqual(cu._context_channels(), (0, 2),
                         'one window serves every group; a per-group answer starves the others')

    def test_a_narrowed_window_projects_the_same_pixels(self):
        cu = self._utils_for({'0': spec_entry('coastal', {'model': 'm.pt', 'cellChannels': [2]})})
        rng = np.random.default_rng(0)
        full = rng.random((5, 4, 8, 8)).astype(np.float32) * 1000
        norm = {2: (0.0, 1000.0)}

        wide = cu._project_window(full, {'cellChannels': [2]}, norm)
        narrow = cu._project_window(full[:, [0, 2]], {'cellChannels': [2]}, norm,
                                    context_channels=(0, 2))
        np.testing.assert_array_equal(wide, narrow)

    def test_a_group_whose_channel_is_absent_raises(self):
        """Better a stopped task than a label set segmented on the wrong channel."""
        cu = self._utils_for({'0': spec_entry('coastal', {'model': 'm.pt', 'cellChannels': [2]})})
        window = np.zeros((5, 2, 8, 8), np.float32)
        with self.assertRaises(ValueError):
            cu._project_window(window, {'cellChannels': [3]}, None, context_channels=(0, 2))


class SharedFlowBetweenTimepointsTest(unittest.TestCase):
    """Consecutive windows overlap by all but one frame; the flow they share must be computed once.

    The cache is the one place in this class that carries state ACROSS calls, so the tests that
    matter are the ones about when it must NOT be used: a different tile is different pixels, and a
    lag pair is never asked for twice and so must not be kept.
    """

    def _utils(self, n_z=2):
        from cecelia.utils.coastal_utils import CoastalUtils
        params = {'taskDir': '/tmp',
                  'models': {'0': spec_entry('coastal', {'model': 'm.pt', 'cellChannels': [0]})}}
        cu = CoastalUtils(params, _DimUtils(shape=(30, 2, n_z, 16, 16)))
        cu._get_inference = lambda _mp: _StubInference()
        cu._match_3d = lambda planes, model_params: planes
        cu._pairs = []

        def _metrics(window, center, scales, cumulative, flow_cache=None, window_offset=0):
            # stand in for coastal: ask the cache for the pairs a real call would
            for scale in scales:
                cu._pairs.append(('ask', window_offset + center - 1,
                                  window_offset + center - 1 + scale))
            for k in range(center - cumulative // 2, center + cumulative // 2):
                key = (window_offset + k, window_offset + k + 1)
                if flow_cache is not None and key in flow_cache:
                    continue
                cu._pairs.append(('compute', *key))
                if flow_cache is not None:
                    flow_cache[key] = ('flow', key)
            return np.asarray(window)[center], {'mag_1': np.zeros_like(window[center])}

        cu._flow_metrics = _metrics
        return cu

    _NORM = {0: (0.0, 1000.0), 1: (0.0, 1000.0)}

    def _step(self, cu, t, tile=(0, 16, 0, 16), n_z=2, channels=(0,), norm=_NORM, z_span=None,
              sparse=False):
        from cecelia.utils.segmentation_utils import TemporalWindow
        ctx = np.ones((9, 2, n_z, 16, 16), np.float32) * 500
        if sparse:                      # near-empty: the only channel allowed to have no window
            ctx[..., 1:, :] = 0
        cu.predict_slice(ctx[3], spec_entry('coastal', {'model': 'm.pt', 'cellChannels': list(channels)}),
                         norm_params=norm,
                         window=TemporalWindow(frames=ctx, index=3, start=t - 3, tile=tile,
                                               id=t, z_span=z_span))

    def _computed(self, cu):
        return [p for p in cu._pairs if p[0] == 'compute']

    def test_a_later_timepoint_reuses_the_overlap(self):
        cu = self._utils()
        self._step(cu, 10); first = len(self._computed(cu))
        self._step(cu, 11); second = len(self._computed(cu)) - first
        self.assertGreater(first, 0)
        self.assertLess(second, first,
                        'consecutive windows share all but one frame — most pairs were already had')

    def test_moving_to_another_tile_starts_over(self):
        """A flow is a property of the PIXELS. Reusing one tile's flow for another segments the
        wrong motion, and nothing downstream would report it."""
        cu = self._utils()
        self._step(cu, 10, tile=(0, 16, 0, 16)); first = len(self._computed(cu))
        self._step(cu, 11, tile=(16, 32, 0, 16)); second = len(self._computed(cu)) - first
        self.assertEqual(second, first, 'a different tile must not be served from the old one')
        self.assertEqual(cu._flow_cache_tile, ((16, 32, 0, 16), None))

    def test_moving_to_another_z_span_starts_over(self):
        """The caches are per z INDEX; once a drift-padded store moves the span, index z is a
        different plane."""
        cu = self._utils()
        self._step(cu, 10, z_span=(0, 2)); first = len(self._computed(cu))
        self._step(cu, 11, z_span=(1, 3)); second = len(self._computed(cu)) - first
        self.assertEqual(second, first, 'a moved z span must not be served from the old one')

    def test_a_group_on_other_channels_computes_its_own_flow(self):
        """A flow is a property of the frames it was computed on. Keyed on the region alone, the
        second group read the first group's consecutive flows and was segmented partly on another
        channel's motion."""
        cu = self._utils()
        self._step(cu, 10, channels=[0]); first = len(self._computed(cu))
        self._step(cu, 10, channels=[1]); second = len(self._computed(cu)) - first
        self.assertEqual(second, first, "group on channel 1 was served channel 0's flows")

    def test_the_same_channel_at_another_clip_range_computes_its_own_flow(self):
        cu = self._utils()
        self._step(cu, 10); first = len(self._computed(cu))
        self._step(cu, 10, norm={0: (100.0, 900.0)}); second = len(self._computed(cu)) - first
        self.assertEqual(second, first)

    def test_a_per_frame_clip_range_computes_afresh_and_holds_one_entry(self):
        """`normaliseToWhole` off: the clip range is the current frame's, so a pair cached at t was
        computed on other pixels at t+1 — and the store must not gain an entry per timepoint."""
        cu = self._utils()
        self._step(cu, 10, norm={0: (0.0, 1000.0)}); first = len(self._computed(cu))
        self._step(cu, 11, norm={0: (5.0, 990.0)}); second = len(self._computed(cu)) - first
        self.assertEqual(second, first)
        self.assertEqual(len(cu._flow_caches), 1)

    def test_without_a_global_clip_range_nothing_is_carried(self):
        """Per-window normalisation projects the same frame differently in the next window. Only a
        near-empty channel reaches that path (a channel with signal raises)."""
        cu = self._utils()
        self._step(cu, 10, norm=None, sparse=True); first = len(self._computed(cu))
        self._step(cu, 11, norm=None, sparse=True); second = len(self._computed(cu)) - first
        self.assertEqual(second, first)

    def _caches(self, cu):
        return [c for _, per_plane in cu._flow_caches.values() for c in per_plane.values()]

    def test_only_consecutive_pairs_are_kept(self):
        """A lag pair moves with the centre frame, so it is never requested twice — keeping it grows
        the cache by three dead entries per timepoint per z-plane."""
        cu = self._utils()
        self._step(cu, 10)
        for cache in self._caches(cu):
            for (i, j) in cache:
                self.assertEqual(j, i + 1, f'({i}, {j}) is not a consecutive pair')

    def test_the_cache_does_not_grow_without_bound(self):
        cu = self._utils()
        sizes = []
        for t in range(10, 30):
            self._step(cu, t)
            sizes.append(max(len(c) for c in self._caches(cu)))
        self.assertLessEqual(max(sizes[5:]), 6,
                             f'entries a later timepoint can never read are not being pruned: {sizes}')

    def test_each_z_plane_has_its_own(self):
        cu = self._utils(n_z=3)
        self._step(cu, 10, n_z=3)
        ((_, per_plane),) = cu._flow_caches.values()
        self.assertEqual(sorted(per_plane), [0, 1, 2])


class SharedFlowBetweenPassesTest(unittest.TestCase):
    """Two-pass runs are a second `models` group, and both groups read the same window.

    The optical flow derived from that window is the most expensive thing in the task and does not
    depend on the group, so computing it twice is pure waste — but sharing it is only safe when the
    two groups really would have computed the same planes. These pin both halves.
    """

    def _two_group_utils(self, second=None):
        from cecelia.utils.coastal_utils import CoastalUtils

        base = spec_entry('coastal', {'model': '/nonexistent/model.pt', 'cellChannels': [0]})
        params = {'taskDir': '/tmp',
                  'models': {'0': dict(base), '1': dict(base, **(second or {}))}}
        cu = CoastalUtils(params, _DimUtils(shape=(30, 2, 3, 16, 16)))
        cu._get_inference = lambda _mp: _StubInference()
        cu._match_3d = lambda planes, model_params: planes
        cu._seen = []

        def _metrics(window, center, scales, cumulative, **_):
            cu._seen.append(center)
            return np.asarray(window)[center], {'mag_1': np.zeros_like(window[center])}

        cu._flow_metrics = _metrics
        return cu, params['models']

    def _run(self, cu, mp, wid):
        ctx = np.ones((9, 2, 3, 16, 16), np.float32) * 500
        return cu.predict_slice(ctx[3], mp, norm_params={0: (0.0, 1000.0), 1: (0.0, 1000.0)},
                                window=_window(ctx, 3, wid=wid))

    def test_a_second_group_reuses_the_first_groups_flow(self):
        cu, models = self._two_group_utils()
        self._run(cu, models['0'], wid=7)
        after_first = len(cu._seen)
        self._run(cu, models['1'], wid=7)

        self.assertEqual(after_first, 3, 'one flow computation per z on the first pass')
        self.assertEqual(len(cu._seen), 3,
                         'the second pass recomputed the flow it was handed by the first')

    def test_a_new_window_is_not_served_from_the_old_one(self):
        cu, models = self._two_group_utils()
        self._run(cu, models['0'], wid=7)
        self._run(cu, models['0'], wid=8)
        self.assertEqual(len(cu._seen), 6, 'a different window must be recomputed, not reused')

    def test_groups_reading_different_channels_do_not_share(self):
        """The cached planes are derived from the PROJECTED window, so a different channel set is a
        different frame — sharing there would segment pass 2 on pass 1's pixels."""
        cu, models = self._two_group_utils(second={'cellChannels': [1]})
        self._run(cu, models['0'], wid=7)
        self._run(cu, models['1'], wid=7)
        self.assertEqual(len(cu._seen), 6)

    def test_a_single_group_run_caches_nothing(self):
        cu = _utils(dim_utils=_DimUtils(shape=(30, 2, 3, 16, 16)))
        cu._match_3d = lambda planes, model_params: planes
        ctx = np.ones((9, 2, 3, 16, 16), np.float32) * 500
        cu.predict_slice(ctx[3], spec_entry('coastal', {'model': 'm.pt', 'cellChannels': [0]}),
                         norm_params={0: (0.0, 1000.0)}, window=_window(ctx, 3, wid=1))
        self.assertEqual(cu._feature_cache, {},
                         'the common case must not carry the memory of a cache it cannot use')


class PredictSliceTest(unittest.TestCase):

    def test_window_and_centre_reach_the_metric_call(self):
        cu = _utils()
        ctx = np.ones((9, 2, 32, 32), np.float32) * 500
        tile = ctx[3]
        out = cu.predict_slice(tile, spec_entry('coastal', {'model': 'm.pt', 'cellChannels': [0]}),
                               norm_params={0: (0.0, 1000.0)}, window=_window(ctx, 3))
        self.assertEqual(out.shape, (32, 32))
        self.assertEqual(out.dtype, np.uint32)
        (window, center, scales, cumulative), = cu._seen
        self.assertEqual(window.shape, (9, 32, 32), 'window must stay at TILE extent')
        self.assertEqual(center, 3)
        self.assertEqual(scales, (1, 2, 4, 8))
        self.assertEqual(cumulative, 5)

    def test_3d_runs_one_plane_per_z(self):
        cu = _utils()
        stitched = []
        cu._match_3d = lambda planes, model_params: stitched.append(model_params["stitchThreshold"]) or planes

        ctx = np.ones((9, 2, 3, 16, 16), np.float32) * 500
        out = cu.predict_slice(ctx[3], spec_entry('coastal', {'model': 'm.pt', 'cellChannels': [0],
                                        'stitchThreshold': 0.25}),
                               norm_params={0: (0.0, 1000.0)},
                               window=_window(ctx, 3))

        self.assertEqual(stitched, [0.25], 'Z stitching must get the task param, not a constant')
        self.assertEqual(out.shape, (3, 16, 16))
        self.assertEqual(len(cu._seen), 3, 'one metric computation per z plane')
        for window, center, _, _ in cu._seen:
            self.assertEqual(window.shape, (9, 16, 16))
            self.assertEqual(center, 3)

    def test_dropped_metrics_are_removed_before_the_model_sees_them(self):
        cu = _utils()
        cu._manifest_cache['m.pt'] = {'droppedMetrics': ['divergence']}
        ctx = np.ones((9, 2, 16, 16), np.float32) * 500
        cu.predict_slice(ctx[3], spec_entry('coastal', {'model': 'm.pt', 'cellChannels': [0]}),
                         norm_params={0: (0.0, 1000.0)}, window=_window(ctx, 3))
        (_, metrics), = cu._stub.calls
        self.assertNotIn('divergence', metrics)
        self.assertIn('mag_1', metrics)

    def test_z_planes_come_back_in_z_order(self):
        """The per-z work is threaded; `_match_3d` stitches neighbours, so ORDER is load-bearing.

        `ThreadPoolExecutor.map` yields in input order regardless of completion order, which is the
        whole reason it is used here rather than `as_completed`. Asserted with a stub whose label
        value IS the plane index and a deliberately uneven per-plane cost, so a result assembled in
        completion order would come back shuffled.
        """
        import time

        cu = _utils(dim_utils=_DimUtils(shape=(30, 2, 8, 16, 16)))
        cu._match_3d = lambda planes, model_params: planes

        n_z = 8
        counter = {'z': 0}

        def _slow_metrics(window, center, scales, cumulative, **_):
            z = counter['z']
            counter['z'] += 1
            time.sleep(0.02 * (n_z - z))     # earlier planes finish LAST
            return np.asarray(window)[center], {'mag_1': np.full_like(window[center], z)}

        cu._flow_metrics = _slow_metrics
        cu._get_inference = lambda _mp: _PlaneIdInference()

        ctx = np.ones((9, 2, n_z, 16, 16), np.float32) * 500
        out = cu.predict_slice(ctx[3], spec_entry('coastal', {'model': 'm.pt', 'cellChannels': [0]}),
                               norm_params={0: (0.0, 1000.0)}, window=_window(ctx, 3))

        self.assertEqual(out.shape, (n_z, 16, 16))
        np.testing.assert_array_equal(
            [int(out[z][0, 0]) for z in range(n_z)], list(range(n_z)),
            'planes came back out of z order — stitching would pair the wrong neighbours')

    def test_threaded_and_serial_agree(self):
        """Widening the pools is a scheduling change; it must not move a single label."""
        import cecelia.utils.coastal_utils as mod

        ctx = np.linspace(0, 1000, 9 * 2 * 6 * 16 * 16, dtype=np.float32).reshape(9, 2, 6, 16, 16)
        mp = spec_entry('coastal', {'model': 'm.pt', 'cellChannels': [0]})

        results = {}
        for workers in ((1, 1), (4, 3)):
            cu = _utils(dim_utils=_DimUtils(shape=(30, 2, 6, 16, 16)))
            cu._match_3d = lambda planes, model_params: planes
            before = (mod.FLOW_WORKERS, mod.PREDICT_WORKERS)
            mod.FLOW_WORKERS, mod.PREDICT_WORKERS = workers
            try:
                results[workers] = cu.predict_slice(
                    ctx[3], mp, norm_params={0: (0.0, 1000.0)}, window=_window(ctx, 3))
            finally:
                mod.FLOW_WORKERS, mod.PREDICT_WORKERS = before

        np.testing.assert_array_equal(results[(1, 1)], results[(4, 3)])

    def test_missing_context_is_an_error_not_a_silent_single_frame_run(self):
        cu = _utils()
        with self.assertRaises(ValueError):
            cu.predict_slice(np.zeros((2, 16, 16), np.float32),
                             spec_entry('coastal', {'model': 'm.pt', 'cellChannels': [0]}))


class FrameIntervalFromManifestTest(unittest.TestCase):
    """What frame rate a model was trained at — or a refusal to guess.

    `physicalScales` records one entry per source movie, unconverted, with its unit (MODEL_VAULT_PLAN
    P0). Turning that into one number is only sound in a narrow case, and every other case has to
    return None rather than something plausible: the caller uses this to decide whether to REWRITE
    the model's temporal scales, so a wrong interval silently feeds the network the wrong motion.
    """

    @staticmethod
    def _fi(manifest):
        from cecelia.utils import coastal_utils
        return coastal_utils.manifest_frame_interval(manifest)

    def test_one_source_movie_in_seconds(self):
        self.assertEqual(self._fi({'physicalScales': {'a': {'t': 15.0, 'tUnit': 's'}}}), 15.0)

    def test_several_movies_that_agree(self):
        self.assertEqual(self._fi({'physicalScales': {'a': {'t': 15.0, 'tUnit': 's'},
                                                      'b': {'t': 15.0, 'tUnit': 's'}}}), 15.0)

    def test_movies_that_disagree_are_unresolvable(self):
        """A model fitted across intervals has no single scale to convert FROM. A mean would be a
        number nobody chose, applied to every scale."""
        self.assertIsNone(self._fi({'physicalScales': {'a': {'t': 15.0, 'tUnit': 's'},
                                                       'b': {'t': 5.0, 'tUnit': 's'}}}))

    def test_a_unit_that_is_not_seconds_is_refused(self):
        """There is no unit converter in this codebase, and inventing one to run over metadata is
        the silent numeric error P0 avoided by recording units in the first place."""
        self.assertIsNone(self._fi({'physicalScales': {'a': {'t': 0.25, 'tUnit': 'min'}}}))

    def test_a_manifest_without_the_field(self):
        self.assertIsNone(self._fi({'temporalScales': [1, 2, 4]}))
        self.assertIsNone(self._fi({}))

    def test_an_entry_missing_t(self):
        """An image whose OME carried no TimeIncrement — `physicalScaleSource: "partial"`."""
        self.assertIsNone(self._fi({'physicalScales': {'a': {'x': 0.33, 'xUnit': 'um'}}}))

    def test_a_nonsense_interval(self):
        self.assertIsNone(self._fi({'physicalScales': {'a': {'t': 0.0, 'tUnit': 's'}}}))


class ResolveScalesForIntervalTest(unittest.TestCase):
    """Re-expressing a model's frame offsets as the same DURATIONS on another movie."""

    @staticmethod
    def _r(scales, cumulative, dt_model, dt_target):
        from cecelia.utils import coastal_utils
        return coastal_utils.resolve_scales_for_interval(scales, cumulative, dt_model, dt_target)

    def test_the_same_interval_changes_nothing_and_says_nothing(self):
        self.assertEqual(self._r([1, 2, 4, 8], 5, 15.0, 15.0), ([1, 2, 4, 8], 5, '', ''))

    def test_a_faster_movie_needs_more_frames_for_the_same_time(self):
        # 15 s/frame trained, 5 s/frame here: scale 4 was 60 s, which is 12 frames now.
        scales, cum, note, problem = self._r([1, 2, 4, 8], 5, 15.0, 5.0)
        self.assertEqual(scales, [3, 6, 12, 24])
        self.assertEqual(cum, 15)
        self.assertEqual(problem, '')
        self.assertIn('15 s/frame trained, 5 s/frame here', note)

    def test_the_resolved_list_pairs_positionally_with_the_trained_one(self):
        """The contract `mag_rename` rests on. Same length, same order, so the i-th resolved offset
        is the i-th trained duration — a shorter or reordered list silently permutes the model's
        input channels, because coastal stacks the metric dict by a STRING sort of its keys."""
        scales, _, _, problem = self._r([1, 2, 4, 8], 5, 15.0, 5.0)
        self.assertEqual(problem, '')
        self.assertEqual(len(scales), 4)
        self.assertEqual(scales, sorted(scales))

    def test_a_slower_movie_that_collapses_durations_is_refused(self):
        """5 s/frame trained, 15 s/frame here: 5 s, 10 s and 20 s all land on 1 frame. The old code
        deduped to `[1, 3]` and reported it, which fed a 12-channel model 11 planes with the tail
        zero-filled and everything after the mag block shifted."""
        scales, cum, note, problem = self._r([1, 2, 4, 8], 5, 5.0, 15.0)
        self.assertEqual((scales, cum, note), ([1, 2, 4, 8], 5, ''), 'nothing may be returned resolved')
        self.assertIn('too coarse', problem)

    def test_a_duration_below_one_target_frame_is_refused_not_clamped(self):
        # 5 s/frame trained, 30 s/frame here: scale 1 was 5 s, which is a sixth of a frame now.
        scales, _, _, problem = self._r([1, 4], 5, 5.0, 30.0)
        self.assertEqual(scales, [1, 4])
        self.assertIn('shorter than one frame', problem)
        self.assertIn('cannot be interpolated', problem)

    def test_an_unknown_interval_leaves_everything_alone(self):
        for dt_model, dt_target in ((None, 5.0), (15.0, None), (None, None), (0, 5.0)):
            self.assertEqual(self._r([1, 2, 4], 5, dt_model, dt_target), ([1, 2, 4], 5, '', ''),
                             f'{dt_model!r}/{dt_target!r} must be a no-op')


class MagRenameTest(unittest.TestCase):
    """The repair for coastal's string-sorted channel order.

    `flow_metrics_for_frame` names its per-scale planes `mag_{offset}`, and BOTH coastal's trainer
    (`train.py::_stack_metrics`) and its inference (`segment.py::predict_frame`) stack the metric dict
    by `sorted(keys)` — lexicographic. So resolving `[1,2,4,8]` to `[2,4,8,16]` puts `mag_16` first,
    in the channel the model reads as `mag_1`, with the right channel COUNT and therefore no error.
    """

    @staticmethod
    def _m(trained, resolved):
        from cecelia.utils import coastal_utils
        return coastal_utils.mag_rename(trained, resolved)

    def test_nothing_to_do_when_the_offsets_are_unchanged(self):
        self.assertEqual(self._m([1, 2, 4, 8], [1, 2, 4, 8]), {})

    def test_the_planes_are_paired_by_position_not_by_name(self):
        self.assertEqual(self._m([1, 2, 4, 8], [3, 6, 12, 24]),
                         {'mag_3': 'mag_1', 'mag_6': 'mag_2',
                          'mag_12': 'mag_4', 'mag_24': 'mag_8'})

    def test_renaming_restores_the_training_channel_order(self):
        """The actual failure, reproduced end to end. Without the rename `mag_16` sorts into the
        channel the model was fitted to read `mag_1` in."""
        from cecelia.utils import coastal_utils
        fixed = ['acceleration', 'cumulative_mag', 'edge_strength', 'normal_flow']
        trained_order = sorted(fixed + [f'mag_{s}' for s in (1, 2, 4, 8)])

        resolved = {k: k for k in fixed + [f'mag_{s}' for s in (2, 4, 8, 16)]}
        self.assertNotEqual(sorted(resolved), trained_order, 'the bug must still be reproducible')

        repaired = coastal_utils.apply_mag_rename(
            resolved, coastal_utils.mag_rename([1, 2, 4, 8], [2, 4, 8, 16]))
        self.assertEqual(sorted(repaired), trained_order)
        # And the plane the model reads as the SHORTEST lag really is the shortest one measured.
        self.assertEqual(repaired['mag_1'], 'mag_2')

    def test_a_length_mismatch_raises_rather_than_pairing_some_of_them(self):
        with self.assertRaises(ValueError):
            self._m([1, 2, 4, 8], [1, 2, 4])

    def test_apply_is_a_no_op_object_when_there_is_nothing_to_rename(self):
        """It sits inside the per-plane, per-timepoint path; an empty rename must not copy the dict."""
        from cecelia.utils import coastal_utils
        metrics = {'mag_1': 1}
        self.assertIs(coastal_utils.apply_mag_rename(metrics, {}), metrics)


class ScalesFromSecondsTest(unittest.TestCase):
    """Resolving DECLARED spans onto a movie — the direct path a seconds-trained model gets."""

    @staticmethod
    def _s(seconds, cum, dt):
        from cecelia.utils import coastal_utils
        return coastal_utils.scales_from_seconds(seconds, cum, dt)

    def test_spans_become_that_movies_own_frame_offsets(self):
        self.assertEqual(self._s([5, 10, 20, 40], 25, 5.0), ([1, 2, 4, 8], 5, ''))
        self.assertEqual(self._s([5, 10, 20, 40], 25, 2.5), ([2, 4, 8, 16], 10, ''))

    def test_one_rounding_not_two(self):
        """Via the offsets this would round `d -> n` at training and `n x ratio` again here. Being
        exactly the span the user declared is the entire reason for declaring one."""
        offsets, _, problem = self._s([7], 0, 3.0)
        self.assertEqual((offsets, problem), ([2], ''))  # 7/3 = 2.33 -> 2

    def test_a_coarse_movie_that_collides_two_spans_is_refused(self):
        # Both spans still round to a whole frame — they just round to the SAME one, which is the
        # failure that has no error of its own downstream: the channel count stays plausible.
        offsets, _, problem = self._s([10, 12], 25, 10.0)
        self.assertEqual(offsets, [])
        self.assertIn('the same frame offset', problem)

    def test_a_span_below_one_frame_is_refused(self):
        offsets, _, problem = self._s([5, 10], 25, 12.0)
        self.assertEqual(offsets, [])
        self.assertIn('shorter than one frame', problem)

    def test_the_cumulative_window_clamps_instead_of_refusing(self):
        """It is one `cumulative_mag` plane at any length, so unlike the per-scale planes it cannot
        change the channel layout. 2 is coastal's floor — a window of 1 is not cumulative."""
        _, cum, problem = self._s([5, 10], 3, 5.0)
        self.assertEqual((cum, problem), (2, ''))


class MaxFrameIntervalTest(unittest.TestCase):
    """The ceiling a seconds-trained model declares.

    Not a closed form, and the reason is the first test below: the predicate is not monotone in dt, so
    "the coarsest rate that works" is not a threshold. What a model can honestly promise is the rate
    below which everything works, and that is what this returns.
    """

    SPAN_SETS = ([15, 30, 60, 120], [5, 10, 20, 40], [10, 15, 40], [3, 7, 30], [12], [10, 15])

    @staticmethod
    def _c(seconds):
        from cecelia.utils import coastal_utils
        return coastal_utils.max_frame_interval(seconds)

    def test_resolving_is_not_monotone_in_the_frame_interval(self):
        """Why there is no closed form. 10 s and 15 s collide at 6 s/frame and separate again at 7 —
        so a ceiling of "the largest dt that resolves" would promise a rate while leaving a hole at a
        FINER one, which is the opposite of a guarantee."""
        from cecelia.utils import coastal_utils
        at6 = coastal_utils.scales_from_seconds([10, 15], 0, 6.0)
        at7 = coastal_utils.scales_from_seconds([10, 15], 0, 7.0)
        self.assertIn('the same frame offset', at6[2])
        self.assertEqual((at7[0], at7[2]), ([1, 2], ''))

    def test_the_ceiling_is_exactly_where_it_starts_failing(self):
        """The contract, both halves. Only the first half was checked before, which is how a ceiling
        that was too TIGHT by a third went unnoticed: spans 15/30/60/120 resolve at 20 s/frame while
        the old closed form advertised 15, so a model would have told someone their data was too
        coarse for it when it was not."""
        from cecelia.utils import coastal_utils
        step = coastal_utils.FRAME_INTERVAL_STEP
        for spans in self.SPAN_SETS:
            dt = self._c(spans)
            self.assertEqual(coastal_utils.scales_from_seconds(spans, 0, dt)[2], '',
                             f'{spans} must resolve at its own ceiling {dt}')
            self.assertNotEqual(coastal_utils.scales_from_seconds(spans, 0, round(dt + step, 6))[2],
                                '', f'{spans} must NOT resolve one step past {dt}')

    def test_everything_finer_than_the_ceiling_resolves_too(self):
        """The promise the number actually makes. A ceiling with a hole below it is worse than none."""
        from cecelia.utils import coastal_utils
        step = coastal_utils.FRAME_INTERVAL_STEP
        for spans in self.SPAN_SETS:
            dt = self._c(spans)
            probe = step
            while probe <= dt:
                self.assertEqual(coastal_utils.scales_from_seconds(spans, 0, probe)[2], '',
                                 f'{spans} failed at {probe}, below its ceiling {dt}')
                probe = round(probe + step, 6)

    def test_the_shortest_span_bounds_it(self):
        """Nothing coarser than twice the shortest span can ever resolve — it rounds below one frame —
        which is what stops the scan."""
        for spans in self.SPAN_SETS:
            self.assertLessEqual(self._c(spans), 2 * min(spans))

    def test_a_single_span(self):
        # One span cannot collide with anything, so only the below-one-frame bound applies.
        self.assertEqual(self._c([12]), 23.99)

    def test_no_spans(self):
        self.assertIsNone(self._c([]))


class TemporalScaleModeTest(unittest.TestCase):
    """The mode is a run-level decision, and the default must reproduce the old behaviour exactly."""

    _MANIFEST = {'temporalScales': [1, 2, 4, 8], 'cumulativeWindow': 5,
                 'physicalScales': {'a': {'t': 15.0, 'tUnit': 's'}}}

    def test_frames_mode_keeps_the_trained_offsets(self):
        cu = _utils(manifest=self._MANIFEST, dim_utils=_DimUtils(frame_interval=5.0))
        self.assertEqual(cu._temporal_for(spec_entry('coastal', {'model': '/nonexistent/model.pt'}))[0], [1, 2, 4, 8])
        self.assertEqual(cu.TEMPORAL_RADIUS, 8)

    def test_seconds_mode_resolves_them_and_widens_the_window(self):
        """`TEMPORAL_RADIUS` follows, which is the consequence to notice: on a 3x faster movie the
        window is 3x deeper, so the run reads and holds 3x the frames per tile."""
        cu = _utils(manifest=self._MANIFEST, dim_utils=_DimUtils(frame_interval=5.0),
                    params_extra={'temporalScaleMode': 'seconds'})
        self.assertEqual(cu._temporal_for(spec_entry('coastal', {'model': '/nonexistent/model.pt'}))[0], [3, 6, 12, 24])
        self.assertEqual(cu.TEMPORAL_RADIUS, 24)

    def test_the_two_modes_agree_at_the_trained_rate(self):
        for mode in ('frames', 'seconds'):
            cu = _utils(manifest=self._MANIFEST, dim_utils=_DimUtils(frame_interval=15.0),
                        params_extra={'temporalScaleMode': mode})
            self.assertEqual(cu._temporal_for(spec_entry('coastal', {'model': '/nonexistent/model.pt'}))[0],
                             [1, 2, 4, 8], mode)

    def test_an_unknown_mode_raises_rather_than_falling_back(self):
        """A typo must not silently pick a behaviour — the two modes feed the network different data."""
        with self.assertRaises(ValueError):
            _utils(manifest=self._MANIFEST, dim_utils=_DimUtils(frame_interval=5.0),
                   params_extra={'temporalScaleMode': 'Seconds'})

    def test_a_movie_with_no_interval_is_never_rewritten(self):
        """Even in seconds mode: nothing is known, so nothing may be converted."""
        cu = _utils(manifest=self._MANIFEST, dim_utils=_DimUtils(frame_interval=None),
                    params_extra={'temporalScaleMode': 'seconds'})
        self.assertEqual(cu._temporal_for(spec_entry('coastal', {'model': '/nonexistent/model.pt'}))[0], [1, 2, 4, 8])

    def test_a_non_second_time_unit_is_never_rewritten(self):
        cu = _utils(manifest=self._MANIFEST,
                    dim_utils=_DimUtils(frame_interval=5.0, frame_interval_unit='ms'),
                    params_extra={'temporalScaleMode': 'seconds'})
        self.assertEqual(cu._temporal_for(spec_entry('coastal', {'model': '/nonexistent/model.pt'}))[0], [1, 2, 4, 8])

    def test_seconds_mode_returns_the_rename_that_keeps_the_channels_in_order(self):
        """Without it the resolution is worse than doing nothing: `mag_24` sorts before `mag_3`, so
        the model reads the longest lag in the channel it was fitted to read the shortest."""
        cu = _utils(manifest=self._MANIFEST, dim_utils=_DimUtils(frame_interval=5.0),
                    params_extra={'temporalScaleMode': 'seconds'})
        self.assertEqual(cu._temporal_for(spec_entry('coastal', {'model': '/nonexistent/model.pt'}))[3],
                         {'mag_3': 'mag_1', 'mag_6': 'mag_2',
                          'mag_12': 'mag_4', 'mag_24': 'mag_8'})

    def test_frames_mode_never_renames(self):
        cu = _utils(manifest=self._MANIFEST, dim_utils=_DimUtils(frame_interval=5.0))
        self.assertEqual(cu._temporal_for(spec_entry('coastal', {'model': '/nonexistent/model.pt'}))[3], {})

    def test_a_target_too_coarse_to_match_is_refused_not_clamped(self):
        """Trained at 5 s/frame, run on a 30 s/frame movie: every trained span is under one frame
        here. Clamping fed the model a channel layout it was never fitted on and returned a mask."""
        with self.assertRaises(ValueError) as ctx:
            _utils(manifest={**self._MANIFEST,
                             'physicalScales': {'a': {'t': 5.0, 'tUnit': 's'}}},
                   dim_utils=_DimUtils(frame_interval=30.0),
                   params_extra={'temporalScaleMode': 'seconds'})
        self.assertIn('cannot match durations', str(ctx.exception))
        self.assertIn('As trained', str(ctx.exception))


class DeclaredSecondsModelTest(unittest.TestCase):
    """A model whose scales were DECLARED in seconds — `opticalFlow.train`'s `seconds` mode.

    Its `temporalScales` are the spans resolved at `temporalReferenceInterval`, so every path that
    predates the mode still sees an ordinary frame-offset model. What changes is that inference
    re-resolves from the SPANS, which is one rounding rather than two, and that the reference interval
    is authoritative even when the source movies disagree — which is the case the whole mode exists
    for and the one `physicalScales` correctly refuses to answer.
    """

    _MANIFEST = {'temporalScales': [1, 2, 4, 8], 'cumulativeWindow': 5,
                 'temporalScaleUnit': 's',
                 'temporalScaleSeconds': [5.0, 10.0, 20.0, 40.0],
                 'cumulativeWindowSeconds': 25.0,
                 'temporalReferenceInterval': 5.0,
                 'maxFrameInterval': 5.0,
                 # Pooled across rates on purpose: two movies, 5 s and 15 s per frame.
                 'physicalScales': {'a': {'t': 5.0, 'tUnit': 's'},
                                    'b': {'t': 15.0, 'tUnit': 's'}}}

    def test_the_reference_interval_wins_over_disagreeing_source_movies(self):
        from cecelia.utils import coastal_utils
        self.assertEqual(coastal_utils.manifest_frame_interval(self._MANIFEST), 5.0)
        # Without it, a mixed-rate model cannot be duration-matched at all.
        self.assertIsNone(coastal_utils.manifest_frame_interval(
            {'physicalScales': self._MANIFEST['physicalScales']}))

    def test_frames_mode_still_feeds_it_the_trained_offsets(self):
        cu = _utils(manifest=self._MANIFEST, dim_utils=_DimUtils(frame_interval=2.5))
        scales, cum, _, rename = cu._temporal_for(spec_entry('coastal', {'model': '/nonexistent/model.pt'}))
        self.assertEqual((scales, cum, rename), ([1, 2, 4, 8], 5, {}))

    def test_seconds_mode_resolves_from_the_spans_and_renames(self):
        cu = _utils(manifest=self._MANIFEST, dim_utils=_DimUtils(frame_interval=2.5),
                    params_extra={'temporalScaleMode': 'seconds'})
        scales, cum, _, rename = cu._temporal_for(spec_entry('coastal', {'model': '/nonexistent/model.pt'}))
        self.assertEqual(scales, [2, 4, 8, 16])
        self.assertEqual(cum, 10)
        self.assertEqual(rename, {'mag_2': 'mag_1', 'mag_4': 'mag_2',
                                  'mag_8': 'mag_4', 'mag_16': 'mag_8'})

    def test_at_the_reference_rate_nothing_moves(self):
        cu = _utils(manifest=self._MANIFEST, dim_utils=_DimUtils(frame_interval=5.0),
                    params_extra={'temporalScaleMode': 'seconds'})
        scales, cum, _, rename = cu._temporal_for(spec_entry('coastal', {'model': '/nonexistent/model.pt'}))
        self.assertEqual((scales, cum, rename), ([1, 2, 4, 8], 5, {}))

    def test_past_the_declared_ceiling_it_refuses_and_names_the_ceiling(self):
        from cecelia.utils import coastal_utils
        spans = self._MANIFEST['temporalScaleSeconds']
        ceiling = coastal_utils.max_frame_interval(spans)
        self.assertLess(ceiling, 12.0, 'the probe below must actually be past the ceiling')
        with self.assertRaises(ValueError) as ctx:
            _utils(manifest=self._MANIFEST, dim_utils=_DimUtils(frame_interval=12.0),
                   params_extra={'temporalScaleMode': 'seconds'})
        msg = str(ctx.exception)
        # The ceiling the resolver ACTUALLY enforces, not a second spelling of it in the test — the
        # two drifting apart is the defect this whole class exists to pin down.
        self.assertIn(f'{ceiling:g} s/frame or finer', msg)
        self.assertIn('As trained', msg)


class _FakeDist:
    """`importlib.metadata.Distribution` reduced to what `coastal_build` reads: its file list and
    `locate_file`. `direct_url.json` holds the bytes pip/pixi really wrote (PEP 610)."""

    def __init__(self, root, direct_url):
        from pathlib import PurePosixPath
        self._root = root
        with open(os.path.join(root, 'direct_url.json'), 'w', encoding='utf-8') as f:
            f.write(direct_url)
        self.files = [PurePosixPath('coastal-0.1.0.dist-info/INSTALLER'),
                      PurePosixPath('direct_url.json')]

    def locate_file(self, f):
        return os.path.join(self._root, f.name)


class CoastalBuildTest(unittest.TestCase):
    """Which coastal ran — `coastal.__version__` is `0.1.0` and never moves, so the commit is the
    identifier that means anything. pixi installs the pin as a source TARBALL (pixi.toml), whose
    `direct_url.json` has no `vcs_info`: the commit is only in the archive URL."""

    def _build(self, direct_url):
        from unittest import mock
        from cecelia.utils import coastal_utils
        with tempfile.TemporaryDirectory() as d, \
                mock.patch('importlib.metadata.distribution', return_value=_FakeDist(d, direct_url)):
            return coastal_utils.coastal_build()

    def test_a_tarball_pin_names_its_commit(self):
        # copied from the installed env's coastal-0.1.0.dist-info/direct_url.json
        sha = 'fad40f2b8308c2f231454c29a1bc66f8f8e13ceb'
        build = self._build('{"url":"https://github.com/schienstockd/coastal/archive/'
                            f'{sha}.tar.gz","archive_info":{{}}}}')
        self.assertEqual(build.get('commit'), sha)

    def test_a_vcs_install_names_its_commit(self):
        sha = '0123456789abcdef0123456789abcdef01234567'
        build = self._build('{"url":"https://github.com/schienstockd/coastal.git",'
                            f'"vcs_info":{{"vcs":"git","commit_id":"{sha}"}}}}')
        self.assertEqual(build.get('commit'), sha)

    def test_the_installed_coastal(self):
        from cecelia.utils import coastal_utils
        build = coastal_utils.coastal_build()
        if build is None:
            self.skipTest('coastal not installed')
        self.assertIn('version', build)
        if 'commit' in build:
            self.assertRegex(build['commit'], r'^[0-9a-f]{7,40}$')

    def test_a_plain_archive_names_no_commit(self):
        build = self._build('{"url":"file:///tmp/coastal-0.1.0.tar.gz","archive_info":{}}')
        self.assertNotIn('commit', build or {})


class RunEnvTest(unittest.TestCase):
    """The run log's `env` for a coastal run: the device inference ran on (chosen at run time),
    the engine build, and the shared base's tiling."""

    def test_device_engine_and_tiling(self):
        from unittest import mock
        from cecelia.utils import coastal_utils
        cu = _utils()
        cu.use_gpu, cu.gpu_device = False, None
        with mock.patch.object(coastal_utils, 'coastal_build',
                               return_value={'version': '0.1.0', 'commit': 'fad40f2'}):
            env = cu.run_env()
        self.assertEqual(env['device'], 'cpu')
        self.assertEqual(env['coastal'], '0.1.0+fad40f2')
        self.assertEqual(env['overlap'], cu.overlap)
        with mock.patch.object(coastal_utils, 'coastal_build', return_value=None):
            self.assertNotIn('coastal', cu.run_env())      # unknown → absent, never a default


class CoastalRunnerTest(unittest.TestCase):
    """`segment/coastal_run.py` hands the env back in the QC sidecar, as cellpose_run.py does."""

    def test_qc_sidecar_carries_run_env(self):
        import importlib.util
        from pathlib import Path
        from unittest import mock
        runner = (Path(__file__).resolve().parents[3]
                  / 'app' / 'src' / 'tasks' / 'segment' / 'coastal_run.py')
        if not runner.is_file():
            self.skipTest(f'runner not present at {runner}')
        spec = importlib.util.spec_from_file_location('coastal_run', runner)
        mod = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(mod)

        fake = mock.MagicMock(use_gpu=False, TEMPORAL_RADIUS=1, normalise_to_whole=False,
                              object_stats=None)
        fake.predict_or_stop.return_value = {'base': 3}
        fake.run_env.return_value = {'device': 'cpu', 'blockSize': 512, 'overlap': 30}
        frame = mock.MagicMock(shape=(2, 1, 8, 8))
        with tempfile.TemporaryDirectory() as d, \
                mock.patch.object(mod.zarr_utils, 'open_as_zarr', return_value=([frame], None)), \
                mock.patch.object(mod.ome_xml_utils, 'parse_meta'), \
                mock.patch.object(mod, 'DimUtils'), \
                mock.patch.object(mod, 'CoastalUtils', return_value=fake):
            qc = os.path.join(d, 'qc.json')
            mod.run({'imPath': 'x.zarr', 'taskDir': d, 'qcOutPath': qc})
            with open(qc, encoding='utf-8') as f:
                out = json.load(f)
        self.assertEqual(out['runEnv'], {'device': 'cpu', 'blockSize': 512, 'overlap': 30})



class OutlineThresholdTest(unittest.TestCase):
    """`outlineThreshold` reaches coastal as `outline_threshold`, with the spec's 0 meaning off: coastal's
    None keeps the outline at `prob_threshold`, so a run that leaves it at 0 is today's run."""

    def _kwargs(self, value):
        import sys
        import types
        import unittest.mock
        from cecelia.utils.coastal_utils import CoastalUtils

        seen = {}
        seg = types.ModuleType('coastal.segment')
        seg.LearnedAffinityInference = lambda model, **kw: seen.update(kw) or object()
        train = types.ModuleType('coastal.train')
        train.load_model = lambda path, device=None: object()
        with tempfile.NamedTemporaryFile(suffix='.pt') as f, \
                unittest.mock.patch.dict(sys.modules, {'coastal.segment': seg, 'coastal.train': train}):
            mp = spec_entry('coastal', {'model': f.name, 'cellChannels': [0], 'outlineThreshold': value})
            cu = CoastalUtils({'taskDir': '/tmp', 'models': {'0': mp}}, _DimUtils())
            cu._device = lambda: 'cpu'
            cu._get_inference(mp)
        return seen

    def test_zero_is_off(self):
        self.assertIsNone(self._kwargs(0.0)['outline_threshold'])

    def test_a_value_passes_through_unitless(self):
        kw = self._kwargs(0.35)
        self.assertEqual(kw['outline_threshold'], 0.35)
        self.assertEqual(kw['prob_threshold'], float(spec_entry('coastal')['probThreshold']))



class BoundaryAndZStitchParamsTest(unittest.TestCase):
    """`boundaryMode` / `boundarySmoothing` reach coastal's inference, and `stitchCover` /
    `stitchCoverMaxArea` its Z matching, with lengths and areas converted from µm (the fake image is
    1 µm/px, so 2 µm² must arrive as 2 px) and the spec's 0 = no cap arriving as None."""

    def _utils(self, extra):
        import sys
        import types
        import unittest.mock
        from cecelia.utils.coastal_utils import CoastalUtils

        seen = {}
        seg = types.ModuleType('coastal.segment')
        seg.LearnedAffinityInference = lambda model, **kw: seen.update(inference=kw) or object()
        train = types.ModuleType('coastal.train')
        train.load_model = lambda path, device=None: object()
        utils = types.ModuleType('coastal.utils')
        utils.match_masks_3d = lambda planes, **kw: seen.update(match=kw) or planes
        with tempfile.NamedTemporaryFile(suffix='.pt') as f, \
                unittest.mock.patch.dict(sys.modules, {'coastal.segment': seg, 'coastal.train': train,
                                                       'coastal.utils': utils}):
            mp = spec_entry('coastal', {'model': f.name, 'cellChannels': [0], **extra})
            cu = CoastalUtils({'taskDir': '/tmp', 'models': {'0': mp}}, _DimUtils())
            cu._device = lambda: 'cpu'
            cu._get_inference(mp)
            cu._match_3d([np.zeros((4, 4), np.uint32)], mp)
        return seen

    def test_defaults_are_todays_behaviour(self):
        seen = self._utils({})
        self.assertEqual(seen['inference']['boundary_mode'], 'affinity')
        self.assertEqual(seen['match']['stitch_cover'], 0.0)

    def test_watershed_and_smoothing_pass_through_in_px(self):
        seen = self._utils({'boundaryMode': 'watershed', 'boundarySmoothing': 1.5})
        self.assertEqual(seen['inference']['boundary_mode'], 'watershed')
        self.assertEqual(seen['inference']['boundary_sigma'], 1.5)

    def test_small_piece_rule_converts_the_area_cap(self):
        seen = self._utils({'stitchThreshold': 0.3, 'stitchCover': 0.5, 'stitchCoverMaxArea': 2.0})
        self.assertEqual(seen['match'], {'stitch_threshold': 0.3, 'stitch_cover': 0.5,
                                         'stitch_cover_max_area': 2})

    def test_a_zero_area_cap_means_no_cap(self):
        seen = self._utils({'stitchCover': 0.5, 'stitchCoverMaxArea': 0.0})
        self.assertIsNone(seen['match']['stitch_cover_max_area'])

if __name__ == '__main__':
    unittest.main()
