"""What `CellposeUtils.predict_slice` sends to cellpose 4, pinned with a fake model.

Cellpose 4 (Cellpose-SAM) removed two arguments and made a third conditional, and it is *lenient*
about the first two — it warns and ignores them. So a stale call does not fail, it silently
segments something else, and only the third combination raises. Verified against
`cellpose==4.2.1.1`; see docs/todo/CELLPOSE_V4_PLAN.md.

  * `channels=`  → warning, ignored. Must not be sent.
  * `model_type=`→ warning, ignored; the model then falls back to `cpsam_v2`. Must not be sent.
  * `z_axis=`    → `ValueError: 2D image processing selected, but z_axis is not None` unless
                   `do_3D` or `stitch_threshold > 0`. That is exactly the call v3 used for
                   "independent 2D slices", so it is the one hard break in the migration.

No cellpose import here: the point is the kwargs, and a real model is 1.2 GB of ViT-L.
Part of the Python (analysis-env) test suite — run with `pixi run test-py`.
"""
import unittest

import numpy as np

from cecelia.utils.cellpose_utils import CellposeUtils
from cecelia.tests.spec_entries import spec_entry


class _FakeModel:
    """Stands in for `cellpose.models.CellposeModel`, recording every `eval` call.

    Reproduces v4's *rejection* rule (z_axis only in 3D mode) so the test fails the same way real
    cellpose would, rather than just asserting on a dict we built ourselves.
    """

    def __init__(self):
        self.calls = []

    def eval(self, x, **kw):
        self.calls.append((x, kw))
        if kw.get('z_axis') is not None and not (kw.get('do_3D') or kw.get('stitch_threshold', 0) > 0):
            raise ValueError('2D image processing selected, but z_axis is not None.')
        if isinstance(x, list):
            return [np.ones(p.shape[:2], np.uint32) for p in x], None, None
        arr = np.asarray(x)
        shape = arr.shape[:-1] if kw.get('channel_axis') in (-1, arr.ndim - 1) else arr.shape
        return np.ones(shape, np.uint32), None, None


class TestUnwindowedChannelGuard(unittest.TestCase):
    """`_prepare_channel` refuses a per-tile window for a channel with signal (shared base check)."""

    def setUp(self):
        self.seg = CellposeUtils({'taskDir': '/tmp'}, None)

    def test_a_channel_with_signal_and_no_window_raises(self):
        tile = np.zeros((16, 16), np.uint16)
        tile[:, :8] = 500                              # 128 > the limit
        for norm in (None, {}, {1: (0.0, 1000.0)}):
            with self.assertRaisesRegex(ValueError, 'no frame/image intensity window'):
                self.seg._prepare_channel(tile, spec_entry('cellpose'), norm, 0)

    def test_a_near_empty_channel_still_gets_a_window(self):
        tile = np.zeros((16, 16), np.uint16)
        tile[0, :CellposeUtils.MAX_UNWINDOWED_VOXELS // 10] = 500
        out = self.seg._prepare_channel(tile, spec_entry('cellpose'), None, 0)
        self.assertTrue(np.all((out >= 0) & (out <= 1)))


class TestCellposeV4CallPath(unittest.TestCase):

    def setUp(self):
        self.seg = CellposeUtils({'taskDir': '/tmp'}, None)   # dim_utils=None → 1 µm/px
        self.model = _FakeModel()
        self.seg._model_cache['cpsam_v2'] = self.model        # skip the real load
        self.plane = np.zeros((8, 8), np.uint16)
        self.plane[2:6, 2:6] = 1000

    def _params(self, **over):
        p = spec_entry('cellpose', {'model': 'cpsam_v2', 'cellChannels': [0], 'cellDiameter': 4, 'normalise': 99.9})
        p.update(over)
        return p

    def _last_kwargs(self):
        return self.model.calls[-1][1]

    def test_no_retired_kwargs_in_2d(self):
        self.seg.predict_slice(self.plane[None], self._params())
        kw = self._last_kwargs()
        self.assertNotIn('channels', kw)       # ignored by v4 — sending it means we did not migrate
        self.assertNotIn('model_type', kw)
        self.assertIsNone(kw.get('z_axis'))    # 2D: never
        self.assertEqual(kw['diameter'], 4.0)  # µm → px, still a real v4 argument

    def test_single_channel_has_no_channel_axis(self):
        self.seg.predict_slice(self.plane[None], self._params())
        self.assertIsNone(self._last_kwargs()['channel_axis'])

    def test_two_channels_stack_last_and_declare_the_axis(self):
        tile = np.stack([self.plane, self.plane])
        self.seg.predict_slice(tile, self._params(nucChannels=[1]))
        x, kw = self.model.calls[-1]
        self.assertEqual(kw['channel_axis'], -1)
        self.assertEqual(np.asarray(x).shape[-1], 2)   # v4 zero-pads 2 → 3 itself

    def test_3d_with_stitching_segments_planes_and_stitches_them_itself(self):
        """Per-plane masks with cellpose's size filter OFF — the same first step as its own stitched
        eval — then `stitch_planes`. Cellpose's `stitch3D` is never asked for (no `stitch_threshold`):
        its dense matrix is what made a whole 26-plane frame take 16 GB."""
        tile = np.stack([np.stack([self.plane] * 3)])   # [C=1, Z=3, Y, X]
        out = self.seg.predict_slice(tile, self._params(stitchThreshold=0.2))
        x, kw = self.model.calls[-1]
        self.assertIsInstance(x, list)
        self.assertEqual(len(x), 3)
        self.assertEqual(kw['min_size'], -1)
        self.assertNotIn('stitch_threshold', kw)
        self.assertIsNone(kw.get('z_axis'))
        self.assertEqual(out.shape, (3, 8, 8))
        self.assertEqual(len(np.unique(out[out > 0])), 1)   # three identical planes → one object

    def test_3d_without_stitching_goes_plane_by_plane(self):
        """The regression: `z_axis` + `stitch_threshold=0` is a ValueError in v4.

        `stitchThreshold` is user-settable to 0 and its tip says "0 = independent 2D slices", so
        this is a reachable GUI state, not a corner case.
        """
        tile = np.stack([np.stack([self.plane] * 3)])
        out = self.seg.predict_slice(tile, self._params(stitchThreshold=0.0))
        x, kw = self.model.calls[-1]
        self.assertIsInstance(x, list)                 # a list of planes, not a volume
        self.assertEqual(len(x), 3)
        self.assertIsNone(kw.get('z_axis'))
        self.assertEqual(out.shape, (3, 8, 8))
        self.assertEqual(out.dtype, np.uint32)

    def test_3d_two_channels_without_stitching(self):
        tile = np.stack([np.stack([self.plane] * 3), np.stack([self.plane] * 3)])
        out = self.seg.predict_slice(tile, self._params(nucChannels=[1], stitchThreshold=0.0))
        x, kw = self.model.calls[-1]
        self.assertEqual(kw['channel_axis'], -1)
        self.assertEqual(np.asarray(x[0]).shape, (8, 8, 2))   # per plane: [Y, X, C]
        self.assertEqual(out.shape, (3, 8, 8))

    def test_run_env_reports_the_device_the_model_resolved(self):
        """The run log's `env` comes from here: the device cellpose itself picked (`model.device`),
        not the one we asked for, and nothing at all when no model reports one."""
        import importlib.metadata
        import torch
        self.assertNotIn('device', self.seg.run_env())          # the fake model has no device → absent
        self.model.device = torch.device('cpu')
        env = self.seg.run_env()
        self.assertEqual(env['device'], 'cpu')
        self.assertEqual(env['cellpose'], importlib.metadata.version('cellpose'))
        self.assertEqual(env['overlap'], self.seg.overlap)       # the shared base's tiling rides along

    def test_default_model_is_a_v4_name(self):
        """The spec's default model, which an entry without one is filled with. A v3 name there would
        load `cpsam_v2` anyway, silently."""
        self.seg._model_cache['cpsam_v2'] = self.model
        self.seg.predict_slice(self.plane[None], spec_entry('cellpose', {'cellChannels': [0], 'cellDiameter': 4}))
        self.assertEqual(len(self.model.calls), 1)


    def test_a_group_without_a_diameter_is_refused(self):
        """No literal `cellDiameter` fallback: Julia fills it at the image's µm scale, and a Python
        default would run cellpose at a size the spec never asked for, in silence."""
        self.seg._model_cache['cpsam_v2'] = self.model
        with self.assertRaisesRegex(ValueError, 'cellDiameter missing'):
            self.seg.predict_slice(self.plane[None],
                                   {k: v for k, v in self._params().items() if k != 'cellDiameter'})
        self.assertEqual(self.model.calls, [])

    def test_cellpose_does_not_renormalise(self):
        """We window every channel to [0, 1] ourselves (global when `normaliseToWhole`). Cellpose's
        default `normalize=True` re-stretches each tile to its own 1st–99th percentile, so a dim
        background tile came out as bright as a full one."""
        self.seg.predict_slice(self.plane[None], self._params())
        self.assertIs(self._last_kwargs()['normalize'], False)

    def test_unset_knobs_use_the_spec_defaults(self):
        self.seg.predict_slice(self.plane[None], self._params())
        kw = self._last_kwargs()
        self.assertEqual((kw['cellprob_threshold'], kw['flow_threshold'], kw['augment']),
                         (0.0, 1.0, False))

    def test_a_group_missing_a_knob_is_refused_not_defaulted(self):
        """No literal fallbacks: `resolve_run_params` fills every sub-param of an entry from the spec.
        `stitchThreshold` fell back to 0.0 here against the spec's 0.2, so a hand-built 3D group ran
        plane by plane in silence."""
        vol = np.stack([np.stack([self.plane] * 3)])
        for key in ('stitchThreshold', 'cellprobThreshold', 'flowThreshold', 'augment', 'invert', 'model'):
            p = {k: v for k, v in self._params().items() if k != key}
            with self.subTest(key=key), self.assertRaisesRegex(ValueError, f'{key} missing.*resolve_run_params'):
                self.seg.predict_slice(vol, p)
        self.assertEqual(self.model.calls, [])

    def test_knobs_reach_every_call_shape(self):
        knobs = dict(cellprobThreshold=-2.0, flowThreshold=0.8, augment=True)
        vol = np.stack([np.stack([self.plane] * 3)])
        for tile, extra in ((self.plane[None], {}), (vol, {'stitchThreshold': 0.2}),
                            (vol, {'stitchThreshold': 0.0})):
            self.seg.predict_slice(tile, self._params(**knobs, **extra))
            kw = self._last_kwargs()
            self.assertEqual((kw['cellprob_threshold'], kw['flow_threshold'], kw['augment']),
                             (-2.0, 0.8, True))
            self.assertIs(kw['normalize'], False)

    def test_invert_flips_the_cell_channel(self):
        self.seg.predict_slice(self.plane[None], self._params(invert=True))
        x = np.asarray(self.model.calls[-1][0])
        self.assertEqual(x[3, 3], 0.0)    # the bright square is now dark
        self.assertEqual(x[0, 0], 1.0)

    def test_a_tile_with_signal_and_no_window_is_refused(self):
        """`norm_params` lacks a channel only when the whole frame is near-empty, so the per-tile
        fallback must never see real signal. If it does (a raised empty cut-off, a narrowed read,
        a caller passing none), each tile would get its own brightness: that has to stop the run."""
        tile = np.zeros((1, 32, 32), np.uint16)
        tile[0, 4:20, 4:20] = 1000                         # 256 non-zero voxels: a cell, not noise
        with self.assertRaisesRegex(ValueError, 'channel 0'):
            self.seg.predict_slice(tile, self._params(), norm_params={})
        with self.assertRaisesRegex(ValueError, 'channel 0'):
            self.seg.predict_slice(tile, self._params(), norm_params={1: (0.0, 1.0)})
        # With a window for the channel, the same tile goes through.
        self.seg.predict_slice(tile, self._params(), norm_params={0: (0.0, 1000.0)})

    def test_a_near_empty_tile_without_a_window_still_runs(self):
        """What the fallback is for: a channel the base found too empty for a window."""
        tile = np.zeros((1, 32, 32), np.uint16)
        tile[0, 0, :10] = 1000                             # 10 stray voxels
        self.seg.predict_slice(tile, self._params(), norm_params={})
        x = np.asarray(self.model.calls[-1][0])
        self.assertTrue(0.0 <= x.min() and x.max() <= 1.0)

    def test_input_is_in_unit_range_without_cellpose_normalising(self):
        flat = np.full((8, 8), 500, np.uint16)          # no contrast: an empty percentile window
        self.seg.predict_slice(flat[None], self._params())
        x = np.asarray(self.model.calls[-1][0])
        self.assertTrue(0.0 <= x.min() and x.max() <= 1.0)


class TestNoSilentModelFallback(unittest.TestCase):
    """Cellpose 4 loads `cpsam_v2` for any name it does not know, with only a log line. So a cellpose 3
    model that reaches the default env — the preview worker always started there before #1555 — would
    segment with SAM under the cyto3 label. `_get_model` refuses before cellpose sees the name."""

    def setUp(self):
        import cecelia.utils.cellpose_utils as cpu
        from cellpose import models
        self.cpu, self.models = cpu, models
        self._major, self._ctor = cpu._CELLPOSE_MAJOR, models.CellposeModel
        cpu._CELLPOSE_MAJOR = 4                                  # the default env
        self.loaded = []
        models.CellposeModel = lambda **kw: self.loaded.append(kw['pretrained_model']) or object()
        self.seg = CellposeUtils({'taskDir': '/tmp'}, None)

    def tearDown(self):
        self.cpu._CELLPOSE_MAJOR = self._major
        self.models.CellposeModel = self._ctor

    def test_cellpose3_model_is_refused_naming_the_env(self):
        with self.assertRaises(ValueError) as ctx:
            self.seg._get_model('cyto3')
        self.assertIn('cellpose-v3', str(ctx.exception))
        self.assertEqual(self.loaded, [])                        # cellpose never saw the name

    def test_unknown_name_is_refused(self):
        with self.assertRaises(ValueError) as ctx:
            self.seg._get_model('not-a-model')
        self.assertIn('cpsam_v2', str(ctx.exception))
        self.assertEqual(self.loaded, [])

    def test_a_dino_model_loads_only_where_dinov3_is(self):
        import importlib.util
        from unittest import mock
        with mock.patch.object(importlib.util, 'find_spec', return_value=None):
            with self.assertRaises(ValueError) as ctx:
                self.seg._get_model('cpdino')
        self.assertIn('cellpose-dino', str(ctx.exception))
        self.assertEqual(self.loaded, [])
        with mock.patch.object(importlib.util, 'find_spec', return_value=object()):
            self.seg._get_model('cpdino')
        self.assertEqual(self.loaded, ['cpdino'])

    def test_builtins_and_checkpoint_files_load(self):
        import tempfile
        with tempfile.NamedTemporaryFile(suffix='.pt') as f:
            for name in ('cpsam_v2', 'cpsam', f.name):
                self.seg._get_model(name)
            self.assertEqual(self.loaded, ['cpsam_v2', 'cpsam', f.name])

    def test_v4_builtins_match_the_julia_catalogue(self):
        """`BUILTIN_CELLPOSE_MODELS` (app/src/config/models.jl) is the one list; the guard mirrors it."""
        import re
        from pathlib import Path
        src = (Path(__file__).resolve().parents[3] / 'app' / 'src' / 'config' / 'models.jl').read_text(encoding='utf-8')
        def named(backend):
            return set(re.findall(r'\("([\w-]+)",\s*"[^"]*",\s*:' + backend + r'\)', src))
        self.assertEqual(named('v4'), set(self.cpu._CELLPOSE_V4_BUILTINS))
        self.assertEqual(named('dino'), set(self.cpu._CELLPOSE_DINO_BUILTINS))


if __name__ == '__main__':
    unittest.main()
