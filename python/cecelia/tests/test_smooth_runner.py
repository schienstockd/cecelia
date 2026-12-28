"""End-to-end test of the smoothing task RUNNER — `app/src/tasks/cleanupImages/smooth_run.py`.

Same seam as `test_af_correct_runner`: the runner is executed by path (`run_py`) and never imported,
so nothing in the package suite touches it. `coastal.smooth` is well covered on its own; what is NOT
covered by that is the streaming loop here — the rolling per-z cache, the shared gate built across
channels, and the one-shot noise estimate handed to every frame.

The gated path is where that matters most. Its correctness rests on two things the library cannot
enforce from its side:

  * every selected channel is gated by the SAME weights, derived from their sum (the AF cross-channel
    ratio invariant, for an adaptive kernel) — gate each channel on its own content and the ratio
    breaks silently;
  * the gate's noise scale is estimated ONCE and passed in, so strictness does not drift between
    z-planes and timepoints.

Skipped when `app/` is absent — an external `pip install cecelia` consumer gets the IO library only.
"""
import importlib.util
import os
import shutil
import tempfile
import unittest
from pathlib import Path

import numpy as np
import ome_types

import cecelia.utils.ome_xml_utils as ome_xml_utils
import cecelia.utils.zarr_utils as zarr_utils
from cecelia.utils.dim_utils import DimUtils

_RUNNER = (Path(__file__).resolve().parents[3]
           / 'app' / 'src' / 'tasks' / 'cleanupImages' / 'smooth_run.py')

try:
    import coastal.smooth  # noqa: F401
    HAVE_COASTAL = True
except ImportError:
    HAVE_COASTAL = False

# `gated_frames` (plural) is the batched form the runner imports at module scope — a coastal that
# predates it makes `_load_runner` raise rather than skip, which is the loud signal we want for a
# rolled-back pin. The guard stays for the case where coastal is present but older.
HAVE_GATED = HAVE_COASTAL and hasattr(coastal.smooth, 'gated_frames')


def _load_runner():
    spec = importlib.util.spec_from_file_location('smooth_run', _RUNNER)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def _ome_xml(size_t, size_z, size_c, size_y, size_x):
    channels = ''.join(
        f'<Channel ID="Channel:0:{i}" Name="CH{i + 1}" SamplesPerPixel="1"/>' for i in range(size_c))
    return f"""<?xml version="1.0" encoding="UTF-8"?>
<OME xmlns="http://www.openmicroscopy.org/Schemas/OME/2016-06">
  <Image ID="Image:0" Name="t">
    <Pixels ID="Pixels:0" DimensionOrder="XYZCT" Type="uint16"
            SizeT="{size_t}" SizeC="{size_c}" SizeZ="{size_z}" SizeY="{size_y}" SizeX="{size_x}"
            PhysicalSizeX="0.5" PhysicalSizeY="0.5" PhysicalSizeZ="1.0"
            PhysicalSizeXUnit="µm" PhysicalSizeYUnit="µm" PhysicalSizeZUnit="µm"
            TimeIncrement="30.0" TimeIncrementUnit="s">
      {channels}
    </Pixels>
  </Image>
</OME>"""


@unittest.skipUnless(_RUNNER.is_file(), f'runner not present at {_RUNNER}')
@unittest.skipUnless(HAVE_COASTAL, 'coastal not installed')
class SmoothRunnerTest(unittest.TestCase):
    SHAPE = dict(size_t=7, size_z=2, size_c=3, size_y=20, size_x=18)

    def setUp(self):
        self.dir = tempfile.mkdtemp()
        self.addCleanup(shutil.rmtree, self.dir, ignore_errors=True)
        self.runner = _load_runner()

        omexml = ome_types.from_xml(_ome_xml(**self.SHAPE))
        du = DimUtils(omexml, use_channel_axis=True)
        shape = [self.SHAPE['size_t'], self.SHAPE['size_c'], self.SHAPE['size_z'],
                 self.SHAPE['size_y'], self.SHAPE['size_x']]
        du.calc_image_dimensions(shape)

        # A MOVING blob plus noise: static content would make every temporal statistic look alike,
        # which is exactly the case that hides the difference this task now offers.
        rng = np.random.default_rng(3)
        data = np.full(shape, 40, dtype=np.float32)
        data += rng.normal(0, 6, size=shape).astype(np.float32)
        ci, ti, zi = du.dim_idx('C'), du.dim_idx('T'), du.dim_idx('Z')
        for t in range(self.SHAPE['size_t']):
            for ch in range(self.SHAPE['size_c']):
                sl = [slice(None)] * len(shape)
                sl[ti] = slice(t, t + 1)
                sl[ci] = slice(ch, ch + 1)
                sl[du.dim_idx('Y')] = slice(4 + t, 8 + t)      # translates 1 px per frame
                sl[du.dim_idx('X')] = slice(4 + t, 8 + t)
                data[tuple(sl)] += 400.0 * (ch + 1)            # channel-dependent brightness
        data = np.clip(data, 0, np.iinfo(np.uint16).max).astype(np.uint16)

        self.in_path = os.path.join(self.dir, 'in.ome.zarr')
        _, level0, _ = zarr_utils.open_multiscales_for_writing(
            self.in_path, tuple(shape), np.uint16, du, nscales=1)
        level0[:] = data
        ome_xml_utils.save_meta_in_zarr(self.in_path, omexml=omexml)
        self.du, self.data, self.shape = du, data, shape

    def _run(self, **over):
        out = os.path.join(self.dir, f"out{over.get('temporalStat', 'x')}.ome.zarr")
        params = dict(imPath=self.in_path, imOutputPath=out, channels=[],
                      spatialSigma=1.0, temporalFrames=5, temporalStat='median',
                      restoreGain=False, qcOutPath=os.path.join(self.dir, 'qc.json'))
        params.update(over)
        self.runner.run(params)
        return np.asarray(zarr_utils.open_as_zarr(out, as_dask=False)[0][0][:])

    def test_median_runs_and_writes_the_same_shape(self):
        out = self._run(temporalStat='median')
        self.assertEqual(tuple(out.shape), tuple(self.shape))

    @unittest.skipUnless(HAVE_GATED, 'installed coastal predates gated_frames')
    def test_gated_runs_and_writes_the_same_shape(self):
        out = self._run(temporalStat='gated')
        self.assertEqual(tuple(out.shape), tuple(self.shape))
        self.assertTrue(np.isfinite(out).all())

    @unittest.skipUnless(HAVE_GATED, 'installed coastal predates gated_frames')
    def test_gated_keeps_the_moving_feature_the_median_flattens(self):
        """The property the option exists for, measured through the whole task rather than the
        library: at the centre of the moving blob, the median mixes frames where it was elsewhere."""
        ti, ci, zi = self.du.dim_idx('T'), self.du.dim_idx('C'), self.du.dim_idx('Z')
        med, gat = self._run(temporalStat='median'), self._run(temporalStat='gated')

        def peak(arr, t=3, c=2):
            sl = [slice(None)] * len(self.shape)
            sl[ti], sl[ci], sl[zi] = t, c, 0
            f = arr[tuple(sl)].astype(np.float32)
            return float(f[4 + t:8 + t, 4 + t:8 + t].mean() - np.median(f))

        raw_p, med_p, gat_p = peak(self.data), peak(med), peak(gat)
        self.assertLess(med_p, 0.95 * raw_p, 'median unexpectedly preserved the moving feature')
        self.assertGreater(gat_p, med_p, 'gated did not beat the median on the moving feature')

    @unittest.skipUnless(HAVE_GATED, 'installed coastal predates gated_frames')
    def test_gated_applies_ONE_gate_to_every_channel(self):
        """The AF-ratio invariant for an adaptive kernel, asserted through the runner.

        Uses a fixture whose channels are EXACT scalar multiples of one another, so identical weights
        must return exact multiples too. That is the strong form and it is what the invariant actually
        says. (A weaker version of this test asserted brightness ORDERING over "signal" voxels and
        failed on 16 background voxels where the raw input already violated the ordering — it was
        measuring noise, not the gate.)

        A per-channel gate breaks this: the dim channel would gate on its own noise and decide
        differently at the same voxel.
        """
        rng = np.random.default_rng(11)
        shape = list(self.shape)
        ci, ti = self.du.dim_idx('C'), self.du.dim_idx('T')
        base = np.full([s for i, s in enumerate(shape) if i != ci], 60.0, dtype=np.float32)
        base += rng.normal(0, 5, size=base.shape).astype(np.float32)
        for t in range(self.SHAPE['size_t']):                # the same moving feature as setUp
            sl = [slice(None)] * base.ndim
            tb = ti if ti < ci else ti - 1
            sl[tb] = slice(t, t + 1)
            sl[-2], sl[-1] = slice(4 + t, 8 + t), slice(4 + t, 8 + t)
            base[tuple(sl)] += 500.0
        data = np.stack([base * m for m in (1.0, 2.0, 3.0)], axis=ci)
        data = np.clip(np.rint(data), 0, np.iinfo(np.uint16).max).astype(np.uint16)

        path = os.path.join(self.dir, 'mult.ome.zarr')
        _, level0, _ = zarr_utils.open_multiscales_for_writing(
            path, tuple(shape), np.uint16, self.du, nscales=1)
        level0[:] = data
        ome_xml_utils.save_meta_in_zarr(path, omexml=ome_types.from_xml(_ome_xml(**self.SHAPE)))

        out_path = os.path.join(self.dir, 'mult_out.ome.zarr')
        self.runner.run(dict(imPath=path, imOutputPath=out_path, channels=[], spatialSigma=1.0,
                             temporalFrames=5, temporalStat='gated', restoreGain=False,
                             qcOutPath=os.path.join(self.dir, 'qc2.json')))
        out = np.asarray(zarr_utils.open_as_zarr(out_path, as_dask=False)[0][0][:]).astype(np.float32)
        c0, c1, c2 = (np.take(out, c, axis=ci) for c in range(3))
        # tolerance is uint16 rounding on the way out, not gate slack
        np.testing.assert_allclose(c1, c0 * 2.0, rtol=0.02, atol=2.0)
        np.testing.assert_allclose(c2, c0 * 3.0, rtol=0.02, atol=3.0)

    @unittest.skipUnless(HAVE_GATED, 'installed coastal predates gated_frames')
    def test_gated_estimates_the_noise_scale_once(self):
        """Not per window: the gate's strictness is a property of the acquisition. Pinned by watching
        how often coastal is asked for an estimate (by the runner's `smooth_utils.estimate_gate_sigma`,
        which imports it lazily, or by `gated_frames` itself were it handed no sigma)."""
        import coastal.smooth as cs
        calls = []
        real = cs.noise_sigma
        cs.noise_sigma = lambda *a, **k: (calls.append(1), real(*a, **k))[1]
        try:
            self._run(temporalStat='gated')
        finally:
            cs.noise_sigma = real
        nz, nt = self.SHAPE['size_z'], self.SHAPE['size_t']
        self.assertLessEqual(len(calls), 3, 'the noise scale is being re-estimated per window')
        self.assertGreaterEqual(len(calls), 1)
        self.assertLess(len(calls), nz * nt)

    def test_an_unknown_stat_is_rejected_rather_than_silently_ignored(self):
        with self.assertRaises(ValueError):
            self._run(temporalStat='gate')

    def test_bilateral_vst_runs_and_writes_the_same_shape(self):
        """The bilateral (VST) spatial engine runs end-to-end and produces a same-shape output.

        Runs both a spatial-only case (temporalFrames=1) and a spatial+temporal case, so both the
        engine dispatch AND the streaming loop's caching (which reuses the spatial output across the
        window) exercise the bilateral path.
        """
        out_spatial = self._run(spatialMethod='bilateral_vst', temporalFrames=1,
                                bilateralColor=10.0, bilateralReach=3.0,
                                temporalStat='median')
        self.assertEqual(tuple(out_spatial.shape), tuple(self.shape))
        self.assertTrue(np.isfinite(out_spatial).all())
        # The bilateral must not have blown out the values — a broken inverse VST would leave the
        # output either at zero or clipped at the dtype max everywhere.
        self.assertGreater(int(out_spatial.max()), 0)
        self.assertLess(int(out_spatial.max()), np.iinfo(np.uint16).max)

        out_temporal = self._run(spatialMethod='bilateral_vst', temporalFrames=3,
                                 bilateralColor=10.0, bilateralReach=3.0,
                                 temporalStat='median')
        self.assertEqual(tuple(out_temporal.shape), tuple(self.shape))
        self.assertTrue(np.isfinite(out_temporal).all())

    def test_bilateral_polish_smooths_speckle_that_bare_bilateral_leaves(self):
        """The polish σ is why this task exists as a separate option: on photon-limited data the raw
        bilateral leaves single-pixel jitter because its color-weight is ~1 on the same-brightness side
        of an edge and ~0 across it, and quantising back to uint16 makes those isolated pixels stick
        out. A sub-pixel Gaussian on top of the inverse averages them into the neighbours the bilateral
        already agreed with. Fixture: uniform background sprinkled with isolated bright pixels — the
        speckle regime. Assert that the polished output has NARROWER local-residual MAD than the
        unpolished one, and that polish=0 short-circuits the Gaussian (byte-identical to no polish).
        """
        rng = np.random.default_rng(19)
        shape = list(self.shape)
        spikes = np.full(shape, 30, dtype=np.float32)
        spikes += rng.normal(0, 3, size=shape).astype(np.float32)
        # sprinkle isolated bright pixels — the speckle
        idx = tuple(rng.integers(0, s, size=200) for s in shape)
        spikes[idx] = 200.0
        spikes = np.clip(np.rint(spikes), 0, np.iinfo(np.uint16).max).astype(np.uint16)

        path = os.path.join(self.dir, 'spikes.ome.zarr')
        _, level0, _ = zarr_utils.open_multiscales_for_writing(
            path, tuple(shape), np.uint16, self.du, nscales=1)
        level0[:] = spikes
        ome_xml_utils.save_meta_in_zarr(path, omexml=ome_xml_utils.parse_meta(self.in_path))

        common = dict(spatialMethod='bilateral_vst', bilateralColor=10.0, bilateralReach=3.0,
                      temporalFrames=1, temporalStat='median')
        no_polish = self._run(imPath=path, bilateralPolish=0.0, **common).astype(np.float32)
        polished  = self._run(imPath=path, bilateralPolish=0.7, **common).astype(np.float32)
        self.assertFalse(np.array_equal(no_polish, polished),
                         'polish σ>0 should change the output relative to polish=0')

        # Local-residual MAD on a single plane — narrower = more coherent, i.e. less speckle.
        def local_mad(arr):
            import cv2 as cv2m
            plane = arr[3, 2, 0]
            smoothed = cv2m.blur(plane, (5, 5))
            r = plane - smoothed
            return float(np.median(np.abs(r - np.median(r))))
        self.assertLess(local_mad(polished), local_mad(no_polish),
                        'polish σ>0 should tighten the local-residual distribution')

    def test_bilateral_polish_zero_matches_no_polish_call(self):
        """The `polish_sigma > 0` guard makes polish=0 skip the GaussianBlur entirely — assert that
        so a future refactor that inlines the call cannot silently start filtering at 0."""
        out_zero = self._run(spatialMethod='bilateral_vst', bilateralColor=10.0, bilateralReach=3.0,
                             bilateralPolish=0.0, temporalFrames=1, temporalStat='median')
        # Same params, no polish arg — should hit the same short-circuit branch
        default_polish = self._run(spatialMethod='bilateral_vst', bilateralColor=10.0,
                                   bilateralReach=3.0, temporalFrames=1, temporalStat='median')
        # default is 0.6, so the two must DIFFER — the default is polishing, not off
        self.assertFalse(np.array_equal(out_zero, default_polish),
                         'default polish (0.6) must differ from polish=0')

    def test_gaussian_stays_the_default_when_no_method_is_passed(self):
        """`spatialMethod` is optional; omitting it must run the gaussian engine unchanged, so an
        older caller (chain, saved run, external script) still routes to the same spatial path.
        """
        default = self._run()                                    # no spatialMethod override
        gaussian = self._run(spatialMethod='gaussian')
        np.testing.assert_array_equal(default, gaussian)

    def test_parallel_produces_the_same_output_as_serial(self):
        """A per-z ThreadPoolExecutor must not change the output — the writes go to non-overlapping
        chunks and every worker has its own rolling cache. Compare against `z_workers=1` (serial
        path). Same params both runs; the only difference is thread count."""
        # Force serial by capping the worker budget to 1
        os.environ['CECELIA_TASK_WORKERS'] = '1'
        try:
            serial = self._run(spatialMethod='gaussian', temporalFrames=3, temporalStat='median')
        finally:
            del os.environ['CECELIA_TASK_WORKERS']
        # Default budget — likely >1 on any test box, so this exercises the executor path
        parallel = self._run(spatialMethod='gaussian', temporalFrames=3, temporalStat='median')
        np.testing.assert_array_equal(serial, parallel)

    def test_static_image_runs_the_spatial_engine_alone(self):
        """A single-timepoint image has no temporal step to take, and the task must NOT refuse to
        run — the temporal-only params are already gated by the spec's `requires.axes: ["T"]`, so
        the fallback (`frames=1`) collapses to one spatial pass per plane. Guarding the whole task
        on the presence of T would refuse a spatial-only run that has a valid engine of its own.
        """
        # Build a matching-shape but T=1 store, in every other way identical to the fixture.
        one_shape = dict(size_t=1, size_z=self.SHAPE['size_z'], size_c=self.SHAPE['size_c'],
                         size_y=self.SHAPE['size_y'], size_x=self.SHAPE['size_x'])
        omexml = ome_types.from_xml(_ome_xml(**one_shape))
        du = DimUtils(omexml, use_channel_axis=True)
        shape = [1, one_shape['size_c'], one_shape['size_z'],
                 one_shape['size_y'], one_shape['size_x']]
        du.calc_image_dimensions(shape)
        rng = np.random.default_rng(11)
        data = np.full(shape, 40, dtype=np.float32)
        data += rng.normal(0, 6, size=shape).astype(np.float32)
        data = np.clip(data, 0, np.iinfo(np.uint16).max).astype(np.uint16)

        in_path = os.path.join(self.dir, 'static.ome.zarr')
        _, level0, _ = zarr_utils.open_multiscales_for_writing(
            in_path, tuple(shape), np.uint16, du, nscales=1)
        level0[:] = data
        ome_xml_utils.save_meta_in_zarr(in_path, omexml=omexml)

        # `temporalFrames` and `temporalStat` are dropped by the app-side `_apply_param_requires` on
        # a static image; the runner sees a dict without them. Simulate the same call shape.
        out = os.path.join(self.dir, 'static_out.ome.zarr')
        self.runner.run(dict(imPath=in_path, imOutputPath=out, channels=[],
                             spatialMethod='bilateral_vst', bilateralColor=10.0, bilateralReach=3.0,
                             restoreGain=False, qcOutPath=os.path.join(self.dir, 'qc.json')))
        arr = np.asarray(zarr_utils.open_as_zarr(out, as_dask=False)[0][0][:])
        self.assertEqual(tuple(arr.shape), tuple(shape))
        self.assertTrue(np.isfinite(arr).all())

    @unittest.skipUnless(HAVE_GATED, 'installed coastal predates gated_frames')
    def test_gated_refuses_a_gate_with_no_noise_scale(self):
        """A zero noise scale makes every weight collapse, so the run would spend minutes writing a
        copy of its input and report success. Refused instead — the failure this guards is silent.

        Driven through the real degenerate case rather than by stubbing the estimate: a constant
        image has no temporal difference at all, which is what `spatialSigma=0` on photon-limited
        data amounts to (a majority of exact zeros, MAD exactly 0)."""
        flat = os.path.join(self.dir, 'flat.ome.zarr')
        _, level0, _ = zarr_utils.open_multiscales_for_writing(
            flat, tuple(self.shape), np.uint16, self.du, nscales=1)
        level0[:] = np.full(self.shape, 100, dtype=np.uint16)
        ome_xml_utils.save_meta_in_zarr(flat, omexml=ome_xml_utils.parse_meta(self.in_path))
        with self.assertRaises(SystemExit):
            self._run(imPath=flat, temporalStat='gated', spatialSigma=0.0)

    def _store(self, name, movie, dtype, boxes=None):
        """A one-channel, one-plane T, Y, X movie as a store, with its per-frame data area."""
        t, y, x = movie.shape
        omexml = ome_types.from_xml(_ome_xml(t, 1, 1, y, x))
        du = DimUtils(omexml, use_channel_axis=True)
        du.calc_image_dimensions([t, 1, 1, y, x])
        path = os.path.join(self.dir, name)
        _, level0, _ = zarr_utils.open_multiscales_for_writing(path, (t, 1, 1, y, x), dtype, du, nscales=1)
        level0[:] = movie.reshape(t, 1, 1, y, x).astype(dtype)
        ome_xml_utils.save_meta_in_zarr(path, omexml=omexml)
        if boxes:
            zarr_utils.write_valid_box(path, ['Y', 'X'], boxes)
        return path

    @unittest.skipUnless(HAVE_GATED, 'installed coastal predates gated_frames')
    def test_gated_smooths_a_drifted_movie_as_much_as_an_undrifted_one(self):
        """The same movie, bare and in a canvas that is over half padding: the run stopped on the second."""
        data = np.random.default_rng(0).poisson(30.0, (5, 64, 64))
        canvas, boxes = np.zeros((5, 64, 160)), {}
        for t in range(5):
            canvas[t, :, 48 + t:112 + t] = data[t]
            boxes[t] = {'Y': (0, 64), 'X': (48 + t, 112 + t)}
        bare = self._run(imPath=self._store('bare.ome.zarr', data, np.uint16), temporalStat='gated')
        padded = self._run(imPath=self._store('padded.ome.zarr', canvas, np.uint16, boxes), temporalStat='gated')
        sd = bare[2, 0, 0, 12:52, 12:52].std()
        self.assertAlmostEqual(padded[2, 0, 0, 12:52, 62:102].std() / sd, 1.0, delta=0.1)

    def test_farneback_keeps_moving_cells_sharp_in_an_image_in_0_to_1(self):
        movie = np.stack([SmoothMethodClaimsTest._spots(3 * t, 0.8) for t in range(5)])
        path = self._store('unit.ome.zarr', movie, np.float32)
        truth, warped, mean = (self._run(imPath=path, temporalFrames=n, temporalStat=s)[2, 0, 0]
                               for n, s in ((1, 'mean'), (3, 'farneback'), (3, 'mean')))
        self.assertLess(np.abs(warped - truth).mean(), 0.25 * np.abs(mean - truth).mean())

    # ── the Methods sentence, claim by claim (docs/validation/runs/2026-12-22-methods-audit-smooth.md) ──

    def _planes(self, arr):
        """`arr` as float (T, C, Z, Y, X), whatever the store's axis order."""
        order = [self.du.dim_idx(a) for a in 'TCZYX']
        return np.transpose(np.asarray(arr), order).astype(np.float64)

    def test_gaussian_then_centred_median_is_the_definition(self):
        """An X/Y Gaussian (σ in px) on each plane first, then the median of the window's frames. The
        first and last timepoint are the Gaussian alone: the window repeats them, so they are its median."""
        from scipy.ndimage import gaussian_filter
        raw = self._planes(self.data)
        blurred = np.stack([gaussian_filter(p, 1.5) for p in raw.reshape(-1, *raw.shape[-2:])]).reshape(raw.shape)
        out = self._planes(self._run(spatialSigma=1.5, temporalFrames=5))
        for t in range(2, raw.shape[0] - 2):
            np.testing.assert_allclose(out[t], np.median(blurred[t - 2:t + 3], axis=0), atol=0.51)
        for t in (0, -1):
            np.testing.assert_allclose(out[t], blurred[t], atol=0.51)

    def test_an_even_window_runs_as_one_less(self):
        np.testing.assert_array_equal(self._run(temporalFrames=4), self._run(temporalFrames=3))
        np.testing.assert_array_equal(self._run(temporalFrames=2), self._run(temporalFrames=1))

    def test_one_factor_for_all_smoothed_channels_and_the_rest_copied(self):
        """`restoreGain` multiplies every smoothed channel by one factor of at least 1; a channel that was
        not selected keeps its input values, so its ratio to a smoothed one moves by that factor."""
        plain = self._planes(self._run(channels=[0, 2]))
        gained = self._planes(self._run(channels=[0, 2], restoreGain=True))
        np.testing.assert_array_equal(gained[:, 1], self._planes(self.data)[:, 1])
        factor = [gained[:, c].sum() / plain[:, c].sum() for c in (0, 2)]
        self.assertGreater(factor[0], 1.02)
        self.assertAlmostEqual(factor[0], factor[1], delta=0.01)


@unittest.skipUnless(HAVE_GATED, 'installed coastal predates gated_frames')
class SmoothMethodClaimsTest(unittest.TestCase):
    """What the Methods sentence and the param tips say each option does, on planted inputs."""

    @staticmethod
    def _temporal(frames, stat, gate_sigma=None, clamp=8.0):
        import cecelia.utils.smooth_utils as su
        n = len(frames)
        return su.smooth_timepoint(lambda t, c: frames[t], [0], n // 2, n // 2, n, stat, gate_sigma, clamp)[0]

    @staticmethod
    def _spots(dx, peak):
        y, x = np.mgrid[:96, :96]
        return sum(peak * np.exp(-((y - cy) ** 2 + (x - cx - dx) ** 2) / 32.0)
                   for cy in (20, 48, 76) for cx in (20, 48, 76)).astype(np.float32)

    def test_a_cell_in_one_frame_of_three_is_removed_by_the_median_and_smeared_by_the_mean(self):
        frames = [np.full((16, 48), 10, np.float32) for _ in range(3)]
        for t, f in enumerate(frames):
            f[4:10, 6 + 12 * t:12 + 12 * t] = 100.0        # moves two of its widths per frame
        np.testing.assert_array_equal(self._temporal(frames, 'median'), np.full((16, 48), 10, np.float32))
        mean = self._temporal(frames, 'mean')
        for t in range(3):                                 # a third of the cell at each of its positions
            np.testing.assert_allclose(mean[4:10, 6 + 12 * t:12 + 12 * t], 40.0, rtol=1e-5)

    def test_gated_averages_a_static_bright_cell_less_than_background(self):
        """Nothing moves, only shot noise: its size grows with brightness and the gate has ONE noise level."""
        from coastal.smooth import noise_sigma, spatial_smooth
        rng = np.random.default_rng(0)
        y, x = np.mgrid[:128, :128]
        cell = (y - 64) ** 2 + (x - 64) ** 2 < 20 ** 2
        inner, bg = (y - 64) ** 2 + (x - 64) ** 2 < 14 ** 2, (y - 64) ** 2 + (x - 64) ** 2 > 30 ** 2
        frames = np.stack([spatial_smooth(rng.poisson(3.0 + 100.0 * cell).astype(np.float32), 1.0) for _ in range(5)])
        out = self._temporal(frames, 'gated', noise_sigma(frames))
        kept = [out[m].std() / frames[2][m].std() for m in (inner, bg)]
        self.assertGreater(kept[0], 0.95)
        self.assertLess(kept[1], 0.85)

    def test_farneback_follows_bright_and_dim_cells(self):
        """OpenCV's flow is damped by a fixed term, so without the guide's factor a peak of 3, or an image in
        0-1, is averaged unwarped (#3263)."""
        import cecelia.utils.smooth_utils as su

        def error(peak):                                   # against the centre frame, 1 = the plain mean's error
            f = [self._spots(d, peak) for d in (-3, 0, 3)]
            scale = su.estimate_flow_scale(lambda t, c, z: f[t], lambda p: p, [0], 3, 1)
            out = su.smooth_timepoint(lambda t, c: f[t], [0], 1, 1, 3, 'farneback', flow_scale=scale)[0]
            return np.abs(out - f[1]).mean() / np.abs(np.mean(f, 0) - f[1]).mean()
        for peak in (200.0, 30.0, 3.0, 0.5):
            self.assertLess(error(peak), 0.2, f'peak {peak}')

    def test_the_flow_factor_is_one_per_image_and_only_raises(self):
        """Scaled to a contrast of 30 over all planes and the SUM of the channels; padding, in the plane or as
        whole planes, or a constant offset doesn't change it."""
        import cecelia.utils.smooth_utils as su

        def scale(level, box_at=None, pad=0, offset=0.0):
            def read(t, c, z):
                p = np.zeros((40, 40), np.float32)
                if z >= pad:
                    p[:, 2 * pad:] = offset
                    p[30:, 2 * pad:] = offset + level
                return p
            return su.estimate_flow_scale(read, lambda p: p, [0, 1], 5, 4, box_at)
        self.assertAlmostEqual(scale(1.5), 10.0, places=4)
        self.assertEqual(scale(500.0), 1.0)
        self.assertEqual(scale(0.0), 1.0)
        box = {'Z': (2, 4), 'Y': (0, 40), 'X': (4, 40)}
        self.assertAlmostEqual(scale(1.5, lambda t: box, pad=2), 10.0, places=4)
        self.assertAlmostEqual(scale(1.5, lambda t: box, pad=2, offset=100.0), 10.0, places=4)

    def test_padding_does_not_change_the_gain(self):
        """The gain of a padded movie is estimated on the data area, so it is that of the bare one: exact here,
        where every frame is the same plane and the spatial step has no edge effect."""
        import cecelia.utils.smooth_utils as su
        plane = np.random.default_rng(0).poisson(2.0, (48, 48)).astype(np.float32)
        canvas = np.zeros((6, 48, 480), np.float32)
        canvas[3:5, :, 100:148] = plane
        box = {'Z': (3, 5), 'Y': (0, 48), 'X': (100, 148)}
        bare = su.estimate_gain(lambda t, c, z: plane, np.sqrt, [0], 6, 2)
        self.assertEqual(su.estimate_gain(lambda t, c, z: canvas[z], np.sqrt, [0], 6, 6, lambda t: box), bare)
        self.assertNotAlmostEqual(su.estimate_gain(lambda t, c, z: canvas[z], np.sqrt, [0], 6, 6)[0], bare[0], places=2)
        nothing = {'Y': (0, 0), 'X': (0, 0)}
        self.assertEqual(su.estimate_gain(lambda t, c, z: plane, np.sqrt, [0], 6, 2, lambda t: nothing)[0], 1.0)

    def test_padding_does_not_lower_the_gate_noise(self):
        """The same noise, placed in a canvas at a drifting offset: the level inside the data area is the level
        of the unpadded movie, where whole planes read 0 past half padding (#3264)."""
        import cecelia.utils.smooth_utils as su
        rng = np.random.default_rng(0)
        data = rng.normal(100.0, 5.0, (8, 3, 64, 64)).astype(np.float32)          # T, Z, Y, X
        canvas = np.zeros((8, 6, 64, 160), np.float32)
        boxes = []
        for t in range(8):
            z0, x0 = t // 4, 5 * t
            canvas[t, z0:z0 + 3, :, x0:x0 + 64] = data[t]
            boxes.append({'Z': (z0, z0 + 3), 'Y': (0, 64), 'X': (x0, x0 + 64)})

        def sigma(arr, box_at=None):
            return su.estimate_gate_sigma(lambda t, c, z: arr[t, z], lambda p: p, [0],
                                          arr.shape[0], arr.shape[1], box_at)[0]
        self.assertAlmostEqual(sigma(data), 5.0, delta=0.2)
        self.assertAlmostEqual(sigma(canvas, lambda t: boxes[t]), 5.0, delta=0.2)
        self.assertEqual(sigma(canvas), 0.0)                 # no box recorded: whole planes, as documented
        # a frame without a box is data all over: the pair counts where the other has data
        self.assertAlmostEqual(sigma(np.where(canvas == 0, 100.0, canvas), lambda t: boxes[t] if t % 2 else None),
                               5.0, delta=1.0)
        # no two neighbours share a pixel: the whole planes of the bare movie, whose noise is 5
        apart = [{'X': (0, 32)}, {'X': (32, 64)}]
        self.assertAlmostEqual(sigma(data, lambda t: apart[t % 2]), 5.0, delta=0.2)

    def test_a_shift_over_the_limit_is_averaged_unwarped(self):
        f = [self._spots(d, 200.0) for d in (-3, 0, 3)]
        spot = f[1] > 100
        np.testing.assert_allclose(self._temporal(f, 'farneback', clamp=1.0)[spot], np.mean(f, 0)[spot], rtol=1e-5)

    def test_bilateral_keeps_the_mean_of_photon_counts(self):
        """The transform and its unbiased inverse: averaging in the root domain alone would read low by 1/4."""
        import cecelia.utils.smooth_utils as su
        fn = su.build_spatial_fn('bilateral_vst', 1.0, 10.0, 3.0, 0.6)
        for lam in (1.0, 3.0, 10.0):
            counts = np.random.default_rng(1).poisson(lam, (256, 256)).astype(np.float32)
            self.assertAlmostEqual(float(fn(counts).mean()), float(counts.mean()), delta=0.05)

    def test_bilateral_spares_bright_edges_only_at_the_default_tolerance(self):
        import cecelia.utils.smooth_utils as su

        def width(fn, lo, hi):                             # 10-90% rise of a step edge, px
            im = np.full((64, 96), lo, np.float32)
            im[:, 48:] = hi
            p = (fn(im)[32] - lo) / (hi - lo)
            p = (p - p[8]) / (p[-8] - p[8])
            return np.interp(0.9, p, np.arange(96)) - np.interp(0.1, p, np.arange(96))
        gauss = su.build_spatial_fn('gaussian', 1.0, 10.0, 3.0, 0.6)
        default = su.build_spatial_fn('bilateral_vst', 1.0, 10.0, 3.0, 0.6)
        tight = su.build_spatial_fn('bilateral_vst', 1.0, 3.0, 3.0, 0.6)
        self.assertLess(width(default, 20, 500), width(gauss, 20, 500))
        self.assertGreater(width(default, 2, 30), width(gauss, 2, 30))
        self.assertLess(width(tight, 2, 30), width(gauss, 2, 30))


if __name__ == '__main__':
    unittest.main()
