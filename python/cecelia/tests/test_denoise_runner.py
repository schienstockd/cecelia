"""Smoke test for the denoise task RUNNER — `app/src/tasks/cleanupImages/denoise_run.py`.

Trains a tiny SUPPORT model for a couple of steps, saves it + a manifest, then runs the runner
against a fake 8-frame OME-ZARR and asserts:
  * the output store lands at its final path (staged_store only renames on success);
  * the interior frames are non-zero (mirror-pad worked — see D8 in DENOISE_INTEGRATION_PLAN.md);
  * the QC sidecar carries the fields `cleanupImages.denoise` reads (`channelsRun`,
    `channelsSkipped`, `inputFrames`, `shape`);
  * a channel-selection with only unknown channels errors, not silently writes.

Skipped when `app/` is absent (external `pip install cecelia` consumer gets IO library only), and
when `torch` fails to import (this is the analysis env's responsibility to provide).
"""
import importlib.util
import json
import os
import shutil
import tempfile
import unittest
from pathlib import Path

import numpy as np
import ome_types
import zarr

import cecelia.utils.ome_xml_utils as ome_xml_utils
import cecelia.utils.zarr_utils as zarr_utils
from cecelia.utils.dim_utils import DimUtils

_RUNNER = (Path(__file__).resolve().parents[3]
           / 'app' / 'src' / 'tasks' / 'cleanupImages' / 'denoise_run.py')


def _load_runner():
    spec = importlib.util.spec_from_file_location('denoise_run', _RUNNER)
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
            PhysicalSizeXUnit="µm" PhysicalSizeYUnit="µm" PhysicalSizeZUnit="µm">
      {channels}
    </Pixels>
  </Image>
</OME>"""


try:
    import torch
    from coastal.support import denoise_stack
    _HAS_TORCH = True
except Exception:
    _HAS_TORCH = False


@unittest.skipUnless(_RUNNER.is_file(), f'runner not present at {_RUNNER}')
@unittest.skipUnless(_HAS_TORCH, 'torch + coastal.support required')
class DenoiseRunnerTest(unittest.TestCase):
    SHAPE = dict(size_t=8, size_z=1, size_c=2, size_y=32, size_x=32)

    # Small model — 5-frame window, tiny UNet — so a 2-batch smoke run is quick on CPU.
    ARCH = dict(
        inputFrames=5, patchXY=16, midChannels=[8, 16], depth=2,
        blindConvChannels=4, oneByOneChannels=[8, 4], lastLayerChannels=[8, 4],
        bsSize=[1, 1], bp=False,
    )

    def setUp(self):
        self.dir = tempfile.mkdtemp()
        self.addCleanup(shutil.rmtree, self.dir, ignore_errors=True)
        self.runner = _load_runner()

        # ── build the OME-ZARR ────────────────────────────────────────────────
        omexml = ome_types.from_xml(_ome_xml(**self.SHAPE))
        du = DimUtils(omexml, use_channel_axis=True)
        shape = [self.SHAPE['size_t'], self.SHAPE['size_c'], self.SHAPE['size_z'],
                 self.SHAPE['size_y'], self.SHAPE['size_x']]
        du.calc_image_dimensions(shape)

        rng = np.random.default_rng(0)
        data = rng.integers(20, 200, size=shape, dtype=np.uint16)

        self.in_path = os.path.join(self.dir, 'in.ome.zarr')
        _, level0, _ = zarr_utils.open_multiscales_for_writing(
            self.in_path, tuple(shape), np.uint16, du, nscales=1)
        level0[:] = data
        ome_xml_utils.save_meta_in_zarr(self.in_path, omexml=omexml)
        self.du = du
        self.shape = shape

        # ── build + save the tiny model + manifest ────────────────────────────
        # coastal.support.build_model is the ONE mapper from `arch` → SUPPORT(...) kwargs;
        # reuse it here so a spec change in coastal fails this test loudly rather than drifting.
        from coastal.support import build_model
        self.model_path = os.path.join(self.dir, 'tiny.pt')
        model = build_model(self.ARCH, torch.device('cpu'))
        torch.save(model.state_dict(), self.model_path)
        self.manifest = {'kind': 'denoise-support', 'arch': self.ARCH,
                         'training': {'imageUids': ['test'], 'epochs': 0},
                         'imaging': {}, 'checksum': 'stub'}

    def _run(self, channels, skipped=None):
        out_path = os.path.join(self.dir, 'out.ome.zarr')
        qc_path = os.path.join(self.dir, 'denoise_stats.json')
        self.runner.run({
            'imPath': self.in_path,
            'imOutputPath': out_path,
            'modelPath': self.model_path,
            'manifest': self.manifest,
            'channels': channels,
            'channelsSkipped': skipped or [],
            'batchSize': 2,
            'qcOutPath': qc_path,
        })
        with open(qc_path, encoding='utf-8') as f:
            return out_path, json.load(f)

    def test_the_runner_completes_and_denoises_all_frames(self):
        out_path, qc = self._run(channels=[0])

        # store landed
        self.assertTrue(os.path.isdir(out_path))
        out = zarr.open_group(out_path, mode='r')['0'][:]
        self.assertEqual(out.shape, tuple(self.shape))
        self.assertEqual(out.dtype, np.uint16)

        # Every frame is populated on the denoised channel — the mirror-pad guarantee (D8). Before
        # the pad was added, the first/last input_frames//2 frames came back as zeros.
        c_idx = self.du.dim_idx('C')
        for t in range(self.shape[0]):
            sl = [slice(None)] * len(self.shape)
            sl[c_idx] = 0
            sl[self.du.dim_idx('T')] = t
            plane = out[tuple(sl)]
            self.assertGreater(plane.sum(), 0,
                               f't={t} came back all-zero (mirror-pad regression)')

        # QC carries the fields `cleanupImages.denoise` reads back through _denoise_qc_findings.
        for k in ('channelsRun', 'channelsSkipped', 'inputFrames', 'shape'):
            self.assertIn(k, qc)
        self.assertEqual(qc['channelsRun'], [0])
        self.assertEqual(qc['inputFrames'], self.ARCH['inputFrames'])
        self.assertEqual(qc['shape'], list(self.shape))

        # Untouched channel is passed through unchanged
        raw = zarr.open_group(self.in_path, mode='r')['0'][:]
        sl = [slice(None)] * len(self.shape)
        sl[c_idx] = 1
        np.testing.assert_array_equal(out[tuple(sl)], raw[tuple(sl)])

    def test_a_constant_channel_keeps_its_value(self):
        # its standard deviation is 0, so the denoiser's scaling returns NaN, stored as 0
        store = zarr.open_group(self.in_path, mode='r+')['0']
        data = store[:]
        sl = [slice(None)] * len(self.shape)
        sl[self.du.dim_idx('C')] = 0
        data[tuple(sl)] = 5
        store[:] = data
        out_path, qc = self._run(channels=[0])
        out = zarr.open_group(out_path, mode='r')['0'][:]
        self.assertEqual(np.unique(out[tuple(sl)]).tolist(), [5])
        self.assertNotIn('0', qc['perChannelMinMax'])      # never denoised: not in the collapse check

    def test_a_model_with_nan_weights_is_refused(self):
        # what a training run on a constant plane saved before the trainer refused it
        sd = torch.load(self.model_path)
        k = next(k for k, v in sd.items() if v.is_floating_point())
        sd[k] = torch.full_like(sd[k], float('nan'))
        torch.save(sd, self.model_path)
        with self.assertRaises(SystemExit):
            self._run(channels=[0])
        self.assertFalse(os.path.exists(os.path.join(self.dir, 'out.ome.zarr')))

    def _run_with(self, fake, **size):
        """Run the runner with `denoise_stack` replaced, on channel 0 of a movie of `size`."""
        self.SHAPE = dict(self.SHAPE, **size)
        self.setUp()
        self.runner.denoise_stack = fake
        out_path, _ = self._run(channels=[0])
        return (zarr.open_group(out_path, mode='r')['0'][:],
                zarr.open_group(self.in_path, mode='r')['0'][:])

    def test_each_z_plane_is_denoised_over_time_on_its_own(self):
        seen = []

        def fake(sub, *args, **kwargs):
            seen.append(sub.copy())
            return sub
        _, raw = self._run_with(fake, size_z=3)
        self.assertEqual(len(seen), 3)
        for z, sub in enumerate(seen):   # [T, C, Z, Y, X]: every timepoint of ONE plane, channel 0
            np.testing.assert_array_equal(sub, raw[:, 0, z])

    def test_predictions_are_rounded_and_clipped_to_the_input_type(self):
        def fake(sub, *args, **kwargs):
            out = np.full_like(sub, 1.6)
            out[..., 0], out[..., 1] = -3.2, 70000.0
            return out
        out, _ = self._run_with(fake)
        self.assertEqual(set(np.unique(out[:, 0, :, :, 2:])), {2})
        self.assertEqual(set(np.unique(out[:, 0, :, :, 0])), {0})
        self.assertEqual(set(np.unique(out[:, 0, :, :, 1])), {65535})

    def test_empty_channels_errors(self):
        """The Julia handler is expected to strip saturated channels before calling; if that leaves
        the list empty the runner must error, not silently write a copy of the input."""
        with self.assertRaises(SystemExit):
            self._run(channels=[])


@unittest.skipUnless(_HAS_TORCH, 'torch + coastal.support required')
class DenoiseMethodsClaimsTest(unittest.TestCase):
    """What the `denoise.json` methodsText says about a denoised pixel, on random weights
    (docs/validation/runs/2026-12-22-methods-audit-denoise.md). Each expected value is a definition:
    a pixel the network cannot see must not move the output, and a z-score undone is an identity.

    Two pixels of one frame are SWAPPED rather than edited, so the movie's mean and SD, which scale
    every pixel, stay the same and only the network's view changes."""

    # The trainer's 3 x 3 blind spot. Widest branch reaches 1 + 2 + (4 + 1) = 8 px within a frame.
    ARCH = dict(inputFrames=5, patchXY=32, midChannels=[8, 16], depth=3, blindConvChannels=4,
                oneByOneChannels=[8, 4], lastLayerChannels=[8, 4], bsSize=[3, 3], bp=False)
    T, Y, X = 6, 20, 20
    FAR = (40, 40)   # > 8 px from the pixel under test

    def setUp(self):
        from coastal.support import build_model
        # A seed whose random network responds to every input it can see; some seeds leave ReLUs dead
        # and the "does move" assertions fail.
        torch.manual_seed(6)
        self.state = build_model(self.ARCH, torch.device('cpu')).state_dict()
        self.movie = np.random.default_rng(0).integers(0, 200, size=(13, 48, 48)).astype(np.float32)

    def _denoise(self, movie):
        return denoise_stack(movie, self.state, self.ARCH, batch_size=4, device=torch.device('cpu'))

    def _moved_by_swap(self, t, y, x, at=T):
        """How far the output at frame `at`, test pixel, moves when input (t, y, x) and a far one trade places."""
        m = self.movie.copy()
        m[t, y, x], m[t, self.FAR[0], self.FAR[1]] = 1000.0, 0.0
        n = m.copy()
        n[t, y, x], n[t, self.FAR[0], self.FAR[1]] = 0.0, 1000.0
        return abs(float(self._denoise(m)[at, self.Y, self.X] - self._denoise(n)[at, self.Y, self.X]))

    def test_a_pixel_is_predicted_without_its_own_value(self):
        same = 1e-3   # float noise; what counts moves it by > 1e-2
        self.assertLess(self._moved_by_swap(self.T, self.Y, self.X), same)          # itself
        self.assertLess(self._moved_by_swap(self.T, self.Y, self.X + 1), same)      # its 8 neighbours
        self.assertGreater(self._moved_by_swap(self.T, self.Y, self.X + 2), 1e-2)   # the surroundings do count
        self.assertGreater(self._moved_by_swap(self.T - 1, self.Y, self.X), 1e-2)   # so do frames before
        self.assertGreater(self._moved_by_swap(self.T + 2, self.Y, self.X), 1e-2)   # and after, to the window's edge
        self.assertLess(self._moved_by_swap(self.T + 3, self.Y, self.X), same)      # not beyond it

    def test_near_the_ends_the_mirrored_frames_bring_the_pixels_own_value_back(self):
        # window of 5 frames at frame 1: -1 0 1 2 3, and frame -1 is the mirror image of frame 1
        self.assertGreater(self._moved_by_swap(1, self.Y, self.X, at=1), 1e-2)
        self.assertLess(self._moved_by_swap(0, self.Y, self.X, at=0), 1e-3)         # frame 0 has no mirror image

    def test_the_scaling_is_by_the_movies_mean_and_sd_and_is_undone(self):
        out = self._denoise(self.movie)
        np.testing.assert_allclose(self._denoise(3.0 * self.movie + 50.0), 3.0 * out + 50.0, rtol=1e-3)

    def test_a_pixel_depends_on_the_brightness_of_the_rest_of_the_movie(self):
        """Why denoised intensities are not comparable between images: brightening pixels the network
        cannot see from the test pixel still moves its value, through the mean and SD."""
        bright = self.movie.copy()
        bright[:, 36:, 36:] += 2000.0
        d = abs(float(self._denoise(bright)[self.T, self.Y, self.X] - self._denoise(self.movie)[self.T, self.Y, self.X]))
        self.assertGreater(d, 1.0)


if __name__ == '__main__':
    unittest.main()
