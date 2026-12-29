"""Smoothing's brightness factor is divided out where intensities are measured.

*Restore dynamic range* multiplies each image by its own factor, larger for a dimmer image. Measured as
stored, a true 4-fold difference between two images read as 3.2-fold. The factor is recorded on the
store (`zarr_utils.write_intensity_gain`), every task that writes an image from one passes it on, and
cells (`measure_labels_run.py`) and branches (`branching_run.py`) divide by it.

Expected values come from the construction: the same cells at 5.5 and 22 mean counts.

Part of the Python (analysis-env) suite — run with `pixi run test-py`.
"""
import importlib.util
import os
import re
import shutil
import tempfile
import unittest
from pathlib import Path

import numpy as np
import ome_types

import cecelia.utils.ome_xml_utils as ome_xml_utils
import cecelia.utils.zarr_utils as zarr_utils
from cecelia.utils.dim_utils import DimUtils

_TASKS = Path(__file__).resolve().parents[3] / 'app' / 'src' / 'tasks'

T, C, Z, Y, X = 1, 2, 2, 96, 96

_XML = f"""<?xml version="1.0" encoding="UTF-8"?>
<OME xmlns="http://www.openmicroscopy.org/Schemas/OME/2016-06"><Image ID="Image:0" Name="t">
<Pixels ID="Pixels:0" DimensionOrder="XYZCT" Type="uint16" SizeT="{T}" SizeC="{C}" SizeZ="{Z}" SizeY="{Y}"
 SizeX="{X}" PhysicalSizeX="0.5" PhysicalSizeY="0.5" PhysicalSizeZ="1.0" PhysicalSizeXUnit="µm"
 PhysicalSizeYUnit="µm" PhysicalSizeZUnit="µm">
<Channel ID="Channel:0:0" Name="A" SamplesPerPixel="1"/><Channel ID="Channel:0:1" Name="B" SamplesPerPixel="1"/>
</Pixels></Image></OME>"""


def _runner(rel):
    path = _TASKS / rel
    spec = importlib.util.spec_from_file_location(path.stem, path)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def _dims():
    du = DimUtils(ome_types.from_xml(_XML), use_channel_axis=True)
    du.calc_image_dimensions([T, C, Z, Y, X])
    return du


def _cells():
    """Nine 16 px squares, through both planes."""
    lab = np.zeros((T, Z, Y, X), np.uint32)
    for i in range(9):
        y, x = 8 + (i // 3) * 28, 8 + (i % 3) * 28
        lab[..., y:y + 16, x:x + 16] = i + 1
    return lab


@unittest.skipUnless(_TASKS.is_dir(), f'task tree not present at {_TASKS}')
class IntensityGainTest(unittest.TestCase):

    def setUp(self):
        self.dir = tempfile.mkdtemp()
        self.addCleanup(shutil.rmtree, self.dir, ignore_errors=True)
        os.makedirs(self._p('labels'))
        _, level0, _ = zarr_utils.open_multiscales_for_writing(
            self._p('labels', 'B.zarr'), (T, Z, Y, X), np.uint32, _dims(), nscales=1,
            axes=['T', 'Z', 'Y', 'X'], kind='labels')
        level0[:] = _cells()

    def _p(self, *parts):
        return os.path.join(self.dir, *parts)

    def _image(self, name, data, gains=None):
        path = self._p(name + '.ome.zarr')
        _, level0, _ = zarr_utils.open_multiscales_for_writing(path, data.shape, data.dtype, _dims(), nscales=1)
        level0[:] = data
        ome_xml_utils.save_meta_in_zarr(path, omexml=ome_types.from_xml(_XML))
        if gains:
            zarr_utils.write_intensity_gain(path, gains)
        return path

    def _photons(self, name, counts, seed):
        """Poisson counts: the cells at `counts`, background at a tenth of it, in both channels."""
        rate = np.where(_cells() > 0, counts, counts / 11.0)
        rate = np.repeat(rate[:, None], C, axis=1)
        return self._image(name, np.random.default_rng(seed).poisson(rate).astype(np.uint16))

    def _smooth(self, path, channels=(), **over):
        try:
            import coastal.smooth  # noqa: F401
        except ImportError:
            self.skipTest('coastal not installed')
        out = path.replace('.ome.zarr', '_smoothed.ome.zarr')
        _runner('cleanupImages/smooth_run.py').run(dict(
            imPath=path, imOutputPath=out, channels=channels, spatialSigma=1.0, temporalFrames=1,
            restoreGain=True, **over))
        return out

    def _measure(self, path, **over):
        """Mean over the cells of each channel's measured intensity."""
        import anndata as ad
        _runner('segment/measure_labels_run.py').run(dict(
            imPath=path, taskDir=self.dir, outputValueName='B', labelDir=self._p('labels'),
            labelFiles=['B.zarr'], intensityMeasure='mean', **over))
        t = ad.read_h5ad(self._p('labelProps', 'B.h5ad'))
        stat = over.get('intensityMeasure', 'mean')
        return [float(np.mean(t[:, f'{stat}_intensity_{c}'].X)) for c in range(C)]

    def test_a_four_fold_difference_measures_as_four_fold_after_smoothing(self):
        dim, bright = self._photons('dim', 5.5, 1), self._photons('bright', 22.0, 2)
        dim_s, bright_s = self._smooth(dim), self._smooth(bright)
        g_dim, g_bright = (zarr_utils.read_intensity_gain(p)[0] for p in (dim_s, bright_s))
        self.assertGreater(g_dim, 1.1 * g_bright)            # the factors differ, or this shows nothing
        # the blur takes the same share of the cells in both
        a, b = self._measure(dim_s), self._measure(bright_s)
        self.assertAlmostEqual(b[0] / a[0], 4.0, delta=0.12)

    def test_a_smoothed_channel_compares_with_one_left_out(self):
        im = self._photons('one', 5.5, 3)
        a, b = self._measure(self._smooth(im, channels=[1]))
        self.assertAlmostEqual(b / a, 1.0, delta=0.12)       # same counts in both; only the blur differs

    def test_smoothing_twice_keeps_both_factors(self):
        once = self._smooth(self._photons('twice', 5.5, 4))
        twice = self._smooth(once)
        self.assertGreaterEqual(zarr_utils.read_intensity_gain(twice)[0], zarr_utils.read_intensity_gain(once)[0])
        self.assertAlmostEqual(self._measure(twice)[0] / self._measure(once)[0], 1.0, delta=0.12)

    def _flat(self, gains, name='flat'):
        """Channel A at 300, B at 40, everywhere; stored as recorded by `gains`."""
        data = np.empty((T, C, Z, Y, X), np.uint16)
        data[:, 0], data[:, 1] = 300, 40
        return self._image(name, data, gains)

    def test_each_channel_by_its_own_factor_for_mean_and_blurred(self):
        im = self._flat({0: 3.0})
        for over in ({}, {'gaussianFilter': 1.0}, {'nThreads': 2, 'blockSize': 64}):
            with self.subTest(**over):
                np.testing.assert_allclose(self._measure(im, **over), [100.0, 40.0], rtol=1e-5)

    def test_branches_divide_by_it_too(self):
        run = _runner('segment/branching_run.py')
        im = self._flat({0: 3.0})
        frames = run._intensity_frames(zarr_utils.open_as_zarr(im, as_dask=False)[0][0], _dims(), [0, 1], 0, 3,
                                       False, 'max', zarr_utils.read_intensity_gain(im))
        self.assertAlmostEqual(float(frames[0].mean()), 100.0, places=3)
        self.assertAlmostEqual(float(frames[1].mean()), 40.0, places=3)

    def test_derived_images_keep_the_factor(self):
        """Every edit whose values stay in the source's units measures as the source does."""
        im = self._flat({0: 3.0})
        for rel, params in {
            'editImages/flip_run.py': dict(axis='X'),
            'editImages/dtype_run.py': dict(dtype='uint16', rescale='none'),
        }.items():
            with self.subTest(runner=rel):
                out = self._p('derived.ome.zarr')
                _runner(rel).run(dict(imPath=im, imOutPath=out, **params))
                np.testing.assert_allclose(self._measure(out), [100.0, 40.0], rtol=1e-5)
        crop = self._p('crop.ome.zarr')
        _runner('editImages/cropImage_run.py').run(dict(imPath=im, imOutPath=crop, x0=0, x1=40, y0=0, y1=40))
        self.assertEqual(zarr_utils.read_intensity_gain(crop), {0: 3.0})

    def test_a_rescale_to_the_full_range_drops_it(self):
        """Stretched to 0-255 per channel, the values no longer hold the factor."""
        out = self._p('u8.ome.zarr')
        _runner('editImages/dtype_run.py').run(dict(imPath=self._photons('p', 5.5, 5), imOutPath=out,
                                                    dtype='uint8', rescale='auto'))
        plain = self._measure(out)
        im = self._photons('q', 5.5, 5)
        zarr_utils.write_intensity_gain(im, {0: 3.0, 1: 3.0})
        _runner('editImages/dtype_run.py').run(dict(imPath=im, imOutPath=out, dtype='uint8', rescale='auto'))
        self.assertEqual(self._measure(out), plain)

    def test_a_registered_stack_keeps_each_cycles_factor(self):
        ref, moving = self._flat({0: 3.0}, 'ref'), self._flat({0: 5.0, 1: 7.0}, 'mov')
        out = self._flat(None, 'stack')
        run = _runner('editImages/register_run.py')
        run._write_intensity_gain(out, [ref, moving], run.output_plan([2, 2], [0, 0], False), [False, False])
        self.assertEqual(zarr_utils.read_intensity_gain(out), {0: 3.0, 1: 1.0, 2: 7.0})


@unittest.skipUnless(_TASKS.is_dir(), f'task tree not present at {_TASKS}')
class IntensityGainPropagationTest(unittest.TestCase):

    def test_every_image_writer_passes_it_on(self):
        writers = [p for d in ('editImages', 'cleanupImages') for p in sorted((_TASKS / d).glob('*_run.py'))
                   if re.search(r'staged_store\s*\(', p.read_text(encoding='utf-8'))]
        self.assertGreaterEqual(len(writers), 10)
        for path in writers:
            with self.subTest(runner=path.name):
                self.assertRegex(path.read_text(encoding='utf-8'), r'(?:carry|write)_intensity_gain\(',
                                 f'{path.name} writes an image but drops the source\'s intensity gain: call '
                                 f'zarr_utils.carry_intensity_gain(src, staging)')


if __name__ == '__main__':
    unittest.main()
