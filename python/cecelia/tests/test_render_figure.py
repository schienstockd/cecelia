"""Figure spec validation + labels (docs/todo/FIGURES_PLAN.md). The look's overlays are rendered end to
end on a tiny store (a GPU adapter or the software one, as the movie runner's tests); the house look
itself is checked by eye."""
import os
import shutil
import tempfile
import unittest

import numpy as np

from cecelia.writers import render_figure as rf


def _spec(**kw):
    s = dict(zarrPath='x.zarr', outDir='out', center=[10, 10], sizePx=20, z=0,
             frames=[0, 1], rows=[{'channels': [{'c': 0, 'colour': '#ff00ff'}]}])
    s.update(kw)
    return s


class _ReadLog:
    """A level that records which channels each read asked for (a zarr level reads lazily; a slice of
    every channel is what made a whole-section figure of a 60-marker panel ask for 66.7 GiB)."""
    def __init__(self, a):
        self.a, self.ndim, self.shape, self.channels = a, a.ndim, a.shape, []

    def __getitem__(self, idx):
        self.channels.append(range(self.shape[1])[idx[1]])      # axes t c z y x
        return self.a[idx]


class TestDisplayRanges(unittest.TestCase):
    def test_reads_only_the_shown_channels_and_measures_them(self):
        rng = np.random.default_rng(0)
        a = rng.integers(0, 255, size=(2, 5, 3, 20, 20), dtype=np.uint8)     # t c z y x
        lvl = _ReadLog(a)
        s = rf.validate(_spec(zHalf=1, z=1, rows=[{'channels': [{'c': 3, 'colour': '#ff00ff'}]}]))
        cols = rf._columns(s, still=False)
        out = rf.display_ranges(s, [lvl], ['t', 'c', 'z', 'y', 'x'], cols)
        self.assertEqual({tuple(r) for r in lvl.channels}, {(3,)})        # channel 3 only, never all five
        lo_p, hi_p = s['display'].get('percentiles', rf._DEFAULT_PERCENTILES)
        allv = np.concatenate([a[t, 3, 0:3, 0:20, 0:20].max(axis=0).ravel() for t in (0, 1)])
        self.assertEqual(out[(3, 0)], (float(np.percentile(allv, lo_p)), float(np.percentile(allv, hi_p))))
        self.assertEqual(out[(3, 0)], out[(3, 1)])                         # one range over every tile

    def test_measures_the_level_the_frames_are_drawn_from(self):
        # a crop drawn from level 1 (a ×2 pyramid) is measured on level 1, in the box scaled to it
        rng = np.random.default_rng(1)
        l0 = rng.integers(0, 50, size=(1, 2, 1, 40, 40), dtype=np.uint8)
        l1 = rng.integers(100, 255, size=(1, 2, 1, 20, 20), dtype=np.uint8)   # unlike l0 on purpose
        s = rf.validate(_spec(center=[20, 20], sizePx=20, frames=[0]))
        cols = rf._columns(s, still=True)
        out = rf.display_ranges(s, [l0, l1], ['t', 'c', 'z', 'y', 'x'], cols, level=1)
        lo_p, hi_p = s['display'].get('percentiles', rf._DEFAULT_PERCENTILES)
        box = l1[0, 0, 0, 5:15, 5:15]                                      # level-0 box 10..30, halved
        self.assertEqual(out[(0, 0)], (float(np.percentile(box, lo_p)), float(np.percentile(box, hi_p))))

    def test_a_crop_over_the_texture_limit_is_measured_on_the_level_it_is_drawn_from(self):
        # A crop wider than one texture on this device (48 here; 2048 on many GPUs) is drawn from a
        # coarser level than its zoom's (`frame_level_2d`); its contrast must be measured there too,
        # or figure.json records ranges from pixels that were never drawn.
        import json
        from unittest import mock
        import zarr
        from cecelia.utils import wgpu_host
        from cecelia.utils.zarr_utils import open_as_zarr, read_axes
        from cecelia.writers import render_animation_run
        d = tempfile.mkdtemp()
        self.addCleanup(shutil.rmtree, d, True)
        rng = np.random.default_rng(2)
        l0 = rng.integers(0, 50, size=(1, 1, 1, 80, 80), dtype=np.uint16)
        l1 = rng.integers(100, 255, size=(1, 1, 1, 40, 40), dtype=np.uint16)   # unlike l0 on purpose
        path = os.path.join(d, 'img.zarr')
        g = zarr.open_group(path, mode='w', zarr_format=2)
        datasets = [dict(path=str(i), coordinateTransformations=[dict(type='scale', scale=[1, 1, 1, f, f])])
                    for i, f in ((0, 1.0), (1, 2.0))]
        g.attrs['multiscales'] = [dict(axes=[dict(name=a) for a in 'tczyx'], datasets=datasets)]
        g.create_array('0', data=l0, chunks=l0.shape)
        g.create_array('1', data=l1, chunks=l1.shape)

        class Host:                           # the real limit test, on a small device
            max_texture_3d = 48
            fits = wgpu_host.MipHost.fits
        drawn = []

        def frames(params, host, log):        # the level render_frames would draw these states from
            levels, _ = open_as_zarr(params['zarrPath'])
            drawn.append(render_animation_run.frame_level_2d(levels, read_axes(params['zarrPath']),
                                                             params['states'], host,
                                                             params['canvasH'], params['canvasW']))
            return [np.zeros((params['canvasH'], params['canvasW'], 3), np.uint8) for _ in params['states']]
        out = os.path.join(d, 'out')
        spec = dict(zarrPath=path, outDir=out, center=[40, 40], sizePx=80, z=0, frames=[0], tilePx=80,
                    interpolation='smooth', rows=[dict(channels=[dict(c=0, colour='#ff00ff')])])
        with mock.patch.object(render_animation_run, 'render_frames', frames):
            rf.render_figure(spec, host=Host())
        self.assertEqual(drawn, [1])                                   # drawn from level 1…
        with open(os.path.join(out, 'figure.json'), encoding='utf-8') as f:
            got = json.load(f)['resolvedRanges']['0:0']
        lo_p, hi_p = rf._DEFAULT_PERCENTILES
        want = [float(np.percentile(l1, lo_p)), float(np.percentile(l1, hi_p))]
        self.assertEqual(got, want)                                    # …and measured there


class TestFigureSpec(unittest.TestCase):
    def test_defaults(self):
        s = rf.validate(_spec())
        self.assertEqual((s['kind'], s['interpolation'], s['zHalf']), ('sequence', 'pixels', 0))
        # auto tile width: a still or a pair 80 mm, nine frames 20 mm (a page width), never past the clamps
        self.assertEqual([rf.tile_mm(rf.STYLE, n) for n in (1, 2, 3, 9, 20)], [80, 80, 60, 20, 20])
        self.assertEqual(rf.tile_mm(dict(rf.STYLE, tileMm=35), 9), 35)          # a chosen width wins
        self.assertEqual(rf.tile_px(s, rf.STYLE, 9), 240)   # 20 mm at 300 dpi = 236 px, snapped to 12 x 20 px
        self.assertEqual(rf.tile_px(s, rf.STYLE, 1), 940)   # 80 mm = 945 px → 47 x 20

    def test_a_crop_past_the_tile_limit_is_drawn_at_the_tile(self):
        # native-pixel blocks need a tile ≥ the crop; a whole section (13,100 px) would be a 13,100 px
        # tile drawn from level 0 of every channel — so past MAX_TILE_PX it is the wanted tile instead
        big = rf.validate(_spec(sizePx=13100))
        tile = rf.tile_px(big, rf.STYLE, 1)
        self.assertEqual(tile, 945)                               # 80 mm at 300 dpi, as `smooth` would be
        self.assertEqual(rf.canvas_px(big, tile), tile)
        smooth = rf.validate(_spec(sizePx=13100, interpolation='smooth'))
        self.assertEqual(rf.canvas_px(smooth, rf.tile_px(smooth, rf.STYLE, 1)), 945)
        # under the limit nothing changes: blocks in `pixels`, the crop's own pixels in `smooth`
        small = rf.validate(_spec(sizePx=1000))
        self.assertEqual(rf.tile_px(small, rf.STYLE, 1), 1000)
        self.assertEqual(rf.canvas_px(rf.validate(_spec(sizePx=1000, interpolation='smooth')), 945), 1000)

    def test_errors_name_the_field(self):
        cases = [(dict(kind='montage'), 'kind'), (dict(frames=[]), 'frames'),
                 (dict(tilePx=99999), 'tilePx'), (dict(interpolation='cubic'), 'interpolation'),
                 (dict(rows=[{'channels': [{'c': 0, 'colour': 'pink'}]}]), 'colour'),
                 (dict(rows=[{'channels': []}]), 'rows[].channels'),
                 (dict(frames=list(range(65))), 'exceeds'),
                 (dict(kind='zstack'), 't and planes'), (dict(layout='matrix'), 'layout')]
        for kw, needle in cases:
            with self.subTest(kw=kw):
                with self.assertRaises(rf.FigureSpecError) as e:
                    rf.validate(_spec(**kw))
                self.assertIn(needle, str(e.exception))

    def test_a_channel_is_drawn_through_its_own_ramp(self):
        ramp = [[1, 1, 1], [0, 0, 1]]                         # white → blue, which '#0000ff' cannot say
        s = rf.validate(_spec(rows=[dict(channels=[dict(c=0, colour='#0000ff', lut=ramp),
                                                   dict(c=1, colour='#ff0000')])]))
        st = rf._states(s, s['rows'][0], [(0, 0, 0, '')], {(0, 0): (0, 9), (1, 0): (0, 9)}, 2, 64)[0]
        self.assertEqual([c['lut'] for c in st['specs']], [ramp, [[0, 0, 0], [1, 0, 0]]])
        # recoloured, or split to white, with the old ramp left in the spec: the colour asked for
        for colour, rgb in (('#ff0000', [1, 0, 0]), ('#ffffff', [1, 1, 1])):
            self.assertEqual(rf._channel_lut(dict(c=0, colour=colour, lut=ramp)), [[0, 0, 0], rgb])
        inverted = [[1, 1, 1], [0, 0, 0]]                     # gray_r goes by its first stop
        self.assertEqual(rf._channel_lut(dict(c=0, colour='#ffffff', lut=inverted)), inverted)
        with self.assertRaisesRegex(rf.FigureSpecError, 'lut'):
            rf.validate(_spec(rows=[dict(channels=[dict(c=0, colour='#0000ff', lut=[[1, 1]])])]))

    def test_elapsed_label(self):
        # the viewer's clock by default; minutes (hours from two hours) as a style option
        self.assertEqual(rf.elapsed_label(50, 15), '0:12:30')
        self.assertEqual(rf.STYLE['timeFormat'], 'clock')
        self.assertEqual(rf.elapsed_label(50, 15, 'min'), '12.5 min')
        self.assertEqual(rf.elapsed_label(64, 15, 'min'), '16 min')
        self.assertEqual(rf.elapsed_label(110, 900, 'min'), '27.5 h')
        self.assertEqual(rf.elapsed_label(7, None), 't7')
        with self.assertRaises(rf.FigureSpecError):     # an unknown format is named, not drawn as minutes
            rf.elapsed_label(50, 15, 'hours')

    def test_still_has_no_time_label(self):
        # a still's only tile is not "t0": no title, and no empty band above the tiles for it
        s = rf.validate(_spec(frames=[0]))
        self.assertEqual([c[3] for c in rf._columns(s, still=True)], [''])
        self.assertEqual([c[3] for c in rf._columns(s)], ['t0'])          # a movie's first frame keeps it

    def test_circle_lands_where_the_crop_puts_it(self):
        # the tile shows the 200 px square around center [y=500, x=300] at 100 px: x 300 → 50, r 40 → 20
        self.assertEqual(rf.circle_box({'x': 300, 'y': 500, 'r': 40}, [500, 300], 200, 100), (30.0, 30.0, 70.0, 70.0))
        self.assertEqual(rf.circle_box({'x': 250, 'y': 450, 'r': 10}, [500, 300], 200, 100), (20.0, 20.0, 30.0, 30.0))
        with self.assertRaises(rf.FigureSpecError):
            rf.validate(_spec(circles=[{'x': 1, 'y': 2}]))
        rf.validate(_spec(circles=[{'x': 1, 'y': 2, 'r': 3, 'colour': '#ffffff'}]))

    def test_quarter_turns_are_whole_clockwise_turns(self):
        self.assertEqual([rf.validate(_spec(quarterTurns=q))['quarterTurns'] for q in (None, 0, 1, 5, -1)],
                         [0, 0, 1, 1, 3])
        for bad in (0.5, 'left'):
            with self.assertRaisesRegex(rf.FigureSpecError, 'quarterTurns'):
                rf.validate(_spec(quarterTurns=bad))

    def test_zstack_columns_label_offset(self):
        s = rf.validate(_spec(kind='zstack', t=3, planes=[4, 5, 6], z=5, zStepUm=2))
        self.assertEqual([c[3] for c in rf._columns(s)], ['z4 (-2 µm)', 'z5 (+0 µm)', 'z6 (+2 µm)'])

    def test_scale_bar_placement(self):
        on = lambda w: [(r, c) for r in range(2) for c in range(3) if rf._shows_bar(w, r, c, 2, 3)]
        self.assertEqual(on('first'), [(0, 0)])
        self.assertEqual(on('last'), [(1, 2)])
        self.assertEqual(len(on('all')), 6)
        with self.assertRaises(rf.FigureSpecError):
            rf._shows_bar('middle', 0, 0, 1, 1)

    def test_grid_columns(self):
        # strip = one line; grid = near-square, the last line as full as it can be
        self.assertEqual(rf.grid_columns(8, 1, 'strip'), 8)
        self.assertEqual(rf.validate(_spec())['layout'], 'strip')
        self.assertEqual([rf.grid_columns(n, 1, 'grid') for n in (1, 2, 4, 8, 9, 10, 16, 64)],
                         [1, 2, 2, 3, 3, 4, 4, 8])
        # a split figure's frame is several tiles tall → more frames per line
        self.assertEqual(rf.grid_columns(8, 4, 'grid'), 4)
        self.assertEqual(rf.grid_columns(9, 3, 'grid'), 5)

    def test_compose_grid_wraps_frames(self):
        from PIL import Image
        tile, n = 30, 8
        style = dict(rf.STYLE, dpi=100)
        tiles = [Image.new('RGB', (tile, tile), (10 * i + 5, 0, 0)) for i in range(n)]  # none black
        labels = [f't{i}' for i in range(n)]
        rows = [(tiles, [('A', (255, 0, 255))])]
        strip = rf._compose(rows, labels, tile, style)
        grid = rf._compose(rows, labels, tile, style, rf.grid_columns(n, 1, 'grid'))
        gap = rf._px(style['gapMm'], style['dpi'])
        self.assertEqual(strip.width, n * tile + (n - 1) * gap)
        self.assertEqual(grid.width, 3 * tile + 2 * gap)
        self.assertGreater(grid.height, 2.5 * strip.height)          # three lines of frames
        # frame 3 opens the second line, at x = 0; frame 7 ends the third, in the middle column
        blocks_y = [y for y in range(grid.height) if grid.getpixel((tile // 2, y)) == (35, 0, 0)]
        self.assertTrue(blocks_y)
        self.assertTrue(any(grid.getpixel((tile + gap + tile // 2, y)) == (75, 0, 0)
                            for y in range(grid.height)))
        # one row → one legend band (black) under the last line only: none between the lines
        bands = [y for y in range(grid.height) if grid.getpixel((tile // 2, y)) == (0, 0, 0)]
        self.assertTrue(all(y > blocks_y[-1] for y in bands) and bands)


class TestFigureLookOverlays(unittest.TestCase):
    """A spec's ``lookOverlays`` (Julia's ``figure_look_overlays``) reach the movie renderer: the mask and
    the points are drawn on the tiles, each frame's points on its own tile, and figure.json keeps only
    that they were drawn."""
    N, Z = 40, 4

    @classmethod
    def setUpClass(cls):
        from cecelia.tests.test_render_animation_run import _store
        from cecelia.tests.test_wgsl_utils import _shared_host
        _shared_host()                      # skip, or fail under CECELIA_REQUIRE_WGPU, like the rest
        cls.d = tempfile.mkdtemp()
        img = np.full((2, 1, cls.Z, cls.N, cls.N), 300, np.uint16)     # a dim channel everywhere
        cls.zarr = _store(os.path.join(cls.d, 'img.zarr'), img, 'tczyx')
        lab = np.zeros((2, cls.Z, cls.N, cls.N), np.uint32)
        lab[:, :, 4:16, 4:16] = 3                                       # one cell, top-left, every t
        cls.labels = _store(os.path.join(cls.d, 'lab.zarr'), lab, 'tzyx')

    @classmethod
    def tearDownClass(cls):
        shutil.rmtree(cls.d, ignore_errors=True)

    def _render(self, name, **extra):
        from PIL import Image
        out = os.path.join(self.d, name)
        spec = dict(zarrPath=self.zarr, outDir=out, center=[20, 20], sizePx=self.N, z=1, frames=[0, 1],
                    tilePx=2 * self.N, rows=[{'channels': [{'c': 0, 'colour': '#ff00ff'}]}],
                    display={'ranges': {'0': [0, 1000]}})
        spec.update(extra)
        rf.render_figure(spec)
        import json
        with open(os.path.join(out, 'figure.json'), encoding='utf-8') as f:
            resolved = json.load(f)
        return np.asarray(Image.open(os.path.join(out, 'figure.png')).convert('RGB')).astype(int), resolved

    def test_the_looks_mask_and_points_are_drawn(self):
        look = {'params': {'labelsPath': self.labels, 'labelOpacity': 1.0, 'labelContourPx': 0,
                           'labelColouring': 'table', 'labelColours': {'ids': [3], 'colours': [[0.0, 0.0, 1.0]]},
                           'pointSizePx': 3, 'overlaySizeUnit': 'image', 'notAFigureKey': 1},
                # a point on t = 1 only, bottom-right; on plane 1, inside the column's window
                'frames': {'1': {'points': {'x': [30.0], 'y': [30.0], 'z': [1.0], 'colour': [[0.0, 1.0, 0.0]]}}},
                'planeFilters': {'1:1': {'points': [0, 2], 'tracks': [0, 2]}}}
        plain, plain_spec = self._render('plain')
        drawn, drawn_spec = self._render('drawn', lookOverlays=look)
        blue = lambda a: (a[..., 2] > 150) & (a[..., 0] < 80) & (a[..., 1] < 80)
        green = lambda a: (a[..., 1] > 150) & (a[..., 0] < 80) & (a[..., 2] < 80)
        self.assertEqual(int(blue(plain).sum()), 0)
        self.assertEqual(int(green(plain).sum()), 0)
        # the mask on both tiles (12 px cell at x2 = 24 x 24 output px each), the point on the second only
        ys, xs = np.nonzero(blue(drawn))
        tile = 2 * self.N
        self.assertGreater(int((xs < tile).sum()), 300)
        self.assertGreater(int((xs > tile).sum()), 300)
        gy, gx = np.nonzero(green(drawn))
        self.assertGreater(len(gx), 4)
        self.assertTrue((gx > tile).all())
        self.assertNotIn('lookOverlays', drawn_spec)
        self.assertTrue(drawn_spec.get('lookOverlaysDrawn'))
        self.assertNotIn('lookOverlaysDrawn', plain_spec)

    def test_a_turned_figure_turns_tiles_overlays_and_circles_but_not_the_bar(self):
        # the cell sits top-left, the ring top-right: clockwise, the cell goes top-right, bottom-right,
        # bottom-left and the ring bottom-right, bottom-left, top-left; the scale bar stays bottom-right
        look = {'params': {'labelsPath': self.labels, 'labelOpacity': 1.0, 'labelContourPx': 0,
                           'labelColouring': 'table', 'labelColours': {'ids': [3], 'colours': [[0.0, 0.0, 1.0]]}}}
        tile = 4 * self.N

        def corner(mask):                                     # (bottom?, right?) of the mask's middle
            ys, xs = np.nonzero(mask)
            self.assertGreater(len(ys), 10)
            return bool(ys.mean() > tile / 2), bool(xs.mean() > tile / 2)
        cell, ring = [], []
        for q in range(4):
            fig, spec = self._render(f'turn{q}', quarterTurns=q, frames=[0], tilePx=tile, lookOverlays=look,
                                     circles=[{'x': 30, 'y': 10, 'r': 5, 'colour': '#00ff00'}],
                                     scaleBarUm=8, pixelSizeUm=1.0, style={'dpi': 100})
            top = next(y for y in range(fig.shape[0]) if fig[y, 0].sum() < 700)     # below the title band
            a = fig[top:top + tile, :tile]
            cell.append(corner((a[..., 2] > 150) & (a[..., 0] < 80) & (a[..., 1] < 80)))
            ring.append(corner((a[..., 1] > 200) & (a[..., 0] < 80) & (a[..., 2] < 80)))
            bar = (a > 240).all(axis=-1)
            self.assertEqual(corner(bar), (True, True))
            self.assertEqual(int(bar.sum(axis=1).max()), 8 * 4 + 1)               # 8 px long, lying flat
            self.assertEqual(spec['quarterTurns'], q)
        self.assertEqual(cell, [(False, False), (False, True), (True, True), (True, False)])
        self.assertEqual(ring, [(False, True), (True, True), (True, False), (False, False)])

    def test_points_off_the_columns_planes_are_hidden(self):
        look = {'params': {'pointSizePx': 3, 'overlaySizeUnit': 'image'},
                'frames': {'1': {'points': {'x': [30.0], 'y': [30.0], 'z': [3.0], 'colour': [[0.0, 1.0, 0.0]]}}},
                'planeFilters': {'1:1': {'points': [0, 2], 'tracks': [0, 2]}}}
        drawn, _ = self._render('offplane', lookOverlays=look)
        self.assertEqual(int(((drawn[..., 1] > 150) & (drawn[..., 0] < 80)).sum()), 0)


    def test_split_rows_show_the_look_on_the_merge_only(self):
        look = {'params': {'labelsPath': self.labels, 'labelOpacity': 1.0, 'labelContourPx': 0,
                           'labelColouring': 'table', 'labelColours': {'ids': [3], 'colours': [[0.0, 0.0, 1.0]]}}}
        rows = [{'channels': [{'c': 0, 'colour': '#ff00ff'}]}, {'channels': [{'c': 0, 'colour': '#ffffff'}]}]
        drawn, _ = self._render('split', lookOverlays=look, rows=rows)
        blue = (drawn[..., 2] > 150) & (drawn[..., 0] < 80) & (drawn[..., 1] < 80)
        ys, _ = np.nonzero(blue)
        self.assertGreater(len(ys), 300)
        self.assertLess(int(ys.max()), drawn.shape[0] // 2)        # the merge row is the top half


class TestLookWidths(unittest.TestCase):
    """The viewer draws the mask outline in image px (it grows with zoom) and the point border in screen
    px — a figure draws each as it looked."""

    def test_scales(self):
        self.assertAlmostEqual(rf.screen_px_scale(300, 100, 100), 3.125)
        self.assertAlmostEqual(rf.screen_px_scale(96, 50, 200), 0.25)     # smooth: drawn small, enlarged
        self.assertAlmostEqual(rf.image_px_scale(828, 414), 2.0)          # a crop enlarged 2x

    def test_outline_is_image_px_border_is_screen_px(self):
        s = {'lookOverlays': {'params': {'labelContourPx': 1, 'pointBorderPx': 2, 'pointSizePx': 3}}}
        self.assertEqual(rf._look_params(s, screen=3.125, image=2.0),
                         {'labelContourPx': 2, 'pointBorderPx': 6, 'pointSizePx': 3})
        self.assertEqual(rf._look_params({'lookOverlays': {'params': {'labelContourPx': 0}}}, image=3.0),
                         {'labelContourPx': 0})
        self.assertEqual(rf._look_params({'lookOverlays': {'params': {'labelContourPx': 1}}}, image=0.2),
                         {'labelContourPx': 1})


class TestFigureStyleFile(unittest.TestCase):
    """`frontend/src/lib/figureStyle.json` is read by three languages: the renderer here, the per-project
    override (`app/src/figures.jl` `clean_figure_style`, which validates by `limits` / `choices`) and the
    style editor (`frontend/src/utils/figureStyle.ts`). A key one side reads that the file lacks, or a
    default with nothing to validate it, is the drift this catches."""

    def setUp(self):
        import json
        import pathlib
        import re
        self.file = pathlib.Path(rf.STYLE_FILE)
        with open(self.file, encoding='utf-8') as f:
            self.schema = json.load(f)
        with open(rf.__file__, encoding='utf-8') as f:
            src = f.read()
        self.read_here = set(re.findall(r"""(?:style|STYLE)(?:\[|\.get\()\s*['"](\w+)['"]""", src))

    def test_the_renderer_reads_the_shared_file(self):
        self.assertEqual(self.file.as_posix().split('/')[-4:], ['frontend', 'src', 'lib', 'figureStyle.json'])

    def test_every_key_the_renderer_reads_has_a_default(self):
        self.assertTrue(self.read_here)
        self.assertEqual(sorted(self.read_here - set(self.schema['defaults'])), [])

    def test_every_default_can_be_validated_by_the_override(self):
        bounded = set(self.schema.get('limits', {})) | set(self.schema.get('choices', {}))
        self.assertEqual(sorted(set(self.schema['defaults']) - bounded), [])


if __name__ == '__main__':
    unittest.main()
