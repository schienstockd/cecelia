import { describe, it, expect } from 'vitest'
import { clampContour, LABEL_CONTOUR_MAX, buildBatchMovieConfig, resolveTrackSources, defaultTrackSourceColour, movieFilename, seedConfigFromViewState, pickBatchChannel, defaultChannelSeed, MOVIE_CHANNELS_TOKEN, resolveFrameRange, storeFrameEnd, withCustomColours } from './batchMovie'
import { safeNamePart } from './safeName'
import { OVERLAY_Z_TOL } from './viewerLabels'

describe('a channel the viewer draws in a multi-colour ramp', () => {
  it('is filled into the batch config and sent with it', () => {
    const lut = [[1, 1, 1], [0, 0, 1]]
    const cfg = seedConfigFromViewState({ layers: { A: { colormap: 'blue', colormap_lut: lut }, B: { colormap: 'red', colormap_lut: null } } }, ['A', 'B'])
    expect(buildBatchMovieConfig(cfg, [], {})).toMatchObject({
      channels: { A: '#0000ff', B: '#ff0000' }, channelRamps: { A: { colormap: '#0000ff', colormap_lut: lut } } })
  })
  it('loses the ramp when a colour is picked, the ramp’s own included; hiding keeps it for the lens', () => {
    const ramp = { colormap: '#0000ff', colormap_lut: [[1, 1, 1], [0, 0, 1]] }
    const cfg = { channels: { A: 'blue', B: 'blue' }, channelRamps: { A: ramp, B: ramp } }
    expect(pickBatchChannel(cfg, 'A', 'blue')).toEqual({ channels: { A: 'blue', B: 'blue' }, channelRamps: { B: ramp } })
    expect(pickBatchChannel({ ...cfg, channelRamps: { A: ramp } }, 'A', 'red').channelRamps).toBeUndefined()
    expect(pickBatchChannel(cfg, 'A', '')).toEqual({ channels: { B: 'blue' }, channelRamps: { A: ramp, B: ramp } })
  })
})

describe('buildBatchMovieConfig', () => {
  it('sends the plane range — the max over it in 2D, the box in 3D — and null when unset', () => {
    expect(buildBatchMovieConfig({ zSlice: 8, zRange: [0, 16] }, [], {}).zRange).toEqual([0, 16])
    expect(buildBatchMovieConfig({}, [], {}).zRange).toBeNull()
  })

  it('fills defaults for an empty config', () => {
    const c = buildBatchMovieConfig({}, ['A', 'B'], {})
    expect(c.valueName).toBe('')
    expect(c.channels).toEqual({})
    expect(c.colourBy).toBe('')
    expect(c.showTracks).toBe(false)
    expect(c.tailWidth).toBe(4)
    expect(c.popType).toBe('flow')
    expect(c.pointsSize).toBe(6)
    expect(c.overlaySizeUnit).toBe('screen')  // a hand-set size is output px
    expect(c.pointBorder).toBe(0)            // no outline unless the look carries the viewer's
    expect(c.labelOpacity).toBe(0.7)         // the viewer's default fill opacity
    expect([c.pointZTol, c.trackZTol]).toEqual([OVERLAY_Z_TOL, OVERLAY_Z_TOL])   // the viewer's default
  })

  it('passes through channels, colour-by and overlay flags', () => {
    const c = buildBatchMovieConfig({
      channels: { Tcells: 'green', SHG: 'bop purple' },
      colourBy: 'live.cell.track.clusters.movement',
      showTrackclust: true, colourLabels: true, popType: 'clust', pointsSize: 10, tailWidth: 8,
    }, [], { '2': '#ff1493' })
    // sent as the hex the picker shows — the renderer's name table disagrees
    expect(c.channels).toEqual({ Tcells: '#00ff00', SHG: '#9b30ff' })
    expect(c.colourBy).toBe('live.cell.track.clusters.movement')
    expect(c.showTrackclust).toBe(true)
    expect(c.colourLabels).toBe(true)
    expect(c.popType).toBe('clust')
    expect(c.pointsSize).toBe(10)
    expect(c.tailWidth).toBe(8)
    // a look filled from the viewer keeps the viewer's unit
    expect(buildBatchMovieConfig({ overlaySizeUnit: 'image' }, [], {}).overlaySizeUnit).toBe('image')
    expect(buildBatchMovieConfig({ pointBorder: 3, labelOpacity: 0 }, [], {}))
      .toMatchObject({ pointBorder: 3, labelOpacity: 0 })   // a deliberate 0 stays 0
    expect(c.colourOverrides).toEqual({ '2': '#ff1493' })
  })

  it('defaults popsFilter to [] and only emits it when populations are on', () => {
    // showPops off ⇒ empty (the backend rule "empty = all pops" is meaningless when pops are off)
    expect(buildBatchMovieConfig({}, [], {}).popsFilter).toEqual([])
    // showPops on, no filter ⇒ empty (= draw ALL pops of the resolved popType)
    expect(buildBatchMovieConfig({ showPopulations: true }, [], {}).popsFilter).toEqual([])
    // showPops on with a filter list ⇒ passed through
    expect(buildBatchMovieConfig({ showPopulations: true, popsFilter: ['/A', '/B/c'] }, [], {}).popsFilter)
      .toEqual(['/A', '/B/c'])
    // showPops off — filter list is dropped (leaked filter would be a UI trap on the next run)
    expect(buildBatchMovieConfig({ showPopulations: false, popsFilter: ['/A'] }, [], {}).popsFilter)
      .toEqual([])
  })

  it('trackSources: what the panel shows ticked, under showTracks (with or without the pops)', () => {
    // Not showTracks → not sent; showTracks + showPops → still sent (a segmentation's tracks are
    // their own layer, as in the viewer)
    expect(buildBatchMovieConfig({}, [], {}, ['cpSAM']).trackSources).toBeUndefined()
    expect(buildBatchMovieConfig({
      showTracks: true, showPopulations: true,
      trackSources: { cpSAM: { visible: true, colour: '#ff6b6b' } },
    }, [], {}, ['cpSAM']).trackSources).toEqual([{ valueName: 'cpSAM', colour: '#ff6b6b' }])
    // Visible entries, in the tracked order, in their colours
    expect(buildBatchMovieConfig({
      showTracks: true,
      trackSources: {
        cpSAM:   { visible: true,  colour: '#ff6b6b' },
        flowTom: { visible: false, colour: '#4ecdc4' },
        default: { visible: true,  colour: '#a78bfa' },
      },
    }, [], {}, ['cpSAM', 'flowTom', 'default']).trackSources).toEqual([
      { valueName: 'cpSAM',   colour: '#ff6b6b' },
      { valueName: 'default', colour: '#a78bfa' },
    ])
    // An untouched source shows ticked in the panel, so it is drawn — in the palette's colour
    expect(buildBatchMovieConfig({ showTracks: true }, [], {}, ['cpSAM', 'flowTom']).trackSources)
      .toEqual([{ valueName: 'cpSAM', colour: defaultTrackSourceColour(0) },
                { valueName: 'flowTom', colour: defaultTrackSourceColour(1) }])
    // Every source hidden → an EMPTY list (draw none), not "unset" (which draws grey tracks)
    expect(buildBatchMovieConfig({ showTracks: true, trackSources: {
      cpSAM: { visible: false, colour: '#ff6b6b' } } }, [], {}, ['cpSAM']).trackSources).toEqual([])
  })

  it('resolveTrackSources keeps a visible source another image is tracked in', () => {
    expect(resolveTrackSources({ other: { visible: true, colour: '#123456' } }, ['cpSAM']))
      .toEqual([{ valueName: 'cpSAM', colour: defaultTrackSourceColour(0) },
                { valueName: 'other', colour: '#123456' }])
  })

  it('popValueName defaults to the first mask column, else the first segmentation', () => {
    // Explicit pick wins.
    expect(buildBatchMovieConfig({ popValueName: 'flowTom' }, ['memTom', 'flowTom'], {}).popValueName)
      .toBe('flowTom')
    // No pick, mask column present ⇒ inherit the first mask column (the segmentation the batch is
    // drawing, which is the pre-picker fallback).
    expect(buildBatchMovieConfig({ labelValueNames: ['memTom'] }, ['flowTom', 'memTom'], {}).popValueName)
      .toBe('memTom')
    // No pick and no mask column ⇒ first available segmentation.
    expect(buildBatchMovieConfig({}, ['flowTom', 'memTom'], {}).popValueName).toBe('flowTom')
    // Nothing at all ⇒ empty string (backend then falls back to the mask segmentation).
    expect(buildBatchMovieConfig({}, [], {}).popValueName).toBe('')
  })

  it('defaults the title card ON with a 3s duration', () => {
    const c = buildBatchMovieConfig({}, [], {})
    expect(c.titleCard).toEqual({ enabled: true, note: '', durationSec: 3 })
  })

  it('passes the title card through and clamps duration to 1–10s', () => {
    expect(buildBatchMovieConfig({ titleCard: { enabled: false, note: 'day 3', durationSec: 5 } }, [], {}).titleCard)
      .toEqual({ enabled: false, note: 'day 3', durationSec: 5 })
    expect(buildBatchMovieConfig({ titleCard: { enabled: true, note: '', durationSec: 99 } }, [], {}).titleCard.durationSec).toBe(10)
    expect(buildBatchMovieConfig({ titleCard: { enabled: true, note: '', durationSec: 0 } }, [], {}).titleCard.durationSec).toBe(1)
  })
})

describe('movieFilename', () => {
  const attrs = { Day: '3', Treatment: 'CNO', Blank: '  ' }
  it('joins attrs in order and terminates with the uid', () => {
    expect(movieFilename(['Day', 'Treatment'], attrs, 'AbC123')).toBe('3_CNO_AbC123.mp4')
  })
  it('falls back to just the uid with no attrs', () => {
    expect(movieFilename([], attrs, 'AbC123')).toBe('AbC123.mp4')
  })
  it('drops blank / missing attr values (no dangling separator)', () => {
    expect(movieFilename(['Blank', 'Missing', 'Day'], attrs, 'AbC123')).toBe('3_AbC123.mp4')
  })
  it('sanitises unsafe characters to underscores', () => {
    expect(movieFilename(['T'], { T: 'a/b c:d' }, 'u1')).toBe('a_b_c_d_u1.mp4')
  })
  it('expands the channels token to the shown channel names joined by "-", in token position', () => {
    const chans = ['CD3', 'CD8']
    expect(movieFilename(['Day', MOVIE_CHANNELS_TOKEN], attrs, 'AbC123', chans)).toBe('3_CD3-CD8_AbC123.mp4')
    expect(movieFilename([MOVIE_CHANNELS_TOKEN, 'Treatment'], attrs, 'AbC123', chans)).toBe('CD3-CD8_CNO_AbC123.mp4')
  })
  it('drops the channels token cleanly when no channels are shown', () => {
    expect(movieFilename(['Day', MOVIE_CHANNELS_TOKEN], attrs, 'AbC123', [])).toBe('3_AbC123.mp4')
  })
})

describe('seedConfigFromViewState', () => {
  it('takes visible channels + their colormap, skips hidden ones', () => {
    const vs = { layers: {
      Tcells: { colormap: 'green', visible: true },
      SHG:    { colormap: 'bop purple', visible: true },
      DAPI:   { colormap: 'blue', visible: false },      // hidden → not seeded
    } }
    const seed = seedConfigFromViewState(vs, ['Tcells', 'SHG', 'DAPI', 'Absent'])
    expect(seed.channels).toEqual({ Tcells: 'green', SHG: 'bop purple' })
  })
  it('detects overlays from the layer-name prefixes (distinguishes track vs trackclust)', () => {
    const vs = { layers: {
      Tcells: { colormap: 'green', visible: true },
      '(trackclust) (A) Tracks /meandering': { visible: true },
      '(flow) (A) /tcells': { visible: true },
    } }
    const seed = seedConfigFromViewState(vs, ['Tcells'])
    expect(seed.showTrackclust).toBe(true)
    expect(seed.showTracks).toBeUndefined()             // '(track)' ≠ '(trackclust)'
    expect(seed.showPopulations).toBe(true)
    expect(seed.popType).toBe('flow')
  })
  it('is safe on an empty / missing view state', () => {
    expect(seedConfigFromViewState(null, ['A']).channels).toEqual({})
    expect(seedConfigFromViewState({}, ['A']).channels).toEqual({})
  })
})

describe('defaultChannelSeed', () => {
  it('assigns palette colours in order, wrapping when channels exceed the palette', () => {
    expect(defaultChannelSeed(['a', 'b', 'c'], ['red', 'green'])).toEqual({ a: 'red', b: 'green', c: 'red' })
    expect(defaultChannelSeed(['a'], [])).toEqual({})
  })
})

describe('buildBatchMovieConfig — segmentation masks', () => {
  it('always sends a mask list, so an authored batch means what it says', () => {
    // ABSENT and EMPTY differ on the backend: absent leaves the canvas alone, empty is "no masks".
    // A batch config is authored, so it must be explicit — otherwise a user who cleared the picker
    // would still get whatever masks happened to be on screen for the first image.
    expect(buildBatchMovieConfig({}, [], {}).labelValueNames).toEqual([])
    expect(buildBatchMovieConfig({ labelValueNames: ['cellpose'] }, [], {}).labelValueNames)
      .toEqual(['cellpose'])
  })

  it('keeps the mask order — the chip order is the column order', () => {
    expect(buildBatchMovieConfig({ labelValueNames: ['coastal', 'cellpose'] }, [], {}).labelValueNames)
      .toEqual(['coastal', 'cellpose'])
  })
})

describe('clampContour / labelContour', () => {
  it('clamps rather than rejects — a bad outline must not fail a whole batch', () => {
    expect(clampContour(undefined)).toBe(0)
    expect(clampContour(-4)).toBe(0)
    expect(clampContour(999)).toBe(LABEL_CONTOUR_MAX)
    expect(clampContour(2.7)).toBe(3)
  })

  it('rides the batch config, defaulting to filled', () => {
    expect(buildBatchMovieConfig({}, [], {}).labelContour).toBe(0)
    expect(buildBatchMovieConfig({ labelContour: 3 }, [], {}).labelContour).toBe(3)
    expect(buildBatchMovieConfig({ labelContour: -1 }, [], {}).labelContour).toBe(0)
  })
})

// Mirrors the Julia `_safe_name_part` testset (api/test/runtests.jl) — the two sanitisers must agree,
// or the filename the batch panel PREVIEWS is not the one the recorder writes.
describe('buildBatchMovieConfig 3D', () => {
  const build = (cfg: Record<string, unknown>) =>
    buildBatchMovieConfig(cfg, ['segA'], {})
  it('sends the viewer’s Steps by default', () => {
    expect(build({ show3D: true }).renderQuality).toBe('viewer')
  })
  it('carries an explicitly chosen quality', () => {
    expect(build({ show3D: true, renderQuality: 'high' }).renderQuality).toBe('high')
  })
  it('sends the captured camera in 3D only', () => {
    const cam = { angles: [30, 45, 0], zoom: 1.5 }
    expect(build({ show3D: true, camera3d: cam }).camera3d).toEqual(cam)
    expect(build({ show3D: true }).camera3d).toBeNull()
    expect(build({ show3D: false, camera3d: cam }).camera3d).toBeNull()
  })
})

describe('safeNamePart', () => {
  it('drops the separator a trailing bracket leaves behind', () => {
    // the reported one: an image named "… -res (cropped)" showed up as "…-res_cropped_"
    expect(safeNamePart('M2b-MERTK_KAT-SWHL-GFP-Tom-res (cropped)'))
      .toBe('M2b-MERTK_KAT-SWHL-GFP-Tom-res_cropped')
  })
  it('keeps the characters a filename may hold, collapses the rest', () => {
    expect(safeNamePart('a/b c:d')).toBe('a_b_c_d')
    expect(safeNamePart('Day 3.v2-final')).toBe('Day_3.v2-final')
  })
  it('strips leading separators and dots too', () => {
    expect(safeNamePart('../../etc/passwd')).toBe('etc_passwd')
    expect(safeNamePart('__x__')).toBe('x')
  })
  it('a name with nothing usable in it comes back empty', () => {
    expect(safeNamePart('   ')).toBe('')
    expect(safeNamePart('()')).toBe('')
  })
})

// The frame range a movie records. The whole subtlety is that `tEnd` null means "the last frame", not
// a number — because one config runs across timelapses of different lengths, and a pinned index would
// truncate every longer one.
describe('resolveFrameRange', () => {
  it('reads an absent range as the whole timelapse', () => {
    expect(resolveFrameRange(undefined, undefined, 100)).toEqual({ lo: 0, hi: 99, full: true })
  })

  it('reads a null end as the last frame', () => {
    expect(resolveFrameRange(10, null, 100)).toEqual({ lo: 10, hi: 99, full: false })
  })

  it('is not "full" once the start moves, even with an open end', () => {
    expect(resolveFrameRange(1, null, 100).full).toBe(false)
  })

  // The batch case: one config, images of different lengths. A stored range past THIS image's end
  // records to its end rather than asking for frames that do not exist.
  it('clamps a range longer than the image to its last frame', () => {
    expect(resolveFrameRange(5, 400, 20)).toEqual({ lo: 5, hi: 19, full: false })
    expect(resolveFrameRange(0, 400, 20).full).toBe(true)   // …and that IS the whole thing
  })

  it('clamps a start past the end rather than inverting the range', () => {
    expect(resolveFrameRange(999, 5, 20)).toEqual({ lo: 19, hi: 19, full: false })
  })

  it('survives a single-frame image', () => {
    expect(resolveFrameRange(0, null, 1)).toEqual({ lo: 0, hi: 0, full: true })
    expect(resolveFrameRange(0, null, 0)).toEqual({ lo: 0, hi: 0, full: true })
  })

  it('rounds a fractional index — a frame is an integer', () => {
    expect(resolveFrameRange(2.6, 7.2, 100)).toEqual({ lo: 3, hi: 7, full: false })
  })
})

describe('storeFrameEnd', () => {
  it('stores the LAST frame as null, so it keeps meaning "to the end"', () => {
    expect(storeFrameEnd(99, 100)).toBeNull()
    expect(storeFrameEnd(120, 100)).toBeNull()
  })

  it('stores anything short of the end as the index', () => {
    expect(storeFrameEnd(50, 100)).toBe(50)
    expect(storeFrameEnd(0, 100)).toBe(0)
  })

  // The pairing that matters: what is stored, read back on a LONGER image, still means "the end".
  it('round-trips through resolveFrameRange, and stays open on a longer image', () => {
    const stored = storeFrameEnd(19, 20)
    expect(resolveFrameRange(0, stored, 20)).toEqual({ lo: 0, hi: 19, full: true })
    expect(resolveFrameRange(0, stored, 200)).toEqual({ lo: 0, hi: 199, full: true })
  })
})

describe('buildBatchMovieConfig — the frame range', () => {
  it('always sends the pair, defaulting to the whole timelapse', () => {
    const c = buildBatchMovieConfig({}, [], {})
    expect(c.tStart).toBe(0)
    expect(c.tEnd).toBeNull()
  })

  it('passes an authored range through', () => {
    const c = buildBatchMovieConfig({ tStart: 10, tEnd: 60 }, [], {})
    expect(c.tStart).toBe(10)
    expect(c.tEnd).toBe(60)
  })

  it('never sends a negative or fractional index', () => {
    const c = buildBatchMovieConfig({ tStart: -5, tEnd: 12.4 }, [], {})
    expect(c.tStart).toBe(0)
    expect(c.tEnd).toBe(12)
  })
})

// What TERMINATES a batch filename. The two recorders had chosen differently — a single viewer
// recording is named after the IMAGE, a batch after the uid — so regenerating a restored viewer config
// wrote a uid-named twin beside the original.
describe('movieFilename — uid vs image name', () => {
  const attrs = { Day: '3' }
  it('ends with the uid by default, which is unique by construction', () => {
    expect(movieFilename(['Day'], attrs, 'AbC123')).toBe('3_AbC123.mp4')
  })

  it('ends with the image name when asked, matching a single recording', () => {
    expect(movieFilename([], attrs, 'AbC123', [], 'M2b-MERTK_KAT (cropped)'))
      .toBe('M2b-MERTK_KAT_cropped.mp4')
  })

  it('still joins the attrs in front of it', () => {
    expect(movieFilename(['Day'], attrs, 'AbC123', [], 'my image')).toBe('3_my_image.mp4')
  })

  // A name of pure punctuation sanitises to nothing, and a file still has to be written. Mirrors
  // `_movie_basename`'s own fallback.
  it('falls back to the uid when the name sanitises to nothing', () => {
    expect(movieFilename([], attrs, 'AbC123', [], '()')).toBe('AbC123.mp4')
    expect(movieFilename([], attrs, 'AbC123', [], '   ')).toBe('AbC123.mp4')
  })

  it('rides the request config, off by default', () => {
    expect(buildBatchMovieConfig({}, [], {}).nameByImage).toBe(false)
    expect(buildBatchMovieConfig({ nameByImage: true }, [], {}).nameByImage).toBe(true)
  })
})

describe('withCustomColours', () => {
  const base = [{ value: '', label: '— hidden —', hex: null }, { value: 'green', label: 'green', hex: '#00ff00' }]
  it('adds one "custom" option per unnamed hex in use, so the picker can show it', () => {
    // the zolIMa restore: viewer colours no palette entry names
    const out = withCustomColours(base, ['#3ce26e', '#a862da', '#3CE26E', 'green'])
    expect(out.slice(2)).toEqual([
      { value: '#3ce26e', label: 'custom', hex: '#3ce26e' },
      { value: '#a862da', label: 'custom', hex: '#a862da' },
    ])
  })
  it('a used hex the palette holds keeps its palette name as the label', () => {
    expect(withCustomColours(base, ['#00ff00'])[2]).toEqual({ value: '#00ff00', label: 'green', hex: '#00ff00' })
  })
  it('leaves palette names and non-hex values alone', () => {
    expect(withCustomColours(base, ['green', 'bop orange', ''])).toEqual(base)
  })
})
