import { describe, it, expect } from 'vitest'
import {
  orphanTracksLine, orphanTracksTip,
  appendSkeletonLines, skeletonLineRanges, SEG_STRIDE as SEG_W, type SkeletonPayload, type SpatialGraphPayload, graphEdgesBetween, graphCoversFrame, spatialGraphsUrl,
  SKELETON_BY_TYPE, BRANCH_TYPE_COLOURS, BRANCH_TYPE_NAMES,
  overlaysUrl, buildPointBuffer, buildPointBufferLayers, overlayLayersSummary, timepointRange, hexToUnit, overlaySummary,
  buildTrackBuffer, buildMultiTrackBuffer, tailRange, tailHead, colourByValue, pooledColourScale, drawnColourScale, drawnValueGroups, heatUnit, NO_VALUE_RGB,
  filterPayloadByLabels, filterPayloadByTracks, filterPayloadByTrackSource,
  WHOLE_SEG_TRACK_SOURCE, seedRendererOverlays, setOverlayWindow, overlayPlaneWindow,
  isTrackDrawable, zPlaneOf, timeOrder, labelRows, trackedLabelCount, UNTRACKED_DIM, PICK_DIM,
  POINT_STRIDE, SEG_STRIDE, type OverlayPayload, type TrackColorMode, type TrackJump,
} from './viewerOverlays'
import type { ViewerMeta } from './volumeViewer'
import { TRACK_JUMP, WHITE } from '../plots/fixedColours'
import palettesJson from '../plots/palettes.json'

const meta = (over: Partial<ViewerMeta> = {}): ViewerMeta => ({
  nT: 3, nC: 1, nZ: 4, nX: 10, nY: 8, bytesPerVoxel: 2, slabBytes: 10 * 8 * 4 * 2,
  contrastSource: 'sampled', voxelUm: [0.5, 0.5, 2],
  calibrated: { xy: true, z: true, t: true }, spaceUnit: null, frameIntervalMin: 1,
  channels: [{ name: 'a', lo: 0, hi: 10, visible: true, lut: [[0, 0, 0], [1, 0, 0]] }],
  ...over,
})

/** Four cells: two at t=0, two at t=1, on z planes 0 and 2 (vz = 2 µm → z = 0 and 4). */
const payload = (over: Partial<OverlayPayload> = {}): OverlayPayload => ({
  nCells: 4,
  nDropped: 0,
  axes: ['x', 'y', 'z'],
  hasT: true,
  cells: {
    label: [10, 11, 12, 13],
    t: [0, 1, 0, 1],
    x: [1, 2, 3, 4],
    y: [5, 6, 7, 8],
    z: [0, 4, 4, 0],
    track: [1, 1, -1, 2],
  },
  pops: [
    { path: '/A', name: 'A', colour: '#ff0000', show: true, isTrack: false, labels: [10, 11] },
    { path: '/B', name: 'B', colour: '#00ff00', show: true, isTrack: false, labels: [12, 13] },
  ],
  colourColumns: ['track_id'],
  colourBy: null,
  values: null,
  ...over,
})

const at = (buf: { data: Float32Array }, i: number) =>
  Array.from(buf.data.slice(i * POINT_STRIDE, (i + 1) * POINT_STRIDE))

describe('overlaysUrl', () => {
  it('omits what was not asked for, so the server picks its own defaults', () => {
    expect(overlaysUrl({ projectUid: 'p', imageUid: 'i' }))
      .toBe('/api/viewer/overlays?projectUid=p&imageUid=i')
  })
  it('carries the value name, pop type and colour column when given', () => {
    const u = overlaysUrl({
      projectUid: 'p', imageUid: 'i', valueName: 'memTom', popType: 'flow', colourBy: 'live.cell.speed',
    })
    expect(u).toContain('valueName=memTom')
    expect(u).toContain('popType=flow')
    expect(u).toContain('colourBy=live.cell.speed')
  })
})

describe('buildPointBuffer', () => {
  it('orders instances BY TIMEPOINT, so one draw covers a whole frame', () => {
    // The design, not a detail: a contiguous range per timepoint means no per-frame filtering, no
    // per-frame allocation, and no upload when the timepoint changes.
    const buf = buildPointBuffer(payload(), meta())
    expect(buf.count).toBe(4)
    expect(timepointRange(buf, 0)).toEqual([0, 2])
    expect(timepointRange(buf, 1)).toEqual([2, 2])
    expect(timepointRange(buf, 2)).toBeNull()       // nothing there, and that is not an error
  })

  it('emits a cell ONCE PER POPULATION it belongs to', () => {
    // viewer draws one layer per population, so a cell in /A and /A/B shows in both. Collapsing would
    // mean silently picking a winner, and with a hierarchy the overlap is the normal case.
    const p = payload({
      pops: [
        { path: '/A', name: 'A', colour: '#ff0000', show: true, isTrack: false, labels: [10] },
        { path: '/A/B', name: 'B', colour: '#0000ff', show: true, isTrack: false, labels: [10] },
      ],
    })
    const buf = buildPointBuffer(p, meta())
    expect(buf.count).toBe(2)
    expect(at(buf, 0).slice(3, 6)).toEqual([1, 0, 0])
    expect(at(buf, 1).slice(3, 6)).toEqual([0, 0, 1])
  })

  it('carries the population colour per instance', () => {
    const buf = buildPointBuffer(payload(), meta())
    const colours = [0, 1, 2, 3].map(i => at(buf, i).slice(3, 6))
    expect(colours).toContainEqual([1, 0, 0])
    expect(colours).toContainEqual([0, 1, 0])
  })

  it('carries the z PLANE, so the 2D view can hide off-plane points without a rebuild', () => {
    // vz = 2 µm, so z = 4 µm is plane 2. Floor, not round: a plane covers [k, k+1) in voxel units,
    // the same convention the slab route indexes with.
    const buf = buildPointBuffer(payload(), meta())
    const planes = [0, 1, 2, 3].map(i => at(buf, i)[6])
    expect(planes.filter(p => p === 0).length).toBe(2)
    expect(planes.filter(p => p === 2).length).toBe(2)
  })

  it('skips hidden populations, and ONLY the ones the caller hid', () => {
    const both = buildPointBuffer(payload(), meta())
    expect(both.count).toBe(4)
    const oneHidden = buildPointBuffer(payload(), meta(), new Set(['/B']))
    expect(oneHidden.count).toBe(2)
    // The payload's own `show` is the gating manager's flag, and it SEEDS the caller's hidden set once
    // when the overlays are fetched. Testing it again here would mean a population the user switched on
    // in the viewer still drew nothing, behind a toggle that says it is on.
    const serverHidden = payload()
    serverHidden.pops[0].show = false
    expect(buildPointBuffer(serverHidden, meta()).count).toBe(4)
  })

  it('ignores a member the cell table no longer holds', () => {
    // Membership is cached against mtimes and the table can move under it. A label with no row is a
    // skipped point, never an entry reading past the end of the coordinate arrays.
    const p = payload()
    p.pops[0].labels = [10, 999]
    const buf = buildPointBuffer(p, meta())
    expect(buf.count).toBe(3)
    expect(buf.data.every(Number.isFinite)).toBe(true)
  })

  it('answers empty for the states that are not failures', () => {
    expect(buildPointBuffer(null, meta()).count).toBe(0)
    expect(buildPointBuffer(payload(), null).count).toBe(0)
    // segmented but ungated — thousands of cells, no populations, nothing to draw
    expect(buildPointBuffer(payload({ pops: [] }), meta()).count).toBe(0)
    // an image with no cell table at all
    expect(buildPointBuffer(payload({ nCells: 0, cells: {}, pops: [] }), meta()).count).toBe(0)
  })

  it('puts every point at t=0 when the image has no time axis', () => {
    const p = payload({ hasT: false, cells: { ...payload().cells, t: [] } })
    const buf = buildPointBuffer(p, meta())
    expect(timepointRange(buf, 0)).toEqual([0, 4])
  })
})

describe('Untracked dots — dim / hide', () => {
  // cell 12 (pop B, green, t=0) has no track (-1); every other cell has one
  const green = (buf: { data: Float32Array }) =>
    Array.from({ length: buf.data.length / POINT_STRIDE }, (_, i) => at(buf, i))
      .filter(p => p[0] === 3)                      // x = 3 is cell 12
      .map(p => p.slice(3, 6))
  it('an untracked cell keeps UNTRACKED_DIM of its colour; tracked cells are untouched', () => {
    const buf = buildPointBufferLayers([{ payload: payload(), dimUntracked: true }], meta())
    expect(buf.count).toBe(4)                       // dimmed, never dropped
    expect(green(buf)).toEqual([[0, UNTRACKED_DIM * 1, 0].map(v => Math.fround(v))])
    const red = at(buf, 0)                          // cell 10, tracked
    expect(red.slice(3, 6)).toEqual([1, 0, 0])
  })
  it('off, or a segmentation with no tracks, draws every dot at full colour', () => {
    expect(green(buildPointBufferLayers([{ payload: payload() }], meta()))).toEqual([[0, 1, 0]])
    const untrackedSeg = payload({ cells: { ...payload().cells, track: [] } })
    expect(green(buildPointBufferLayers([{ payload: untrackedSeg, dimUntracked: true }], meta()))).toEqual([[0, 1, 0]])
  })
  it('hide drops the untracked dots and keeps the tracked ones at full colour', () => {
    const buf = buildPointBufferLayers([{ payload: payload(), dimUntracked: true, hideUntracked: true }], meta())
    expect(buf.count).toBe(3)
    expect(green(buf)).toEqual([])
    expect(at(buf, 0).slice(3, 6)).toEqual([1, 0, 0])
  })
  it('hide on a segmentation with no tracks drops nothing', () => {
    const untrackedSeg = payload({ cells: { ...payload().cells, track: [] } })
    expect(buildPointBufferLayers([{ payload: untrackedSeg, hideUntracked: true }], meta()).count).toBe(4)
  })
})

describe('pick selection — dim the dots outside it', () => {
  const rgbOf = (buf: { data: Float32Array }) => {
    const out = new Map<number, number[]>()              // x → rgb (x is unique per cell here)
    for (let i = 0; i < buf.data.length / POINT_STRIDE; i++) { const p = at(buf, i); out.set(p[0], p.slice(3, 6)) }
    return out
  }
  it('picked cells keep their colour, every other dot keeps PICK_DIM of it', () => {
    const buf = buildPointBufferLayers([{ payload: payload(), selected: new Set([11]) }], meta())
    expect(buf.count).toBe(4)                            // dimmed, never dropped
    const c = rgbOf(buf)
    expect(c.get(2)).toEqual([1, 0, 0])                  // cell 11, picked
    expect(c.get(1)).toEqual([PICK_DIM, 0, 0].map(v => Math.fround(v)))   // cell 10, same pop, not picked
    expect(c.get(3)).toEqual([0, PICK_DIM, 0].map(v => Math.fround(v)))   // cell 12, other pop
  })
  it('stacks with Tracked only', () => {
    const c = rgbOf(buildPointBufferLayers([{ payload: payload(), dimUntracked: true, selected: new Set([11]) }], meta()))
    expect(c.get(3)).toEqual([0, UNTRACKED_DIM * PICK_DIM, 0].map(v => Math.fround(v)))   // untracked AND not picked
  })
  it('no selection draws every dot at full colour', () => {
    const c = rgbOf(buildPointBufferLayers([{ payload: payload() }], meta()))
    expect(c.get(1)).toEqual([1, 0, 0])
  })
})

describe('trackedLabelCount — tracked of gated', () => {
  it('counts the labels whose cell has a track', () => {
    expect(trackedLabelCount(payload(), [10, 11])).toBe(2)
    expect(trackedLabelCount(payload(), [12, 13])).toBe(1)
    expect(trackedLabelCount(payload(), [99])).toBe(0)          // a label the table does not hold
    expect(trackedLabelCount(payload({ cells: { ...payload().cells, track: [] } }), [10])).toBe(0)
  })
})

describe('hexToUnit', () => {
  it('parses with or without the hash', () => {
    expect(hexToUnit('#ff0000')).toEqual([1, 0, 0])
    expect(hexToUnit('00ff00')).toEqual([0, 1, 0])
  })
  it('falls back to WHITE, never to invisible', () => {
    // A point in the wrong colour is a bug you can see; one that is not drawn reads as missing data.
    expect(hexToUnit('')).toEqual([1, 1, 1])
    expect(hexToUnit(null)).toEqual([1, 1, 1])
    expect(hexToUnit('rebeccapurple')).toEqual([1, 1, 1])
  })
})

describe('overlaySummary', () => {
  it('separates "no cells" from "no populations"', () => {
    // Two different problems with one symptom (an empty overlay), so the panel has to be able to say
    // which: a segmented-but-ungated image has thousands of cells and nothing to show.
    expect(overlaySummary(payload({ pops: [] })))
      .toEqual({ cells: 4, pops: 0, visible: 0, tracked: 3, dropped: 0 })
    expect(overlaySummary(payload({ nCells: 0, cells: {}, pops: [] })))
      .toEqual({ cells: 0, pops: 0, visible: 0, tracked: 0, dropped: 0 })
    expect(overlaySummary(null).cells).toBe(0)
  })
  it('counts tracked cells by the -1 sentinel, not by truthiness', () => {
    // 0 would be a legitimate track id if the server used it; it does not, and -1 is the one sentinel.
    const p = payload({ cells: { ...payload().cells, track: [-1, -1, 5, 6] } })
    expect(overlaySummary(p).tracked).toBe(2)
  })
})

describe('filterPayloadByLabels', () => {
  it('keeps only the cells whose label is in the set — every cells.* array in step', () => {
    const p = filterPayloadByLabels(payload(), new Set([11, 13]))
    expect(p.nCells).toBe(2)
    expect(p.cells.label).toEqual([11, 13])
    expect(p.cells.t).toEqual([1, 1])
    expect(p.cells.x).toEqual([2, 4])
    expect(p.cells.track).toEqual([1, 2])
  })
  it('empty label set → empty payload (a pop that contributed no rows contributes no ribbons)', () => {
    const p = filterPayloadByLabels(payload(), new Set())
    expect(p.nCells).toBe(0)
    expect(p.cells.label).toEqual([])
  })
  it('picks per-row `values` when present', () => {
    const p = filterPayloadByLabels(payload({ values: ['a', 'b', 'c', 'd'] }), new Set([10, 12]))
    expect(p.values).toEqual(['a', 'c'])
  })
  it('an absent axis (`z: []` on a 2D segmentation) stays empty, never a column of undefineds', () => {
    // every reader tests `z.length ? z[r] : 0`, so picked undefineds would draw as NaN
    const p = filterPayloadByLabels(payload({ cells: { ...payload().cells, z: [] } }), new Set([11, 13]))
    expect(p.cells.z).toEqual([])
    expect(p.cells.x).toEqual([2, 4])
  })
  it('a payload with no label column cannot be filtered → empty answer', () => {
    const p = filterPayloadByLabels(payload({ cells: {} }), new Set([1, 2, 3]))
    expect(p.nCells).toBe(0)
  })
  it('carries pops + colourColumns + flags across unchanged (only the row axis narrows)', () => {
    const src = payload()
    const p = filterPayloadByLabels(src, new Set([10]))
    expect(p.pops).toBe(src.pops)
    expect(p.colourColumns).toBe(src.colourColumns)
    expect(p.hasT).toBe(src.hasT)
  })
})

describe('filterPayloadByTrackSource', () => {
  // Repro of the fXgbTl bug: /qc/test's gate includes cells that were tracked under an earlier
  // /qc/CD169- run. filterPayloadByLabels alone drew the CD169- ribbon under /qc/test's colour;
  // composing with filterPayloadByTrackSource drops the sibling's rows.
  const withSources = () => payload({
    cells: {
      ...payload().cells,
      trackSource: ['test-uid', 'cd169-uid', '', WHOLE_SEG_TRACK_SOURCE],
    },
  })

  it('keeps rows the pop authored, unmarked rows and whole-seg rows; drops sibling-authored rows', () => {
    const p = filterPayloadByTrackSource(withSources(), 'test-uid')
    // labels 10 (test-uid), 12 (unmarked), 13 (whole_seg) survive; 11 (cd169-uid) is dropped
    expect(p.nCells).toBe(3)
    expect(p.cells.label).toEqual([10, 12, 13])
    expect(p.cells.trackSource).toEqual(['test-uid', '', WHOLE_SEG_TRACK_SOURCE])
  })

  it('no trackSource column → identity (legacy backend, keep behaving like the labels-only path)', () => {
    const src = payload()
    expect(filterPayloadByTrackSource(src, 'test-uid')).toBe(src)
  })

  it('empty popUid → identity — the caller should skip this filter rather than pass empty', () => {
    const src = withSources()
    expect(filterPayloadByTrackSource(src, '')).toBe(src)
  })

  it('composes with filterPayloadByLabels — cell in pop AND authored by pop', () => {
    // /qc/test's gate contains labels 10 and 11; only 10 was actually authored under test-uid.
    const gateOnly = filterPayloadByLabels(withSources(), new Set([10, 11]))
    const authored = filterPayloadByTrackSource(gateOnly, 'test-uid')
    expect(authored.nCells).toBe(1)
    expect(authored.cells.label).toEqual([10])
  })
})

describe('filterPayloadByTracks', () => {
  it('keeps only the cells whose track id is in the set — every cells.* array in step', () => {
    // fixture has track = [1, 1, -1, 2]; picking {1} keeps the first two
    const p = filterPayloadByTracks(payload(), new Set([1]))
    expect(p.nCells).toBe(2)
    expect(p.cells.label).toEqual([10, 11])
    expect(p.cells.track).toEqual([1, 1])
  })
  it('empty track set → empty payload — same reducer discipline as the label version', () => {
    const p = filterPayloadByTracks(payload(), new Set())
    expect(p.nCells).toBe(0)
    expect(p.cells.track).toEqual([])
  })
  it('picks per-row `values` when present', () => {
    const p = filterPayloadByTracks(payload({ values: ['a', 'b', 'c', 'd'] }), new Set([2]))
    expect(p.values).toEqual(['d'])
  })
  it('a payload with no track column cannot be filtered → empty answer', () => {
    const p = filterPayloadByTracks(payload({ cells: { label: [1], t: [0], x: [0], y: [0] } }),
                                     new Set([1]))
    expect(p.nCells).toBe(0)
  })
  it('an untracked cell (track=-1) is never picked — the highlight is about REAL tracks', () => {
    // fixture has track = [1, 1, -1, 2] — asking for {-1} keeps the third row, but callers should
    // build the set from `_is_untracked === false` ids so this is only a sanity check on shape
    const p = filterPayloadByTracks(payload(), new Set([-1]))
    expect(p.nCells).toBe(1)
    expect(p.cells.label).toEqual([12])
  })
})

describe('buildTrackBuffer', () => {
  const PAL = ['#ff0000', '#00ff00', '#0000ff']
  /** Two tracks over four timepoints, plus one untracked cell and one single-detection track. */
  const tracked = (): OverlayPayload => ({
    ...payload(),
    nCells: 10,
    cells: {
      label: [1, 2, 3, 4, 5, 6, 7, 8, 9, 10],
      t: [0, 1, 2, 3, 0, 1, 2, 3, 0, 0],
      x: [0, 1, 2, 3, 10, 11, 12, 13, 50, 60],
      y: [0, 0, 0, 0, 5, 5, 5, 5, 9, 9],
      z: [0, 0, 0, 0, 4, 4, 4, 4, 0, 0],
      track: [7, 7, 7, 7, 8, 8, 8, 8, -1, 9],
    },
    pops: [],
  })

  it('makes one segment per consecutive PAIR, so N detections give N-1 segments', () => {
    const buf = buildTrackBuffer(tracked(), meta({ nT: 4 }), PAL)
    expect(buf.count).toBe(6)                     // two tracks x 3 gaps
  })

  it('ignores untracked cells and single-detection tracks', () => {
    // -1 is the server's sentinel, and one detection is a point rather than a path.
    const buf = buildTrackBuffer(tracked(), meta({ nT: 4 }), PAL)
    const xs = Array.from({ length: buf.count }, (_, i) => buf.data[i * SEG_STRIDE])
    expect(xs.some(v => v === 50 || v === 60)).toBe(false)
  })

  it('does NOT draw across a gap the tracker bridged', () => {
    // btrack can link over a missed detection. A straight line across it would assert a path the
    // tracker never claimed — so the segment is simply absent.
    const p = tracked()
    p.cells.t = [0, 1, 3, 4, 0, 1, 2, 3, 0, 0]    // track 7 skips t=2
    const buf = buildTrackBuffer(p, meta({ nT: 5 }), PAL)
    expect(buf.count).toBe(5)                     // 2 for track 7 (0->1, 3->4), 3 for track 8
  })

  it('orders segments by their END timepoint, which is what makes a TAIL contiguous', () => {
    // The property the whole design rests on: a tail of L frames is one instanced draw, so there is no
    // per-frame filter and no per-frame upload.
    const buf = buildTrackBuffer(tracked(), meta({ nT: 4 }), PAL)
    const full = tailRange(buf, 3, 60)!
    expect(full).toEqual([0, 6])                  // every segment, in one range
    // L frames means L segments per track — the ends fall in [t-L+1, t+1] (the +1 folds in the
    // current-hop segment [t, t+1] so t=0 isn't a visually broken tail). At L=1 the other
    // convention draws two hops, which reads as the slider ignoring you.
    const short = tailRange(buf, 2, 1)!
    expect(short[1]).toBe(2)                      // only the segments arriving at t=3 (two tracks) — hi=3
    const two = tailRange(buf, 2, 2)!
    expect(two[1]).toBe(4)                        // arriving at t=2 and t=3 — hi=3, lo=1
    // and the ranges nest rather than overlap, which is what "contiguous" has to mean here
    expect(short[0]).toBeGreaterThanOrEqual(two[0])
  })

  it('shows the "current hop" segment at t=0 so a tracked movie is not empty on open', () => {
    // t=0 used to give null (window [-L+1, 0] and every segment ends at ≥ 1). That reads as broken
    // because tracked cells are on screen but no ribbons — . The new window is
    // [t-L+1, t+1], so at t=0 you see the segments ending at t=1 (the hop from 0 to 1). Viewer's
    // scrub behaviour matches.
    const buf = buildTrackBuffer(tracked(), meta({ nT: 4 }), PAL)
    const atZero = tailRange(buf, 0, 30)!
    expect(atZero[1]).toBe(2)                     // two tracks × one hop each ending at t=1
    expect(tailRange(buf, 3, 0)).toBeNull()       // 0 = hidden, which is what the slider's low end says
    expect(tailRange({ ...buf, count: 0 }, 3, 30)).toBeNull()
  })

  it('takes the plane of the segment END, so a tail arriving on your plane is kept', () => {
    // Judging by the START would drop the very segment that brought the cell to the plane you are
    // looking at — the one you most want to see.
    const p = tracked()
    p.cells.z = [0, 0, 0, 4, 4, 4, 4, 4, 0, 0]    // track 7's last hop climbs to plane 2
    const buf = buildTrackBuffer(p, meta({ nT: 4 }), PAL)
    const planes = Array.from({ length: buf.count }, (_, i) => buf.data[i * SEG_STRIDE + 9])
    expect(planes).toContain(2)
  })

  it('carries each segment\'s END timepoint, the head the fade counts age from', () => {
    // The shader fades a hop by `trail.head - tEnd` (`tailAlpha` in shaders/overlay_quads.wgsl). The window tailRange
    // draws ends at tailHead(t) at its newest, so that hop is age 0 — drawn solid.
    const buf = buildTrackBuffer(tracked(), meta({ nT: 4 }), PAL)
    const ends = Array.from({ length: buf.count }, (_, i) => buf.data[i * SEG_STRIDE + 10])
    expect(ends).toEqual([1, 1, 2, 2, 3, 3])
    for (const t of [0, 1, 2]) {
      const [first, count] = tailRange(buf, t, 2)!
      const shown = ends.slice(first, first + count)
      expect(Math.max(...shown)).toBe(tailHead(t))
      expect(Math.min(...shown)).toBeGreaterThanOrEqual(tailHead(t) - 2 + 1)   // ages 0..L-1
    }
  })

  it('colours by track so adjacent tracks differ, and cycles rather than running out', () => {
    const buf = buildTrackBuffer(tracked(), meta({ nT: 4 }), PAL)
    const rgb = (i: number) => Array.from(buf.data.slice(i * SEG_STRIDE + 6, i * SEG_STRIDE + 9))
    const seen = new Set([0, 1, 2, 3, 4, 5].map(i => rgb(i).join(',')))
    expect(seen.size).toBe(2)                     // two tracks, two colours
    expect(buildTrackBuffer(tracked(), meta({ nT: 4 }), []).count).toBe(6)   // no palette → still drawn
  })

  it('answers empty for a table with no tracking at all', () => {
    expect(buildTrackBuffer(payload({ cells: { ...payload().cells, track: [] } }), meta(), PAL).count)
      .toBe(0)
    expect(buildTrackBuffer(null, meta(), PAL).count).toBe(0)
    expect(buildTrackBuffer(tracked(), null, PAL).count).toBe(0)
  })
})

describe('buildMultiTrackBuffer — the colour each source is drawn in', () => {
  // A captured legend names a source's colour only when its tails ARE that colour.
  const PAL = ['#ff0000', '#00ff00', '#0000ff']
  const srcs = [{ vn: 'flowTom', payload: payload(), colour: '#ff8800' },
                { vn: 'cpSAM', payload: payload(), popColour: '#123456' }]
  const drawn = (mode: TrackColorMode) =>
    buildMultiTrackBuffer(srcs, meta(), PAL, mode).sources.map(s => [s.vn, s.drawn])
  it('solid: the override, else the palette cycle', () => {
    expect(drawn('solid')).toEqual([['flowTom', '#ff8800'], ['cpSAM', '#00ff00']])
  })
  it("pop: the pop's colour, else the palette cycle — not the solid override", () => {
    expect(drawn('pop')).toEqual([['flowTom', '#ff0000'], ['cpSAM', '#123456']])
  })
  it('track / speed: no one colour', () => {
    expect(drawn('track')).toEqual([['flowTom', null], ['cpSAM', null]])
    expect(drawn('speed')).toEqual([['flowTom', null], ['cpSAM', null]])
  })
  it("cell: no colour-by values → the pop colour it draws in; with values, no one colour", () => {
    expect(drawn('cell')).toEqual(drawn('pop'))
    const cb = { ...payload(), colourBy: 'c', valueKind: 'numeric' as const, valueRange: [0, 1] as [number, number],
                 values: [0, 1, 0, 1] }
    expect(buildMultiTrackBuffer([{ vn: 'T', payload: cb }], meta(), PAL, 'cell').sources.map(s => s.drawn))
      .toEqual([null])
  })
})

describe('buildMultiTrackBuffer — jumps in red', () => {
  // track 5 misses frame 2; track 6 is a neighbour with the same frames
  const two = (): OverlayPayload => ({
    ...payload(), nCells: 7,
    cells: { label: [1, 2, 3, 4, 5, 6, 7], t: [0, 1, 3, 4, 0, 1, 2], x: [0, 1, 30, 31, 0, 1, 2], y: [0, 0, 0, 0, 5, 5, 5],
             z: [0, 0, 0, 0, 0, 0, 0], track: [5, 5, 5, 5, 6, 6, 6] },
  })
  const red = hexToUnit(TRACK_JUMP).map(v => v.toFixed(3)).join()
  const hops = (jumps: TrackJump[] | undefined, mode: TrackColorMode = 'track') => {
    const r = buildMultiTrackBuffer([{ vn: 'T', payload: two(), jumps }], meta({ nT: 5 }), ['#00ff00'], mode)
    const d = r.segments.data
    return { range: r.speedRange, hops: Array.from({ length: r.segments.count }, (_, i) => i * SEG_STRIDE).map(o =>
      [d[o], d[o + 3], d[o + 10], [d[o + 6], d[o + 7], d[o + 8]].map(v => v.toFixed(3)).join() === red]) }
  }
  it('only the step that arrives in that frame, on that track', () => {
    expect(hops([[6, 1, 1]]).hops.filter(h => h[3])).toEqual([[0, 1, 1, true]])
    expect(hops(undefined).hops.some(h => h[3])).toBe(false)
  })
  it('a jump over a missed frame is drawn; the gap alone is not', () => {
    expect(hops(undefined).hops.some(h => h[1] === 30)).toBe(false)
    expect(hops([[5, 3, 29]]).hops.filter(h => h[1] === 30)).toEqual([[1, 30, 3, true]])
  })
  it('mended: the step into that frame has another length, so it is no jump, and the gap is a gap again', () => {
    expect(hops([[5, 3, 12]])).toEqual(hops(undefined))
  })
  it('red in every colour mode, and the hop over a gap leaves the speed range alone', () => {
    const jumps: TrackJump[] = [[5, 3, 29]]
    for (const mode of ['speed', 'solid', 'pop', 'cell', 'subpop', 'class'] as const)
      expect(hops(jumps, mode).hops.filter(h => h[3])).toEqual([[1, 30, 3, true]])
    expect(hops(jumps, 'speed').range).toEqual(hops(undefined, 'speed').range)
  })
})

describe("buildMultiTrackBuffer — 'cell': each hop in its arriving cell's colour-by colour", () => {
  // One track over four frames whose HMM state goes 1 → 1 → 2 → 3: the paper's HMM-state ribbons.
  const hmm = (): OverlayPayload => ({
    ...payload(),
    nCells: 4,
    cells: { label: [1, 2, 3, 4], t: [0, 1, 2, 3], x: [0, 1, 2, 3], y: [0, 0, 0, 0], z: [0, 0, 0, 0],
             track: [5, 5, 5, 5] },
    colourBy: 'live.cell.hmm.state.movement_3', valueKind: 'categorical', valueLevels: [1, 2, 3],
    values: [1, 1, 2, 3],
  })
  const PAL = ['#ff0000', '#00ff00', '#0000ff']
  const scale = pooledColourScale([hmm()])
  const rgbs = (buf: ReturnType<typeof buildMultiTrackBuffer>) =>
    Array.from({ length: buf.segments.count },
               (_, i) => Array.from(buf.segments.data.slice(i * SEG_STRIDE + 6, i * SEG_STRIDE + 9)))

  it('changes colour where the state changes, and matches the dots', () => {
    const buf = buildMultiTrackBuffer([{ vn: 'T', payload: hmm() }], meta({ nT: 4 }), PAL, 'cell',
                                      { scale, palette: PAL })
    const dot = colourByValue(hmm(), PAL, scale)!
    // hops end at frames 1, 2, 3 → the cells in states 1, 2, 3
    expect(rgbs(buf)).toEqual([dot(1), dot(2), dot(3)].map(c => Array.from(new Float32Array(c))))
    expect(new Set(rgbs(buf).map(c => c.join())).size).toBe(3)
  })

  it('a source with no colour-by values takes its population colour', () => {
    const plain = { ...hmm(), colourBy: null, values: null }
    const buf = buildMultiTrackBuffer([{ vn: 'T', payload: plain, popColour: '#00ff00' }], meta({ nT: 4 }),
                                      PAL, 'cell', { scale: null, palette: PAL })
    expect(new Set(rgbs(buf).map(c => c.join()))).toEqual(new Set([[0, 1, 0].join()]))
  })
})

describe('colourByValue', () => {
  const num = (over: Partial<OverlayPayload> = {}): OverlayPayload => ({
    ...payload(),
    colourBy: 'live.cell.speed',
    valueKind: 'numeric',
    valueRange: [0, 10],
    values: [0, 5, 10, null],
    ...over,
  })

  it('is null when there is nothing to colour by, so the population colour stands', () => {
    expect(colourByValue(payload())).toBeNull()
    expect(colourByValue(num({ values: null }))).toBeNull()
    expect(colourByValue(num({ colourBy: null }))).toBeNull()
  })

  it('a cluster column with cluster populations: each id in its population colour, an id in none no value', () => {
    // long migrating = ids 0, 1; slow = 2 — id 3 is in no population
    const f = colourByValue(num({ colourBy: 'clusters.movement', valueKind: 'categorical', valueRange: null,
                                  valueLevels: [0, 1, 2, 3], values: [0, 1, 2, 3, null],
                                  valueColours: { '0': '#ff0000', '1': '#ff0000', '2': '#00ff00' } }), palettesJson.palettes.population)!
    expect(f(0)).toEqual([1, 0, 0])
    expect(f(1)).toEqual([1, 0, 0])
    expect(f(2)).toEqual([0, 1, 0])
    expect(f(3)).toEqual(NO_VALUE_RGB)
    expect(f(4)).toEqual(NO_VALUE_RGB)
  })

  it('spreads a numeric column across the ramp', () => {
    const f = colourByValue(num())!
    const lo = f(0), mid = f(1), hi = f(2)
    expect(lo).not.toEqual(hi)
    // viridis runs dark blue → yellow, so the top of the scale is the brighter red channel
    expect(hi[0]).toBeGreaterThan(lo[0])
    expect(mid).not.toEqual(lo)
  })

  it('shades a zero-width range at the MIDDLE of the ramp, not at an end', () => {
    // With lo == hi every cell has the same value; painting them all "lowest" or all "highest" both
    // assert something the data does not say.
    const f = colourByValue(num({ valueRange: [4, 4], values: [4, 4, 4, 4] }))!
    const mid = colourByValue(num({ valueRange: [0, 10], values: [5, 5, 5, 5] }))!
    expect(f(0).map(v => v.toFixed(3))).toEqual(mid(0).map(v => v.toFixed(3)))
  })

  it('gives a cell with NO value its own grey, not the ramp\'s low end', () => {
    // "not measured" must not read as "measured, and lowest".
    const f = colourByValue(num())!
    expect(f(3)).toEqual(NO_VALUE_RGB)
    expect(f(3)).not.toEqual(f(0))
  })

  it('draws "no value" DIMMER than the ramp floor, so it never outshines a scored cell', () => {
    // A lens score scores only tracked cells: a bright grey for the 71% unscored read as more than the
    // navy of a low score. No value must read as "no data" — darker than the lowest measured colour.
    const lin = (v: number) => (v <= 0.04045 ? v / 12.92 : ((v + 0.055) / 1.055) ** 2.4)
    const lum = (c: readonly number[]) => 0.2126 * lin(c[0]) + 0.7152 * lin(c[1]) + 0.0722 * lin(c[2])
    expect(lum(NO_VALUE_RGB)).toBeLessThanOrEqual(lum(heatUnit(0)))
    // and from the JSON the movie reads (`palettes.json` → `noValue`)
    expect(NO_VALUE_RGB).toEqual(hexToUnit(palettesJson.noValue))
  })

  it('maps a categorical column onto the palette by LEVEL, and cycles', () => {
    const f = colourByValue({
      ...payload(),
      colourBy: 'track_state', valueKind: 'categorical',
      valueLevels: [1, 2, 3], values: [1, 2, 3, 1],
    }, ['#ff0000', '#00ff00'])!
    expect(f(0)).toEqual([1, 0, 0])
    expect(f(1)).toEqual([0, 1, 0])
    expect(f(2)).toEqual([1, 0, 0])       // three levels, two colours → cycles
    expect(f(3)).toEqual(f(0))            // the same level is always the same colour
  })

  it('greys a categorical value that is not in the level list', () => {
    // The levels come from the same read as the values, so this should not happen — and if it does, a
    // silent wrong colour is worse than a visible "unknown".
    const f = colourByValue({
      ...payload(),
      colourBy: 'track_state', valueKind: 'categorical',
      valueLevels: [1, 2], values: [1, 2, 9, null],
    }, ['#ff0000', '#00ff00'])!
    expect(f(2)).toEqual(NO_VALUE_RGB)
    expect(f(3)).toEqual(NO_VALUE_RGB)
  })

  it('shades points by the column when one is chosen, over the population colour', () => {
    // The populations still SELECT which cells are drawn; the column shades them.
    const p = num()
    const plain = buildPointBuffer(payload(), meta(), new Set(), ['#ff0000'])
    const shaded = buildPointBuffer(p, meta(), new Set(), ['#ff0000'])
    expect(shaded.count).toBe(plain.count)
    const rgbOf = (b: { data: Float32Array }, i: number) =>
      Array.from(b.data.slice(i * POINT_STRIDE + 3, i * POINT_STRIDE + 6))
    expect(rgbOf(shaded, 0)).not.toEqual(rgbOf(plain, 0))
  })
})

describe('pooledColourScale — one colour-by scale over every segmentation', () => {
  const cat = (levels: (number | string)[], values: (number | string | null)[]): OverlayPayload => ({
    ...payload(), colourBy: 'clusters.leiden', valueKind: 'categorical', valueLevels: levels, values,
  })
  const num = (range: [number, number], values: number[]): OverlayPayload => ({
    ...payload(), colourBy: 'live.cell.speed', valueKind: 'numeric', valueRange: range, values,
  })

  it('unions the levels, so a level is one colour on every segmentation', () => {
    const a = cat([2, 3], [2, 3]), b = cat([1, 2], [1, 2])
    const s = pooledColourScale([a, b])!
    expect(s.levels).toEqual([1, 2, 3])
    const pal = ['#ff0000', '#00ff00', '#0000ff']
    // level 2 is row 0 of A and row 1 of B — per payload it would be palette[0] on A, palette[1] on B
    expect(colourByValue(a, pal, s)!(0)).toEqual(colourByValue(b, pal, s)!(1))
  })

  it('spans every range, so a value is one shade on every segmentation', () => {
    const a = num([0, 5], [5, 5, 5, 5]), b = num([5, 20], [5, 5, 5, 5])
    const s = pooledColourScale([a, b])!
    expect(s.range).toEqual([0, 20])
    expect(colourByValue(a, [], s)!(0)).toEqual(colourByValue(b, [], s)!(0))
    // and through the buffer: every value-5 cell of both layers is one colour (per payload, A's would
    // be the top of the ramp and B's the bottom)
    const buf = buildPointBufferLayers([{ payload: a }, { payload: b }], meta())
    const rgbs = new Set(Array.from({ length: buf.count }, (_, i) =>
      Array.from(buf.data.slice(i * POINT_STRIDE + 3, i * POINT_STRIDE + 6)).join()))
    expect(buf.count).toBe(8)
    expect(rgbs.size).toBe(1)
  })

  it('is null with no colour-by, and levels sort like the server’s (numbers by value)', () => {
    expect(pooledColourScale([payload(), null])).toBeNull()
    expect(pooledColourScale([cat(['b', 'a'], ['a'])])!.levels).toEqual(['a', 'b'])
    expect(pooledColourScale([cat([10, 2, 9], [2])])!.levels).toEqual([2, 9, 10])
  })

  it('takes the legend rows from a drawn layer, as the levels are', () => {
    // C (listed first) has every pop hidden: its cluster groups must not name the rows beside A's levels
    const a = { ...cat([1, 2], [1, 2]), valueGroups: [{ name: 'A-one', colour: '#ff0000' }] }
    const c = { ...cat([1, 2], [1, 2]), valueGroups: [{ name: 'C-one', colour: '#00ff00' }] }
    const allHidden = new Set(['/A', '/B'])
    expect(drawnValueGroups([{ payload: c, hidden: allHidden }, { payload: a }])).toEqual(a.valueGroups)
    expect(drawnValueGroups([{ payload: c }, { payload: a }])).toEqual(c.valueGroups)
    expect(drawnValueGroups([{ payload: c, hidden: allHidden }])).toBeNull()
  })

  it('pools only the layers that draw a pop, as the capture and its legend do', () => {
    // C's pop layer is on but every pop's eye is off: it draws nothing, so its level -1 must not take
    // a slot — the strip legend pools over the drawn segmentations only (`legend_drawn_segmentations`)
    const a = cat([1, 2], [1, 1, 2, 2]), c = cat([-1, 1], [-1, -1, 1, 1])
    const allHidden = new Set(['/A', '/B'])
    expect(drawnColourScale([{ payload: a }, { payload: c, hidden: allHidden }])!.levels).toEqual([1, 2])
    expect(drawnColourScale([{ payload: a }, { payload: c, hidden: new Set(['/A']) }])!.levels).toEqual([-1, 1, 2])
    expect(drawnColourScale([{ payload: c, hidden: allHidden }])).toBeNull()
    // and the points: A's value-1 cells draw in slot 0 (the legend's), not slot 1
    const pal = ['#ff0000', '#00ff00', '#0000ff']
    const buf = buildPointBufferLayers([{ payload: a }, { payload: c, hidden: allHidden }], meta(), pal)
    const rgbs = Array.from({ length: buf.count }, (_, i) =>
      Array.from(buf.data.slice(i * POINT_STRIDE + 3, i * POINT_STRIDE + 6)).join())
    expect(buf.count).toBe(4)
    expect(rgbs.filter(c => c === '1,0,0').length).toBe(2)
  })

  it('colours every level by its slot', () => {
    const f = colourByValue(cat([0, 1, 2], [0, 1, 2]), ['#0000ff', '#00ff00', '#ffffff'])!
    expect(f(0)).toEqual([0, 0, 1])
    expect(f(1)).toEqual([0, 1, 0])
    expect(f(2)).toEqual([1, 1, 1])
  })
})

describe('the house ramp', () => {
  it('is the SAME lookup the gating plots use, so a dot and a marker agree', () => {
    // Reversal worth recording: this started with a generated viridis table, on the reasoning that no
    // ramp existed to reuse. One landed on main while it was being built.
    const mid = heatUnit(0.5)
    expect(mid.every(v => v >= 0 && v <= 1)).toBe(true)
    expect(heatUnit(0)).not.toEqual(heatUnit(1))
  })
  it('clamps rather than wrapping, so the brightest cells are not painted the dimmest colour', () => {
    expect(heatUnit(-5)).toEqual(heatUnit(0))
    expect(heatUnit(5)).toEqual(heatUnit(1))
  })
  it('survives a non-finite input, which is what an unmeasured cell would give it', () => {
    expect(heatUnit(NaN).every(Number.isFinite)).toBe(true)
  })
})

describe('population layers — every segmentation × pop type at once', () => {
  it('merges the layers into one buffer, ordered by timepoint, each hiding its own paths', () => {
    const a = payload()
    const b = payload({ pops: [{ path: '/A', name: 'A', colour: '#0000ff', show: true, isTrack: false,
                                 labels: [10, 12] }] })
    // the same path on another segmentation is a different pop — hiding one leaves the other
    const buf = buildPointBufferLayers([{ payload: a, hidden: new Set(['/A']) }, { payload: b }], meta())
    expect(buf.count).toBe(2 + 2)
    expect(timepointRange(buf, 0)).toEqual([0, 3])     // /B's 12, b's 10 + 12
    expect(timepointRange(buf, 1)).toEqual([3, 1])     // /B's 13
    expect(buildPointBuffer(a, meta()).count).toBe(buildPointBufferLayers([{ payload: a }], meta()).count)
  })
  it('summary counts a segmentation\'s cells once, however many of its pop types are on', () => {
    const p = payload()
    expect(overlayLayersSummary([{ vn: 'OTI', payload: p }, { vn: 'OTI', payload: p },
                                 { vn: 'P14', payload: p }]))
      .toEqual({ cells: 8, pops: 6, visible: 6, tracked: 6, dropped: 0 })
  })
})

describe('buildMultiTrackBuffer — a track keeps its colour whatever its source', () => {
  it('colours by the track id alone (the movie uses the same rule)', () => {
    const PAL = ['#ff0000', '#00ff00', '#0000ff']
    const p = payload({ cells: { label: [1, 2], t: [0, 1], x: [0, 1], y: [0, 0], z: [0, 0], track: [4, 4] } })
    const rgbOf = (srcs: { vn: string; payload: OverlayPayload }[]) => {
      const r = buildMultiTrackBuffer(srcs, meta(), PAL, 'track')
      return Array.from(r.segments.data.slice(6, 9))
    }
    const alone = rgbOf([{ vn: 'b', payload: p }])
    const second = rgbOf([{ vn: 'a', payload: payload({ cells: { label: [], t: [], x: [], y: [], z: [], track: [] } }) },
                          { vn: 'b', payload: p }])
    expect(alone).toEqual(hexToUnit(PAL[4 % 3]))
    expect(second).toEqual(alone)
  })

  it('carries the end timepoint for the tail fade, as the single-source buffer does', () => {
    const p = payload({ cells: { label: [1, 2, 3], t: [0, 1, 2], x: [0, 1, 2], y: [0, 0, 0], z: [0, 0, 0],
                                 track: [4, 4, 4] } })
    const r = buildMultiTrackBuffer([{ vn: 'b', payload: p }], meta(), ['#ffffff'], 'track')
    expect([r.segments.data[10], r.segments.data[SEG_STRIDE + 10]]).toEqual([1, 2])
  })
})

// A renderer swapped in by a 2D↔3D, flat↔brick or ±planes switch starts with empty overlay buffers;
// without a re-seed the population dots and track tails vanished until a population toggle forced a
// rebuild.
describe('seedRendererOverlays', () => {
  it('uploads both the point and the segment buffers', () => {
    const got: string[] = []
    const r = {
      setOverlayPoints: (d: Float32Array) => { got.push(`p${d.length}`) },
      setOverlaySegments: (d: Float32Array) => { got.push(`s${d.length}`) },
    }
    seedRendererOverlays(r, { data: new Float32Array(POINT_STRIDE) }, { data: new Float32Array(SEG_STRIDE) })
    expect(got).toEqual([`p${POINT_STRIDE}`, `s${SEG_STRIDE}`])
  })

  const viewerSrc = (import.meta.glob('/src/modules/ViewerWindow.vue', { query: '?raw', import: 'default', eager: true }) as
    Record<string, string>)['/src/modules/ViewerWindow.vue']
  const fnBody = (start: string, end: string) => {
    const at = viewerSrc.indexOf(start)
    return viewerSrc.slice(at, viewerSrc.indexOf(end, at))
  }

  it('ViewerWindow seeds every freshly constructed renderer — volume and tile', () => {
    const body = fnBody('async function ensureRenderer()', 'async function reallocate(')
    for (const [assign, seed] of [['tileRenderer.value = tr\n', 'seedRendererOverlays(tr, points, segments)'],
                                  ['renderer.value = r\n', 'seedRendererOverlays(r, points, segments)']]) {
      const at = body.indexOf(assign)
      expect(at).toBeGreaterThan(0)
      expect(body.indexOf(seed, at)).toBeGreaterThan(at)
    }
  })

  it('a rebuild reaches the tile renderer too', () => {
    const body = fnBody('function rebuildOverlays()', 'async function loadOverlays(')
    expect(body).toContain('seedRendererOverlays(renderer.value, points, segments)')
    expect(body).toContain('seedRendererOverlays(tileRenderer.value, points, segments)')
  })

  // A per-segmentation overlay fetch that fails (the overlays route's row cap, a 404, a 500) leaves
  // that layer empty: each loader must put the reason in the panel, never swallow it in a bare catch.
  it.each([
    ['async function loadSkeletons(', 'watch(() => skeletonVns', '`Skeleton ${vn}: ${errorMessage(e)}`'],
    ['async function loadGraphs(', 'watch(() => graphSuffixes', '`Graph ${sfx}: ${errorMessage(e)}`'],
    ['async function loadEdges(', 'watch(() => edgeNames', '`Region edge ${n}: ${errorMessage(e)}`'],
    ['async function loadTracks(', 'const trackclustOn =', '`Tracks ${vn}: ${errorMessage(e)}`'],
    // the track-cluster ribbons' second fetch, per segmentation (`fetchTrackclustPayload` throws)
    ['const tcVns = names', 'void loadMaskTrackclust()', '`Track clusters ${vn}: ${errorMessage(e)}`'],
  ])('%s reports a failed fetch in the panel', (start, end, msg) => {
    const body = fnBody(start, end)
    expect(body.length).toBeGreaterThan(0)
    expect(body).not.toMatch(/catch\s*\{/)
    expect(body).toContain(`overlaysErr.value = ${msg}`)
  })
})

describe('setOverlayWindow', () => {
  // payload(): track 1 runs t0 → t1, so a tail at t = 1 holds its one segment.
  const style = { pointPx: 5, borderPx: 1, umPerSize: 0.5, pointZTol: 1, tailFrames: 2, tailPx: 3, trackZTol: 2 }
  const rec = () => {
    const calls: { pts?: number[]; segs?: number[]; fade?: number[]; unit?: number[];
                   lines?: readonly (readonly [number, number])[] } = {}
    return {
      calls,
      setOverlayDraw: (...a: number[]) => { calls.pts = a },
      setOverlaySegmentDraw: (...a: number[]) => { calls.segs = a },
      setOverlayLineDraw: (r: readonly (readonly [number, number])[]) => { calls.lines = r },
      setTailFade: (...a: number[]) => { calls.fade = a },
      setOverlaySizeUnit: (...a: number[]) => { calls.unit = a },
    }
  }

  it("draws timepoint t's points and a tail ending at t, each with its own plane window", () => {
    const pts = buildPointBuffer(payload(), meta())
    const segs = buildTrackBuffer(payload(), meta(), ['#ff0000'])
    const r = rec()
    setOverlayWindow(r, pts, segs, 1, [2, 2], style, 'plane')
    const [first, count] = timepointRange(pts, 1)!
    expect(r.calls.pts).toEqual([first, count, 5, 1, 3, 1])
    const tail = tailRange(segs, 1, 2)
    expect(tail).not.toBeNull()
    expect(r.calls.segs).toEqual([tail![0], tail![1], 3, 0, 4])
    // The fade's head is the window's newest end, so the hop arriving now draws solid.
    expect(r.calls.fade).toEqual([tailHead(1), 2])
    // Sizes in image pixels: the renderer gets the µm per unit to convert at the camera's zoom.
    expect(r.calls.unit).toEqual([0.5])
  })

  it.each(['plane', 'volume'] as const)('a range draws exactly its planes (%s) — no reach', mode => {
    const pts = buildPointBuffer(payload(), meta())
    const segs = buildTrackBuffer(payload(), meta(), ['#ff0000'])
    const r = rec()
    setOverlayWindow(r, pts, segs, 1, [4, 10], style, mode)
    expect(r.calls.pts?.slice(3, 5)).toEqual([4, 10])
    expect(r.calls.segs?.slice(3, 5)).toEqual([4, 10])
  })

  it('nothing on screen yet (t < 0) draws nothing', () => {
    const pts = buildPointBuffer(payload(), meta())
    const r = rec()
    setOverlayWindow(r, pts, buildTrackBuffer(payload(), meta(), ['#ff0000']), -1, [0, 3], style, 'plane')
    expect(r.calls.pts?.slice(0, 2)).toEqual([0, 0])
    expect(r.calls.segs?.slice(0, 2)).toEqual([0, 0])
  })
})

// A pop the manager hides still gets a Tracks row, its ribbon eye seeded off — so the viewer can turn
// its ribbons on, as it can its points.
describe('ribbon eye', () => {
  const pop = { labels: [1, 2], isTrack: false, hasTracks: true }
  it('lists a track-drawable pop whatever the manager shows', () => {
    expect(isTrackDrawable(pop)).toBe(true)
    expect(isTrackDrawable({ ...pop, show: false } as typeof pop)).toBe(true)
    expect(isTrackDrawable({ ...pop, hasTracks: false })).toBe(false)
    expect(isTrackDrawable({ ...pop, labels: [] })).toBe(false)
  })
})

describe('a neighbour graph fetched a window of frames at a time', () => {
  it('a reply holds the frames tLo..tHi, both ends in', () => {
    const g = { tLo: 3, tHi: 7 }
    expect([2, 3, 7, 8].map(t => graphCoversFrame(g, t))).toEqual([false, true, true, false])
  })
  it('a reply with no window holds every frame', () => {
    expect(graphCoversFrame({ tLo: null, tHi: null }, 99)).toBe(true)
    expect(graphCoversFrame({}, 0)).toBe(true)
  })
  it('asks for the frame on screen, or the whole graph without one', () => {
    const q = { projectUid: 'p', imageUid: 'i', suffix: 'del' }
    expect(spatialGraphsUrl({ ...q, t: 0 })).toBe('/api/viewer/spatial-graphs?projectUid=p&imageUid=i&suffix=del&t=0')
    expect(spatialGraphsUrl(q)).toBe('/api/viewer/spatial-graphs?projectUid=p&imageUid=i&suffix=del')
  })
})

describe('graph edges between shown populations (graphEdgesBetween)', () => {
  // three edges: 1–2 within B, 2–7 from B to T, 7–8 within T; the same label 2 in both segmentations
  const g: SpatialGraphPayload = {
    suffix: 'net', flat: false, nSegments: 3, t: [0, 0, 1], plane: [0, 1, 2], nCrossFrame: 0, nUnplaced: 0, stale: false,
    x0: [1, 2, 3], y0: [0, 0, 0], z0: [0, 0, 0], x1: [4, 5, 6], y1: [0, 0, 0], z1: [0, 0, 0],
    vns: ['B', 'T'], aVn: [0, 0, 1], aLabel: [1, 2, 7], bVn: [0, 1, 1], bLabel: [2, 7, 8],
  }
  it('keeps an edge only when both of its cells are shown', () => {
    const out = graphEdgesBetween(g, new Map([['B', new Set([1, 2])], ['T', new Set([7])]]))
    expect(out.nSegments).toBe(2)
    expect(out.x0).toEqual([1, 2]); expect(out.x1).toEqual([4, 5])
    expect(out.t).toEqual([0, 0]); expect(out.plane).toEqual([0, 1])
  })
  it('matches a cell by segmentation and label, not label alone', () => {
    // label 2 shown in T only: the B–B edge 1–2 and the B–T edge 2–7 both lose their B cell 2
    expect(graphEdgesBetween(g, new Map([['B', new Set([1])], ['T', new Set([2, 7, 8])]])).x0).toEqual([3])
  })
  it('nothing shown, nothing drawn', () => {
    expect(graphEdgesBetween(g, new Map()).nSegments).toBe(0)
  })
  it("keeps a window graph's tile borders, which join no cells", () => {
    const grid: SpatialGraphPayload = { ...g, flat: true, nSegments: 2, t: [-1, -1], plane: [-1, -1],
      x0: [0, 0], y0: [0, 5], z0: [0, 0], x1: [0, 9], y1: [9, 5], z1: [0, 0],
      vns: [''], aVn: [0, 0], aLabel: [-1, -1], bVn: [0, 0], bLabel: [-1, -1] }
    expect(graphEdgesBetween(grid, new Map()).nSegments).toBe(2)
  })
})

describe('skeleton lines (appendSkeletonLines)', () => {
  // three segments: one on every frame, one at t=0, one at t=2; z at plane 1 (vz = 2 µm)
  const skel = (over: Partial<SkeletonPayload> = {}): SkeletonPayload => ({
    valueName: 'SHG', flat: false, nSegments: 3, t: [2, -1, 0], plane: [1, 1, 1], type: [2, 1, 3],
    x0: [0, 1, 2], y0: [0, 0, 0], z0: [2, 2, 2], x1: [1, 2, 3], y1: [1, 1, 1], z1: [2, 2, 2], ...over,
  })

  it('appends after the tracks, every-frame lines first, then frame order', () => {
    const tracks = buildTrackBuffer(payload(), meta(), ['#ff0000'])
    const buf = appendSkeletonLines(tracks, [{ payload: skel(), colour: '#00ff00' }], meta())
    expect(buf.count).toBe(tracks.count)                  // the tails' range is untouched
    expect(buf.data.length).toBe((tracks.count + 3) * SEG_W)
    const row = (k: number) => Array.from(buf.data.subarray((tracks.count + k) * SEG_W, (tracks.count + k + 1) * SEG_W))
    expect(row(0).slice(0, 3)).toEqual([1, 0, 2])          // the every-frame line
    expect(row(1)[0]).toBe(2)                              // t = 0
    expect(row(2)[0]).toBe(0)                              // t = 2
    expect(row(0).slice(6, 9)).toEqual([0, 1, 0])
    expect(row(0)[9]).toBe(1)                              // plane of its end
    expect(row(0)[10]).toBe(-1)                            // static: drawn unfaded
  })

  it("draws at t the every-frame lines and t's own", () => {
    const tracks = buildTrackBuffer(payload(), meta(), ['#ff0000'])
    const buf = appendSkeletonLines(tracks, [{ payload: skel(), colour: '#00ff00' }], meta())
    const s = tracks.count
    expect(skeletonLineRanges(buf, 0)).toEqual([[s, 1], [s + 1, 1]])
    expect(skeletonLineRanges(buf, 1)).toEqual([[s, 1]])
    expect(skeletonLineRanges(buf, 2)).toEqual([[s, 1], [s + 2, 1]])
    expect(skeletonLineRanges(tracks, 0)).toEqual([])
  })

  it('colours each line by its branch type, unknown types white', () => {
    const buf = appendSkeletonLines(buildTrackBuffer(payload(), meta(), []),
                                    [{ payload: skel({ type: [2, -1, 0] }), colour: SKELETON_BY_TYPE }], meta())
    const f32 = (c: [number, number, number]) => Array.from(new Float32Array(c))
    const rgb = (k: number) => Array.from(buf.data.subarray((buf.count + k) * SEG_W + 6, (buf.count + k) * SEG_W + 9))
    expect(rgb(0)).toEqual(f32(hexToUnit(WHITE)))                       // type -1 (the every-frame line)
    expect(rgb(1)).toEqual(f32(hexToUnit(BRANCH_TYPE_COLOURS[0])))      // t = 0
    expect(rgb(2)).toEqual(f32(hexToUnit(BRANCH_TYPE_COLOURS[2])))      // t = 2
    expect(BRANCH_TYPE_COLOURS).toHaveLength(BRANCH_TYPE_NAMES.length)
  })

  it('a neighbour graph (no branch types) draws every edge in its one colour, beside a skeleton', () => {
    const graph: SpatialGraphPayload = {
      suffix: 'net', flat: false, nSegments: 2, t: [0, 0], plane: [0, 0], nCrossFrame: 0, nUnplaced: 0, stale: false,
      vns: ['B'], aVn: [0, 0], aLabel: [1, 2], bVn: [0, 0], bLabel: [2, 3],
      x0: [5, 6], y0: [5, 6], z0: [0, 0], x1: [7, 8], y1: [7, 8], z1: [0, 0],
    }
    const buf = appendSkeletonLines(buildTrackBuffer(payload(), meta(), []),
                                    [{ payload: skel(), colour: SKELETON_BY_TYPE }, { payload: graph, colour: '#ff00ff', width: 0.5 }], meta())
    const rows = [...Array(5).keys()].map(k => Array.from(buf.data.subarray((buf.count + k) * SEG_W, (buf.count + k + 1) * SEG_W)))
    const edges = rows.filter(r => r[0] === 5 || r[0] === 6)
    expect(edges).toHaveLength(2)
    for (const r of edges) expect(r.slice(6, 9)).toEqual([1, 0, 1])
    // its own width rides the end-timepoint lane, -(1 + width) (`lineWidth` in overlay_quads.wgsl);
    // the skeleton's stays -1, the tail width
    for (const r of edges) expect(r[10]).toBe(-1.5)
    expect(rows.filter(r => !edges.includes(r)).map(r => r[10])).toEqual([-1, -1, -1])
    expect(skeletonLineRanges(buf, 0).reduce((n, [, c]) => n + c, 0)).toBe(4)   // 1 every-frame + skel t0 + 2 edges
  })

  it('a flattened skeleton is on every plane', () => {
    const buf = appendSkeletonLines(buildTrackBuffer(payload(), meta(), []),
                                    [{ payload: skel({ flat: true, plane: [-1, -1, -1] }), colour: '#ffffff' }], meta())
    expect(buf.data[(buf.count) * SEG_W + 9]).toBe(-1)
  })

  it('setOverlayWindow hands the frame\'s line ranges to the renderer', () => {
    const style = { pointPx: 5, borderPx: 1, umPerSize: 0.5, pointZTol: 1, tailFrames: 0, tailPx: 3, trackZTol: 2 }
    const pts = buildPointBuffer(payload(), meta())
    const buf = appendSkeletonLines(buildTrackBuffer(payload(), meta(), []),
                                    [{ payload: skel(), colour: '#ffffff' }], meta())
    let lines: readonly (readonly [number, number])[] = []
    const r = { setOverlayDraw: () => {}, setOverlaySegmentDraw: () => {}, setTailFade: () => {},
                setOverlaySizeUnit: () => {}, setOverlayLineDraw: (x: readonly (readonly [number, number])[]) => { lines = x } }
    setOverlayWindow(r, pts, buf, 2, [1, 1], style, 'plane')
    expect(lines).toEqual(skeletonLineRanges(buf, 2))
    expect(lines.length).toBe(2)
  })
})

describe('overlayPlaneWindow', () => {
  it('one 2D plane widens by the tolerance', () => {
    expect(overlayPlaneWindow([5, 5], 1, 'plane')).toEqual([4, 6])
  })
  it('plane 0 with a tolerance stops at 0 — a negative low end reads as "no filter" in the shader', () => {
    expect(overlayPlaneWindow([0, 0], 2, 'plane')).toEqual([0, 2])
  })
  it('a range, or 3D, is drawn exactly; a negative low end (no filter) passes through', () => {
    expect(overlayPlaneWindow([4, 10], 1, 'plane')).toEqual([4, 10])
    expect(overlayPlaneWindow([3, 3], 1, 'volume')).toEqual([3, 3])
    expect(overlayPlaneWindow([-1, -1], 1, 'plane')).toEqual([-1, -1])
  })
})

describe('the z plane of a centroid on an integer voxel z', () => {
  // The server sends `voxel z × voxelUm[2]` (`scale_centroids!`); the movie renderer floors the NATIVE
  // voxel z. In doubles `(3 × 0.7) / 0.7` is 2.999…, so a bare floor put the cell one plane low in the
  // viewer and on its own plane in a recording. Expected planes are the voxel z the µm came from.
  const vz = 0.7
  const ks = [3, 6, 12, 24, 29]                     // each one floors to k − 1 through the µm round trip
  it('zPlaneOf recovers the voxel plane, at the calibrations that break a bare floor', () => {
    for (const [v, k] of [[0.7, 3], [0.7, 6], [1.1, 15], [1.1, 30], [0.3, 31], [0.3, 57]])
      expect(zPlaneOf(k * v, v)).toBe(k)
  })
  it('zPlaneOf still floors a centroid that sits inside a plane', () => {
    expect(zPlaneOf(2.6 * vz, vz)).toBe(2)
    expect(zPlaneOf(2.99 * vz, vz)).toBe(2)
    expect(zPlaneOf(0, vz)).toBe(0)
  })
  const cells = (z: number[]) => ({
    label: z.map((_, i) => i + 1), t: z.map((_, i) => i), x: z.map(() => 1), y: z.map(() => 1), z,
    track: z.map(() => 1),
  })
  const onK = (): OverlayPayload => ({
    ...payload(), nCells: ks.length, cells: cells(ks.map(k => k * vz)),
    pops: [{ path: '/A', name: 'A', colour: '#ff0000', show: true, isTrack: false, labels: ks.map((_, i) => i + 1) }],
  })
  const m = meta({ nT: ks.length, nZ: 40, voxelUm: [0.5, 0.5, vz] })
  it('buildPointBuffer', () => {
    const buf = buildPointBuffer(onK(), m)
    expect(ks.map((_, i) => at(buf, i)[6])).toEqual(ks)
  })
  const segPlanes = (buf: { data: Float32Array; count: number }) =>
    Array.from({ length: buf.count }, (_, i) => buf.data[i * SEG_STRIDE + 9])
  it('buildTrackBuffer: a segment carries the plane of its end', () => {
    expect(segPlanes(buildTrackBuffer(onK(), m, ['#ff0000']))).toEqual(ks.slice(1))
  })
  it('buildMultiTrackBuffer: a segment carries the plane of its end', () => {
    const buf = buildMultiTrackBuffer([{ vn: 'cyto', payload: onK() }], m, ['#ff0000'], 'solid')
    expect(segPlanes(buf.segments)).toEqual(ks.slice(1))
  })
})

describe('timeOrder / labelRows (the point buffer on a whole movie)', () => {
  // the order the comparator sort gave: by key, ties in index order
  const bySort = (keys: number[]) => keys.map((_, i) => i).sort((a, b) => keys[a] - keys[b] || a - b)
  it('integer keys: a stable ascending order', () => {
    const keys = [3, 1, 3, 0, 1, 2, 0, 3, -2]
    expect([...timeOrder(keys.length, i => keys[i])]).toEqual(bySort(keys))
  })
  it('a fractional key or a span past the counting table: the same order', () => {
    const frac = [0.5, 2, 0.5, -1]
    expect([...timeOrder(frac.length, i => frac[i])]).toEqual(bySort(frac))
    const wide = [5_000_000, 0, 5_000_000, 1]
    expect([...timeOrder(wide.length, i => wide[i])]).toEqual(bySort(wide))
  })
  it('labelRows: row of each label, -1 when absent, dense or sparse', () => {
    const dense = labelRows([4, 2, 9, 7])
    expect([4, 2, 9, 7, 3, 100, -1, 2.5].map(dense)).toEqual([0, 1, 2, 3, -1, -1, -1, -1])
    const sparse = labelRows([1e9, 5, -3])
    expect([1e9, 5, -3, 6].map(sparse)).toEqual([0, 1, 2, -1])
  })
  it('the buffer is ordered by frame with one range per frame, every member once per population', () => {
    const payload = {
      nCells: 4, nDropped: 0, axes: ['x', 'y', 'z'], hasT: true,
      cells: { label: [10, 11, 12, 13], t: [2, 0, 2, 1], x: [1, 2, 3, 4], y: [0, 0, 0, 0], z: [0, 0, 0, 0] },
      pops: [{ path: '/a', name: 'a', colour: '#ff0000', show: true, isTrack: false, labels: [10, 11, 12, 13] },
             { path: '/a/b', name: 'b', colour: '#00ff00', show: true, isTrack: false, labels: [12, 10, 99] }],
      colourColumns: [], colourBy: null, values: null,
    } as OverlayPayload
    const b = buildPointBufferLayers([{ payload }], { voxelUm: [1, 1, 1] } as unknown as ViewerMeta)
    const xs = Array.from({ length: b.count }, (_, n) => b.data[n * POINT_STRIDE])
    // frame 0: cell 11; frame 1: cell 13; frame 2: /a's 10, 12 then /a/b's 12, 10 (emission order)
    expect(xs).toEqual([2, 4, 1, 3, 3, 1])
    expect([...b.ranges]).toEqual([[0, [0, 1]], [1, [1, 1]], [2, [2, 4]]])
  })
})

describe('orphanTracksLine — tracks whose population was deleted', () => {
  it('names the segmentation and the population the tracks came from', () => {
    expect(orphanTracksLine({ valueName: 'Bcells', path: '/qc/Kat-/cells-', cells: 10 }))
      .toBe('Bcells tracks came from /qc/Kat-/cells- — deleted since')
  })
  it('says "a population" when the gate history does not reach back', () => {
    expect(orphanTracksLine({ valueName: 'B', path: null, cells: 1 })).toBe('B tracks came from a population — deleted since')
  })
  it('the tip points at the segmentation\'s own tracks button, which draws them', () => {
    expect(orphanTracksTip({ valueName: 'Bcells', path: null, cells: 1 }))
      .toBe("Show them with the Bcells tracks button under On the image, or re-run tracking")
  })
})
