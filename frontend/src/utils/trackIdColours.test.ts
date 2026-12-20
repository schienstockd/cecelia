import { describe, it, expect } from 'vitest'
import {
  buildMultiTrackBuffer, buildPointBufferLayers, colourByValue, hexToUnit, NO_VALUE_RGB, pooledColourScale,
  trackHeadLayer, trackHeadLayers, trackIdHex, TRACK_HEAD_PATH, POINT_STRIDE, SEG_STRIDE, type OverlayPayload,
} from './viewerOverlays'
import type { ViewerMeta } from './volumeViewer'
import palettesJson from '../plots/palettes.json'

// The house palette, read from the file both renderers read — the definition, not the code under test.
const PAL: string[] = palettesJson.palettes.cecelia
const own = (id: number) => hexToUnit(PAL[id % PAL.length])

const meta: ViewerMeta = {
  nT: 4, nC: 1, nZ: 1, nX: 10, nY: 10, bytesPerVoxel: 2, slabBytes: 200,
  contrastSource: 'sampled', voxelUm: [1, 1, 1],
  calibrated: { xy: true, z: true, t: true }, spaceUnit: null, frameIntervalMin: 1,
  channels: [{ name: 'a', lo: 0, hi: 10, visible: true, lut: [[0, 0, 0], [1, 0, 0]] }],
}

/** Track 3 over t 0-2 (labels 1-3), track 14 over t 0-1 (labels 4-5), an untracked cell (label 6). */
const tracked = (over: Partial<OverlayPayload> = {}): OverlayPayload => ({
  nCells: 6, nDropped: 0, axes: ['x', 'y', 'z'], hasT: true,
  cells: { label: [1, 2, 3, 4, 5, 6], t: [0, 1, 2, 0, 1, 0], x: [1, 2, 3, 5, 6, 8], y: [1, 1, 1, 5, 5, 8],
           z: [0, 0, 0, 0, 0, 0], track: [3, 3, 3, 14, 14, -1] },
  pops: [], colourColumns: ['track_id'], colourBy: null, values: null,
  ...over,
})

describe('colour by track_id', () => {
  const byTrack = tracked({ colourBy: 'track_id', valueKind: 'track', values: [3, 3, 3, 14, 14, null] })

  it('gives each cell its track ribbon colour, not a ramp over the ids', () => {
    const f = colourByValue(byTrack)!
    expect([0, 1, 2].map(f)).toEqual([own(3), own(3), own(3)])
    expect(f(3)).toEqual(own(14))
    expect(f(5)).toEqual(NO_VALUE_RGB)
  })

  it('pools as a track scale: no levels, no range', () => {
    expect(pooledColourScale([byTrack])).toEqual({ kind: 'track', levels: [], range: null })
  })

  it('matches the "track" ribbon of the same cell', () => {
    const r = buildMultiTrackBuffer([{ vn: 'cells', payload: tracked() }], meta, PAL, 'track')
    const f = colourByValue(byTrack)!
    // every segment's colour is the mask colour of the cell it arrives at
    for (let n = 0; n < r.segments.count; n++) {
      const o = n * SEG_STRIDE
      const seg = Array.from(r.segments.data.slice(o + 6, o + 9))
      const x = r.segments.data[o + 3]
      const row = tracked().cells.x!.indexOf(x)
      expect(seg).toEqual(Array.from(new Float32Array(f(row))))
    }
  })

  it('trackIdHex is palette[|id| % n]', () => {
    expect(trackIdHex(14)).toBe(PAL[14 % PAL.length])
    expect(trackIdHex(-3)).toBe(PAL[3])
  })
})

describe('track head dots', () => {
  it('collects a colour for every tracked cell in a hop, arrival over departure', () => {
    const solid = '#123456'
    const r = buildMultiTrackBuffer([{ vn: 'cells', payload: tracked(), colour: solid, heads: true }], meta, PAL, 'solid')
    const h = r.heads[0]!
    expect([...h.keys()].sort()).toEqual([0, 1, 2, 3, 4])  // not the untracked row 5
    for (const c of h.values()) expect(c).toEqual(hexToUnit(solid))
  })

  it('is not collected for a source not asking for it', () => {
    expect(buildMultiTrackBuffer([{ vn: 'cells', payload: tracked() }], meta, PAL, 'track').heads).toEqual([null])
  })

  it('in speed mode, a cell takes the hop arriving at it and a first cell its first hop', () => {
    // track 3: a 1 µm hop (t0→t1) then a 1 µm hop; track 14: one 1 µm hop — move cell 3 to make t1→t2 fast
    const p = tracked({ cells: { ...tracked().cells, x: [1, 2, 9, 5, 6, 8] } })
    const r = buildMultiTrackBuffer([{ vn: 'cells', payload: p, heads: true }], meta, PAL, 'speed')
    const h = r.heads[0]!
    expect(h.get(0)).toEqual(h.get(1))      // first cell: its first (slow) hop
    expect(h.get(2)).not.toEqual(h.get(1))  // the fast hop arrives at row 2
  })

  it('stands down for a cell a population draws, and draws the rest in their ribbon colour', () => {
    const p = tracked()
    const r = buildMultiTrackBuffer([{ vn: 'cells', payload: p, heads: true }], meta, PAL, 'track')
    const layer = trackHeadLayer(p, r.heads[0], new Set([2]))!
    expect(layer.payload.pops.map(x => [x.path, [...x.labels].sort()])).toEqual([[TRACK_HEAD_PATH, [1, 3, 4, 5]]])
    const buf = buildPointBufferLayers([layer], meta)
    expect(buf.count).toBe(4)
    const colours = Array.from({ length: buf.count }, (_, i) =>
      Array.from(buf.data.slice(i * POINT_STRIDE + 3, i * POINT_STRIDE + 6)))
    const want = [own(3), own(14), own(3), own(14)].map(c => Array.from(new Float32Array(c)))
    expect(colours.sort()).toEqual(want.sort())
  })

  it('is null when every tracked cell already has a dot', () => {
    const p = tracked()
    const r = buildMultiTrackBuffer([{ vn: 'cells', payload: p, heads: true }], meta, PAL, 'track')
    expect(trackHeadLayer(p, r.heads[0], new Set([1, 2, 3, 4, 5]))).toBeNull()
  })

  it('stands down only for the shown pops of the SAME segmentation', () => {
    const p = tracked()
    const r = buildMultiTrackBuffer([{ vn: 'cells', payload: p, heads: true }], meta, PAL, 'track')
    const pops = (labels: number[]) => tracked({ pops: [{ path: '/A', name: 'A', colour: '#f00', show: true, isTrack: false, labels }] })
    const labelsOf = (layers: ReturnType<typeof trackHeadLayers>) => layers.flatMap(l => l.payload.pops[0].labels).sort()
    const src = [{ vn: 'cells', payload: p }]
    // another segmentation's pop, and a hidden pop of this one, take no dot away
    expect(labelsOf(trackHeadLayers(r.heads, src, [{ vn: 'other', payload: pops([1, 2]), hidden: new Set() },
                                                   { vn: 'cells', payload: pops([3]), hidden: new Set(['/A']) }])))
      .toEqual([1, 2, 3, 4, 5])
    expect(labelsOf(trackHeadLayers(r.heads, src, [{ vn: 'cells', payload: pops([1, 2]), hidden: new Set() }])))
      .toEqual([3, 4, 5])
  })
})
