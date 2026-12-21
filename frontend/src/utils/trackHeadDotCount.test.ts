// RESULT-REVIEW: result-e9ceaf1c
// The Populations panel's "N drawn" counts population dots; the track head dots added beside them
// (`trackHeadLayers`) are no population's and must not inflate it.
import { describe, it, expect } from 'vitest'
import { buildMultiTrackBuffer, buildPointBufferLayers, popDotCount, trackHeadLayers, type OverlayPayload, type PointLayer } from './viewerOverlays'
import type { ViewerMeta } from './volumeViewer'
import palettesJson from '../plots/palettes.json'

const meta: ViewerMeta = {
  nT: 4, nC: 1, nZ: 1, nX: 10, nY: 10, bytesPerVoxel: 2, slabBytes: 200,
  contrastSource: 'sampled', voxelUm: [1, 1, 1],
  calibrated: { xy: true, z: true, t: true }, spaceUnit: null, frameIntervalMin: 1,
  channels: [{ name: 'a', lo: 0, hi: 10, visible: true, lut: [[0, 0, 0], [1, 0, 0]] }],
}

// five tracked cells (two tracks); population /A holds one of them
const payload: OverlayPayload = {
  nCells: 5, nDropped: 0, axes: ['x', 'y', 'z'], hasT: true,
  cells: { label: [1, 2, 3, 4, 5], t: [0, 1, 2, 0, 1], x: [1, 2, 3, 5, 6], y: [1, 1, 1, 5, 5], z: [0, 0, 0, 0, 0],
           track: [3, 3, 3, 14, 14] },
  pops: [{ path: '/A', name: 'A', colour: '#ff0000', show: true, isTrack: false, labels: [2] }],
  colourColumns: [], colourBy: null, values: null,
}

describe('popDotCount', () => {
  it('counts the population dots only, not the track head dots', () => {
    const layers: PointLayer[] = [{ payload, hidden: new Set() }]
    const r = buildMultiTrackBuffer([{ vn: 'cells', payload, heads: true }], meta, palettesJson.palettes.cecelia, 'track')
    layers.push(...trackHeadLayers(r.heads, [{ vn: 'cells', payload }], [{ vn: 'cells', payload, hidden: new Set() }]))
    const points = buildPointBufferLayers(layers, meta)
    expect(points.count).toBe(5)                     // 1 population dot + 4 head dots on screen
    expect(popDotCount(points.count, layers)).toBe(1)
  })
})
