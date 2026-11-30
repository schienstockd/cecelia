// RESULT-REVIEW: result-861d54fa
// *Colour: Populations* with a categorical colour-by, and a second segmentation's pops shown with a
// level the mask's segmentation lacks: the dots shade with ONE scale pooled over every layer
// (`pooledColourScale`), so the mask must too, or its cluster-2 cells paint in the dots' cluster-1 colour.
import { describe, expect, it } from 'vitest'
import { maskPopTable, popsMaskLayer, type LabelTable } from './maskPopTable'
import { colourByValue, pooledColourScale, type OverlayPayload } from './viewerOverlays'

const PALETTE = ['#1271c5', '#f36e9f', '#547606']
const seg = (levels: number[], values: number[]): OverlayPayload => ({
  nCells: values.length, nDropped: 0, axes: [], hasT: false, cells: { label: values.map((_, i) => i + 1) },
  pops: [{ path: '/all', name: '/all', colour: '#94c56f', labels: values.map((_, i) => i + 1), show: true }],
  popType: 'clust', colourColumns: ['clusters'], colourBy: 'clusters', valueKind: 'categorical',
  valueLevels: levels, values,
} as unknown as OverlayPayload)

function colourOf(t: LabelTable, id: number): number[] {
  const w = t.width, row = Math.floor(id / w)
  const o = (row * w + (id % w)) * 4
  return [t.bytes[o], t.bytes[o + 1], t.bytes[o + 2]]
}

describe('pops mask shades with the dots\' pooled scale', () => {
  it('a level only another segmentation has does not shift this mask off its dots', () => {
    const a = seg([1, 2], [1, 2])          // the mask's segmentation
    const b = seg([0, 1, 2], [0, 1, 2])    // also shown; adds level 0
    const pooled = pooledColourScale([a, b])
    const t = maskPopTable([popsMaskLayer(a, undefined, PALETTE, pooled)])!
    const dot = colourByValue(a, PALETTE, pooled)!          // what the points draw for a's rows
    expect(colourOf(t, 1)).toEqual(dot(0).map(v => Math.round(v * 255)))
    expect(colourOf(t, 2)).toEqual(dot(1).map(v => Math.round(v * 255)))
  })
})
