import { describe, it, expect } from 'vitest'
import { waveRows, insideExtent, waveValues, waveValueLabel } from './proximityWave'
import type { PlotDataResponse } from '../plots/types'

// a region-edge run, bands −30…−15, −15…0, 0…15 plus an open band beyond 15 µm
const resp = (): PlotDataResponse => ({
  chartType: 'matrix', matrixMode: 'proximity', measure: '', granularity: 'cell', series: [],
  signed: true, yLabels: ['T', 'B'], xLabels: ['−30 to −15 µm', '−15 to 0 µm', '0 to 15 µm', '>15 µm'],
  bandLo: [-30, -15, 0, 15], bandHi: [-15, 0, 15, null],
  cells: [
    { x: '0 to 15 µm', y: 'B', value: -1, share: 0.1, lo: 0, hi: 15, count: 3 },
    { x: '−30 to −15 µm', y: 'B', value: 2, share: 0.7, lo: -30, hi: -15 },
    { x: '−15 to 0 µm', y: 'T', value: 0.5, share: 0.3, lo: -15, hi: 0 },
    { x: '>15 µm', y: 'T', value: 1, share: 0.9, lo: 15, hi: null },
    { x: '0 to 15 µm', y: 'T', value: 0.2, share: null, lo: 0, hi: 15 },
  ],
})

describe('waveRows', () => {
  it('places each closed band at its midpoint, populations in run order, x ascending', () => {
    const rows = waveRows(resp(), 'share')
    // T: −7.5 only (its open band has no midpoint; its 0…15 band has no share) · B: −22.5 then 7.5
    expect(rows.map(r => [r.pop, r.x, r.y])).toEqual([['T', -7.5, 0.3], ['B', -22.5, 0.7], ['B', 7.5, 0.1]])
  })
  it('reads the enrichment instead of the share on request', () => {
    expect(waveRows(resp(), 'log2Enrichment').map(r => r.y)).toEqual([0.5, 0.2, 2, -1])
  })
  it('reads the density, and offers it only when the run measured band areas', () => {
    const r = resp()
    expect(waveValues(r)).toEqual(['share', 'log2Enrichment'])
    r.densityUnit = 'cells/mm²'
    r.cells![1]!.density = 400
    r.cells![2]!.density = 120
    expect(waveValues(r)).toContain('density')
    expect(waveRows(r, 'density').map(p => [p.pop, p.x, p.y])).toEqual([['T', -7.5, 120], ['B', -22.5, 400]])
    expect(waveValueLabel('density', r)).toBe('Density (cells/mm²)')
  })
})

describe('insideExtent', () => {
  it('shades from the deepest band to the edge on a signed run, nothing on a structure run', () => {
    const r = resp()
    expect(insideExtent(waveRows(r, 'share'), r)).toEqual([-30, 0])
    expect(insideExtent(waveRows(r, 'share'), { ...r, signed: false })).toBeNull()
  })
})
