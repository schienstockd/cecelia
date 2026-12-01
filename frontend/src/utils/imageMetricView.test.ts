import { describe, expect, it } from 'vitest'
import { atTooltip, compareOptions, imageMetricLayout, metricAt, metricSelectionBody } from './imageMetricView'

const prox = { source: 'proximityProfile', slice: { label: 'band', popLabel: 'population' } }

describe('imageMetricLayout', () => {
  it('reads the spec', () => {
    expect(imageMetricLayout(undefined)).toBeNull()
    expect(imageMetricLayout({ source: 'spatialPattern', pickPops: true })).toBe('pickPops')
    expect(imageMetricLayout({ source: 'neighbourStats' })).toBe('one')
    expect(imageMetricLayout({ source: 'proximityWaves', allPops: true })).toBe('all')
    expect(imageMetricLayout(prox)).toBe('slice')
  })
})

describe('metricSelectionBody', () => {
  it('one row: the picked pop, else nothing (the server plots all until the run is named)', () => {
    expect(metricSelectionBody('one', { metricPop: 'A × B' })).toEqual({ pop: 'A × B' })
    expect(metricSelectionBody('one', {})).toEqual({})
  })
  it('all rows / picker: no selection fields', () => {
    expect(metricSelectionBody('all', { metricPop: 'stale' })).toEqual({})
    expect(metricSelectionBody('pickPops', {})).toEqual({})
  })
  it('sliced: what goes on x and the held value', () => {
    expect(metricSelectionBody('slice', {})).toEqual({ compare: 'pops' })
    expect(metricSelectionBody('slice', { metricCompare: 'slices', metricAt: 'T' })).toEqual({ compare: 'slices', at: 'T' })
    // never the old single-row `pop`
    expect(metricSelectionBody('slice', { metricPop: 'T · 0–15 µm', metricAt: '>15 µm' })).toEqual({ compare: 'pops', at: '>15 µm' })
  })
})

describe('metricAt', () => {
  it('reads the band of a board saved with a "population · band" row', () => {
    expect(metricAt({ metricPop: 'cells/Lymphoid, mixed (AF) · −60 to −45 µm' })).toBe('−60 to −45 µm')
    expect(metricAt({ metricPop: 'T · 0–15 µm', metricCompare: 'slices' })).toBe('')
    expect(metricAt({ metricPop: 'T · 0–15 µm', metricAt: '' })).toBe('')
    expect(metricAt({ metricPop: 'A × B' })).toBe('')
  })
})

describe('labels', () => {
  it('names both modes and the held dimension', () => {
    expect(compareOptions(prox).map(o => o.label)).toEqual(['Populations at one band', 'Bands of one population'])
    expect(atTooltip(prox, 'pops')).toBe('Band')
    expect(atTooltip(prox, 'slices')).toBe('Population')
  })
})
