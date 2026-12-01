// RESULT-REVIEW: result-3e825c82
// A proximity per-image plot holds one band (or one population, comparing bands): the raw CSV must say
// which band each row is for, or exports made at different bands are indistinguishable.
import { describe, it, expect } from 'vitest'
import { plotDataToCsv } from './plot'
import type { PlotDataResponse } from './types'

describe('raw CSV of a sliced per-image metric', () => {
  it('carries the band beside the population', () => {
    const r: PlotDataResponse = {
      chartType: 'raw', measure: 'log2Enrichment', granularity: 'cell', series: [],
      rows: [
        { uID: 'a1', value_name: '', pop: 'T', slice: '−15 to 0 µm', value: 12 },
        { uID: 'a1', value_name: '', pop: 'B', slice: '−15 to 0 µm', value: 112 },
      ],
    } as PlotDataResponse
    const lines = plotDataToCsv(r).split('\n')
    expect(lines[0]).toBe('uID,pop,band,log2Enrichment')
    expect(lines[1]).toBe('a1,T,−15 to 0 µm,12')
  })
  it('a source without bands has no band column', () => {
    const r = { chartType: 'raw', measure: 'm', granularity: 'cell', series: [],
                rows: [{ uID: 'a1', value_name: '', pop: 'T', slice: '', value: 1 }] } as PlotDataResponse
    expect(plotDataToCsv(r).split('\n')[0]).toBe('uID,pop,m')
  })
})
