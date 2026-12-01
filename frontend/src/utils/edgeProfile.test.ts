import { describe, it, expect } from 'vitest'
import { edgeRequestFields, edgeLineRows, edgeShareRows, edgeExtent, edgeProfileCsv, edgeUnitNote, type EdgeBand } from './edgeProfile'
import type { PlotDataResponse, PlotSeries } from '../plots/types'

const param = (defaults: Record<string, unknown>) => (k: string, d: unknown) => defaults[k] ?? d
const SPEC = param({ bandWidth: 10, maxDist: 0, edgeWeight: 'track' })
const band = (b: number, w: number, extra: Partial<EdgeBand>): EdgeBand =>
  ({ band: b, lo: b * w, hi: (b + 1) * w, x: (b + 0.5) * w, n: 2, nObs: 4, ...extra })
const ser = (pop: string, edgeBands: EdgeBand[]): PlotSeries => ({ pop, value_name: 'B', uID: '', group: '', edgeBands })

describe('edgeRequestFields', () => {
  it('sends the spec defaults, no limit and no run when unset', () => {
    expect(edgeRequestFields({}, SPEC)).toEqual({ bandWidth: 10, edgeWeight: 'track' })
  })
  it('sends the persisted picks', () => {
    expect(edgeRequestFields({ bandWidth: 25, maxDist: 100, edgeWeight: 'cell', statsSuffix: 'gc' }, SPEC))
      .toEqual({ bandWidth: 25, maxDist: 100, edgeWeight: 'cell', suffix: 'gc' })
  })
  it('a band width that is not positive falls back to the default; max 0 is no limit', () => {
    expect(edgeRequestFields({ bandWidth: 0, maxDist: 0 }, SPEC)).toEqual({ bandWidth: 10, edgeWeight: 'track' })
    expect(edgeRequestFields({ bandWidth: -5 }, SPEC).bandWidth).toBe(10)
  })
})

describe('edge chart rows', () => {
  const s = [ser('B/T', [band(-1, 10, { mean: 1, sd: 0.5, sem: 0.25, ci95: 0.49 }),
                         band(0, 10, { mean: 5, sd: NaN, sem: NaN, ci95: NaN })])]
  it('numeric: the band centre and the chosen spread as the ribbon; no spread = a flat ribbon', () => {
    expect(edgeLineRows(s, x => x.pop, 'sd')).toEqual([
      { series: 'B/T', x: -5, y: 1, lo: 0.5, hi: 1.5, n: 2 },
      { series: 'B/T', x: 5, y: 5, lo: 5, hi: 5, n: 2 }])
    expect(edgeLineRows(s, x => x.pop, 'sem')[0]).toMatchObject({ lo: 0.75, hi: 1.25 })
  })
  it('categorical: every category at every band, a missing share as 0', () => {
    const c = [ser('B/T', [band(-2, 10, { fractions: [0.75, 0.25] }), band(0, 10, { fractions: [0, 1] })])]
    const rows = edgeShareRows(c, ['1', '2'], x => x.pop)
    expect(rows.map(r => [r.x, r.category, r.value])).toEqual([[-15, '1', 0.75], [-15, '2', 0.25], [5, '1', 0], [5, '2', 1]])
  })
  it('extent spans every band of every series', () => {
    expect(edgeExtent([...s, ser('B/U', [band(3, 10, { mean: 2 })])])).toEqual([-10, 40])
    expect(edgeExtent([ser('B/T', [])])).toBeNull()
  })
})

describe('edge CSV and unit', () => {
  it('one row per series × band, with n and the observations behind it', () => {
    const r = { chartType: 'edge', measure: 'm', granularity: 'cell', measureType: 'numeric',
                series: [ser('B/T', [band(-1, 10, { mean: 1, sd: 0.5, sem: 0.25, ci95: 0.49 })])] } as PlotDataResponse
    const csv = edgeProfileCsv(r)
    expect(csv.header).toEqual(['uID', 'value_name', 'pop', 'band_lo_um', 'band_hi_um', 'mean', 'sd', 'sem', 'ci95', 'n', 'n_obs'])
    expect(csv.rows).toEqual([['', 'B', 'B/T', -10, 0, 1, 0.5, 0.25, 0.49, 2, 4]])
  })
  it('categorical CSV has a row per category', () => {
    const r = { chartType: 'edge', measure: 'm', granularity: 'cell', measureType: 'categorical', categories: ['1', '2'],
                series: [ser('B/T', [band(0, 5, { fractions: [0.4, 0.6] })])] } as PlotDataResponse
    expect(edgeProfileCsv(r).rows).toEqual([['', 'B', 'B/T', 0, 5, '1', 0.4, 2, 4], ['', 'B', 'B/T', 0, 5, '2', 0.6, 2, 4]])
  })
  it('says what n counts', () => {
    expect(edgeUnitNote({ weighting: 'track' })).toBe('n = tracks per band')
    expect(edgeUnitNote({ weighting: 'cell' })).toBe('n = cells per band')
    expect(edgeUnitNote(null)).toBe('')
  })
})
