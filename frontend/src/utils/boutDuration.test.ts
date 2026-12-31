import { describe, it, expect } from 'vitest'
import * as Plot from '@observablehq/plot'
import { boutSteps, boutCuts, boutNote, boutMedianText, boutDurationCsv, survivalAt, type BoutCurve } from './boutDuration'
import { statUnitApplies } from './statUnitState'
import { summaryLegend } from './panelLegend'
import { buildPlotOptions, plotDataToCsv, seriesNames, DEFAULT_VIS, type BuildOpts } from '../plots/plot'
import type { PlotDataResponse, PlotSeries } from '../plots/types'

// bouts of 2, 4 and 4+ min: S(2) = 2/3, S(4) = 1/3 (app/test/suite/bout_duration.jl works it out)
const curve = (o: Partial<BoutCurve> = {}): BoutCurve =>
  ({ unit: '', time: [2, 4], survival: [2 / 3, 1 / 3], atRisk: [3, 2], events: [1, 1], cutAt: [4], median: 4, followed: 4, n: 3, ...o })
const series = (pop: string, o: Partial<PlotSeries> = {}): PlotSeries =>
  ({ pop, value_name: 'T', uID: '', group: '', n: 3, median: 4, followed: 4, nLeftOut: 2, nUnits: 1, boutCurves: [curve()], ...o })
const response = (ss: PlotSeries[], o: Partial<PlotDataResponse> = {}): PlotDataResponse =>
  ({ chartType: 'survival', measureType: 'numeric', measure: 'live.cell.contact#flow./T', series: ss, statUnit: 'individual', ...o } as PlotDataResponse)
const never = series('/B', { median: null, followed: 20, nLeftOut: 0, n: 1,
  boutCurves: [curve({ time: [], survival: [], atRisk: [], events: [], cutAt: [20], median: null, followed: 20, n: 1 })] })
const none = series('/C', { n: 0, median: null, followed: null, boutCurves: [curve({ time: [], survival: [], cutAt: [], median: null, followed: null, n: 0 })] })
const mouse = { one: 'mouse', many: 'mice' }

describe('the drawn curve', () => {
  it('starts at 1 and drops where bouts ended', () => {
    expect(boutSteps([series('/A')], s => s.pop).map(p => [p.x, p.y])).toEqual([[0, 1], [2, 2 / 3], [4, 1 / 3]])
  })
  it('is held to the longest time followed, and flat when nothing ended', () => {
    expect(boutSteps([series('/A', { boutCurves: [curve({ followed: 9 })] })], s => s.pop).at(-1)).toMatchObject({ x: 9, y: 1 / 3 })
    expect(boutSteps([never], s => s.pop).map(p => [p.x, p.y])).toEqual([[0, 1], [20, 1]])
    expect(boutSteps([none], s => s.pop)).toEqual([])
  })
  it('puts a cut bout on its own curve, after the drop at the same time', () => {
    expect(boutCuts([series('/A')], s => s.pop)).toMatchObject([{ x: 4, y: 1 / 3 }])
    expect(survivalAt(curve(), 1.9)).toBe(1)
    expect(survivalAt(curve(), 3)).toBe(2 / 3)
  })
  it('keeps the curves of two images apart', () => {
    const two = series('/A', { boutCurves: [curve({ unit: 'u1' }), curve({ unit: 'u2' })] })
    expect(new Set(boutSteps([two], s => s.pop).map(p => p.curve)).size).toBe(2)
  })
})

describe('the line under the plot', () => {
  it('gives the median, the bouts and what was left out', () => {
    expect(boutNote(response([series('/A')]), ['A'], null)).toBe('median 4 min (3 bouts, 2 left out: start not seen)')
  })
  it('never gives a number for a median that was not reached', () => {
    expect(boutMedianText(never)).toBe('median not reached by 20 min')
    expect(boutMedianText(none)).toBe('no bout with a seen start')
    expect(boutNote(response([series('/A'), never]), ['A', 'B'], mouse))
      .toBe('A: median 4 min (3 bouts, 1 mouse, 2 left out: start not seen) · B: median not reached by 20 min (1 bout, 1 mouse)')
  })
  it('stands in the figure legend in place of n and point', () => {
    const l = summaryLegend('A', { plot: 'Bout duration', measure: 'live.cell.contact#flow./T', chart: 'survival',
      series: [{ pop: 'T/A', n: 3 }], statUnit: 'image', imageAgg: 'mean', unitNoun: mouse, test: '', bouts: 'median 4 min (3 bouts)' })
    expect(l).toContain('Kaplan-Meier')
    expect(l).toContain('Median 4 min (3 bouts).')
    expect(l).not.toContain('mean of')
  })
})

describe('the chart', () => {
  const o = { chartType: 'survival', byImage: false, normalize: false, errorMetric: 'ci95', colorOf: () => '#123456', ...DEFAULT_VIS } as unknown as BuildOpts
  it('draws, with one panel per state', () => {
    const r = response([series('/A', { group: '1' }), series('/A', { group: '2' })])
    const opts = buildPlotOptions(Plot, r, o) as { fx?: { domain?: unknown[] }; x: { domain: number[] }; y: { domain: number[] } }
    expect(opts.fx).toBeDefined()
    expect(opts.x.domain).toEqual([0, 4])
    expect(opts.y.domain[0]).toBe(0)
    expect(seriesNames(r, false)).toEqual(['1', '2'])
    expect((buildPlotOptions(Plot, response([series('/A')]), o) as { fx?: unknown }).fx).toBeUndefined()
    expect(buildPlotOptions(Plot, response([none]), o)).toBeNull()
  })
  it('exports the drops, and a row for a curve with none', () => {
    const { header, rows } = boutDurationCsv(response([series('/A'), never]))
    expect(rows).toHaveLength(3)
    expect(rows.every(x => x.length === header.length)).toBe(true)
    expect(rows[0]!.slice(5, 9)).toEqual([2, 2 / 3, 3, 1])
    expect(plotDataToCsv(response([never])).split('\n')).toHaveLength(2)
  })
  it('honours the datapoint setting across images only', () => {
    const at = { imageMetric: false, composition: false, chartType: 'survival' }
    expect(statUnitApplies({ ...at, crossImage: true })).toBe(true)
    expect(statUnitApplies({ ...at, crossImage: false })).toBe(false)
  })
})
