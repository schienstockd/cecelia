import { describe, it, expect } from 'vitest'
import { buildPlotOptions, plotDataToCsv } from './plot'
import type { PlotDataResponse } from './types'

// Three tracked T cell populations gated at different depths. The axis names the population; the server's
// stats groups and the CSV keep the path, so a bracket must still find its boxes.
const PlotStub = new Proxy({}, { get: (_t, k) => (...a: unknown[]) => ({ mark: k, a }) }) as never
const POPS = ['qc/OTI/_tracked', 'qc/non-OTI/gBT/_tracked', 'qc/non-OTI/P14/_tracked']
const box: PlotDataResponse = {
  chartType: 'boxplot', measure: 'live.track.speed', granularity: 'track',
  series: POPS.map((p, i) => ({ pop: `Tcells/${p}`, value_name: 'Tcells', uID: '', median: 17 + i, q1: 16, q3: 19,
    lower: 13, upper: 20, mean: 17, n: 4, points: [16, 17, 18, 19] })),
  comparisons: { test: 'kruskal', groups: POPS, n: [4, 4, 4], means: [17, 17, 17], medians: [17, 18, 19],
    statistic: 6, pValue: 0.04, significance: '*', methodNote: 'Kruskal-Wallis',
    comparisonPairs: [{ a: POPS[0], b: POPS[2], pAdj: 0.03, significance: '*' }] },
}
// eslint-disable-next-line @typescript-eslint/no-explicit-any
const build = (r: PlotDataResponse, o: Record<string, unknown> = {}): any => buildPlotOptions(PlotStub, r, {
  chartType: r.chartType, fontSize: 11, legend: true, plotWidth: 500, plotHeight: 320, colorOf: (s: { pop: string }) => s.pop,
  jitter: 'none', pointSize: 3, pointOpacity: 0.8, palette: 'standard', ...o,
} as never)

describe('a summary plot names its series by population', () => {
  it('on the axis and in the colour domain, each keeping its own colour', () => {
    const opts = build(box)
    expect([0, 1, 2].map(i => opts.x.tickFormat(i))).toEqual(['OTI', 'gBT', 'P14'])
    expect(opts.color.domain).toEqual(['OTI', 'gBT', 'P14'])
    expect(opts.color.range).toEqual(box.series.map(s => s.pop))
  })
  it('stats brackets still land on their boxes', () => {
    const rows = build(box, { statsEnabled: true }).marks.filter((m: { mark: string }) => m.mark === 'text')
      .flatMap((m: { a: [unknown] }) => (Array.isArray(m.a[0]) ? m.a[0] : []))
    expect(rows).toEqual([expect.objectContaining({ x: 1, label: 'p = 0.03' })])   // midway from OTI (0) to P14 (2)
  })
  it('populations sharing a name stay two series', () => {
    const r = { ...box, comparisons: undefined, series: ['a/CD8', 'b/CD8'].map(p => ({ ...box.series[0], pop: `Tcells/${p}` })) }
    expect(build(r).color.domain).toEqual(['a/CD8', 'b/CD8'])
  })
  it('the CSV keeps the path', () => {
    expect(plotDataToCsv(box)).toContain('qc/non-OTI/gBT/_tracked')
  })
})
