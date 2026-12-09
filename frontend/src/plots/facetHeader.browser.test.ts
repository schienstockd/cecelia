// Facet headers as Chromium draws them. Plot draws the `fx` headers in the top margin, which was sized
// for the legend/title overlay only — 12 px with neither — so the header text was cut off at the top.
import { describe, expect, it } from 'vitest'
import * as Plot from '@observablehq/plot'
import { buildPlotOptions, defaultVis } from './plot'
import type { PlotDataResponse } from './types'

const series = (uID: string, pop: string, base: number) => ({
  pop, value_name: 'T', uID, group: '', points: [base, base + 300, base + 600],
  q1: base, median: base + 300, q3: base + 600, lower: base, upper: base + 600, mean: base + 300, n: 3 })
const r = { chartType: 'boxplot', measure: 'count', granularity: 'image',
            series: [series('MERTK', '/A', 400), series('MERTK', '/B', 900),
                     series('WT', '/A', 300), series('WT', '/B', 700)] } as unknown as PlotDataResponse

function draw(vis: object = {}): SVGElement {
  const o = { ...defaultVis(), ...vis, chartType: 'boxplot', byImage: false, normalize: false,
              errorMetric: 'sd', nonNegative: true, plotWidth: 360, plotHeight: 300, facetBy: 'image',
              imageLabel: (u: string) => u, colorOf: () => '#b07a2a' }
  const svg = Plot.plot({ ...(buildPlotOptions(Plot, r, o as never) as object), width: 360, height: 300 }) as SVGElement
  document.body.appendChild(svg)
  return svg
}
const headers = (svg: SVGElement) => [...svg.querySelectorAll('g[aria-label="fx-axis tick label"] text')]

describe('facet headers', () => {
  for (const vis of [{ legend: false }, { legend: true }, { legend: false, fontSize: 16 }])
    it(`sit wholly inside the plot (${JSON.stringify(vis)})`, () => {
      const svg = draw(vis)
      const hs = headers(svg)
      expect(hs.length).toBe(2)
      const top = svg.getBoundingClientRect().top
      for (const h of hs) expect(h.getBoundingClientRect().top).toBeGreaterThanOrEqual(top)
      svg.remove()
    })
})

// a categorical measure along the edge splits into one panel per series, headers in the same margin
const band = (x: number, f: number[]) => ({ x, lo: x - 5, hi: x + 5, n: 10, fractions: f })
const edge = { chartType: 'edge', measure: 'state', measureType: 'categorical', categories: ['a', 'b'],
               series: ['/A', '/B'].map(pop => ({ pop, value_name: 'T', uID: '', group: '',
                 edgeBands: [band(-10, [0.4, 0.6]), band(0, [0.5, 0.5]), band(10, [0.7, 0.3])] })) } as unknown as PlotDataResponse

describe('edge-profile panel headers', () => {
  it('sit wholly inside the plot', () => {
    const o = { ...defaultVis(), legend: false, chartType: 'edge', plotWidth: 360, plotHeight: 300, colorOf: () => '#b07a2a' }
    const svg = Plot.plot({ ...(buildPlotOptions(Plot, edge, o as never) as object), width: 360, height: 300 }) as SVGElement
    document.body.appendChild(svg)
    const hs = headers(svg)
    expect(hs.length).toBe(2)
    for (const h of hs) expect(h.getBoundingClientRect().top).toBeGreaterThanOrEqual(svg.getBoundingClientRect().top)
    svg.remove()
  })
})
