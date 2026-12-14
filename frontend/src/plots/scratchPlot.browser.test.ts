// The agent's Plot spec as Chromium draws it (docs/todo/SCRATCH_VIEWS_PLAN.md → S2): every whitelisted
// mark renders from a spec alone, and a dot cloud at the row cap draws in time. The cap
// (`scratchPlotSpec.json` maxRows) was set from `ROW_CAP_TIMINGS` below: SVG dots cost per row.
import { describe, expect, it } from 'vitest'
import * as Plot from '@observablehq/plot'
import REGISTRY from './scratchPlotSpec.json'
import { buildScratchPlot, SCRATCH_PLOT_MAX_ROWS, type ScratchPlotSpec } from './scratchPlot'

const look = { width: 420, height: 300, ink: '#222', ground: '#fff' }
const rows = Array.from({ length: 60 }, (_, i) => ({
  a: i % 10, b: (i * 7) % 13, a2: (i % 10) + 1, b2: ((i * 7) % 13) + 1, g: ['OTI', 'gBT', 'P14'][i % 3], t: `c${i}` }))

// per mark, the options that make it draw something (most need x/y; a few have their own channels)
const OPTS: Record<string, Record<string, unknown>> = {
  rect: { x1: 'a', x2: 'a2', y1: 'b', y2: 'b2' }, link: { x1: 'a', x2: 'a2', y1: 'b', y2: 'b2' },
  arrow: { x1: 'a', x2: 'a2', y1: 'b', y2: 'b2' }, text: { x: 'a', y: 'b', text: 't' },
  textX: { x: 'a', text: 't' }, textY: { y: 'b', text: 't' }, cell: { x: 'g', y: 'g', fill: 'b' },
  cellX: { x: 'g', fill: 'a' }, cellY: { y: 'g', fill: 'a' }, ruleX: { x: 'a' }, ruleY: { y: 'b' }, tickX: { x: 'a', y: 'g' },
  tickY: { y: 'b', x: 'g' }, boxX: { x: 'a', y: 'g' }, boxY: { y: 'b', x: 'g' }, frame: {},
  hexagon: { x: 'a', y: 'b' }, density: { x: 'a', y: 'b' }, contour: { x: 'a', y: 'b', fill: 'b' },
  barX: { x: 'a', y: 'g' }, barY: { y: 'b', x: 'g' }, rectX: { x: 'a', y: 'b' }, rectY: { y: 'b', x: 'a' },
  dotX: { x: 'a' }, dotY: { y: 'b' }, lineX: { x: 'a' }, lineY: { y: 'b' }, areaX: { x: 'a' }, areaY: { y: 'b' },
}

describe('scratch Plot spec in a real browser', () => {
  for (const mark of REGISTRY.marks) {
    it(`draws a ${mark}`, () => {
      const spec = { data: rows, marks: [{ mark, options: OPTS[mark] ?? { x: 'a', y: 'b' } }] } as ScratchPlotSpec
      const svg = Plot.plot(buildScratchPlot(spec, look)) as SVGElement
      document.body.appendChild(svg)
      try {
        // Plot labels a mark's group by its base name (`dotX` → "dot", `barY` → "bar")
        // (`hexagon` is a dot with a hexagon symbol; `frame` is one rect, not a group)
        const base = mark === 'boxX' || mark === 'boxY' ? 'bar' : mark === 'hexagon' ? 'dot' : mark.replace(/[XY]$/, '')
        expect(svg.querySelector(`[aria-label="${base}"]`), mark).not.toBeNull()
      } finally { svg.remove() }
    })
  }
  it('draws a binned histogram with a title (a figure around the svg)', () => {
    const spec = { title: 'Speed', data: rows, marks: [{ mark: 'rectY', options: { x: 'a' },
      transform: { name: 'binX', outputs: { y: 'count' } } }] } as ScratchPlotSpec
    const fig = Plot.plot(buildScratchPlot(spec, look)) as HTMLElement
    document.body.appendChild(fig)
    try {
      expect(fig.querySelector('h2')?.textContent).toBe('Speed')
      expect(fig.querySelectorAll('g[aria-label="rect"] rect').length).toBeGreaterThan(1)
    } finally { fig.remove() }
  })
  it('a dot cloud at the row cap draws in under 2 s', () => {
    const big = Array.from({ length: SCRATCH_PLOT_MAX_ROWS }, (_, i) => ({ x: Math.sin(i), y: Math.cos(i * 1.3), g: String(i % 4) }))
    const t0 = performance.now()
    const svg = Plot.plot(buildScratchPlot({ data: big, marks: [{ mark: 'dot', options: { x: 'x', y: 'y', fill: 'g', r: 1.5 } }] } as ScratchPlotSpec, look)) as SVGElement
    document.body.appendChild(svg)
    svg.getBoundingClientRect()
    const ms = performance.now() - t0
    svg.remove()
    // eslint-disable-next-line no-console
    console.info(`ROW_CAP_TIMINGS ${SCRATCH_PLOT_MAX_ROWS} dots: ${ms.toFixed(0)} ms`)
    expect(ms).toBeLessThan(2000)
  })
})
