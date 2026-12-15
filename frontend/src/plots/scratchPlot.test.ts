import { describe, it, expect } from 'vitest'
import CASES from './scratchPlotSpec.cases.json'
import REGISTRY from './scratchPlotSpec.json'
import { validateScratchPlot, buildScratchPlot, isCategoryColumn, SCRATCH_PLOT_MAX_ROWS, type ScratchPlotSpec } from './scratchPlot'
import { POPULATION_PALETTE } from './plot'

const look = { width: 400, height: 300, ink: '#111', ground: '#fff' }

describe('validateScratchPlot (the shared cases — the kernel checks the same file)', () => {
  for (const c of CASES.cases as { name: string; spec: unknown; refused?: string }[]) {
    it(c.name, () => {
      const errs = validateScratchPlot(c.spec)
      if (c.refused) expect(errs[0] ?? '').toContain(c.refused)
      else expect(errs).toEqual([])
    })
  }
  it('refuses a table over the row cap and says what to do instead', () => {
    const data = Array.from({ length: SCRATCH_PLOT_MAX_ROWS + 1 }, (_, i) => ({ x: i }))
    const errs = validateScratchPlot({ data, marks: [{ mark: 'dot', options: { x: 'x' } }] })
    expect(errs[0]).toContain('over the')
    expect(errs[0]).toContain('binX')
  })
  it('every whitelisted mark and transform is a real Plot export', async () => {
    const Plot = await import('@observablehq/plot') as unknown as Record<string, unknown>
    for (const m of REGISTRY.marks) expect(typeof Plot[m], m).toBe('function')
    for (const t of Object.keys(REGISTRY.transforms)) expect(typeof Plot[t], t).toBe('function')
  })
})

describe('buildScratchPlot', () => {
  const spec = (CASES.cases[1] as { spec: ScratchPlotSpec }).spec
  it('builds one Plot mark per spec mark, with the title', () => {
    const o = buildScratchPlot(spec, look)
    expect(o.marks).toHaveLength(2)
    expect(o.title).toBe('Speed')
    expect(o.width).toBe(400)
  })
  it('colours categories with the house palette unless the spec names a scheme', () => {
    const dots = (CASES.cases[0] as { spec: ScratchPlotSpec }).spec
    expect((buildScratchPlot(dots, look).color as { range: string[] }).range).toEqual([...POPULATION_PALETTE])
    const schemed = (CASES.cases[2] as { spec: ScratchPlotSpec }).spec
    expect((buildScratchPlot(schemed, look).color as { range?: string[] }).range).toBeUndefined()
  })
  it('a numeric colour column keeps Plot\'s sequential ramp; a constant colour uses no palette', () => {
    const data = [{ x: 1, y: 2, speed: 0 }, { x: 2, y: 3, speed: 10 }]
    const numeric = { data, marks: [{ mark: 'dot', options: { x: 'x', y: 'y', fill: 'speed' } }] } as ScratchPlotSpec
    expect(buildScratchPlot(numeric, look).color).toBeUndefined()
    const constant = { data, marks: [{ mark: 'dot', options: { x: 'x', y: 'y', fill: 'steelblue' } }] } as ScratchPlotSpec
    expect(buildScratchPlot(constant, look).color).toBeUndefined()
  })
  it('isCategoryColumn: text or true/false values, nulls aside; not a number column or a missing one', () => {
    const data = [{ a: null, b: 1, c: true, d: 'x' }, { a: 'OTI', b: null, c: false, d: 2 }]
    expect(isCategoryColumn(data, 'a')).toBe(true)
    expect(isCategoryColumn(data, 'b')).toBe(false)
    expect(isCategoryColumn(data, 'c')).toBe(true)
    expect(isCategoryColumn(data, 'd')).toBe(false)     // mixed: Plot reads it as numbers where it can
    expect(isCategoryColumn(data, 'red')).toBe(false)
    expect(isCategoryColumn(data, 3)).toBe(false)
  })
  it('refuses to build what the check refuses', () => {
    expect(() => buildScratchPlot({ data: [], marks: [{ mark: 'image' }] } as ScratchPlotSpec, look)).toThrow(/not an allowed mark/)
  })
})
