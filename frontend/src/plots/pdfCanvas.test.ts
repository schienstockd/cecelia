import { describe, it, expect } from 'vitest'
import { paginateCanvas, layoutPages, type CanvasPanelOut } from './pdf'

// a tiled canvas: `cols` × `rows` plots of w×h px with an 8 px gap (CanvasArrangeButtons' Tile)
function tiled(cols: number, rows: number, w = 357, h = 320, gap = 8): CanvasPanelOut[] {
  const out: CanvasPanelOut[] = []
  for (let r = 0; r < rows; r++) for (let c = 0; c < cols; c++)
    out.push({ geom: { x: gap + c * (w + gap), y: gap + r * (h + gap), w, h }, slot: { png: null, name: `r${r}c${c}` } })
  return out
}
const rowsOf = (page: { slots: { name?: string }[] }) => [...new Set(page.slots.map(s => s.name!.split('c')[0]))]

describe('paginateCanvas', () => {
  it('splits a tall 3×7 canvas over portrait pages between rows, never through a plot', () => {
    const pages = paginateCanvas(tiled(3, 7), 'Behaviour')
    expect(pages.map(p => p.orientation)).toEqual(['portrait', 'portrait'])
    expect(pages.map(rowsOf)).toEqual([['r0', 'r1', 'r2', 'r3'], ['r4', 'r5', 'r6']])
    expect(pages.map(p => p.title)).toEqual(['Behaviour (1/2)', 'Behaviour (2/2)'])
    expect(pages.flatMap(p => p.slots)).toHaveLength(21)
  })
  it('keeps one scale on every page — the last, shorter strip is top-aligned, not enlarged', () => {
    const laid = layoutPages(paginateCanvas(tiled(3, 7), 'B'))
    const w0 = laid[0].slots[0].w, w1 = laid[1].slots[0].w
    expect(w1).toBeCloseTo(w0, 6)
    expect(laid[1].slots[0].yTop).toBeCloseTo(laid[0].slots[0].yTop, 6)
    // every slot stays on its sheet
    for (const lp of laid) for (const s of lp.slots) expect(s.yTop + s.h).toBeLessThanOrEqual(lp.pageH)
  })
  it('a canvas that fits stays one page, untitled by count', () => {
    const pages = paginateCanvas(tiled(5, 2), 'Phenotype')
    expect(pages).toHaveLength(1)
    expect(pages[0].orientation).toBe('landscape')
    expect(pages[0].title).toBe('Phenotype')
  })
  it('moves the cut up past a plot that would straddle it (free layout)', () => {
    const ps = tiled(1, 3, 1000, 300)
    // a tall plot beside rows 1–2 forbids a cut between them
    ps.push({ geom: { x: 1016, y: 316, w: 300, h: 616 }, slot: { png: null, name: 'r1tall' } })
    const pages = paginateCanvas(ps, 'Free')
    for (const p of pages) for (const s of p.slots) expect(s.rect.y + s.rect.h).toBeLessThanOrEqual(1 + 1e-9)
    const withTall = pages.find(p => p.slots.some(s => s.name === 'r1tall'))!
    expect(withTall.slots.map(s => s.name)).toEqual(expect.arrayContaining(['r1c0', 'r2c0', 'r1tall']))
  })
  it('a plot taller than a page gets a page of its own, shrunk to fit', () => {
    const pages = paginateCanvas([
      { geom: { x: 0, y: 0, w: 400, h: 300 }, slot: { png: null, name: 'a' } },
      { geom: { x: 0, y: 310, w: 400, h: 3000 }, slot: { png: null, name: 'huge' } },
    ], 'X')
    expect(pages.map(p => p.slots.map(s => s.name))).toEqual([['a'], ['huge']])
    const [, lp] = layoutPages(pages)
    expect(lp.slots[0].yTop + lp.slots[0].h).toBeLessThanOrEqual(lp.pageH)
  })
  it('ignores panels with no geometry and returns nothing for an empty canvas', () => {
    expect(paginateCanvas([], 'E')).toEqual([])
    expect(paginateCanvas([{ geom: { x: 0, y: 0, w: 0, h: 0 }, slot: { png: null } }], 'E')).toEqual([])
  })
})

describe('layoutPages orientation pin', () => {
  it('a pinned orientation wins over the aspect', () => {
    const [lp] = layoutPages([{ title: 't', aspect: 3, orientation: 'portrait', slots: [] }])
    expect(lp.pageW).toBeLessThan(lp.pageH)
  })
})
