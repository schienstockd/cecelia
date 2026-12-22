import { describe, it, expect } from 'vitest'
import { containRect, clampView, zoomAt, zoomTo, panBy, nativeScale, maxScale, FIT, toNorm, fromNorm, NORM_FIT } from './imagePanZoom'

// a wide strip (16 frames side by side) in a squarish panel: letterboxed top and bottom
const box = { w: 400, h: 300 }
const natural = { w: 4000, h: 500 }
const rect = containRect(box, natural)   // 400 × 50 at y = 125

describe('imagePanZoom', () => {
  it('contain-fits the figure and centres the letterbox', () => {
    expect(rect).toEqual({ x: 0, y: 125, w: 400, h: 50 })
  })

  it('keeps the point under the cursor fixed while zooming', () => {
    const p = { x: 100, y: 150 }
    const v = zoomAt(FIT, 4, p.x, p.y, box, rect)
    // the figure point under the cursor before: ((p - t) / s); after: the same
    expect((p.x - v.tx) / v.s).toBeCloseTo(p.x)
    expect(v.s).toBe(4)
  })

  it('centres an axis the zoomed figure still does not fill', () => {
    const v = zoomAt(FIT, 2, 10, 10, box, rect)   // strip is 100 px tall at 2×: still letterboxed
    expect(v.ty + v.s * rect.y + (v.s * rect.h) / 2).toBeCloseTo(box.h / 2)
  })

  it('never leaves a gap on an axis the figure overflows', () => {
    const v = panBy(zoomAt(FIT, 4, 200, 150, box, rect), 10_000, 0, box, rect)
    expect(v.tx).toBeCloseTo(0)                       // left edge pinned at the box's left
    const w = panBy(v, -1e6, 0, box, rect)
    expect(w.tx + w.s * rect.w).toBeCloseTo(box.w)    // right edge pinned at the box's right
  })

  it('does not zoom out past the fit, or in past the cap', () => {
    expect(zoomAt(FIT, 0.2, 50, 50, box, rect)).toEqual(FIT)
    const cap = maxScale(rect, natural)
    expect(zoomAt(FIT, 1e6, 50, 50, box, rect, cap).s).toBe(cap)
  })

  it('1:1 is one figure pixel per screen pixel, never below the fit', () => {
    expect(nativeScale(rect, natural)).toBe(10)
    expect(nativeScale(containRect(box, { w: 100, h: 50 }), { w: 100, h: 50 })).toBe(1)
    expect(zoomTo(FIT, 10, 0, 0, box, rect).s).toBe(10)
  })

  it('re-clamps a zoomed view when the panel shrinks', () => {
    const v = zoomAt(FIT, 4, 400, 150, box, rect)
    const small = { w: 200, h: 300 }
    const r2 = containRect(small, natural)
    const c = clampView(v, small, r2)
    expect(c.tx).toBeLessThanOrEqual(0)
    expect(c.tx + c.s * r2.w).toBeGreaterThanOrEqual(small.w - 1e-9)
  })
})

describe('normalised view (one zoom across figures of different sizes)', () => {
  // a square figure in a 400×200 box fits as 200×200 at x = 100
  const box = { w: 400, h: 200 }
  const rect = containRect(box, { w: 400, h: 400 })
  it('reads the fit as the figure centre at zoom 1', () => {
    expect(toNorm(FIT, box, rect)).toEqual(NORM_FIT)
  })
  it('puts the named figure point at the box centre at the named zoom', () => {
    // figure point (0.4, 0.5) is box x = 100 + 0.4·200 = 180, y = 100; at zoom 4 the box centre (200, 100)
    // sits over it when tx = 200 − 4·180 and ty = 100 − 4·100
    expect(fromNorm({ s: 4, cx: 0.4, cy: 0.5 }, box, rect)).toEqual({ s: 4, tx: -520, ty: -300 })
    const back = toNorm({ s: 4, tx: -520, ty: -300 }, box, rect)
    expect(back.cx).toBeCloseTo(0.4); expect(back.cy).toBeCloseTo(0.5); expect(back.s).toBe(4)
  })
  it('clamps each figure on its own: a point one figure cannot reach stops that one only', () => {
    const wide = containRect(box, { w: 800, h: 200 })          // fills the width: 400×100 at y = 50
    const n = { s: 2, cx: 0.5, cy: 0.7 }
    // at zoom 2 the wide figure is 200 px tall, exactly the box: it stays centred vertically
    expect(toNorm(fromNorm(n, box, wide), box, wide).cy).toBeCloseTo(0.5)
    // the square one is 400 px tall and goes on to 0.7: ty = 100 − 2·(0 + 0.7·200)
    const sq = fromNorm(n, box, rect)
    expect(sq.ty).toBeCloseTo(100 - 2 * 140)
    expect(toNorm(sq, box, rect).cy).toBeCloseTo(0.7)
  })
  it('caps the zoom at the figure\'s own max', () => {
    expect(fromNorm({ s: 50, cx: 0.5, cy: 0.5 }, box, rect, 8).s).toBe(8)
  })
})
