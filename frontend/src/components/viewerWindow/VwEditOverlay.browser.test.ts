// What Edit draws on the image: the width of a brush stroke is the pixels it covers, at any zoom.
import { describe, expect, it } from 'vitest'
import { h } from 'vue'
import { mountInto } from '../../test/browser/mount'
import VwEditOverlay from './VwEditOverlay.vue'

const ZOOM = 5
const mount = (over: object) => mountInto({ render: () => h('div', { style: 'position:relative;width:400px;height:300px' },
  [h(VwEditOverlay, { matrix: [ZOOM, 0, 0, ZOOM, 0, 0], strokes: [], brush: null, ghost: null, hint: '', note: null, ...over } as never)]) })
const stroke = (over: object) => ({ id: 1, tool: 'paint', size: 6, pts: [[10, 20], [40, 20]], ...over })

describe('VwEditOverlay', () => {
  it('a brush stroke is as wide as the brush, and a dab is a dot of that size', () => {
    const host = mount({ strokes: [stroke({}), stroke({ id: 2, pts: [[60, 40]] })] })
    const [line, dab] = [...host.querySelectorAll<SVGPathElement>('path')]
    const at = (p: SVGPathElement, x: number, y: number) => p.isPointInStroke(new DOMPoint(x, y))
    expect([at(line, 25, 22.9), at(line, 25, 23.1), at(line, 7.2, 20), at(line, 6.8, 20)]).toEqual([true, false, true, false])
    expect([at(dab, 62.9, 40), at(dab, 63.1, 40)]).toEqual([true, false])
    expect(getComputedStyle(line).vectorEffect).toBe('none')
  })
  it('the brush circle is the brush, and turns red to erase', () => {
    const of = (erase: boolean) => mount({ brush: { at: [30, 30], size: 8, erase } }).querySelector('circle')!
    const paint = of(false), erase = of(true)
    // 8 pixels at zoom 5 (the box leaves the line's own width out)
    expect(paint.getBoundingClientRect().width).toBeCloseTo(8 * ZOOM, 0)
    expect(getComputedStyle(erase).stroke).not.toBe(getComputedStyle(paint).stroke)
  })
  it('Split shows the straight line it will cut along', () => {
    const host = mount({ strokes: [stroke({ tool: 'split', pts: [[10, 10], [20, 40], [50, 10]] })] })
    const box = host.querySelector('path')!.getBBox()
    expect([box.x, box.y, box.width, box.height]).toEqual([10, 10, 40, 0])
  })
  it('what an edit did stands under the hint, and long lines stay off the boxes at the sides', () => {
    const long = 'Track 1 ends, and track 2 starts close by. '.repeat(4)
    const host = mount({ hint: long, note: { text: 'Undone: link' } })
    const [hint, note] = ['.vw-edit-hint', '.vw-edit-note'].map(c => host.querySelector(c)!.getBoundingClientRect())
    expect(note.top).toBeGreaterThanOrEqual(hint.bottom)
    expect(hint.width).toBeLessThan(host.firstElementChild!.getBoundingClientRect().width * 0.8)
    expect(mount({}).querySelector('.cc-hud-chip')).toBeNull()
  })
})
