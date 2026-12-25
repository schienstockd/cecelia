import { describe, expect, it } from 'vitest'
import { clampBrush, editCommand, ghostPlane, planesText, runsOutline, stepBrush, takesText, type CellRun, type EditCell } from './labelEdit'

/** Total length of the drawn edges, and whether every vertex has an even number of them (closed). */
function edges(d: string) {
  let len = 0
  const deg = new Map<string, number>()
  for (const [, x, y, dir, v] of d.matchAll(/M(-?\d+) (-?\d+)([HV])(-?\d+)/g)) {
    const a = [Number(x), Number(y)], b = dir === 'H' ? [Number(v), a[1]] : [a[0], Number(v)]
    const n = Math.abs(b[0] - a[0]) + Math.abs(b[1] - a[1])
    len += n
    for (let i = 0; i < n; i++) for (const s of [i, i + 1]) {
      const k = [a[0] + Math.sign(b[0] - a[0]) * s, a[1] + Math.sign(b[1] - a[1]) * s].join()
      deg.set(k, (deg.get(k) ?? 0) + 1)
    }
  }
  return { len, closed: [...deg.values()].every(n => n % 2 === 0) }
}

describe('runsOutline', () => {
  it('is the perimeter of the pixels, closed', () => {
    expect(edges(runsOutline([[3, 5, 1]]))).toEqual({ len: 4, closed: true })
    // 4 × 3 block
    expect(edges(runsOutline([[0, 0, 4], [0, 1, 4], [0, 2, 4]]))).toEqual({ len: 14, closed: true })
    // 3 × 3 ring: 12 outside + 4 round the hole
    expect(edges(runsOutline([[0, 0, 3], [0, 1, 1], [2, 1, 1], [0, 2, 3]]))).toEqual({ len: 16, closed: true })
    // an L: a 2-wide row under a 1-wide one keeps the bounding box's perimeter
    expect(edges(runsOutline([[0, 0, 1], [0, 1, 2]]))).toEqual({ len: 8, closed: true })
  })
  it('draws no line where two store chunks meet, whatever order the runs come in', () => {
    const cut: CellRun[] = [[2, 1, 2], [0, 0, 2], [0, 1, 2], [2, 0, 2]]
    expect(edges(runsOutline(cut))).toEqual({ len: 12, closed: true })
  })
  it('is empty for no pixels', () => expect(runsOutline([])).toBe(''))
})

const cellOn = (...zs: number[]): EditCell => ({ cell: 7, planes: zs.map(z => ({ z, runs: [[0, 0, 1]] })) })
describe('ghostPlane', () => {
  it('is the nearest plane, and none when the cell is on this one', () => {
    expect(ghostPlane(cellOn(6, 8), 8)).toBeNull()
    expect(ghostPlane(cellOn(6, 8), 7)?.z).toBe(6)
    expect(ghostPlane(cellOn(2, 9), 7)?.z).toBe(9)
    expect(ghostPlane(null, 7)).toBeNull()
  })
  it('names planes as the z slider does', () => {
    expect(planesText(cellOn(6, 8))).toBe('Planes 6, 8')
    expect(planesText(cellOn(0))).toBe('Plane 0')
  })
})

describe('editCommand', () => {
  const key = (k: string, m: Partial<KeyboardEvent> = {}) =>
    editCommand({ key: k, ctrlKey: false, metaKey: false, shiftKey: false, altKey: false, ...m })
  it('maps the keys, caps lock included', () => {
    expect(key('v')).toEqual({ do: 'tool', tool: 'select' })
    expect(key('D')).toEqual({ do: 'tool', tool: 'draw' })
    expect(key('z', { ctrlKey: true })).toEqual({ do: 'undo' })
    expect(key('Z', { metaKey: true, shiftKey: true })).toEqual({ do: 'redo' })
    expect(key('Backspace')).toEqual({ do: 'delete' })
  })
  it("leaves the browser's and the viewer's keys alone", () => {
    for (const k of [key('d', { ctrlKey: true }), key(' '), key('ArrowLeft'), key('1'), key('z')]) expect(k).toBeNull()
  })
  it('stays off in a text field but not on a toggle or slider', () => {
    expect(takesText({ tagName: 'INPUT', type: 'text' })).toBe(true)
    expect(takesText({ tagName: 'TEXTAREA' })).toBe(true)
    expect(takesText({ tagName: 'INPUT', type: 'checkbox' })).toBe(false)
    expect(takesText({ tagName: 'CANVAS' })).toBe(false)
  })
})

describe('the brush size', () => {
  it('moves by a pixel when small and by about a tenth when wide', () => {
    expect([stepBrush(8, 1), stepBrush(8, -1), stepBrush(40, 1), stepBrush(1, -1), stepBrush(100, 1)]).toEqual([9, 7, 44, 1, 100])
  })
  it('a stored value that is no size falls back', () => {
    expect([clampBrush(NaN), clampBrush(0), clampBrush(500), clampBrush(12.4)]).toEqual([8, 1, 100, 12])
  })
})
