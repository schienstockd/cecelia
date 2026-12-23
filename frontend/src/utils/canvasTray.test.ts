import { describe, expect, it } from 'vitest'
import { fitTray, freeSpot, middleTruncate, searchTray, trayEntry, trayGroups, unminimisePanel } from './canvasTray'

const it_ = (key: string, claude: boolean, at: number, title = key) => ({ key, title, claude, at })

describe('trayGroups', () => {
  it('yours first, then Claude’s, each most recently minimised first', () => {
    const g = trayGroups([it_('a', false, 1), it_('x', true, 5), it_('b', false, 3), it_('y', true, 2)])
    expect(g.mine.map(i => i.key)).toEqual(['b', 'a'])
    expect(g.agent.map(i => i.key)).toEqual(['x', 'y'])
  })
})

describe('trayEntry', () => {
  it('a title starting with ✦ is Claude’s, shown without the ✦', () => {
    expect(trayEntry(it_('a', false, 0, '✦ Top hits'))).toMatchObject({ title: 'Top hits', claude: true })
    expect(trayEntry(it_('b', false, 0, 'Kept analysis'))).toMatchObject({ title: 'Kept analysis', claude: false })
  })
})

describe('fitTray', () => {
  it('everything fits: no overflow', () => {
    expect(fitTray(3, 2, 5, 4)).toEqual({ mine: 3, agent: 2 })
  })
  it('six of yours and four of Claude’s in room for five: Claude keeps one chip on the bar', () => {
    expect(fitTray(6, 4, 6, 5)).toEqual({ mine: 4, agent: 1 })
  })
  it('few of yours: Claude’s fill the rest of the bar', () => {
    expect(fitTray(1, 6, 5, 4)).toEqual({ mine: 1, agent: 3 })
  })
  it('only one group: it fills the bar', () => {
    expect(fitTray(0, 8, 5, 4)).toEqual({ mine: 0, agent: 4 })
    expect(fitTray(8, 0, 5, 4)).toEqual({ mine: 4, agent: 0 })
  })
  it('room for one chip: yours', () => {
    expect(fitTray(2, 2, 1, 1)).toEqual({ mine: 1, agent: 0 })
  })
  it('no room: all behind +N', () => {
    expect(fitTray(2, 2, 0, 0)).toEqual({ mine: 0, agent: 0 })
  })
})

describe('searchTray', () => {
  const items = [{ title: 'Known bleb: nuc-GFP inside the mask' }, { title: 'Fragmentation candidate' }]
  it('every word, any order, any case', () => {
    expect(searchTray(items, 'gfp known')).toEqual([items[0]])
  })
  it('empty query → all', () => {
    expect(searchTray(items, '  ')).toEqual(items)
  })
})

describe('middleTruncate', () => {
  it('short titles stay whole', () => {
    expect(middleTruncate('Kept analysis', 20)).toBe('Kept analysis')
  })
  it('keeps both the start and the end, at exactly max characters', () => {
    const a = middleTruncate('Known bleb: nuc-GFP inside the mask', 20)
    const b = middleTruncate('Known bleb cell, frames 79-94: mem-GFP', 20)
    expect(a.length).toBeLessThanOrEqual(20)
    expect(a.startsWith('Known')).toBe(true)
    expect(a.endsWith('the mask')).toBe(true)
    expect(b.endsWith('mem-GFP')).toBe(true)
    expect(a).not.toBe(b)
  })
})

describe('freeSpot', () => {
  const box = { x: 0, y: 0, w: 100, h: 100 }
  it('its own spot when clear', () => {
    expect(freeSpot({ ...box, x: 300 }, [box])).toEqual({ x: 300, y: 0 })
  })
  it('covered: the nearest clear spot beside the plot covering it', () => {
    expect(freeSpot(box, [box], 8)).toEqual({ x: 108, y: 0 })
  })
  it('no room to the right: below', () => {
    expect(freeSpot(box, [{ x: 0, y: 0, w: 250, h: 100 }], 8, 300)).toEqual({ x: 0, y: 108 })
  })
})

describe('unminimisePanel', () => {
  const G: Record<number, { x: number; y: number; w: number; h: number }> = {}
  const geomOf = (id: number) => G[id]
  it('with no workspace width: stays within the width the plots span (below, not off to the right)', () => {
    G[1] = { x: 0, y: 0, w: 300, h: 200 }; G[2] = { x: 0, y: 0, w: 300, h: 200 }
    const e = { arrangeSeq: 0, panels: [
      { id: 1, arrange: null, state: {}, minimised: true, minimisedAt: 1, overlapped: [] as number[] },
      { id: 2, arrange: null, state: {} }] }
    unminimisePanel(e, 1, geomOf)
    expect(e.panels[0]).toMatchObject({ minimised: false, arrange: { x: 0, y: 208 } })
    expect(e.panels[0]).not.toHaveProperty('minimisedAt')
    expect(e.panels[0]).not.toHaveProperty('overlapped')
  })
})
