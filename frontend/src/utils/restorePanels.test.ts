import { describe, it, expect } from 'vitest'
import { mergePanelsFromCapture, samePanelState, type CapturedPanel } from './restorePanels'
import type { CanvasItem } from '../composables/useCanvasPanels'
import type { PanelGeom } from '../stores/canvasPanels'

function fakeStore(panels: CanvasItem<unknown>[], nextId: number) {
  const entry = { panels, activeId: 0, nextId, arrangeSeq: 0 }
  const geoms: Record<string, PanelGeom> = {}
  return { entry, geoms, ensure: () => entry, getGeom: (k: string) => geoms[k], setGeom: (k: string, g: PanelGeom) => { geoms[k] = g } }
}
const cap = (panelId: string, ui: Record<string, unknown>): CapturedPanel =>
  ({ panelId, position: { x: 10, y: 20, w: 300, h: 200 }, plotRef: { specId: String(ui.specId), ui } })
const build = (cp: CapturedPanel) => ({ ...(cp.plotRef!.ui as Record<string, unknown>) })

describe('samePanelState', () => {
  it('ignores key order and the capture-only selUids', () => {
    expect(samePanelState({ specId: 's', sel: ['a'], vis: { x: 1, y: 2 } },
                          { vis: { y: 2, x: 1 }, sel: ['a'], specId: 's', selUids: ['u'] })).toBe(true)
  })
  it('a changed measure is a different plot', () => {
    expect(samePanelState({ specId: 's', measure: 'speed' }, { specId: 's', measure: 'angle' })).toBe(false)
  })
})

describe('mergePanelsFromCapture', () => {
  const images = { id: 1, arrange: null, state: { kind: 'images' } }
  const plot = { id: 2, arrange: null, state: { specId: 's', measure: 'speed' } }

  it('focuses a panel that still shows the captured plot, and touches nothing else', () => {
    const s = fakeStore([images, plot], 2)
    const ids = mergePanelsFromCapture(s, 'k', [cap('2', { specId: 's', measure: 'speed', selUids: [] })], build)
    expect(ids).toEqual([2])
    expect(s.entry.panels).toHaveLength(2)
    expect(s.entry.activeId).toBe(2)
    expect(Object.keys(s.geoms)).toEqual([])
  })

  it('focusing a minimised panel brings it out of the tray', () => {
    const s = fakeStore([images, { ...plot, minimised: true }], 2)
    mergePanelsFromCapture(s, 'k', [cap('2', { specId: 's', measure: 'speed' })], build)
    expect(s.entry.panels.find(p => p.id === 2)!.minimised).toBe(false)
  })

  it('adds the captured plot beside the others when the live panel has changed since', () => {
    const s = fakeStore([images, plot], 2)
    const ids = mergePanelsFromCapture(s, 'k', [cap('2', { specId: 's', measure: 'angle' })], build, { x: 5, y: 5 })
    expect(ids).toEqual([3])
    expect(s.entry.panels.map(p => p.id)).toEqual([1, 2, 3])     // nothing removed or renumbered
    expect(s.entry.nextId).toBe(3)
    expect(s.geoms['k:3']).toEqual({ x: 15, y: 25, w: 300, h: 200 })
  })

  it('adds a panel whose id is gone', () => {
    const s = fakeStore([images], 9)
    expect(mergePanelsFromCapture(s, 'k', [cap('2', { specId: 's' })], build)).toEqual([10])
    expect(s.entry.panels.map(p => p.id)).toEqual([1, 10])
  })
})

describe('mergePanelsFromCapture normalising the live panel', () => {
  it('an untouched panel matches its capture once the live state gets the same defaults', () => {
    const s = fakeStore([{ id: 2, arrange: null, state: { specId: 's', vis: { a: 1 } } }], 2)
    const withDefaults = (st: Record<string, unknown>) => ({ ...st, vis: { a: 1, b: 2, ...(st.vis as object) } })
    const ids = mergePanelsFromCapture(s, 'k', [cap('2', { specId: 's', vis: { a: 1 } })],
      cp => withDefaults(build(cp)), null, withDefaults)
    expect(ids).toEqual([2])
    expect(s.entry.panels).toHaveLength(1)
  })
})
