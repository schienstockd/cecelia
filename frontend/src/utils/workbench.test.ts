import { describe, it, expect } from 'vitest'
import { workbenchCanvasKey, workbenchCaptureSet, sendPanelToWorkbench, WORKBENCH_TAG, type CanvasEntryLike } from './workbench'
import { moduleRouteFor } from './moduleRoute'

describe('workbench keys', () => {
  it('the canvas key is a summary key filed under the set, so canvasPanels saves it', () => {
    expect(workbenchCanvasKey('S1')).toBe('summary:workbench:S1')
    expect(workbenchCanvasKey('S1').split(':')[2]).toBe('S1')       // objectOf takes the 3rd segment
  })

  it('a reopen routes back to the Workbench', () => {
    expect(moduleRouteFor(WORKBENCH_TAG)).toBe('/workbench')
  })

  it('reads the set a Workbench capture was shared from, and nothing from another page', () => {
    const env = (params: Record<string, unknown>) => ({ address: { plotSpec: { specId: 'multi-panel', params } } })
    expect(workbenchCaptureSet(env({ module: 'workbench', setUid: 'S1' }))).toBe('S1')
    expect(workbenchCaptureSet(env({ module: 'phenotype', setUid: 'S1' }))).toBeNull()
    expect(workbenchCaptureSet(env({ module: 'workbench' }))).toBeNull()
    expect(workbenchCaptureSet({ address: null })).toBeNull()
  })
})

describe('sendPanelToWorkbench', () => {
  const entry = (over: Partial<CanvasEntryLike> = {}): CanvasEntryLike =>
    ({ panels: [], activeId: 0, nextId: 0, shared: {}, ...over })

  it('adds a copy drawing the populations shown, not the panel’s stale own pick', () => {
    const t = entry()
    // an agent unit's panel: the copy is the user's, not the unit a redraw would swap
    const src = { specId: 'track_measures', measure: 'speed', sel: ['old'], vis: { a: 1 }, unitId: 'u1' }
    const { id } = sendPanelToWorkbench(t, src, { sel: ['live::T/OTI'], vis: { a: 2 } }, null, [])
    expect(id).toBe(1)
    expect(t.panels[0].state).toEqual({ specId: 'track_measures', measure: 'speed', sel: ['live::T/OTI'], vis: { a: 2 } })
    expect(t.activeId).toBe(1)
    src.measure = 'changed'                 // a copy: editing the module page's plot leaves it
    expect(t.panels[0].state.measure).toBe('speed')
  })

  it('switches a global Workbench to local, each open plot keeping the global pick', () => {
    const t = entry({ panels: [{ id: 3, arrange: null, state: { specId: 'x', sel: [] } }], nextId: 3,
                      shared: { scope: 'global', sel: ['g'], vis: { v: 1 } } })
    sendPanelToWorkbench(t, { specId: 'y' }, { sel: ['mine'], vis: null }, null, [])
    expect(t.shared.scope).toBe('local')
    expect(t.panels[0].state.sel).toEqual(['g'])
    expect(t.panels[0].state.vis).toEqual({ v: 1 })
    expect(t.panels[1]).toMatchObject({ id: 4, state: { sel: ['mine'] } })
  })

  it('leaves a local Workbench’s plots alone', () => {
    const t = entry({ panels: [{ id: 1, arrange: null, state: { sel: ['own'] } }], nextId: 1,
                      shared: { scope: 'local', sel: ['g'] } })
    sendPanelToWorkbench(t, { specId: 'y' }, { sel: [], vis: null }, null, [])
    expect(t.panels[0].state.sel).toEqual(['own'])
  })

  it('places the copy at the source size under the lowest plot', () => {
    const t = entry()
    const { box } = sendPanelToWorkbench(t, { specId: 'y' }, { sel: [], vis: null },
      { x: 500, y: 40, w: 320, h: 240 }, [{ x: 8, y: 8, w: 100, h: 100 }, { x: 200, y: 50, w: 100, h: 300 }], 8)
    expect(box).toEqual({ x: 8, y: 358, w: 320, h: 240 })
  })
})
