import { describe, it, expect, beforeEach, afterEach, vi } from 'vitest'
import { setActivePinia, createPinia } from 'pinia'
import { nextTick, ref } from 'vue'
import { useCanvasPanelsStore } from './canvasPanels'
import { useCanvasPanels } from '../composables/useCanvasPanels'

// the save reads only the open project's uid; the real store needs a browser window
vi.mock('./projectMeta', () => ({ useProjectMetaStore: () => ({ current: { uid: 'PRJ' } }) }))

// The autosave watches `geom` only one level deep (a drag writes it per mousemove). These pin that
// every way geometry changes — a moved panel, a removed one — still reaches disk, and that a panel's
// nested state, watched deep, does too.

const KEY = 'summary:phenotype:IMG1'
let posts: Array<{ objects: Record<string, { entries: Record<string, unknown>; geom: Record<string, unknown> }> }>

async function settleSave() {
  await nextTick()                      // the watcher runs → schedules the debounced save
  await vi.advanceTimersByTimeAsync(500) // past the 400ms debounce; the save's lazy import resolves
  await vi.dynamicImportSettled()
  await vi.advanceTimersByTimeAsync(0)
}

describe('canvasPanels autosave', () => {
  beforeEach(() => {
    vi.useFakeTimers()
    setActivePinia(createPinia())
    posts = []
    vi.stubGlobal('fetch', vi.fn(async (_url: string, init: RequestInit) => {
      posts.push(JSON.parse(String(init.body)))
      return new Response('{}')
    }))
  })
  afterEach(() => { vi.unstubAllGlobals(); vi.useRealTimers() })

  it('saves a moved panel — each move replaces the geometry object', async () => {
    const s = useCanvasPanelsStore()
    s.setGeom(`${KEY}:1`, { x: 10, y: 20, w: 300, h: 200 })
    await settleSave()
    s.setGeom(`${KEY}:1`, { x: 40, y: 60, w: 300, h: 200 })
    await settleSave()
    expect(posts.at(-1)!.objects.IMG1.geom[`${KEY}:1`]).toEqual({ x: 40, y: 60, w: 300, h: 200 })
  })

  it('saves a removed panel geometry', async () => {
    const s = useCanvasPanelsStore()
    s.setGeom(`${KEY}:1`, { x: 10, y: 20, w: 300, h: 200 })
    s.setGeom(`${KEY}:2`, { x: 400, y: 20, w: 300, h: 200 })
    await settleSave()
    s.delGeom(`${KEY}:2`)
    await settleSave()
    expect(Object.keys(posts.at(-1)!.objects.IMG1.geom)).toEqual([`${KEY}:1`])
  })

  it('saves an edit deep inside a panel state', async () => {
    const s = useCanvasPanelsStore()
    s.ensure(KEY).panels.push({ id: 0, arrange: null, state: { vis: { opts: { size: 1 } } } })
    await settleSave()
    ;(s.entries[KEY].panels[0].state as { vis: { opts: { size: number } } }).vis.opts.size = 3
    await settleSave()
    const saved = posts.at(-1)!.objects.IMG1.entries[KEY] as { panels: Array<{ state: unknown }> }
    expect(saved.panels[0].state).toEqual({ vis: { opts: { size: 3 } } })
  })
})

// A plot addressed from outside its canvas (Kiwi marking a point on it) comes out of the tray by its key.
describe('canvasPanels.showPanel', () => {
  beforeEach(() => setActivePinia(createPinia()))
  it('un-minimises exactly the panel the persist key names', () => {
    const store = useCanvasPanelsStore()
    const e = store.ensure(KEY)
    e.panels.push({ id: 1, arrange: null, state: {}, minimised: true }, { id: 12, arrange: null, state: {}, minimised: true })
    store.showPanel(`${KEY}:12`)
    expect(e.panels.map(p => p.minimised)).toEqual([true, false])
    store.showPanel('summary:other:IMG9:1')                       // another canvas: nothing to do
    expect(e.panels[0]!.minimised).toBe(true)
  })
  it('leaves the Workbench\'s Rounds view, where the canvas is not drawn; revealCanvas keeps the tray', () => {
    const store = useCanvasPanelsStore()
    const e = store.ensure(KEY)
    e.panels.push({ id: 1, arrange: null, state: {}, minimised: true })
    e.shared.workbenchView = 'rounds'
    store.revealCanvas(`${KEY}:1`)
    expect([e.shared.workbenchView, e.panels[0]!.minimised]).toEqual(['canvas', true])
    e.shared.workbenchView = 'rounds'
    store.showPanel(`${KEY}:1`)
    expect([e.shared.workbenchView, e.panels[0]!.minimised]).toEqual(['canvas', false])
  })
  it('the same way back as the tray: a plot put on its spot meanwhile → a clear spot', () => {
    const store = useCanvasPanelsStore()
    const e = store.ensure(KEY)
    e.panels.push({ id: 1, arrange: null, state: {} }, { id: 2, arrange: null, state: {} })
    store.setGeom(`${KEY}:1`, { x: 0, y: 0, w: 300, h: 200 })
    store.setGeom(`${KEY}:2`, { x: 600, y: 0, w: 300, h: 200 })
    useCanvasPanels(ref(null), () => ({}), KEY).setMinimised(1, true)
    store.setGeom(`${KEY}:2`, { x: 0, y: 0, w: 300, h: 200 })    // dragged onto 1's spot
    store.showPanel(`${KEY}:1`)
    expect(e.panels[0]!.minimised).toBe(false)
    expect(e.panels[0]!.arrange).toMatchObject({ x: 0, y: 208 })
  })
})
