import { describe, it, expect, beforeEach, vi } from 'vitest'
import { setActivePinia, createPinia } from 'pinia'
import { ref } from 'vue'
import { useCanvasPanels } from './useCanvasPanels'
import { useCanvasPanelsStore } from '../stores/canvasPanels'

// the store's autosave reads the open project; the real one needs a browser window
vi.mock('../stores/projectMeta', () => ({ useProjectMetaStore: () => ({ current: null }) }))

const KEY = 'summary:phenotype:IMG1'

// Duplicate used to `add()` a panel at the default size — the copy of a plot you had resized came up
// a different shape, so comparing the two meant resizing one by hand first.
describe('useCanvasPanels.duplicate', () => {
  beforeEach(() => setActivePinia(createPinia()))

  it('gives the copy the source size, offset so both stay visible', () => {
    const c = useCanvasPanels(ref(null), () => ({}), KEY)
    const src = c.add()
    const store = useCanvasPanelsStore()
    store.setGeom(`${KEY}:${src}`, { x: 100, y: 50, w: 420, h: 610 })
    const id = c.duplicate(src)
    expect(id).not.toBe(src)
    expect(c.activeId.value).toBe(id)
    const g = store.getGeom(`${KEY}:${id}`)!
    expect({ w: g.w, h: g.h }).toEqual({ w: 420, h: 610 })
    expect(g.x).toBeGreaterThan(100)
    expect(g.y).toBeGreaterThan(50)
  })

  it('a source with no saved geometry leaves the copy at the default placement', () => {
    const c = useCanvasPanels(ref(null), () => ({}), KEY)
    const id = c.duplicate(c.add())
    expect(useCanvasPanelsStore().getGeom(`${KEY}:${id}`)).toBeUndefined()
  })
})

// Show series used to `add()` one panel per measure and then Tile the whole canvas: every copy came up
// at the grid cell's size, not the plot you asked to see the series of (and the source was resized too).
describe('useCanvasPanels.duplicate — series', () => {
  beforeEach(() => setActivePinia(createPinia()))

  const SRC = { x: 100, y: 50, w: 420, h: 610 }
  const overlap = (a: typeof SRC, b: typeof SRC) =>
    a.x < b.x + b.w && b.x < a.x + a.w && a.y < b.y + b.h && b.y < a.y + a.h

  it('every series panel takes the source size, laid out beside it without overlapping', () => {
    const c = useCanvasPanels(ref(null), () => ({}), KEY, { tileBox: () => ({ w: 1400, h: 900 }) })
    const src = c.add()
    const store = useCanvasPanelsStore()
    store.setGeom(`${KEY}:${src}`, SRC)
    const ids = c.duplicate(src, 4)
    expect(ids).toHaveLength(4)
    const geoms = ids.map(id => store.getGeom(`${KEY}:${id}`)!)
    for (const g of geoms) expect({ w: g.w, h: g.h }).toEqual({ w: 420, h: 610 })
    expect(store.getGeom(`${KEY}:${src}`)).toEqual(SRC)                 // the source is left alone
    const all = [SRC, ...geoms]
    for (let i = 0; i < all.length; i++)
      for (let j = i + 1; j < all.length; j++) expect(overlap(all[i], all[j]), `${i} vs ${j}`).toBe(false)
    // wraps at the workspace edge: 1400 wide from x=100 fits 3 source-sized cells per row
    for (const g of geoms) expect(g.x + g.w).toBeLessThanOrEqual(1400)
  })
})

// Minimise parks a panel in the canvas's tray. Tile/Cascade lay out the panels you can SEE: a minimised
// one keeping a cell would leave a hole in the grid, and one Tiled while hidden would come back somewhere new.
describe('useCanvasPanels — minimised panels', () => {
  beforeEach(() => setActivePinia(createPinia()))

  it('Tile and Cascade skip a minimised panel and leave it untouched', () => {
    const c = useCanvasPanels(ref(null), () => ({}), KEY, { tileBox: () => ({ w: 1200, h: 800 }) })
    const [a, b, d] = [c.add(), c.add(), c.add()]
    c.setMinimised(a, true)
    c.arrangeCascade()
    const by = (id: number) => c.panels.value.find(p => p.id === id)!
    expect(by(a).arrange).toBeNull()
    expect([by(b).arrange!.x, by(d).arrange!.x]).toEqual([16, 50])   // first and second shown panel
    c.arrangeGrid()
    expect(by(a).arrange).toBeNull()
    expect(by(b).arrange!.x).toBeLessThan(by(d).arrange!.x)          // two cells side by side, no hole
    expect(by(b).arrange!.y).toBe(by(d).arrange!.y)
  })

  it('restoring makes it the active panel; arrange_plots asking for it by id brings it back', () => {
    const c = useCanvasPanels(ref(null), () => ({}), KEY, { tileBox: () => ({ w: 1200, h: 800 }) })
    const [a, b] = [c.add(), c.add()]
    c.setMinimised(a, true)
    c.setMinimised(a, false)
    expect(c.activeId.value).toBe(a)
    c.setMinimised(a, true)
    c.arrangeRows([[b]])                                             // not asked → stays in the tray
    expect(c.panels.value.find(p => p.id === a)!.minimised).toBe(true)
    c.arrangeRows([[a, b]])
    expect(c.panels.value.find(p => p.id === a)!.minimised).toBe(false)
  })
})

// The tray: a plot comes back to its own spot unless one was put there while it was away (a cascade's
// overlap was there before, and stays); a close from the tray can be undone.
describe('useCanvasPanels — back from the tray, and undo', () => {
  beforeEach(() => setActivePinia(createPinia()))
  const geom = (x: number, y: number) => ({ x, y, w: 300, h: 200 })

  it('its spot taken while minimised: back at the nearest spot clear of the plot that took it', () => {
    const c = useCanvasPanels(ref(null), () => ({}), KEY, { tileBox: () => ({ w: 1200, h: 800 }) })
    const store = useCanvasPanelsStore()
    const [a, b] = [c.add(), c.add()]
    store.setGeom(`${KEY}:${a}`, geom(0, 0)); store.setGeom(`${KEY}:${b}`, geom(600, 0))
    c.setMinimised(a, true)
    store.setGeom(`${KEY}:${b}`, geom(0, 0))                      // B dragged onto A's spot
    c.setMinimised(a, false)
    const arr = c.panels.value.find(p => p.id === a)!.arrange!
    expect({ x: arr.x, y: arr.y }).toEqual({ x: 0, y: 208 })      // below B (200 tall + 8 gap): nearer than beside it
  })

  it('a cascade overlap from before minimising: back exactly where it was', () => {
    const c = useCanvasPanels(ref(null), () => ({}), KEY, { tileBox: () => ({ w: 1200, h: 800 }) })
    const store = useCanvasPanelsStore()
    const [a, b] = [c.add(), c.add()]
    store.setGeom(`${KEY}:${a}`, geom(0, 0)); store.setGeom(`${KEY}:${b}`, geom(30, 30))
    c.setMinimised(a, true)
    c.setMinimised(a, false)
    expect(c.panels.value.find(p => p.id === a)!.arrange).toBeNull()
  })

  it('putBack restores closed panels at their place in the list, with their geometry and tray state', () => {
    const c = useCanvasPanels(ref(null), () => ({ n: 0 }), KEY)
    const store = useCanvasPanelsStore()
    const [a, b, d] = [c.add(), c.add(), c.add()]
    store.setGeom(`${KEY}:${b}`, geom(5, 6))
    c.setMinimised(b, true)
    const snap = c.snapshot([b])
    c.remove(b)
    expect(store.getGeom(`${KEY}:${b}`)).toBeUndefined()
    c.putBack(snap)
    expect(c.panels.value.map(p => p.id)).toEqual([a, b, d])
    expect(c.panels.value[1]!.minimised).toBe(true)
    expect(store.getGeom(`${KEY}:${b}`)).toEqual(geom(5, 6))
    c.putBack(snap)                                                // twice: no duplicate
    expect(c.panels.value).toHaveLength(3)
  })
})
