// SummaryCanvas's global/local scope switch in a real browser: going global → local keeps what every
// plot showed. It used to read each plot's own (usually empty) local state, so every plot dropped its
// populations and settings at once. utils/scopeSwitch.ts.
import { afterEach, describe, expect, it, vi } from 'vitest'
import { h, provide, reactive } from 'vue'
import { routeLocationKey } from 'vue-router'
import SummaryCanvas from './SummaryCanvas.vue'
import { useCanvasPanelsStore } from '../../stores/canvasPanels'
import { useProjectStore } from '../../stores/project'
import { useProjectMetaStore } from '../../stores/projectMeta'
import { useWsStore } from '../../stores/ws'
import { defaultVis } from '../../plots/plot'
import { frames, mountInto, unmountAll } from '../../test/browser/mount'
import spec from '../../../../app/src/plotDefinitions/cell_properties.json'
import trackSpec from '../../../../app/src/plotDefinitions/track_measures.json'

const KEY = 'test:scope'
const POP = 'live::default/T cells'

afterEach(() => vi.unstubAllGlobals())

describe('SummaryCanvas scope switch', () => {
  it('global → local: every plot keeps the global populations and look', async () => {
    vi.stubGlobal('fetch', vi.fn(async (url: string) => {
      const u = String(url)
      const body = u.startsWith('/api/plots/definitions') ? [spec] : u.startsWith('/api/plots/populations') ? [] : {}
      return new Response(JSON.stringify(body), { headers: { 'Content-Type': 'application/json' } })
    }))
    let store!: ReturnType<typeof useCanvasPanelsStore>
    const host = mountInto({
      setup() {
        provide(routeLocationKey, reactive({ path: '/analysis', query: {}, params: {} }) as never)
        store = useCanvasPanelsStore()
        const e = store.ensure(KEY)
        const blank = () => ({ specId: 'cell_properties', sel: [] as string[], vis: defaultVis() })
        e.panels = [{ id: 1, arrange: null, state: blank() }, { id: 2, arrange: null, state: blank() }]
        e.nextId = 2; e.activeId = 1
        e.shared = { scope: 'global', sel: [POP], vis: { ...defaultVis(), pointSize: 7 } }
      },
      render: () => h('div', { style: 'width:1000px;height:700px' }, [h(SummaryCanvas, { imageUids: ['A'], canvasKey: KEY })]),
    })
    await frames(4)
    const local = host.querySelector<HTMLElement>('.pi-map-marker')?.closest('button')
    expect(local, 'local scope control rendered').toBeTruthy()
    local!.click()
    await frames(2)
    const e = store.ensure(KEY)
    expect(e.shared.scope).toBe('local')
    for (const p of e.panels) {
      const s = p.state as { sel: string[]; vis: { pointSize?: number } }
      expect(s.sel).toEqual([POP])
      expect(s.vis.pointSize).toBe(7)
    }
    // copies, not the global array itself
    expect((e.panels[0]!.state as { sel: string[] }).sel).not.toBe(e.shared.sel)
  })
})

// "Show series" opened its copies at the Tile grid's cell size (and Tile resized the source too), so a
// plot sized for reading came back as a set of differently shaped plots. Each copy now takes the
// source's size and the set lays out beside it (useCanvasPanels.duplicate).
describe('SummaryCanvas Show series', () => {
  it('every series plot opens at the source plot\'s size, none on top of another', async () => {
    vi.stubGlobal('fetch', vi.fn(async (url: string) => {
      const u = String(url)
      const body = u.startsWith('/api/plots/definitions') ? [trackSpec] : u.startsWith('/api/plots/populations') ? []
        : u.includes('/api/plot_data') ? { chartType: 'boxplot', measure: 'live.track.speed', series: [] } : {}
      return new Response(JSON.stringify(body), { headers: { 'Content-Type': 'application/json' } })
    }))
    const SRC = { x: 24, y: 20, w: 520, h: 390 }
    const host = mountInto({
      setup() {
        provide(routeLocationKey, reactive({ path: '/analysis', query: {}, params: {} }) as never)
        const store = useCanvasPanelsStore()
        const e = store.ensure('test:series')
        e.panels = [{ id: 1, arrange: null, state: { specId: 'track_measures', sel: [], vis: defaultVis(), chartType: 'boxplot' } }]
        e.nextId = 1; e.activeId = 1
        store.setGeom('test:series:1', SRC)
      },
      render: () => h('div', { style: 'width:1600px;height:900px' }, [h(SummaryCanvas, { imageUids: ['A'], canvasKey: 'test:series' })]),
    })
    await frames(6)
    const btn = [...host.querySelectorAll<HTMLButtonElement>('button')].find(b => b.querySelector('.pi-chart-bar'))
    expect(btn, 'Show series button rendered').toBeTruthy()
    btn!.click()
    await frames(4)
    const pop = document.querySelector<HTMLElement>('.sp-explode-pop')!
    const rows = pop.querySelectorAll<HTMLInputElement>('input[type="checkbox"]')
    for (const r of [...rows].filter(r => r.checked).slice(3)) r.click()   // keep three: a 2x2 set with the source
    await frames(2)
    ;[...pop.querySelectorAll('button')].find(b => b.textContent?.startsWith('Show'))!.click()
    await frames(6)
    const panels = [...host.querySelectorAll<HTMLElement>('.panel')]
    expect(panels).toHaveLength(4)
    const boxes = panels.map(p => ({ x: p.offsetLeft, y: p.offsetTop, w: p.offsetWidth, h: p.offsetHeight }))
    for (const b of boxes) expect({ w: b.w, h: b.h }).toEqual({ w: SRC.w, h: SRC.h })
    expect({ x: boxes[0].x, y: boxes[0].y }).toEqual({ x: SRC.x, y: SRC.y })   // the source stays put
    const overlap = (a: typeof SRC, b: typeof SRC) => a.x < b.x + b.w && b.x < a.x + a.w && a.y < b.y + b.h && b.y < a.y + a.h
    for (let i = 0; i < boxes.length; i++)
      for (let j = i + 1; j < boxes.length; j++) expect(overlap(boxes[i], boxes[j]), `${i} vs ${j}`).toBe(false)
  })
})

// "Send to Workbench": a module page's plot lands on its set's Workbench canvas as a copy, drawing the
// populations it draws on the page (utils/workbench.ts → sendPanelToWorkbench). The Workbench itself
// has no such button.
describe('SummaryCanvas Send to Workbench', () => {
  const stubDefs = () => vi.stubGlobal('fetch', vi.fn(async (url: string) => {
    const u = String(url)
    const body = u.startsWith('/api/plots/definitions') ? [spec] : u.startsWith('/api/plots/populations') ? [] : {}
    return new Response(JSON.stringify(body), { headers: { 'Content-Type': 'application/json' } })
  }))
  const mount = (canvasKey: string, workbench: boolean) => {
    let store!: ReturnType<typeof useCanvasPanelsStore>
    const host = mountInto({
      setup() {
        provide(routeLocationKey, reactive({ path: '/segment', query: {}, params: {} }) as never)
        useProjectStore().activeSetUid = 'S1'
        store = useCanvasPanelsStore()
        const e = store.ensure(canvasKey)
        e.panels = [{ id: 1, arrange: null, state: { specId: 'cell_properties', sel: [], vis: defaultVis(), measure: 'area' } }]
        e.nextId = 1; e.activeId = 1
        e.shared = { scope: 'global', sel: [POP], vis: defaultVis() }
        store.setGeom(`${canvasKey}:1`, { x: 30, y: 30, w: 410, h: 300 })
      },
      render: () => h('div', { style: 'width:1000px;height:700px' },
        [h(SummaryCanvas, { imageUids: ['A'], canvasKey, workbench })]),
    })
    return { host, store: () => store }
  }
  const sendBtn = (host: HTMLElement) =>
    [...host.querySelectorAll<HTMLButtonElement>('button')].find(b => b.querySelector('.pi-send'))

  it('copies the plot, with the populations it shows, onto the set\'s Workbench', async () => {
    stubDefs()
    const { host, store } = mount('summary:segment:S1', false)
    await frames(4)
    store().ensure('summary:workbench:S1').shared.workbenchView = 'rounds'   // left in Rounds: the canvas opens instead
    const btn = sendBtn(host)
    expect(btn, 'send button rendered').toBeTruthy()
    btn!.click()
    await frames(1)
    const wb = store().ensure('summary:workbench:S1')
    expect(wb.panels).toHaveLength(1)
    expect(wb.panels[0]!.state).toMatchObject({ specId: 'cell_properties', measure: 'area', sel: [POP] })
    expect(wb.shared.workbenchView).toBe('canvas')
    const src = store().getGeom('summary:segment:S1:1')!   // as the panel measured itself on mount
    expect(store().getGeom(`summary:workbench:S1:${wb.panels[0]!.id}`)).toMatchObject({ w: src.w, h: src.h })
    expect(store().ensure('summary:segment:S1').panels).toHaveLength(1)   // the page keeps its plot
  })

  it('the Workbench offers no send button', async () => {
    stubDefs()
    const { host } = mount('summary:workbench:S1', true)
    await frames(4)
    expect(host.querySelector('.panel')).toBeTruthy()
    expect(sendBtn(host)).toBeUndefined()
  })
})

// The Rounds view stands in for the Workbench's canvas, so nothing on the bar may change the canvas behind
// it: Tile, Cascade and Close all used to move or discard plots nobody could see. The agent's `arrange_plots`
// is not answered there either: its plots are not open, and a second tab showing the canvas may answer.
describe('SummaryCanvas Workbench Rounds', () => {
  afterEach(unmountAll)      // a panel deregisters its plot as it goes: while fetch is still stubbed
  const CK = 'summary:workbench:S1'
  const mount = () => {
    vi.stubGlobal('fetch', vi.fn(async (url: string) => {
      const u = String(url)
      const body = u.startsWith('/api/plots/definitions') ? [spec] : u.startsWith('/api/plots/populations') ? [] : {}
      return new Response(JSON.stringify(body), { headers: { 'Content-Type': 'application/json' } })
    }))
    let store!: ReturnType<typeof useCanvasPanelsStore>
    const asks: ((d: Record<string, unknown>) => void)[] = []
    const host = mountInto({
      setup() {
        provide(routeLocationKey, reactive({ path: '/workbench', query: {}, params: {} }) as never)
        useProjectStore().activeSetUid = 'S1'
        useProjectMetaStore().current = { uid: 'P', name: 'P' } as never
        const ws = useWsStore(), on = ws.on
        vi.spyOn(ws, 'on').mockImplementation((type, h) => { if (type === 'plot:request') asks.push(h as never); on(type, h) })
        store = useCanvasPanelsStore()
        const e = store.ensure(CK)
        e.panels = [{ id: 1, arrange: null, state: { specId: 'cell_properties', sel: [], vis: defaultVis() } }]
        e.nextId = 1; e.activeId = 1
        e.shared = { workbenchView: 'rounds' }
      },
      render: () => h('div', { style: 'width:1200px;height:700px' },
        [h(SummaryCanvas, { imageUids: ['A'], canvasKey: CK, workbench: true })]),
    })
    return { host, store: () => store, asks }
  }
  const bar = (host: HTMLElement) => host.querySelector<HTMLElement>('.sc-bar')!
  const CANVAS_ICONS = ['.pi-clone', '.pi-sitemap']

  it('offers only the view switch over Rounds, and the canvas controls again on the canvas', async () => {
    const { host, store } = mount()
    await frames(4)
    expect(bar(host).textContent).toMatch(/Canvas.*Rounds/)
    for (const i of CANVAS_ICONS) expect(bar(host).querySelector(i), i).toBeNull()
    const before = bar(host).children.length
    expect(before).toBe(1)
    store().ensure(CK).shared.workbenchView = 'canvas'
    await frames(3)
    for (const i of CANVAS_ICONS) expect(bar(host).querySelector(i), i).toBeTruthy()
    expect(store().ensure(CK).panels).toHaveLength(1)
  })

  it('arrange_plots leaves the plots behind Rounds alone, and lays them out on the canvas', async () => {
    const { store, asks } = mount()
    await frames(4)
    const arrange = async () => {
      for (const ask of asks) ask({ type: 'plot:request', kind: 'arrange', projectUid: 'P', plotId: CK, requestId: 'req-1', args: { rows: [['1']] } })
      await frames(4)
    }
    await arrange()
    expect(store().ensure(CK).panels[0]!.arrange).toBeNull()
    expect(store().ensure(CK).shared.workbenchView).toBe('rounds')
    store().ensure(CK).shared.workbenchView = 'canvas'
    await frames(3)
    await arrange()
    expect(store().ensure(CK).panels[0]!.arrange).toMatchObject({ x: expect.any(Number), w: expect.any(Number) })
  })
})
