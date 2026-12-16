// The Gate page's plot canvas: Duplicate copies a gate plot with its settings, and "All gates" lays
// out one plot per gate group (utils/gateHierarchy), narrowed to the gating paths of two or more
// ticked populations, with "Show all" as the way back. Turning the mode off brings back the plots the
// user had.
import { describe, expect, it, vi } from 'vitest'
import { h } from 'vue'
import { createMemoryHistory, createRouter } from 'vue-router'
import GatingPlots from './GatingPlots.vue'
import { useCanvasPanelsStore } from '../../stores/canvasPanels'
import { useWsStore } from '../../stores/ws'
import { frames, mountInto } from '../../test/browser/mount'

const lin = { kind: 'linear' }
const gate = (x: string, y: string) => ({ kind: 'rectangle', x_channel: x, y_channel: y,
  x_transform: lin, y_transform: lin, x_min: 1, x_max: 2, y_min: 1, y_max: 2 })
const pop = (name: string, g: unknown, children: unknown[] = []) =>
  ({ name, uid: `u-${name}`, colour: '#888888', show: true, gate: g, children })
// three gate groups: root (a×b) · /A (c×d) · /A/B (e×f); /A/C is gated beside B on /A (c×d)
const TREE = { value_name: 'seg', pop_type: 'flow', populations: [
  pop('A', gate('a', 'b'), [pop('B', gate('c', 'd'), [pop('D', gate('e', 'f'))]), pop('C', gate('d', 'c'))]),
] }
const KEY = 'gate:flow:I:seg'

function stubApi() {
  vi.stubGlobal('fetch', vi.fn(async (url: string) => {
    const u = String(url)
    if (u.includes('/plotdata')) return new Response(new ArrayBuffer(0))
    const body = u.includes('/pop-tree') ? { tree: TREE }
      : u.includes('/channels') ? { valueNames: ['seg'], valueName: 'seg', channels: ['a', 'b', 'c', 'd', 'e', 'f'],
          columns: ['a', 'b', 'c', 'd', 'e', 'f'] }
      : u.includes('/plotmeta') ? { xExtent: [0, 10], yExtent: [0, 10], xTicks: [], yTicks: [], gates: [] }
      : {}
    return new Response(JSON.stringify(body), { headers: { 'Content-Type': 'application/json' } })
  }))
}

function mount() {
  localStorage.setItem('cc.gate.lastVn.flow.I', 'seg')
  let store!: ReturnType<typeof useCanvasPanelsStore>
  let push!: (d: Record<string, unknown>) => void
  const router = createRouter({ history: createMemoryHistory(), routes: [{ path: '/:p(.*)*', component: { render: () => null } }] })
  const host = mountInto({
    setup() {
      store = useCanvasPanelsStore()
      const ws = useWsStore()
      const on = ws.on
      ws.on = (t, fn) => { if (t === 'gating:pop-tree') push = fn; on(t, fn) }
      return () => h('div', { style: 'width:1200px;height:900px' }, [h(GatingPlots, { imageUid: 'I', popType: 'flow' })])
    },
  }, app => app.use(router))
  const plots = () => host.querySelectorAll('[data-guide="gate.plot"]').length
  const button = (text: string) =>
    [...host.querySelectorAll<HTMLButtonElement>('button')].find(b => b.textContent?.trim() === text)!
  const parents = (key: string) => (store.entries[key]?.panels ?? []).map(p => (p.state as { parent: string }).parent)
  const sendTree = async (t: unknown) => { push({ imageUid: 'I', valueName: 'seg', popType: 'flow', tree: t }); await frames(3) }
  return { host, plots, button, parents, store: () => store, sendTree }
}

describe('GatingPlots', () => {
  it('Duplicate copies a gate plot with its settings', async () => {
    stubApi()
    const { host, plots, store } = mount()
    await vi.waitFor(() => expect(plots()).toBe(2))            // the two starter plots
    const panels = store().entries[KEY].panels
    Object.assign(panels[0].state as Record<string, unknown>, { parent: '/A', x: 'c', y: 'd', xt: 'log' })
    await frames(2)
    host.querySelector<HTMLButtonElement>('[aria-label="Duplicate plot"]')!.click()
    await vi.waitFor(() => expect(plots()).toBe(3))
    const copy = store().entries[KEY].panels[2].state as Record<string, unknown>
    expect([copy.parent, copy.x, copy.y, copy.xt]).toEqual(['/A', 'c', 'd', 'log'])
    expect(copy).not.toBe(panels[0].state)                    // its own settings, not a shared object
    vi.unstubAllGlobals()
  })

  it('All gates shows a plot per gate group, narrows to ticked paths, and gives the user plots back', async () => {
    stubApi()
    const { plots, button, parents, store } = mount()
    await vi.waitFor(() => expect(plots()).toBe(2))
    button('All gates').click()
    // root (A), /A (B + C share c×d), /A/B (D)
    await vi.waitFor(() => expect(plots()).toBe(3))
    expect(parents(`${KEY}:tree`)).toEqual(['root', '/A', '/A/B'])

    // two ticks narrow: D's path is root → A → B; C's is root → A
    store().entries[KEY].shared.hl = ['/A/C', '/A/B/D']
    await vi.waitFor(() => expect(parents(`${KEY}:tree`)).toEqual(['root', '/A', '/A/B']))
    store().entries[KEY].shared.hl = ['/A/C', '/A']
    await vi.waitFor(() => expect(parents(`${KEY}:tree`)).toEqual(['root', '/A']))
    // one tick is just colour: the whole tree
    store().entries[KEY].shared.hl = ['/A/C']
    await vi.waitFor(() => expect(parents(`${KEY}:tree`)).toEqual(['root', '/A', '/A/B']))

    store().entries[KEY].shared.hl = ['/A/C', '/A']
    await vi.waitFor(() => expect(plots()).toBe(2))
    button('Show all').click()
    await vi.waitFor(() => expect(plots()).toBe(3))
    expect(store().entries[KEY].shared.hl).toEqual(['/A/C', '/A'])   // the ticks stay

    button('All gates').click()
    await vi.waitFor(() => expect(plots()).toBe(2))
    expect(parents(KEY)).toEqual(['root', 'root'])
    vi.unstubAllGlobals()
  })

  it('a rename reaches the plots of the canvas that is off screen', async () => {
    stubApi()
    const { plots, button, parents, store, sendTree } = mount()
    await vi.waitFor(() => expect(plots()).toBe(2))
    ;(store().entries[KEY].panels[0].state as Record<string, unknown>).parent = '/A/B'
    button('All gates').click()
    await vi.waitFor(() => expect(plots()).toBe(3))
    const ids = () => store().entries[`${KEY}:tree`].panels.map(p => p.id)
    const before = ids()
    // B renamed to B2 while the user's own plots are off screen
    const renamed = JSON.parse(JSON.stringify(TREE).replaceAll('"B"', '"B2"'))
    await sendTree(renamed)
    await vi.waitFor(() => expect(parents(KEY)).toEqual(['/A/B2', 'root']))
    // the All gates plot on B is the same plot, re-keyed — not rebuilt
    expect(parents(`${KEY}:tree`)).toEqual(['root', '/A', '/A/B2'])
    expect(ids()).toEqual(before)
    vi.unstubAllGlobals()
  })

  it('Show all survives a rename of a ticked pop', async () => {
    stubApi()
    const { plots, button, store, sendTree } = mount()
    await vi.waitFor(() => expect(plots()).toBe(2))
    button('All gates').click()
    store().entries[KEY].shared.hl = ['/A/C', '/A']
    // already 2 plots before the ticks, so wait for what the ticks render: the Show all button
    await vi.waitFor(() => expect(button('Show all')).toBeTruthy())
    button('Show all').click()
    await vi.waitFor(() => expect(plots()).toBe(3))
    await sendTree(JSON.parse(JSON.stringify(TREE).replaceAll('"C"', '"C2"')))
    await vi.waitFor(() => expect(store().entries[KEY].shared.hl).toEqual(['/A/C2', '/A']))
    await frames(3)
    expect(plots()).toBe(3)
    vi.unstubAllGlobals()
  })
})
