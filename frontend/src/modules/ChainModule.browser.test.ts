// Building a chain with the mouse on the real Vue Flow: dragging from a step's output dot into empty
// canvas offers the next step, and a step dropped from the palette lands under the pointer. The task
// specs are the app's own.
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest'
import { h, provide, reactive } from 'vue'
import { routeLocationKey, routerKey } from 'vue-router'
import { useVueFlow } from '@vue-flow/core'
import ChainModule from './ChainModule.vue'
import { useProjectMetaStore } from '../stores/projectMeta'
import { useSettingsStore } from '../stores/settings'
import { frames, mountInto, unmountAll } from '../test/browser/mount'
import cellpose from '../../../app/src/tasks/segment/cellpose.json'
import btrack from '../../../app/src/tasks/tracking/bayesian_tracking.json'
import drift from '../../../app/src/tasks/cleanupImages/drift_correct.json'

const chain = {
  name: 'c', umScaled: true, startTargets: [],
  nodes: [{ id: 'seg', fn: 'segment.cellpose', scope: 'image', params: { outputValueName: 'Tcells' }, barrier_policy: 'all', resource_pool: '' }],
  edges: [], positions: { seg: { x: 100, y: 100 }, __start__: { x: 0, y: 200 } },
}
beforeEach(() => vi.stubGlobal('fetch', vi.fn(async (url: string) => {
  const u = String(url)
  const body = u.startsWith('/api/tasks/definitions') ? { segment: [cellpose], tracking: [btrack], cleanupImages: [drift] }
    : u.startsWith('/api/chains/get') ? chain : u.startsWith('/api/chains/runs') ? { runs: [] }
    : u.startsWith('/api/chains') ? { chains: ['c'] } : u.startsWith('/api/pools') ? [] : {}
  return new Response(JSON.stringify(body), { headers: { 'Content-Type': 'application/json' } })
})))
afterEach(() => { unmountAll(); vi.unstubAllGlobals() })

async function setup() {
  let flow!: ReturnType<typeof useVueFlow>
  const el = mountInto({
    setup() {
      provide(routeLocationKey, reactive({ path: '/chains', query: {}, params: {} }) as never)
      provide(routerKey, { push: () => {}, resolve: () => ({ matched: [] }) } as never)
      useProjectMetaStore().$patch({ current: { uid: 'P' } } as never)
      useSettingsStore()
      flow = useVueFlow({ id: 'chain-whiteboard' })
      return () => h('div', { style: 'position:fixed;inset:0;display:flex' }, [h(ChainModule, { style: 'flex:1' })])
    },
  })
  const node = (id: string) => el.querySelector<HTMLElement>(`.vue-flow__node[data-id="${id}"]`)
  await vi.waitFor(() => { if (!node('seg')?.querySelector('.source')) throw new Error('not drawn yet') }, { timeout: 5000 })
  await frames(6)
  const pane = () => el.querySelector('.wb-canvas .vue-flow__pane')!.getBoundingClientRect()
  const centre = (e: Element): [number, number] => { const r = e.getBoundingClientRect(); return [r.left + r.width / 2, r.top + r.height / 2] }
  const dot = (id: string, type: 'source' | 'target') => node(id)!.querySelector(`.vue-flow__handle.${type}`)!
  /** A point of the pane with nothing over it. */
  const empty = (): [number, number] => { const r = pane(); return [r.left + r.width * 0.6, r.top + r.height * 0.85] }
  const mouse = (on: EventTarget, type: string, [clientX, clientY]: [number, number]) =>
    on.dispatchEvent(new MouseEvent(type, { bubbles: true, cancelable: true, button: 0, clientX, clientY, view: window }))
  const drag = async (from: Element, to: [number, number]) => {
    mouse(from, 'mousedown', centre(from))
    const [x, y] = centre(from)
    for (const f of [0.5, 1]) { mouse(document, 'mousemove', [x + (to[0] - x) * f, y + (to[1] - y) * f]); await frames(1) }
    mouse(document.elementFromPoint(...to)!, 'mouseup', to)
    await frames(3)
  }
  const list = () => document.querySelector<HTMLElement>('.ss-menu')
  const item = (label: string) => [...list()!.querySelectorAll<HTMLElement>('.ss-item')].find(b => b.textContent?.trim() === label)!
  const groups = () => [...list()!.querySelectorAll('.ss-group')].map(g => g.textContent)
  const pick = async (label: string) => { mouse(item(label), 'mousedown', [0, 0]); await frames(3) }
  const steps = () => flow.nodes.value.filter(n => n.id !== '__start__')
  return { el, flow, drag, dot, empty, list, groups, pick, steps, node, mouse }
}

describe('chain: next step from a drag', () => {
  it('opens the list at the drop; a pick adds one connected, prefilled step, and one undo takes it back', async () => {
    const c = await setup()
    const at = c.empty()
    await c.drag(c.dot('seg', 'source'), at)
    expect(c.list(), 'the list opened').not.toBeNull()
    const menu = c.list()!.getBoundingClientRect()
    // at the drop, or flipped above it where the window ends
    expect(Math.abs(menu.left - at[0])).toBeLessThan(20)
    expect(Math.min(Math.abs(menu.top - at[1]), Math.abs(menu.bottom - at[1]))).toBeLessThan(30)
    expect(c.groups()[0]).toBe('Uses Tcells')
    expect(c.list()!.querySelectorAll('.ss-item')[0].textContent?.trim()).toBe('Bayesian tracking')
    expect(c.groups()).toHaveLength(3)                          // and the other two steps under their pages
    await c.pick('Bayesian tracking')
    expect(c.list()).toBeNull()
    const added = c.steps().filter(n => n.id !== 'seg')
    expect(added).toHaveLength(1)
    expect(added[0].data).toMatchObject({ fn: 'tracking.bayesian_tracking', params: { valueName: 'Tcells' } })
    expect(c.flow.edges.value.map(e => [e.source, e.target])).toEqual([['seg', added[0].id]])
    const box = c.node(added[0].id)!.getBoundingClientRect()
    expect(Math.abs(box.left - at[0]) + Math.abs(box.top - at[1])).toBeLessThan(4)

    window.dispatchEvent(new KeyboardEvent('keydown', { key: 'z', ctrlKey: true, cancelable: true }))
    await frames(4)
    expect(c.steps().map(n => n.id)).toEqual(['seg'])
    expect(c.steps()[0].data.params.outputValueName).toBe('Tcells')
    expect(c.flow.edges.value).toHaveLength(0)
  })

  it('Escape or a click elsewhere adds nothing', async () => {
    const c = await setup()
    for (const dismiss of [
      () => document.activeElement!.dispatchEvent(new KeyboardEvent('keydown', { key: 'Escape', bubbles: true, cancelable: true })),
      () => c.el.dispatchEvent(new PointerEvent('pointerdown', { bubbles: true })),
    ]) {
      await c.drag(c.dot('seg', 'source'), c.empty())
      expect(c.list()).not.toBeNull()
      dismiss()
      await frames(3)
      expect(c.list()).toBeNull()
      expect(c.steps()).toHaveLength(1)
    }
  })

  it('from the start dot it lists the pages', async () => {
    const c = await setup()
    await c.drag(c.dot('__start__', 'source'), c.empty())
    expect(c.groups()).toEqual(['Cleanup', 'Segment', 'Track'])
  })

  it('stays shut for a drag that connected, one from an input dot, and one dropped on a step', async () => {
    const c = await setup()
    await c.drag(c.dot('seg', 'target'), c.empty())
    expect(c.list(), 'from an input').toBeNull()
    const seg = c.node('seg')!.getBoundingClientRect()
    await c.drag(c.dot('__start__', 'source'), [seg.left + seg.width / 2, seg.top + seg.height / 2])
    expect(c.list(), 'onto a step').toBeNull()
    // just off the input dot: Vue Flow joins within a radius, with the pointer over the empty canvas
    const t = c.dot('seg', 'target').getBoundingClientRect()
    await c.drag(c.dot('__start__', 'source'), [t.left - 6, t.top + t.height / 2])
    expect(c.flow.edges.value).toHaveLength(1)
    expect(c.list(), 'after connecting').toBeNull()
  })
})

describe('chain: palette', () => {
  it('a step lands under the pointer it is dropped with', async () => {
    const c = await setup()
    const at = c.empty()
    const row = [...c.el.querySelectorAll<HTMLElement>('.palette-item')].find(p => p.textContent?.includes('Drift'))!
    const data = new DataTransfer()
    row.dispatchEvent(new DragEvent('dragstart', { bubbles: true, dataTransfer: data }))
    c.el.querySelector('.wb-canvas .vue-flow__pane')!
      .dispatchEvent(new DragEvent('drop', { bubbles: true, cancelable: true, dataTransfer: data, clientX: at[0], clientY: at[1] }))
    await frames(4)
    const added = c.steps().find(n => n.id !== 'seg')!
    const box = c.node(added.id)!.getBoundingClientRect()
    expect(box.left).toBeCloseTo(at[0], 0)
    expect(box.top).toBeCloseTo(at[1], 0)
  })
})
