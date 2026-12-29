// Population lists follow a write made elsewhere (Gate page, another tab, an agent): the server's
// `gating:pop-tree` push. The task form and Batch movies read theirs once, so an open one kept offering a
// deleted population and never listed a new one until the image or segmentation changed.
//
// The REAL components' setup runs, on a renderer that draws nothing (this suite has no DOM): what is
// checked is the list each hands its picker.
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest'
import { createRenderer, h, ssrContextKey, type Component } from 'vue'
import { createPinia, setActivePinia } from 'pinia'
import { createMemoryHistory, createRouter } from 'vue-router'
import ParamRenderer from '../tasks/ParamRenderer.vue'
import BatchMoviesPanel from '../modules/batchmovies/BatchMoviesPanel.vue'
import { useWsStore } from '../stores/ws'
import { useProjectStore } from '../stores/project'
import { useProjectMetaStore } from '../stores/projectMeta'
import { useSettingsStore } from '../stores/settings'

type Handler = Parameters<ReturnType<typeof useWsStore>['on']>[1]
interface Pop { name: string; uid: string; transient?: boolean }
let pops: Pop[]
let fail: boolean
let reads: string[]
let handlers: Handler[]
let unmount: (() => void) | null = null

const isPopRead = (u: string) => u.includes('/api/gating/pop-tree') || u.includes('/api/plots/populations')
beforeEach(() => {
  pops = [{ name: 'Alpha', uid: 'u1' }]; fail = false; reads = []; handlers = []
  vi.stubGlobal('window', { addEventListener() {}, removeEventListener() {} })
  vi.stubGlobal('localStorage', { getItem: () => null, setItem() {}, removeItem() {} })
  vi.stubGlobal('fetch', vi.fn(async (input: unknown) => {
    const url = String(input)
    if (!isPopRead(url)) return new Response('null', { headers: { 'Content-Type': 'application/json' } })
    reads.push(url)
    if (fail) return new Response(JSON.stringify({ error: 'x' }), { status: 500 })
    return new Response(JSON.stringify(url.includes('pop-tree') ? { tree: { populations: pops } }
      : [{ valueName: 'A', populations: pops.map(p => ({ path: `/${p.name}`, name: p.name, popType: 'flow',
                                                        granularity: 'cell', category: 'gated' })) }]))
  }))
  setActivePinia(createPinia())
  const ws = useWsStore()
  vi.spyOn(ws, 'on').mockImplementation((t, fn) => { if (t === 'gating:pop-tree') handlers.push(fn) })
  vi.spyOn(ws, 'off').mockImplementation((t, fn) => { if (t === 'gating:pop-tree') handlers = handlers.filter(x => x !== fn) })
})
afterEach(() => { unmount?.(); unmount = null; vi.restoreAllMocks(); vi.unstubAllGlobals() })

const { createApp } = createRenderer<object, object>({
  createElement: () => ({}), createText: () => ({}), createComment: () => ({}), insert() {}, remove() {},
  setText() {}, setElementText() {}, patchProp() {}, parentNode: () => null, nextSibling: () => null,
})

/** Mount `comp` drawing nothing; its script's own bindings come back (an SFC's `setup` state). */
function mount(comp: Component, props: Record<string, unknown>): Record<string, unknown> {
  let state!: Record<string, unknown>
  const inert = { ...(comp as object), render() { return null } } as Component
  const app = createApp({ render: () => h(inert, { ...props, ref: (i: unknown) => {
    if (i) state = (i as { $: { setupState: Record<string, unknown> } }).$.setupState } }) })
  app.use(createRouter({ history: createMemoryHistory(), routes: [{ path: '/:p(.*)*', component: { render: () => null } }] }))
  app.provide(ssrContextKey, {})   // a Node run compiles an SFC for SSR, and its setup registers here
  app.mount({})
  unmount = () => app.unmount()
  return state
}

const settle = () => new Promise(r => setTimeout(r, 20))
const push = async (d: Record<string, unknown> = {}) => {
  handlers.forEach(f => f({ projectUid: 'P', imageUid: 'I', valueName: 'A', popType: 'flow', ...d }))
  await settle()
}

describe('the task form’s population picker', () => {
  const form = async (multiple: boolean) => {
    const images = [{ uid: 'I', name: 'I', labels: { A: {} }, filepaths: {} }]
    const s = mount(ParamRenderer, {
      param: { key: 'pops', label: 'Pops', type: 'popSelection', accepts: ['flow'], multiple },
      modelValue: multiple ? [] : 'NONE',
      context: { projectUid: 'P', funName: 'x.y', images, values: { valueName: 'A' },
                 params: [{ key: 'valueName', label: 'S', type: 'valueNameSelection', field: 'labels' }] } })
    await settle()
    return () => JSON.stringify(multiple ? s.popMultiGroupsShown : s.popPickShown)
  }

  for (const multiple of [false, true]) {
    const kind = multiple ? 'several' : 'one'
    it(`${kind}: lists one added elsewhere, drops one deleted; another image's push reads nothing`, async () => {
      const listed = await form(multiple)
      expect(listed()).toContain('/Alpha')
      pops = [{ name: 'Beta', uid: 'u2' }]
      const n = reads.length
      await push({ imageUid: 'OTHER' })
      expect(reads.length).toBe(n)
      await push()
      expect(listed()).toContain('/Beta')
      expect(listed()).not.toContain('/Alpha')
    })

    it(`${kind}: a failed re-read keeps the list`, async () => {
      const listed = await form(multiple)
      fail = true
      const n = reads.length
      await push()
      expect(reads.length).toBe(n + 1)
      expect(listed()).toContain('/Alpha')
    })
  }

  it('one: another segmentation’s push reads nothing; several: it does', async () => {
    await form(false)
    let n = reads.length
    await push({ valueName: 'B' })
    expect(reads.length).toBe(n)
    unmount!()
    expect(handlers).toEqual([])
    await form(true)
    n = reads.length
    await push({ valueName: 'B' })
    expect(reads.length).toBe(n + 1)
  })

  it('never offers the viewer’s pick selection, which no run can read', async () => {
    const listed = await form(false)
    pops = [{ name: 'Gamma', uid: 'u3' }, { name: 'Pick selection', uid: 'p', transient: true }]
    await push()
    expect(listed()).toContain('/Gamma')
    expect(listed()).not.toContain('Pick selection')
  })
})

describe('Batch movies’ population list', () => {
  const panel = async () => {
    useProjectMetaStore().current = { uid: 'P', name: 'P' } as never
    const project = useProjectStore()
    project.sets = [{ uid: 'S', name: 'S', images: [{ uid: 'I', name: 'I', labels: { A: ['A.zarr'] }, filepaths: {} }] }] as never
    project.activeSetUid = 'S'
    const settings = useSettingsStore()
    settings.setBatchMovieConfig('S', { popType: 'flow', popValueName: 'A', popsFilter: ['/Alpha'] })
    const s = mount(BatchMoviesPanel, { selectedUids: ['I'], selectedNames: ['I'] })
    await settle()
    return { listed: () => (s.popPathOptions as { value: string }[]).map(o => o.value),
             picked: () => settings.getBatchMovieConfig('S').popsFilter }
  }

  it('a rename elsewhere relists the population and carries the pick', async () => {
    const { listed, picked } = await panel()
    expect(listed()).toEqual(['/Alpha'])
    pops = [{ name: 'Beta', uid: 'u1' }]
    await push({ imageUid: 'OTHER' })
    expect(listed()).toEqual(['/Alpha'])
    await push()
    expect(listed()).toEqual(['/Beta'])
    expect(picked()).toEqual(['/Beta'])
  })

  it('a failed re-read keeps the list and the pick', async () => {
    const { listed, picked } = await panel()
    fail = true
    const n = reads.length
    await push()
    expect(reads.length).toBe(n + 1)
    expect(listed()).toEqual(['/Alpha'])
    expect(picked()).toEqual(['/Alpha'])
  })
})
