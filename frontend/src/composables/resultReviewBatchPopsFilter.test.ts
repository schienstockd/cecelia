// RESULT-REVIEW: result-7be85f99
//
// Batch movies' saved population pick, when the tree changes while the panel is open. An EMPTY pick
// means "draw all populations", so a live re-read must never empty one: gates copied onto the image
// (same path, the source's uid), or the picked population deleted (and restored with Undo), would turn
// a movie of `/Alpha` into a movie of everything, with no notice.
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest'
import { createRenderer, h, ref, ssrContextKey, type Component } from 'vue'
import { createPinia, setActivePinia } from 'pinia'
import { createMemoryHistory, createRouter } from 'vue-router'
import BatchMoviesPanel from '../modules/batchmovies/BatchMoviesPanel.vue'
import { useWsStore } from '../stores/ws'
import { useProjectStore } from '../stores/project'
import { useProjectMetaStore } from '../stores/projectMeta'
import { useSettingsStore } from '../stores/settings'

type Handler = Parameters<ReturnType<typeof useWsStore>['on']>[1]
interface Pop { name: string; uid: string }
const ALPHA = { name: 'Alpha', uid: 'u1' }, OTHER = { name: 'Other', uid: 'u2' }
let pops: Pop[]
let handlers: Handler[]
let unmount: (() => void) | null = null

beforeEach(() => {
  pops = [ALPHA, OTHER]; handlers = []
  vi.stubGlobal('window', { addEventListener() {}, removeEventListener() {} })
  vi.stubGlobal('localStorage', { getItem: () => null, setItem() {}, removeItem() {} })
  vi.stubGlobal('fetch', vi.fn(async (input: unknown) => new Response(
    JSON.stringify(String(input).includes('/api/gating/pop-tree') ? { tree: { populations: pops } } : null))))
  setActivePinia(createPinia())
  vi.spyOn(useWsStore(), 'on').mockImplementation((t, fn) => { if (t === 'gating:pop-tree') handlers.push(fn) })
})
afterEach(() => { unmount?.(); unmount = null; vi.restoreAllMocks(); vi.unstubAllGlobals() })

const { createApp } = createRenderer<object, object>({
  createElement: () => ({}), createText: () => ({}), createComment: () => ({}), insert() {}, remove() {},
  setText() {}, setElementText() {}, patchProp() {}, parentNode: () => null, nextSibling: () => null,
})
const settle = () => new Promise(r => setTimeout(r, 20))

async function panel() {
  useProjectMetaStore().current = { uid: 'P', name: 'P' } as never
  const project = useProjectStore()
  project.sets = [{ uid: 'S', name: 'S', images: ['I', 'J'].map(uid => ({ uid, name: uid, labels: { A: ['A.zarr'], B: ['B.zarr'] }, filepaths: {} })) }] as never
  project.activeSetUid = 'S'
  const settings = useSettingsStore()
  settings.setBatchMovieConfig('S', { popType: 'flow', popValueName: 'A', popsFilter: ['/Alpha'] })
  let state!: Record<string, unknown>
  const ticked = ref(['I'])
  const inert = { ...(BatchMoviesPanel as object), render() { return null } } as Component
  const app = createApp({ render: () => h(inert, { selectedUids: ticked.value, selectedNames: ticked.value, ref: (i: unknown) => {
    if (i) state = (i as { $: { setupState: Record<string, unknown> } }).$.setupState } }) })
  app.use(createRouter({ history: createMemoryHistory(), routes: [{ path: '/:p(.*)*', component: { render: () => null } }] }))
  app.provide(ssrContextKey, {})   // a Node run compiles an SFC for SSR, and its setup registers here
  app.mount({})
  unmount = () => app.unmount()
  await settle()
  return {
    /** The tree is now `next`, and the server says so. */
    write: async (next: Pop[]) => {
      pops = next
      handlers.forEach(f => f({ projectUid: 'P', imageUid: 'I', valueName: 'A', popType: 'flow' }))
      await settle()
    },
    /** Tick these images; the first one's tree is `next`. */
    tick: async (uids: string[], next: Pop[]) => { pops = next; ticked.value = uids; await settle() },
    /** Choose another population type or segmentation in the panel; its tree is `next`. */
    choose: async (key: 'popType' | 'popValueName', v: string, next: Pop[]) => { pops = next; state[key] = v; await settle() },
    failReads: () => vi.stubGlobal('fetch', vi.fn(async () => new Response('{"error":"x"}', { status: 500 }))),
    picked: () => settings.getBatchMovieConfig('S').popsFilter,
    chips: () => (state.popPathOptions as { value: string }[]).map(o => o.value),
  }
}

describe('Batch movies keeps its population pick over a live tree change', () => {
  it('gates copied onto the image (same path, source uid) keep the pick', async () => {
    const { write, picked, chips } = await panel()
    await write([{ name: 'Alpha', uid: 's1' }, { name: 'Other', uid: 's2' }])
    expect(picked()).toEqual(['/Alpha'])
    expect(chips()).toEqual(['/Alpha', '/Other'])
  })

  it('deleting the only picked population does not widen the movie to all, and its chip can be unpicked', async () => {
    const { write, picked, chips } = await panel()
    await write([OTHER])
    expect(picked()).toEqual(['/Alpha'])
    expect(chips()).toEqual(['/Other', '/Alpha'])
  })

  it('delete then undo keeps the pick', async () => {
    const { write, picked, chips } = await panel()
    await write([OTHER])
    await write([ALPHA, OTHER])
    expect(picked()).toEqual(['/Alpha'])
    expect(chips()).toEqual(['/Alpha', '/Other'])
  })

  it('a rename after a copy still follows the population', async () => {
    const { write, picked } = await panel()
    await write([{ name: 'Alpha', uid: 's1' }, OTHER])
    await write([{ name: 'Beta', uid: 's1' }, OTHER])
    expect(picked()).toEqual(['/Beta'])
  })
})

// The same rule when the list is read for another image: ticking is not choosing other populations.
describe('Batch movies keeps its population pick when the ticked images change', () => {
  it('untick the image, then tick it again or another one gated on its own', async () => {
    const { tick, picked, chips } = await panel()
    await tick([], [])
    expect(picked()).toEqual(['/Alpha'])
    await tick(['J'], [{ name: 'Alpha', uid: 'j1' }, { name: 'Other', uid: 'j2' }])
    expect(picked()).toEqual(['/Alpha'])
    expect(chips()).toEqual(['/Alpha', '/Other'])
    await tick(['I'], [ALPHA, OTHER])
    expect(picked()).toEqual(['/Alpha'])
  })

  it('an image without the population, or whose tree can not be read', async () => {
    const { tick, failReads, picked } = await panel()
    await tick(['J'], [OTHER])
    expect(picked()).toEqual(['/Alpha'])
    failReads()
    await tick(['I'], [])
    expect(picked()).toEqual(['/Alpha'])
  })

  it('choosing another type or segmentation drops a pick its list lacks', async () => {
    const { choose, picked } = await panel()
    await choose('popValueName', 'B', [{ name: 'Alpha', uid: 'b1' }])
    expect(picked()).toEqual(['/Alpha'])
    await choose('popType', 'clust', [{ name: 'Cluster', uid: 'c1' }])
    expect(picked()).toEqual([])
  })
})
