// The Chains page while its lists or a past run are on their way: it says it is loading, not that there is nothing.
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest'
import { h, provide, reactive } from 'vue'
import { routeLocationKey, routerKey } from 'vue-router'
import { useVueFlow } from '@vue-flow/core'
import ChainModule from './ChainModule.vue'
import { useProjectMetaStore } from '../stores/projectMeta'
import { useProjectStore } from '../stores/project'
import { useSettingsStore } from '../stores/settings'
import { useTaskStore } from '../stores/tasks'
import { useWsStore } from '../stores/ws'
import cellpose from '../../../app/src/tasks/segment/cellpose.json'
import { mountInto, unmountAll } from '../test/browser/mount'

const run = {
  runId: 'r1', chainName: 'c', createdAt: 1, imageUids: ['i1'], edges: [], reused: {},
  nodes: [{ id: 'seg', fn: 'segment.cellpose', params: {}, scope: 'image' }], imageStates: { i1: { seg: 'done' } },
}
let release: Record<'list' | 'run' | 'chains', (r: Response) => void>
const json = (body: unknown, status = 200) =>
  new Response(JSON.stringify(body), { status, headers: { 'Content-Type': 'application/json' } })

beforeEach(() => {
  release = {} as typeof release
  const held = (k: 'list' | 'run' | 'chains') => new Promise<Response>(res => { release[k] = res })
  vi.stubGlobal('fetch', vi.fn((url: string) => {
    const u = String(url)
    if (u.startsWith('/api/chains/runs')) return held('list')
    if (u.startsWith('/api/chains/run?')) return held('run')
    if (u.startsWith('/api/chains?')) return held('chains')
    return Promise.resolve(json(u.startsWith('/api/pools') ? [] : {}))
  }))
})
afterEach(() => { unmountAll(); vi.unstubAllGlobals() })

async function open() {
  release = {} as typeof release      // an earlier page's: the wait below is for this page's request
  const el = mountInto({
    setup() {
      provide(routeLocationKey, reactive({ path: '/chains', query: {}, params: {} }) as never)
      provide(routerKey, { push: () => {}, resolve: () => ({ matched: [] }) } as never)
      useProjectMetaStore().$patch({ current: { uid: 'P' } } as never)
      useSettingsStore()
      return () => h('div', { style: 'position:fixed;inset:0;display:flex' }, [h(ChainModule, { style: 'flex:1' })])
    },
  })
  await vi.waitFor(() => expect(release.chains).toBeTypeOf('function'))
  return el
}

async function openLive() {
  const el = await open()
  const live = await vi.waitFor(() => {
    const b = [...el.querySelectorAll<HTMLElement>('button')].find(x => x.textContent?.trim() === 'Live')
    if (!b) throw new Error('no Live tab yet')
    return b
  })
  live.click()
  const view = () => el.querySelector<HTMLElement>('.chain-live')!
  const see = (text: string) => vi.waitFor(() => expect(view().textContent).toContain(text), { timeout: 3000 })
  return { view, see }
}

describe('Live view while a run loads', () => {
  it('shows the wheel for the run list and for the run, then the run', async () => {
    const { view, see } = await openLive()
    expect(view().textContent).not.toContain('No runs yet')       // nor in the moment before the wheel
    await see('Loading run…')
    release.list(json({ runs: [{ runId: 'r1', chainName: 'c', createdAt: 1, imageCount: 1 }] }))
    await vi.waitFor(() => expect(release.run).toBeTypeOf('function'))
    await see('Loading run…')
    expect(view().textContent).not.toContain('No nodes for this run yet')
    release.run(json(run))
    await vi.waitFor(() => expect(view().querySelector('.live-node')).toBeTruthy(), { timeout: 3000 })
    expect(view().querySelector('.plot-spinner')).toBeNull()
  })

  it('says so when there are no runs, and when the history or the run could not be loaded', async () => {
    const { see } = await openLive()
    release.list(json({ runs: [{ runId: 'r1', chainName: 'c', createdAt: 1, imageCount: 1 }] }))
    await vi.waitFor(() => expect(release.run).toBeTypeOf('function'))
    release.run(json({ error: 'run not found: r1' }, 404))
    await see('This run could not be loaded')
    unmountAll()
    const empty = await openLive()
    release.list(json({ runs: [] }))
    await empty.see('No runs yet')
    unmountAll()
    const failed = await openLive()
    release.list(json({ error: 'x' }, 500))
    await failed.see('The run history could not be loaded')
  })
})

describe('Edit view while the chain list loads', () => {
  it('shows the wheel, then whether there are none or the list failed', async () => {
    const el = await open()
    expect(el.textContent).not.toContain('No chains yet')
    await vi.waitFor(() => expect(el.textContent).toContain('Loading chains…'), { timeout: 3000 })
    release.chains(json({ chains: [] }))
    await vi.waitFor(() => expect(el.textContent).toContain('No chains yet'))
    expect(el.textContent).not.toContain('Loading chains…')
    unmountAll()
    const failed = await open()
    release.chains(json({ error: 'x' }, 500))
    await vi.waitFor(() => expect(failed.textContent).toContain('Chains could not be loaded'))
  })
})

describe('Edit view while the task definitions load', () => {
  it('opens the chain only once they are in: named steps, with the defaults the file left out', async () => {
    let defsIn!: (r: Response) => void
    const defs = new Promise<Response>(res => { defsIn = res })
    const template = { name: 'c', umScaled: true, startTargets: [], edges: [], positions: {},
      nodes: [{ id: 'seg', fn: 'segment.cellpose', scope: 'image', params: {}, barrier_policy: 'all', resource_pool: '' }] }
    vi.stubGlobal('fetch', vi.fn(async (url: string) => {
      const u = String(url)
      if (u.startsWith('/api/tasks/definitions')) return (await defs).clone()
      return json(u.startsWith('/api/chains/get') ? template : u.startsWith('/api/chains/runs') ? { runs: [] }
        : u.startsWith('/api/chains?') ? { chains: ['c'] } : u.startsWith('/api/pools') ? [] : {})
    }))
    let flow!: ReturnType<typeof useVueFlow>
    const on = new Map<string, (d: Record<string, unknown>) => void>()
    const el = mountInto({
      setup() {
        provide(routeLocationKey, reactive({ path: '/chains', query: {}, params: {} }) as never)
        provide(routerKey, { push: () => {}, resolve: () => ({ matched: [] }) } as never)
        useProjectMetaStore().$patch({ current: { uid: 'P' } } as never)
        useWsStore().on = (t, h) => { on.set(t, h) }
        flow = useVueFlow({ id: 'chain-whiteboard' })
        return () => h('div', { style: 'position:fixed;inset:0;display:flex' }, [h(ChainModule, { style: 'flex:1' })])
      },
    })
    await vi.waitFor(() => expect(on.has('chains_updated')).toBe(true))
    on.get('chains_updated')!({ projectUid: 'P' })                  // a second way to the list
    await vi.waitFor(() => expect(el.textContent).toContain('Loading chains…'), { timeout: 3000 })
    defsIn(json({ segment: [cellpose] }))
    await vi.waitFor(() => expect(flow.nodes.value).toHaveLength(1), { timeout: 3000 })
    const { data } = flow.nodes.value[0]
    expect(data.label).toBe(cellpose.label)
    expect(data.resource_pool).toBe(cellpose.resource_pool)
    expect(Object.keys(data.params).length).toBeGreaterThan(0)      // the file stored none
  })

  it('fills an open chain in when the first load failed and Retry succeeds', async () => {
    let down = true
    const template = { name: 'c', umScaled: true, startTargets: [], edges: [], positions: {},
      nodes: [{ id: 'seg', fn: 'segment.cellpose', scope: 'image', params: {}, barrier_policy: 'all', resource_pool: '' }] }
    vi.stubGlobal('fetch', vi.fn(async (url: string) => {
      const u = String(url)
      if (u.startsWith('/api/tasks/definitions')) return down ? json({ error: 'x' }, 500) : json({ segment: [cellpose] })
      return json(u.startsWith('/api/chains/get') ? template : u.startsWith('/api/chains/runs') ? { runs: [] }
        : u.startsWith('/api/chains?') ? { chains: ['c'] } : u.startsWith('/api/pools') ? [] : {})
    }))
    let flow!: ReturnType<typeof useVueFlow>
    const el = mountInto({
      setup() {
        provide(routeLocationKey, reactive({ path: '/chains', query: {}, params: {} }) as never)
        provide(routerKey, { push: () => {}, resolve: () => ({ matched: [] }) } as never)
        useProjectMetaStore().$patch({ current: { uid: 'P' } } as never)
        flow = useVueFlow({ id: 'chain-whiteboard' })
        return () => h('div', { style: 'position:fixed;inset:0;display:flex' }, [h(ChainModule, { style: 'flex:1' })])
      },
    })
    await vi.waitFor(() => expect(flow.nodes.value).toHaveLength(1), { timeout: 3000 })
    expect(flow.nodes.value[0].data.label).toBe('cellpose')
    down = false
    el.querySelector<HTMLElement>('.palette-retry-btn')!.click()
    await vi.waitFor(() => expect(flow.nodes.value[0].data.label).toBe(cellpose.label), { timeout: 3000 })
    expect(flow.nodes.value[0].data.resource_pool).toBe(cellpose.resource_pool)
    expect(Object.keys(flow.nodes.value[0].data.params).length).toBeGreaterThan(0)
  })
})

describe('Live view after Run chain', () => {
  const template = { name: 'c', umScaled: true, startTargets: [], edges: [], positions: { seg: { x: 0, y: 0 } },
    nodes: [{ id: 'seg', fn: 'segment.cellpose', scope: 'image', params: {}, barrier_policy: 'all', resource_pool: '' }] }
  const past = { runId: 'r1', chainName: 'c', createdAt: 1, imageCount: 1 }

  /** The page with a finished past run of chain `c`, then Run chain pressed. */
  async function pressRun() {
    vi.stubGlobal('fetch', vi.fn(async (url: string) => {
      const u = String(url)
      return json(u.startsWith('/api/tasks/definitions') ? { segment: [cellpose] }
        : u.startsWith('/api/chains/get') ? template : u.startsWith('/api/chains/runs') ? { runs: [past] }
        : u.startsWith('/api/chains/run?') ? run : u.startsWith('/api/chains?') ? { chains: ['c'] }
        : u.startsWith('/api/pools') ? [] : {})
    }))
    const on = new Map<string, (d: Record<string, unknown>) => void>()
    let sent: Record<string, unknown> | undefined
    const el = mountInto({
      setup() {
        provide(routeLocationKey, reactive({ path: '/chains', query: {}, params: {} }) as never)
        provide(routerKey, { push: () => {}, resolve: () => ({ matched: [] }) } as never)
        useProjectMetaStore().$patch({ current: { uid: 'P' } } as never)
        useProjectStore().$patch({ sets: [{ uid: 'S', name: 's', images: [{ uid: 'i1', name: 'img', attr: {} }] }] } as never)
        const ws = useWsStore()
        ws.status = 'connected'
        ws.on = (t, h) => { on.set(t, h) }
        ws.send = m => { sent = m }
        return () => h('div', { style: 'position:fixed;inset:0;display:flex' }, [h(ChainModule, { style: 'flex:1' })])
      },
    })
    const button = (label: string) => vi.waitFor(() => {
      const b = [...el.querySelectorAll<HTMLButtonElement>('button')].find(x => x.textContent?.trim() === label && !x.disabled)
      if (!b) throw new Error(`no ${label} button yet`)
      return b
    }, { timeout: 3000 })
    ;(await button('Live')).click()
    const view = () => el.querySelector<HTMLElement>('.chain-live')
    await vi.waitFor(() => expect(view()?.querySelector('.live-node')).toBeTruthy(), { timeout: 3000 })   // the past run
    ;(await button('Edit')).click()
    ;(await button('Run chain')).click()
    await vi.waitFor(() => expect(sent?.type).toBe('chain:run'), { timeout: 3000 })
    await vi.waitFor(() => expect(view()).toBeTruthy())
    return { view: () => view()!, on, select: () => view()!.querySelector<HTMLSelectElement>('.live-run-select')! }
  }

  it('says the new run is starting, not the previous run, then shows it', async () => {
    const { view, select } = await pressRun()
    expect(view().querySelector('.live-node')).toBeNull()
    expect(select().selectedOptions[0].textContent).toContain('starting')
    await vi.waitFor(() => expect(view().textContent).toContain('Starting c…'), { timeout: 3000 })
    useTaskStore().addFromChainEvent({ runId: 'r2', nodeId: 'seg', imageUid: 'i1', imageName: 'img',
      projectUid: 'P', fn: 'segment.cellpose', label: 'Cellpose', status: 'queued', chainName: 'c' })
    await vi.waitFor(() => expect(view().querySelector('.live-node')).toBeTruthy(), { timeout: 3000 })
    expect(select().value).toBe('r2')
  })

  it('says why a run did not start, and picking the previous run shows that one', async () => {
    const { view, on, select } = await pressRun()
    on.get('chain:run:failed')!({ type: 'chain:run:failed', error: 'All selected images are excluded' })
    await vi.waitFor(() => expect(view().textContent).toContain('c did not start: All selected images are excluded'))
    expect(view().querySelector('.live-node')).toBeNull()
    select().value = 'r1'
    select().dispatchEvent(new Event('change'))
    await vi.waitFor(() => expect(view().querySelector('.live-node')).toBeTruthy(), { timeout: 3000 })
  })
})
