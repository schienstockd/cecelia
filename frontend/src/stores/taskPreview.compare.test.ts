import { beforeEach, afterEach, describe, expect, it, vi } from 'vitest'
import { createPinia, setActivePinia } from 'pinia'
import { useTaskPreviewStore } from './taskPreview'
import { useViewerStore } from './viewer'

// The comparison is one request per model, the form's first, and one model failing must not take the
// others down.
type Body = { params: { models: Record<string, { model: string }> }; compare?: { id: string; reference: boolean } }
const paths = { same: 'M0 0L1 0L1 1Z', extra: '', missing: '' }

function stubRun(reply: (b: Body) => { status?: number; body: unknown }) {
  const runs: Body[] = []
  vi.stubGlobal('fetch', vi.fn((url: string, init?: RequestInit) => {
    if (String(url).includes('/api/preview/run')) {
      const b = JSON.parse(String(init?.body)) as Body
      runs.push(b)
      const r = reply(b)
      return Promise.resolve(new Response(JSON.stringify(r.body), { status: r.status ?? 200 }))
    }
    return Promise.resolve(new Response(JSON.stringify({ alive: true, starting: false }), { status: 200 }))
  }))
  return runs
}
/** Every model answers at once but `cpsam`, whose reply waits for `finish()`. */
function heldRun() {
  let release = () => {}
  const runs = stubRun(() => ({ body: { counts: { base: 3 }, compare: { cells: 3, paths } } }))
  const inner = fetch
  vi.stubGlobal('fetch', vi.fn(async (url: string, init?: RequestInit) => {
    const res = await inner(url, init)
    if (String(url).includes('/api/preview/run') && modelOf(JSON.parse(String(init?.body))) === 'cpsam')
      await new Promise<void>(r => { release = r })
    return res
  }))
  return { runs, finish: () => release() }
}
const modelOf = (b: Body) => b.params.models['0'].model
const params = { valueName: 'default', models: { '0': { model: 'cpsam_v2', matchAs: 'base' } } }

async function started(picks: string[]) {
  const viewer = useViewerStore(), preview = useTaskPreviewStore()
  viewer.setOpenImage({ projectUid: 'p', imageUid: 'i', valueName: 'default', zarrPath: '/z', taskDir: '/t' } as never)
  viewer.setVisibleRegion({ xy: { X: [0, 64], Y: [0, 32] }, z: 2, t: 1, ndisplay: 2 })
  preview.compareOffered = ['cpsam', 'mine'].map(v => ({ value: v, label: v }))
  preview.compareLabels = { cpsam_v2: 'Two' }
  preview.comparePicks = picks
  preview.setContext({ projectUid: 'p', imageUid: 'i', valueName: 'default', funName: 'segment.cellpose', params })
  await preview.start()
  await vi.runAllTimersAsync()
  return { viewer, preview }
}

describe('taskPreview — comparing models', () => {
  beforeEach(() => {
    vi.useFakeTimers()
    vi.stubGlobal('window', { addEventListener() {}, removeEventListener() {},
      setTimeout: (...a: Parameters<typeof setTimeout>) => setTimeout(...a), clearTimeout: (t: number) => clearTimeout(t) })
    setActivePinia(createPinia())
  })
  afterEach(() => { vi.useRealTimers(); vi.unstubAllGlobals() })

  it('runs the form first as the reference, then each other model under the same id', async () => {
    const runs = stubRun(b => ({ body: { counts: { base: 3 }, compare: { cells: modelOf(b) === 'cpsam' ? 5 : 3, extra: 2, missing: 0, paths } } }))
    const { viewer } = await started(['mine', 'cpsam'])
    const last = runs.slice(-3)
    expect(last.map(modelOf)).toEqual(['cpsam_v2', 'cpsam', 'mine'])
    expect(last.map(b => b.compare?.reference)).toEqual([true, false, false])
    expect(new Set(last.map(b => b.compare?.id)).size).toBe(1)
    expect(viewer.modelCompare?.panes.map(p => [p.model, p.state, p.cells])).toEqual(
      [['cpsam_v2', 'done', 3], ['cpsam', 'done', 5], ['mine', 'done', 3]])
    expect(viewer.modelCompare?.panes.map(p => p.label)).toEqual(['Two', 'cpsam', 'mine'])   // the picker's name
    expect(viewer.modelCompare?.region).toEqual({ x0: 0, x1: 64, y0: 0, y1: 32, z: 2, t: 1 })
  })

  it('a model that fails leaves the others up', async () => {
    stubRun(b => modelOf(b) === 'cpsam'
      ? { status: 409, body: { error: 'Downloading', code: 'weights-downloading' } }
      : { body: { counts: { base: 3 }, compare: { cells: 3, paths } } })
    const { viewer, preview } = await started(['cpsam', 'mine'])
    expect(viewer.modelCompare?.panes.map(p => p.state)).toEqual(['done', 'failed', 'done'])
    expect(viewer.modelCompare?.panes[1].errorCode).toBe('weights-downloading')
    expect(preview.error).toBe('')
  })

  it('without a tick it is the ordinary preview, and closing goes back to it', async () => {
    const runs = stubRun(() => ({ body: { counts: { base: 3 }, compare: { cells: 3, paths } } }))
    const { viewer, preview } = await started(['cpsam'])
    expect(viewer.modelCompare).not.toBeNull()
    viewer.sendCompareAction('close')
    await vi.runAllTimersAsync()
    expect(preview.comparePicks).toEqual([])
    expect(viewer.modelCompare).toBeNull()
    expect(runs.at(-1)?.compare).toBeUndefined()
  })

  it('closing while a model is still running closes at once, and its late result does not reopen it', async () => {
    const { runs, finish } = heldRun()
    const { viewer } = await started(['cpsam'])
    expect(viewer.modelCompare?.panes.map(p => p.state)).toEqual(['done', 'running'])
    viewer.sendCompareAction('close')
    await vi.advanceTimersByTimeAsync(0)
    expect(viewer.modelCompare).toBeNull()
    finish()
    await vi.runAllTimersAsync()
    expect(viewer.modelCompare).toBeNull()
    expect(runs.at(-1)?.compare).toBeUndefined()
  })

  it('closing a pinned preview runs none of the models still waiting', async () => {
    const { runs, finish } = heldRun()
    const { viewer, preview } = await started(['cpsam', 'mine'])
    preview.pinned = true
    viewer.sendCompareAction('close')
    finish()
    await vi.runAllTimersAsync()
    expect(runs.map(modelOf)).not.toContain('mine')
    expect(viewer.modelCompare).toBeNull()
  })
})
