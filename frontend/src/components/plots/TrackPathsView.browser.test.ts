// Track paths in a real browser: a newer selection does not wait for the older paths request. Each
// change (a track clicked in the timeline, the cap, the colour) is a different `/api/tracking/paths`
// request; the superseded one is aborted so the newer one goes out at once, and the server stops
// working on a reply nobody will draw.
import { afterEach, describe, expect, it, vi } from 'vitest'
import { h, reactive } from 'vue'
import TrackPathsView from './TrackPathsView.vue'
import { mountInto, unmountAll } from '../../test/browser/mount'
import { slowServer, until } from '../../test/browser/slowServer'
import { useViewerStore } from '../../stores/viewer'

function mount(state: Record<string, unknown>) {
  return mountInto({ render: () => h('div', { style: 'width:460px;height:420px;display:flex;flex-direction:column' },
    [h(TrackPathsView, { projectUid: 'p', imageUids: ['img1'], setUid: null, state })]) })
}

afterEach(() => vi.unstubAllGlobals())

describe('TrackPathsView load', () => {
  it('a newer request aborts the older one and goes out without waiting for it', async () => {
    const paths = slowServer(['/api/tracking/paths'])
    const state = reactive<Record<string, unknown>>({ limit: 100 })
    mount(state)
    await until(() => paths.length === 1)
    expect(paths[0]!.params.get('limit')).toBe('100')
    state.limit = 2000
    await until(() => paths.length === 2)
    expect(paths[0]!.signal?.aborted).toBe(true)
    expect(paths.map(p => p.params.get('limit'))).toEqual(['100', '2000'])
  })

  it('closing the panel stops its request', async () => {
    const paths = slowServer(['/api/tracking/paths'])
    mount(reactive({}))
    await until(() => paths.length === 1)
    unmountAll()
    expect(paths[0]!.signal?.aborted).toBe(true)
  })

  it('closed while its track list loads, it asks for nothing after', async () => {
    const reqs = slowServer(['/api/gating/channels', '/api/tracking/paths'])
    mount(reactive({}))
    await until(() => reqs.length === 1)
    unmountAll()                                  // cancels the track-list read; the mount's await resumes
    await new Promise(r => setTimeout(r, 300))    // past the load's debounce
    expect(reqs.map(r => r.path)).toEqual(['/api/gating/channels'])
  })
})

it('a track Claude marks is drawn on the path of its segmentation only, in a pooled group', async () => {
  const track = (y: number) => ({ t: [0, 1], x: [0, 10], y: [y, y], label: [1, 2] })
  const group = { key: 'g', label: '', imageUids: ['img1'], valueName: '', tracked: true, total: 2, shown: 2,
                  stepScale: 1, colorBy: '', colorKind: 'none', values: {}, paths: { 'A:2': track(0), 'B:2': track(8) },
                  sources: [{ label: 'A', imageUid: 'img1', valueName: 'A' }, { label: 'B', imageUid: 'img1', valueName: 'B' }] }
  vi.stubGlobal('fetch', vi.fn(async (url: string) => new Response(JSON.stringify(
    String(url).includes('/api/tracking/paths')
      ? { valueName: 'A', tracked: true, dropped: 0, total: 2, shown: 2, colorBy: '', colorKind: 'none', groups: [group] }
      : String(url).includes('/api/gating/channels')
        ? { valueNames: ['A', 'B'], trackedValueNames: ['A', 'B'], valueName: 'A', columns: [] } : []),
    { headers: { 'Content-Type': 'application/json' } })))
  const host = mount(reactive({ ends: false }))
  await until(() => !!host.querySelector('svg [aria-label="line"] path'), 3000)
  useViewerStore().setTrackHighlight({ imageUid: 'img1', valueName: 'B', trackIds: [2], origin: 'claude' })
  const marked = () => [...host.querySelectorAll<SVGPathElement>('svg [aria-label="line"][stroke-width="2.6"] path')]
  await until(() => marked().length > 0)
  expect(marked()).toHaveLength(1)
  const d = marked()[0].getAttribute('d')
  const base = [...host.querySelectorAll('svg [aria-label="line"]:not([stroke-width="2.6"]) path')].map(p => p.getAttribute('d'))
  expect(base.indexOf(d)).toBe(1)                         // the second path drawn, B's
  useViewerStore().setTrackHighlight(null)
})
