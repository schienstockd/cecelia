// Track paths in a real browser: a newer selection does not wait for the older paths request. Each
// change (a track clicked in the timeline, the cap, the colour) is a different `/api/tracking/paths`
// request; the superseded one is aborted so the newer one goes out at once, and the server stops
// working on a reply nobody will draw.
import { afterEach, describe, expect, it, vi } from 'vitest'
import { h, reactive } from 'vue'
import TrackPathsView from './TrackPathsView.vue'
import { mountInto, unmountAll } from '../../test/browser/mount'
import { slowServer, until } from '../../test/browser/slowServer'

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
