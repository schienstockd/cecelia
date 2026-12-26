// Track diagnostics in a real browser: switching image while the diagnostics are loading aborts the old
// request, so its reply can never land over the new image's — and closing the panel stops it too.
import { afterEach, describe, expect, it, vi } from 'vitest'
import { h, reactive } from 'vue'
import TrackDiagnosticsView from './TrackDiagnosticsView.vue'
import { mountInto, unmountAll } from '../../test/browser/mount'
import { slowServer, until } from '../../test/browser/slowServer'

function mount(sel: { imageUids: string[] }) {
  return mountInto({ render: () => h('div', { style: 'width:460px;height:420px;display:flex;flex-direction:column' },
    [h(TrackDiagnosticsView, { projectUid: 'p', imageUids: sel.imageUids, setUid: null, state: {} })]) })
}

afterEach(() => vi.unstubAllGlobals())

describe('TrackDiagnosticsView load', () => {
  it('a newer image aborts the older request', async () => {
    const reqs = slowServer(['/api/tracking/diagnostics'])
    const sel = reactive({ imageUids: ['img1'] })
    mount(sel)
    await until(() => reqs.length === 1)
    sel.imageUids = ['img2']
    await until(() => reqs.length === 2)
    expect(reqs[0]!.signal?.aborted).toBe(true)
    expect(reqs[1]!.signal?.aborted).toBe(false)
  })

  it('closing the panel stops its request', async () => {
    const reqs = slowServer(['/api/tracking/diagnostics'])
    mount(reactive({ imageUids: ['img1'] }))
    await until(() => reqs.length === 1)
    unmountAll()
    expect(reqs[0]!.signal?.aborted).toBe(true)
  })

  it('closed while its track list loads, it asks for nothing after', async () => {
    const reqs = slowServer(['/api/gating/channels', '/api/tracking/diagnostics'])
    mount(reactive({ imageUids: ['img1'] }))
    await until(() => reqs.length === 1)
    unmountAll()                                  // cancels the track-list read; the mount's await resumes
    await new Promise(r => setTimeout(r, 300))    // past the load's debounce
    expect(reqs.map(r => r.path)).toEqual(['/api/gating/channels'])
  })
})
