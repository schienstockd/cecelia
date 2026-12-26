// The track timeline in a real browser: its load is three requests in a row (paths, issues,
// detections). Switching image mid-load aborts the old request and the old load stops — it does not go
// on to ask for the old image's issues, whose reply would overwrite the new image's.
import { afterEach, describe, expect, it, vi } from 'vitest'
import { h, reactive } from 'vue'
import TrackSchemeView from './TrackSchemeView.vue'
import { mountInto, unmountAll } from '../../test/browser/mount'
import { slowServer, until } from '../../test/browser/slowServer'

function mount(sel: { imageUids: string[] }) {
  return mountInto({ render: () => h('div', { style: 'width:600px;height:420px;display:flex;flex-direction:column' },
    [h(TrackSchemeView, { projectUid: 'p', imageUids: sel.imageUids, setUid: null, state: {} })]) })
}

afterEach(() => vi.unstubAllGlobals())

describe('TrackSchemeView load', () => {
  it('a newer image aborts the older load, which asks for nothing more', async () => {
    const reqs = slowServer(['/api/tracking/paths', '/api/tracking/issues', '/api/tracking/detections'])
    const sel = reactive({ imageUids: ['img1'] })
    mount(sel)
    await until(() => reqs.length === 1)
    sel.imageUids = ['img2']
    await until(() => reqs.length === 2)
    await new Promise(r => setTimeout(r, 100))
    expect(reqs[0]!.signal?.aborted).toBe(true)
    // only the two paths requests went out: the old load did not carry on to img1's issues
    expect(reqs.map(r => r.path)).toEqual(['/api/tracking/paths', '/api/tracking/paths'])
  })

  it('closing the panel stops its request', async () => {
    const reqs = slowServer(['/api/tracking/paths'])
    mount(reactive({ imageUids: ['img1'] }))
    await until(() => reqs.length === 1)
    unmountAll()
    expect(reqs[0]!.signal?.aborted).toBe(true)
  })

  it('closed while its track list loads, it asks for nothing after', async () => {
    const reqs = slowServer(['/api/gating/channels', '/api/tracking/paths'])
    mount(reactive({ imageUids: ['img1'] }))
    await until(() => reqs.length === 1)
    unmountAll()                                  // cancels the track-list read; the mount's await resumes
    await new Promise(r => setTimeout(r, 300))    // past the load's debounce
    expect(reqs.map(r => r.path)).toEqual(['/api/gating/channels'])
  })
})
