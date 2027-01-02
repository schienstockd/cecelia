// Track diagnostics in a real browser: switching image while the diagnostics are loading aborts the old
// request, so its reply can never land over the new image's — and closing the panel stops it too.
import { afterEach, describe, expect, it, vi } from 'vitest'
import { h, reactive } from 'vue'
import TrackDiagnosticsView from './TrackDiagnosticsView.vue'
import { useLinkedSelectionStore } from '../../stores/linkedSelection'
import { useProjectStore } from '../../stores/project'
import { useSettingsStore } from '../../stores/settings'
import { showHighlightedTracks } from '../../utils/viewer/selectionMirror'
import { useViewerStore } from '../../stores/viewer'
import { frames, mountInto, unmountAll } from '../../test/browser/mount'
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

describe('TrackDiagnosticsView dots', () => {
  const curve = { lag: [], value: [], sem: [], n: [] }
  const reply = { valueName: 'tracks', tracked: true, dropped: 0, groups: [{
    key: 'g', label: '', imageUids: ['img1'], valueName: 'tracks', pop: '', popType: 'live', nSources: 1, timeStep: 1,
    tracked: true, nTracks: 4, msd: curve, acor: curve, findings: [],
    sources: [{ imageUid: 'img1', valueName: 'tracks', pop: '' }],
    pairs: { trend: { distance: [2, 60], angle: [5, 120] }, source: [0, 0], track: [1, 3], other: [2, 4], t: [6, 0], angle: [5, 120], distance: [2, 60],
             flagged: [true, false], shown: 2, total: 2, meanAngleFar: 90, drifting: false },
    steps: { source: [0, 0, 0], track: [1, 1, 2], t: [1, 2, 0], step: [1, 30, 2], ratio: [1, 30, 1],
             flagged: [false, true, false], shown: 3, total: 3, factor: 4, cutoffs: [10] },
  }] }

  async function shown(mode: 'pairs' | 'steps', data: unknown = reply) {
    vi.stubGlobal('fetch', vi.fn(async (url: string) => new Response(JSON.stringify(
      String(url).includes('/diagnostics') ? data
        : String(url).includes('/channels') ? { valueNames: ['tracks'], trackedValueNames: ['tracks'], valueName: 'tracks', columns: [] } : []),
      { headers: { 'Content-Type': 'application/json' } })))
    const opened = vi.spyOn(window, 'open').mockReturnValue(null)
    let settings!: ReturnType<typeof useSettingsStore>, selection!: ReturnType<typeof useLinkedSelectionStore>, viewer!: ReturnType<typeof useViewerStore>
    const el = mountInto({
      setup() { selection = useLinkedSelectionStore(); viewer = useViewerStore(); settings = useSettingsStore()
                showHighlightedTracks(viewer, settings)
                useProjectStore().openImageUid = 'img1' },
      render: () => h('div', { class: 'panel controls-pinned', style: 'width:560px;height:460px;display:flex;flex-direction:column' },
        [h(TrackDiagnosticsView, { projectUid: 'p', imageUids: ['img1'], setUid: null, state: { mode } })]),
    })
    const circles = () => [...el.querySelectorAll<SVGCircleElement>('.cc-brush-dot circle')]
    await until(() => circles().length > 0, 4000)
    return { el, opened, circles, selection, viewer, settings }
  }
  const press = (c: Element, mods: MouseEventInit = {}) => c.dispatchEvent(new MouseEvent('click', { bubbles: true, ...mods }))
  const url = (f: { mock: { calls: unknown[][] } }) => String(f.mock.calls.at(-1)?.[0])

  it('a click on a pair opens the viewer on it, at its frame, and lights both tracks up', async () => {
    const v = await shown('pairs')
    const red = v.circles().at(-1)!
    expect(red.querySelector('title')?.textContent).toContain('Tracks 1 and 2')
    press(red); await frames(2)
    expect(url(v.opened)).toMatch(/image=img1&edit=tracks-\d+&track=1&frame=6$/)
    expect(v.viewer.trackHighlight).toMatchObject({ imageUid: 'img1', valueName: 'tracks', trackIds: [1, 2] })
    expect(v.circles().map(c => c.classList.contains('tdv-dot-on'))).toEqual([false, true])
    press(v.circles()[0], { shiftKey: true }); await frames(2)
    expect(v.opened).toHaveBeenCalledTimes(1)       // adding does not leave the plot
    expect(v.selection.bag?.ids).toEqual([1, 2, 3, 4])
  })

  it('a click on a step goes to the frame it arrives in; both limits are drawn', async () => {
    const v = await shown('steps')
    press(v.circles().at(-1)!)
    expect(url(v.opened)).toMatch(/&track=1&frame=2$/)
    const words = [...v.el.querySelectorAll('svg text')].map(t => t.textContent)
    expect(words).toEqual(expect.arrayContaining(['4×', '10.0 µm']))
  })

  it('the controls never lie over a dot', async () => {
    const v = await shown('steps')
    await frames(4)
    for (const c of v.circles()) {
      const r = c.getBoundingClientRect()
      expect(document.elementFromPoint(r.x + r.width / 2, r.y + r.height / 2)).toBe(c)
    }
  })

  it('the two lines under the plot never lie over each other', async () => {
    const g = reply.groups[0]!
    const { el } = await shown('steps', { ...reply, groups: [{ ...g, steps: { ...g.steps, total: 30 },
                                                               summary: { msdSlope: 1.45, motionKind: 'random walk' } }] })
    const box = (s: string) => el.querySelector(s)!.getBoundingClientRect()
    expect(box('.tdv-note').top).toBeGreaterThanOrEqual(box('.tdv-summary').bottom)
  })

  it('a lasso lights up its tracks and opens nothing', async () => {
    const v = await shown('steps')
    const svg = v.el.querySelector('.tdv-host svg')!, r = svg.getBoundingClientRect()
    const at = (type: string, x: number, y: number, on: Element = svg) =>
      on.dispatchEvent(new MouseEvent(type, { bubbles: true, button: 0, clientX: x, clientY: y }))
    at('mousedown', r.left + 1, r.top + 1)
    svg.dispatchEvent(new MouseEvent('mouseleave'))      // round the dots at the edge, the pointer leaves the plot
    at('mousemove', r.right + 9, r.top + 1, document.body); at('mousemove', r.right + 9, r.bottom - 1, document.body)
    at('mousemove', r.left + 1, r.bottom - 1); at('mouseup', r.left + 1, r.bottom - 1); await frames(2)
    expect([...v.selection.bag!.ids].sort()).toEqual([1, 2])
    expect([...v.viewer.trackHighlight!.trackIds].sort()).toEqual([1, 2])
    expect(v.viewer.trackHighlight!.jumps).toEqual([[1, 2, 30]])    // the flagged step, so the viewer draws it in red
    expect(v.settings.getTrackVisibility('img1', ['tracks'])).toEqual({ tracks: true })    // a highlight in a hidden layer shows nothing
    expect(v.opened).not.toHaveBeenCalled()
  })
})
