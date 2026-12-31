// The track timeline in a real browser: what a click on a lane shows, its flags, and the way into the viewer.
// Hit-testing needs real layout, so not jsdom.
import { afterEach, beforeEach, expect, it, vi } from 'vitest'
import { h, nextTick, reactive } from 'vue'
import TrackSchemeView from './TrackSchemeView.vue'
import { useSettingsStore } from '../../stores/settings'
import { useViewerStore } from '../../stores/viewer'
import { trackSetKey, useCorrectionCockpitStore } from '../../stores/correctionCockpit'
import type { DetectionFrame } from '../../plots/trackScheme'
import { frames, mountInto } from '../../test/browser/mount'

const wait = (ms: number) => new Promise(r => setTimeout(r, ms))
const json = (d: unknown) => new Response(JSON.stringify(d), { headers: { 'Content-Type': 'application/json' } })

/** Three tracks, all present in frames 0–9. */
const t = Array.from({ length: 10 }, (_, i) => i)
const paths = Object.fromEntries(['1', '2', '3'].map(k => [k, { t, x: t, y: t }]))

let detections: DetectionFrame[] = []
let flags: unknown[] = []
let posted: Record<string, unknown>[] = []
let group: Record<string, unknown> = {}

beforeEach(() => {
  detections = []; flags = []; posted = []
  group = { valueName: 'B', paths, sources: [{ label: '', imageUid: 'img1', valueName: 'B' }] }
  vi.stubGlobal('fetch', vi.fn(async (url: string, init?: RequestInit) => {
    const u = String(url)
    if (u.includes('/api/tracking/flag-fine')) { posted.push(JSON.parse(String(init?.body))); return json({ ok: true }) }
    if (u.includes('/api/gating/channels')) return json({ valueNames: ['B'], trackedValueNames: ['B'], valueName: 'B' })
    if (u.includes('/api/tracking/paths'))
      return json({ groups: [{ imageUids: ['img1'], tracked: true, total: 3, shown: 3, ...group }] })
    if (u.includes('/api/tracking/issues')) return json({ issues: flags, fine: [], thresholds: {} })
    if (u.includes('/api/tracking/detections')) return json({ frames: detections })
    return json([])
  }))
})
afterEach(() => vi.unstubAllGlobals())

async function timeline() {
  const state = reactive({})
  const imageUids = ['img1']
  let cockpit!: ReturnType<typeof useCorrectionCockpitStore>
  const host = mountInto({
    setup: () => { cockpit = useCorrectionCockpitStore() },
    render: () => h('div', { style: 'width:600px;height:400px;display:flex;flex-direction:column' }, [
      h(TrackSchemeView, { projectUid: 'p', imageUids, setUid: null, state }),
    ]),
  })
  const bars = () => [...host.querySelectorAll<SVGRectElement>('.tsv-host rect[rx="2"]')]
  for (let i = 0; i < 80 && bars().length < 3; i++) await wait(25)
  /** Click the middle of `frame` on lane `i`: each bar spans the ten frames. */
  const click = async (i: number, frame: number, shiftKey = false) => {
    const b = bars()[i].getBoundingClientRect()
    host.querySelector('.tsv-host')!.dispatchEvent(new MouseEvent('click', {
      bubbles: true, shiftKey, clientX: b.left + b.width * (frame + 0.5) / 10, clientY: b.top + b.height / 2 }))
    await frames(4)
  }
  return { host, click, cockpit }
}

it('selects lanes, says which frames two share, and Escape clears them; no key or click edits', async () => {
  const { host, click, cockpit } = await timeline()
  const picked = () => cockpit.state(trackSetKey('p', 'img1', 'B')).selectedTracks
  const key = async (k: string) => { host.querySelector('.tsv')!.dispatchEvent(new KeyboardEvent('keydown', { key: k, bubbles: true, cancelable: true })); await frames(2) }
  await click(0, 3); await click(1, 6, true)
  expect(picked()).toEqual(['1', '2'])
  expect(host.textContent).toContain('1 and 2 both exist at frames 0–9')
  for (const k of ['l', 'b', 's', 'r', 'a', 'Enter', 'Backspace']) await key(k)
  expect(picked()).toEqual(['1', '2']); expect(posted).toEqual([])
  await key('Escape')
  expect(picked()).toEqual([])
})
it('Correct opens the viewer on this image, in Edit on its tracks', async () => {
  const opened = vi.spyOn(window, 'open').mockReturnValue(null)
  const { host, cockpit } = await timeline()
  const correct = () => [...host.querySelectorAll('button')].find(b => b.textContent?.trim() === 'Correct')!.click()
  correct()
  expect(String(opened.mock.calls[0][0])).toMatch(/viewer-window\?project=p&image=img1&edit=tracks-\d+$/)
  // … and on the track picked here
  cockpit.setSelectedTracks(trackSetKey('p', 'img1', 'B'), ['3'])
  await nextTick(); correct()
  expect(String(opened.mock.calls[1][0])).toMatch(/&edit=tracks-\d+&track=3$/)
  opened.mockRestore()
})
it('RESULT-REVIEW result-2286e150: Correct has the viewer show, and so edit, the segmentation of the timeline', async () => {
  const opened = vi.spyOn(window, 'open').mockReturnValue(null)
  const { host } = await timeline()
  const settings = useSettingsStore()
  settings.setLabelVisibility('img1', { A: true, B: false })
  ;[...host.querySelectorAll('button')].find(b => b.textContent?.trim() === 'Correct')!.click()
  expect(settings.getLabelVisibility('img1', ['A', 'B'])).toEqual({ A: false, B: true })
  opened.mockRestore()
})
it('the untracked cells are shown per frame, and are nothing to click', async () => {
  detections = [{ t: 4, count: 2, labels: [7, 8], x: [0, 0], y: [0, 0] }]
  const { host, cockpit } = await timeline()
  await vi.waitFor(() => expect(host.textContent).toContain('2 untracked at frame 4'))
  const r = [...host.querySelectorAll('.tsv-host rect')].find(x => x.textContent === '2 untracked at frame 4')!.getBoundingClientRect()
  host.querySelector('.tsv-host')!.dispatchEvent(new MouseEvent('click', { bubbles: true, clientX: r.left + r.width / 2, clientY: r.top + r.height / 2 }))
  await frames(2)
  expect(cockpit.state(trackSetKey('p', 'img1', 'B')).selectedTracks).toEqual([])
})

it('a flag of the selected track is called fine, and can be taken back', async () => {
  const flag = (key: string, id: number) => ({ kind: 'jump', op: { op: 'track.split', trackId: id, atT: 4 }, trackIds: [id],
    atT: 4, centroid: [0, 0], severity: 1, reason: `jumps on ${id}`, key })
  flags = [flag('k1', 1), flag('k2', 2)]
  const { host, click } = await timeline()
  const button = (label: string) => [...host.querySelectorAll('button')].filter(b => b.textContent?.trim() === label)
  expect(button('Fine')).toHaveLength(0)                 // nothing selected
  await click(0, 3)
  expect(host.textContent).toContain('jumps on 1')
  expect(host.textContent).not.toContain('jumps on 2')
  button('Fine')[0].click(); await wait(50); await frames(4)
  expect(posted).toEqual([{ projectUid: 'p', imageUid: 'img1', valueName: 'B', key: 'k1', fine: true }])
  expect(button('Fine')).toHaveLength(0)
  expect(host.textContent).toContain('1 flagged')

  ;[...host.querySelectorAll<HTMLElement>('button, .cc-section-head, summary')].find(e => e.textContent?.trim() === 'Flagging')!.click()
  await frames(4)
  button('Flag again')[0].click(); await wait(50); await frames(4)
  expect(posted[1]).toMatchObject({ key: 'k1', fine: false })
  expect(host.textContent).toContain('2 flagged')
})

it('a scan begun before Fine does not bring the flag back', async () => {
  const flag = (key: string, id: number) => ({ kind: 'jump', op: { op: 'track.split', trackId: id, atT: 4 }, trackIds: [id],
    atT: 4, centroid: [0, 0], severity: 1, reason: `jumps on ${id}`, key })
  flags = [flag('k1', 1), flag('k2', 2)]
  const sel = reactive({ poolGroups: false }), imageUids = ['img1'], state = reactive({})
  const host = mountInto({ render: () => h('div', { style: 'width:600px;height:400px;display:flex;flex-direction:column' }, [
    h(TrackSchemeView, { projectUid: 'p', imageUids, setUid: null, state, ...sel })]) })
  await vi.waitFor(() => { expect(host.textContent).toContain('2 flagged'); expect(host.querySelectorAll('.tsv-host rect[rx="2"]')).toHaveLength(3) })
  const b = host.querySelector('.tsv-host rect[rx="2"]')!.getBoundingClientRect()
  host.querySelector('.tsv-host')!.dispatchEvent(new MouseEvent('click', { bubbles: true, clientX: b.left + 5, clientY: b.top + b.height / 2 }))
  const usual = globalThis.fetch, before = json({ issues: flags, fine: [], thresholds: {} })
  let release: (() => void) | undefined
  vi.stubGlobal('fetch', (url: string, init?: RequestInit) => String(url).includes('/api/tracking/issues') && !release
    ? new Promise<Response>(r => { release = () => r(before) }) : usual(url, init))
  sel.poolGroups = true                                  // another load, held at its scan
  await vi.waitFor(() => expect(release).toBeTruthy())
  flags = [flag('k2', 2)]
  ;[...host.querySelectorAll('button')].find(x => x.textContent?.trim() === 'Fine')!.click()
  await vi.waitFor(() => expect(host.textContent).toContain('1 flagged'))
  release!(); await wait(200); await frames(4)
  expect(host.textContent).toContain('1 flagged')
  expect(host.textContent).not.toContain('jumps on 1')
})

// One population picked in two segmentations and pooled: lanes are `source:id`, while the selection the
// Viewer picks panel shows and Claude's marks are plain ids in one segmentation (#3359).
const pool = (sources: { label: string; valueName: string }[], keys: string[]) => {
  group = { valueName: '', paths: Object.fromEntries(keys.map(k => [k, { t, x: t, y: t }])),
            sources: sources.map(s => ({ ...s, imageUid: 'img1' })) }
}
const AB = [{ label: 'A', valueName: 'A' }, { label: 'B', valueName: 'B' }]
/** The lanes whose label is drawn as selected. */
const lit = (host: HTMLElement) => [...host.querySelectorAll('.tsv-host text[font-weight="600"]')]
  .map(e => e.firstChild!.textContent)

it('a lane of a pooled timeline is selected as its plain id, in its own segmentation, and back', async () => {
  pool(AB, ['A:2', 'B:2', 'B:3'])                       // drawn in id order: A:2, B:2, B:3
  const { host, click, cockpit } = await timeline()
  const picked = (vn: string) => cockpit.state(trackSetKey('p', 'img1', vn)).selectedTracks
  await click(1, 3)
  expect([picked('A'), picked('B')]).toEqual([[], ['2']])
  expect(lit(host)).toEqual(['B:2'])
  await click(0, 3, true)
  expect([picked('A'), picked('B')]).toEqual([['2'], ['2']])
  expect(host.textContent).toContain('A:2 and B:2 both exist at frames 0–9')
  cockpit.setSelectedTracks(trackSetKey('p', 'img1', 'A'), [])
  cockpit.setSelectedTracks(trackSetKey('p', 'img1', 'B'), ['3'])   // what Read writes
  await frames(4)
  expect(lit(host)).toEqual(['B:3'])
  await click(2, 3)
  expect([picked('A'), picked('B')]).toEqual([[], []])
})
it('one track under two pooled populations is one selected track', async () => {
  pool([{ label: 'OTI', valueName: 'B' }, { label: 'qc', valueName: 'B' }], ['OTI:2', 'qc:2', 'qc:3'])
  const { host, click } = await timeline()
  await click(0, 3)
  expect(lit(host)).toEqual(['OTI:2', 'qc:2'])
  expect(host.textContent).toContain('Track OTI:2 selected')
  expect(host.textContent).not.toContain('both exist')
})
it('a track Claude marks is drawn on the lane of its segmentation only', async () => {
  pool(AB, ['A:2', 'B:2', 'B:3'])
  const { host } = await timeline()
  useViewerStore().setTrackHighlight({ imageUid: 'img1', valueName: 'A', trackIds: [2], origin: 'claude' })   // the panel is on B
  await frames(4)
  const bands = [...host.querySelectorAll('.tsv-host rect[fill-opacity="0.12"]')]
  const bars = [...host.querySelectorAll('.tsv-host rect[rx="2"]')]
  expect(bands).toHaveLength(1)
  expect(host.textContent).toContain('Viewer: 1 highlighted')
  expect(Number(bands[0].getAttribute('y')) + 2).toBe(Number(bars[0].getAttribute('y')))
  useViewerStore().setTrackHighlight(null)
})
it('Correct on a pooled timeline opens on the selected lane: its segmentation, and its plain track id', async () => {
  const opened = vi.spyOn(window, 'open').mockReturnValue(null)
  pool(AB, ['A:2', 'B:2', 'B:3'])                       // the panel is on B
  const { host, click } = await timeline()
  await click(0, 3)
  ;[...host.querySelectorAll('button')].find(b => b.textContent?.trim() === 'Correct')!.click()
  expect(useSettingsStore().getLabelVisibility('img1', ['A', 'B'])).toEqual({ A: true, B: false })
  expect(String(opened.mock.calls[0][0])).toMatch(/&edit=tracks-\d+&track=2$/)
  opened.mockRestore()
})
