// The track timeline in a real browser: a click arms the frame a Split or a Swap uses, and the frame
// never outlives the selection it was clicked for. Hit-testing needs real layout, so not jsdom.
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest'
import { h, reactive } from 'vue'
import TrackSchemeView from './TrackSchemeView.vue'
import { useCorrectionCockpitStore } from '../../stores/correctionCockpit'
import { trackOpsKey } from '../../stores/trackOpsQueue'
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

beforeEach(() => {
  detections = []; flags = []; posted = []
  vi.stubGlobal('fetch', vi.fn(async (url: string, init?: RequestInit) => {
    const u = String(url)
    if (u.includes('/api/tracking/flag-fine')) { posted.push(JSON.parse(String(init?.body))); return json({ ok: true }) }
    if (u.includes('/api/gating/channels')) return json({ valueNames: ['B'], trackedValueNames: ['B'], valueName: 'B' })
    if (u.includes('/api/tracking/paths'))
      return json({ groups: [{ imageUids: ['img1'], valueName: 'B', tracked: true, total: 3, shown: 3, paths }] })
    if (u.includes('/api/tracking/issues')) return json({ issues: flags, fine: [], thresholds: {} })
    if (u.includes('/api/tracking/detections')) return json({ frames: detections })
    return json([])
  }))
})
afterEach(() => vi.unstubAllGlobals())

async function timeline() {
  const state = reactive<{ splitAt?: number | null }>({})
  const imageUids = ['img1']
  const host = mountInto({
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
  const cursors = () => [...host.querySelectorAll('.tsv-host line title')].map(e => e.textContent)
  return { host, state, click, cursors }
}

describe('TrackSchemeView armed frame', () => {
  it('one lane arms a Split, a second arms the Swap on both, a third arms nothing', async () => {
    const { state, click, cursors } = await timeline()
    await click(0, 3)
    expect(state.splitAt).toBe(3)
    expect(cursors()).toEqual(['Split track 1 at frame 3'])
    await click(1, 6, true)
    expect(state.splitAt).toBe(6)
    expect(cursors().sort()).toEqual(['Swap track 1 at frame 6', 'Swap track 2 at frame 6'])
    await click(2, 4, true)
    expect(state.splitAt).toBeNull()
    expect(cursors()).toEqual([])
  })

  it('shift-click on a selected lane moves the Swap frame; a plain click clears it with the lanes', async () => {
    const { state, click, cursors } = await timeline()
    await click(0, 3)
    await click(1, 6, true)
    await click(1, 8, true)
    expect(state.splitAt).toBe(8)
    expect(cursors().sort()).toEqual(['Swap track 1 at frame 8', 'Swap track 2 at frame 8'])
    await click(0, 2)
    expect(state.splitAt).toBeNull()
    expect(cursors()).toEqual([])
  })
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

it('an untracked cell picked on one segmentation is not offered on another', async () => {
  detections = [{ t: 4, count: 1, labels: [7], x: [0], y: [0] }]
  const pick = { frame: 4, labels: [7] }
  const shown = async (vn: string) => {
    const state = reactive({ detSel: pick, detFor: trackOpsKey('p', 'img1', vn) })
    const imageUids = ['img1']
    let cockpit!: ReturnType<typeof useCorrectionCockpitStore>
    const host = mountInto({
      setup: () => { cockpit = useCorrectionCockpitStore() },
      render: () => h(TrackSchemeView, { projectUid: 'p', imageUids, setUid: null, state }),
    })
    await vi.waitUntil(() => host.querySelectorAll('.tsv-host rect[rx="2"]').length >= 3)
    await frames(2)
    return cockpit.state(trackOpsKey('p', 'img1', 'B')).detSelection
  }
  expect(await shown('B')).toEqual(pick)
  expect(await shown('other')).toBeNull()
})
