// RESULT-REVIEW: result-1f64c08e
// The timeline draws one page of lanes, but the selection isn't limited to it: a track whose other lane
// is on a later page still shares its frames, and the panel must not say "no shared frames".
import { afterEach, expect, it, vi } from 'vitest'
import { h, reactive } from 'vue'
import TrackSchemeView from './TrackSchemeView.vue'
import { trackSetKey, useCorrectionCockpitStore } from '../../stores/correctionCockpit'
import { frames, mountInto } from '../../test/browser/mount'
import { until } from '../../test/browser/slowServer'

const path = (from: number, to: number) => {
  const t = Array.from({ length: to - from + 1 }, (_, i) => from + i)
  return { t, x: t, y: t, label: t }
}
const json = (d: unknown) => new Response(JSON.stringify(d), { headers: { 'Content-Type': 'application/json' } })

afterEach(() => vi.unstubAllGlobals())

it('finds frames shared with a lane that is on another page', async () => {
  const paths = {
    'moving:2': path(0, 4), 'moving:3': path(10, 39), 'arrested:2': path(25, 39),
    ...Object.fromEntries(Array.from({ length: 60 }, (_, i) => [`moving:${i + 10}`, path(12, 20)])),
  }
  const sources = ['moving', 'arrested'].map(label => ({ label, imageUid: 'img1', valueName: 'B' }))
  vi.stubGlobal('fetch', vi.fn(async (url: string) => {
    const u = String(url)
    if (u.includes('/api/gating/channels')) return json({ valueNames: ['B'], trackedValueNames: ['B'], valueName: 'B' })
    if (u.includes('/api/tracking/paths'))
      return json({ groups: [{ imageUids: ['img1'], valueName: 'B', tracked: true, total: 63, shown: 63, paths, sources }] })
    if (u.includes('/api/tracking/issues')) return json({ issues: [], fine: [], thresholds: {} })
    if (u.includes('/api/tracking/detections')) return json({ frames: [] })
    return json([])
  }))
  let cockpit!: ReturnType<typeof useCorrectionCockpitStore>
  const state = reactive({ order: 'start' })
  const host = mountInto({
    setup: () => { cockpit = useCorrectionCockpitStore() },
    render: () => h('div', { style: 'width:600px;height:400px;display:flex;flex-direction:column' },
      [h(TrackSchemeView, { projectUid: 'p', imageUids: ['img1'], setUid: null, state })]),
  })
  const drawn = () => [...host.querySelectorAll('.tsv-host text')].map(e => e.firstChild?.textContent)
  await until(() => drawn().includes('moving:3'), 2000)
  expect(drawn()).not.toContain('arrested:2')            // on a later page
  cockpit.setSelectedTracks(trackSetKey('p', 'img1', 'B'), ['2', '3'])
  await frames(4)
  expect(host.textContent).toContain('moving:3 and arrested:2 both exist at frames 25–39')
  expect(host.textContent).not.toContain('no shared frames')
})
