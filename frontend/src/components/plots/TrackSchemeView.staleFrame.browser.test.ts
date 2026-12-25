// RESULT-REVIEW: result-314930d1
// The correction cockpit changes the track selection without going through the timeline. A frame clicked
// for the old lanes must not reach a Split or Swap of the new ones.
import { afterEach, beforeEach, expect, it, vi } from 'vitest'
import { h, reactive } from 'vue'
import TrackSchemeView from './TrackSchemeView.vue'
import { useCorrectionCockpitStore } from '../../stores/correctionCockpit'
import { trackOpsKey } from '../../stores/trackOpsQueue'
import { frames, mountInto } from '../../test/browser/mount'

const json = (d: unknown) => new Response(JSON.stringify(d), { headers: { 'Content-Type': 'application/json' } })
const t = Array.from({ length: 10 }, (_, i) => i)
const paths = Object.fromEntries(['1', '2', '3'].map(k => [k, { t, x: t, y: t }]))

beforeEach(() => {
  vi.stubGlobal('fetch', vi.fn(async (url: string) => {
    const u = String(url)
    if (u.includes('/api/gating/channels')) return json({ valueNames: ['B'], trackedValueNames: ['B'], valueName: 'B' })
    if (u.includes('/api/tracking/paths'))
      return json({ groups: [{ imageUids: ['img1'], valueName: 'B', tracked: true, total: 3, shown: 3, paths }] })
    return json({})
  }))
})
afterEach(() => vi.unstubAllGlobals())

it.each([
  { left: ['1'], what: 'one lane dropped' },
  { left: ['2', '3'], what: 'two other tracks read from the viewer' },
])('a Swap frame does not outlive its two lanes: $what', async ({ left }) => {
  const state = reactive({})
  const imageUids = ['img1']
  let cockpit!: ReturnType<typeof useCorrectionCockpitStore>
  const host = mountInto({
    setup: () => { cockpit = useCorrectionCockpitStore() },
    render: () => h('div', { style: 'width:600px;height:400px;display:flex;flex-direction:column' }, [
      h(TrackSchemeView, { projectUid: 'p', imageUids, setUid: null, state })]),
  })
  const bars = () => [...host.querySelectorAll<SVGRectElement>('.tsv-host rect[rx="2"]')]
  await vi.waitUntil(() => bars().length === 3)
  const click = async (lane: number, shiftKey: boolean) => {
    const b = bars()[lane].getBoundingClientRect()
    host.querySelector('.tsv-host')!.dispatchEvent(new MouseEvent('click', {
      bubbles: true, shiftKey, clientX: b.left + b.width * 0.65, clientY: b.top + b.height / 2 }))
    await frames(4)
  }
  await click(0, false)
  await click(1, true)
  const scope = () => cockpit.state(trackOpsKey('p', 'img1', 'B'))
  const armed = () => scope().actions.filter(a => a.key === 'split' || a.key === 'swap').map(a => a.op?.atT ?? null)
  expect(scope().splitFrame).toBe(6)
  expect(armed()).toContain(6)

  cockpit.setSelectedTracks(trackOpsKey('p', 'img1', 'B'), left)      // what the cockpit's chips and Read do
  await frames(4)
  expect(scope().splitFrame).toBeNull()
  expect(armed()).toEqual([null, null])
  expect(host.querySelectorAll('.tsv-host line title')).toHaveLength(0)
})
