// A plot of a cluster population picked before its clustering was re-run says so in its footer, and its
// exported image carries a caption line. The plots hosted by InteractivePanel drew it with no sign.
import { afterEach, expect, it, vi } from 'vitest'
import { defineComponent, h, provide, reactive, ref } from 'vue'
import { routeLocationKey } from 'vue-router'
import InteractivePanel from './InteractivePanel.vue'
import { mountInto } from '../../test/browser/mount'
import { until } from '../../test/browser/slowServer'
import { loadImg } from '../../plots/export'

const json = (o: unknown) => new Response(JSON.stringify(o), { headers: { 'Content-Type': 'application/json' } })
const group = { key: 'g', label: '', imageUids: ['img1'], valueName: 'A', tracked: true, total: 1, shown: 1, stepScale: 1,
                colorBy: '', colorKind: 'none', values: {}, paths: { 1: { t: [0, 1], x: [0, 10], y: [0, 5], label: [1, 2] } } }

function serve(stale: boolean) {
  vi.stubGlobal('fetch', vi.fn(async (url: string) => String(url).includes('/api/tracking/paths')
    ? json({ valueName: 'A', tracked: true, dropped: 0, total: 1, shown: 1, colorBy: '', colorKind: 'none', groups: [group],
             ...(stale ? { stalePops: { pops: ['A/Slow'], images: ['img1'] } } : {}) })
    : String(url).includes('/api/gating/channels')
      ? json({ valueNames: ['A'], trackedValueNames: ['A'], valueName: 'A', columns: [] }) : json([])))
}
interface Panel { exportImage(): Promise<string | null>; exportSvg(): Promise<string | null>; stalePops(): unknown }
function mount() {
  const panel = ref<Panel | null>(null)
  const state = reactive({})
  const Root = defineComponent({
    setup() {
      provide(routeLocationKey, reactive({ path: '/analysis' }) as never)
      return () => h('div', { style: 'position:relative;width:460px;height:420px' }, [h(InteractivePanel, {
        ref: panel as never, index: 0, active: true, docked: true, view: 'trackPaths', state,
        context: { projectUid: 'p', imageUids: ['img1'], setUid: null } })])
    },
  })
  return { host: mountInto(Root), panel }
}
const drawn = (host: HTMLElement) => until(() => !!host.querySelector('svg [aria-label="line"] path'), 3000)
afterEach(() => vi.unstubAllGlobals())

it('an out-of-date cluster population is flagged on the panel, its exports and to the board', async () => {
  serve(true)
  const { host, panel } = mount()
  await drawn(host)
  await until(() => !!host.querySelector('.pn-warn'))
  expect(host.querySelector('.pn-warn')!.getAttribute('aria-label')).toBe('Clustering re-run since')
  expect(panel.value!.stalePops()).toEqual({ pops: ['A/Slow'], images: ['img1'] })
  expect(await panel.value!.exportSvg()).toContain('clusters of A/Slow picked before a re-run')
  // the PNG is the plot plus one caption band
  const el = host.querySelector<HTMLElement>('.tpv-host')!
  const img = (await loadImg((await panel.value!.exportImage())!))!
  expect(img.naturalHeight / img.naturalWidth).toBeCloseTo((el.clientHeight + 16) / el.clientWidth, 2)
})

it('a current one shows no note and exports as drawn', async () => {
  serve(false)
  const { host, panel } = mount()
  await drawn(host)
  expect(host.querySelector('.pn-warn')).toBeNull()
  expect(await panel.value!.exportSvg()).not.toContain('picked before a re-run')
})
