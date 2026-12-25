// RESULT-REVIEW: result-b2616129
// The real GatePlotPanel <script setup> on a no-op renderer (no DOM): old overlay read is slow, y axis is switched.
import { expect, it, vi } from 'vitest'
import { ssrContextKey, createRenderer, defineComponent, h, reactive } from 'vue'
import { createPinia } from 'pinia'
import { createMemoryHistory, createRouter } from 'vue-router'
import GatePlotPanel from './GatePlotPanel.vue'
import { provideGatingStore } from '../../stores/gating'
const store = { getItem: () => null, setItem: () => {}, removeItem: () => {} }
const target = () => new EventTarget() as any
const win = Object.assign(target(), { localStorage: store, sessionStorage: store, location: { origin: 'http://x', search: '', pathname: '/', href: 'http://x/' },
  matchMedia: () => Object.assign(target(), { matches: false }), innerWidth: 1280, innerHeight: 800, setTimeout, clearTimeout })
vi.stubGlobal('window', win); vi.stubGlobal('localStorage', store); vi.stubGlobal('sessionStorage', store); vi.stubGlobal('location', win.location)
vi.stubGlobal('document', Object.assign(target(), { documentElement: { classList: { contains: () => false, toggle() {}, add() {}, remove() {} }, style: { setProperty() {} }, dataset: {} }, body: {}, querySelector: () => null, visibilityState: 'visible' }))
const sleep = (n: number) => new Promise(r => setTimeout(r, n))

async function setup(hl: any[], ui: any, reply: (u: URL) => Promise<Response>) {
  vi.stubGlobal('fetch', vi.fn((url: string) => reply(new URL(String(url), 'http://x'))))
  const node = () => ({}) as any, no = () => {}
  const { createApp } = createRenderer<any, any>({ patchProp: no, insert: no, remove: no, createElement: node, createText: node,
    createComment: node, setText: no, setElementText: no, parentNode: () => null, nextSibling: () => null })
  let inst: any, g: any
  const st = reactive({ highlight: hl })
  const Panel = { ...(GatePlotPanel as any), render: () => null }
  const Host = defineComponent({ setup() {
    g = provideGatingStore('flow'); g.imageUid = 'imgA'; g.valueName = 'B'
    g.channels = ['mean_intensity_0']; g.columns = ['mean_intensity_0', 'area', 'perimeter']
    return () => h(Panel, { ref: (r: any) => { if (r) inst = r }, index: 0, active: true, parent: 'root', highlight: st.highlight,
      gateLineWidth: 1, gateLabels: true, axisFromZero: true, dotSize: 2, ui }) } })
  const app = createApp(Host); app.use(createPinia())
  app.use(createRouter({ history: createMemoryHistory(), routes: [{ path: '/:p(.*)*', component: { render: () => null } }] }))
  app.provide(ssrContextKey, { modules: new Set() }); app.mount({})
  await sleep(150)
  return { s: inst.$.setupState, g, st }
}
const js = (v: unknown) => new Response(JSON.stringify(v))

it('highlight ticked while an axis switch loads', async () => {
  // slow = the highlight read issued by the watcher; the chain read of the same pop is fast
  let nA = 0; const log: string[] = []
  const ui: any = reactive({ x: 'mean_intensity_0', y: 'area', xt: 'linear', yt: 'linear', overlays: [] })
  const { s, st } = await setup([], ui, async u => {
    const y = u.searchParams.get('y')
    if (u.pathname === '/api/gating/plotmeta') { await sleep(y === 'area' ? 0 : 60)
      return js({ xExtent: [0, 10], yExtent: [0, 10], xTicks: [], yTicks: [], usedX: 'linear', usedY: 'linear', gates: [] }) }
    if (u.pathname === '/api/gating/plotdata') { const pop = u.searchParams.get('pop')
      if (pop === '/A') { const k = ++nA; log.push(`A#${k} y=${y}`); await sleep(k === 1 ? 400 : 5); return new Response(new Float32Array(y === 'area' ? [1, 800] : [1, 30]).buffer) }
      return new Response(new Float32Array([5, 5, 1]).buffer) }
    return js([]) })
  st.highlight = ['/A']; await sleep(30)      // slow read of /A on the area axis
  ui.y = 'perimeter'; await sleep(200)
  console.log('HL settled chain', JSON.stringify(log), [...(s.popLayers[0]?.points ?? [])], 'loading', s.loading)
  await sleep(500)
  console.log('HL after late reply', [...(s.popLayers[0]?.points ?? [])], 'loading', s.loading, 'showPops', s.showPops, 'CSV', JSON.stringify(s.buildCsv()))
  expect([...s.popLayers[0].points]).toEqual([1, 30])
})
