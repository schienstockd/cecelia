// RESULT-REVIEW: result-fb504046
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

it('typed cofactor is applied', async () => {
  const log: string[] = []
  const ui: any = reactive({ x: 'mean_intensity_0', y: 'area', xt: 'asinh', yt: 'linear', overlays: [] })
  const { s, g } = await setup([], ui, async u => {
    const c = Number(u.searchParams.get('xc') ?? u.searchParams.get('xcof') ?? u.searchParams.get('xcofactor') ?? 0)
    if (u.pathname.startsWith('/api/gating/plot')) log.push(u.pathname + '?' + [...u.searchParams].filter(([k]) => /^x/.test(k)).join('&'))
    if (u.pathname === '/api/gating/plotmeta') return js({ xExtent: [0, 10], yExtent: [0, 10], xTicks: [], yTicks: [], usedX: 'asinh', usedY: 'linear', xSpec: { kind: 'asinh', cofactor: c || 100 }, gates: [{ path: '/g', colour: '#f00', kind: 'rectangle', x_min: Math.asinh(1000 / (c || 100)), x_max: Math.asinh(5000 / (c || 100)), y_min: 1, y_max: 9 }] })
    if (u.pathname === '/api/gating/plotdata') return new Response(new Float32Array([c, 1, 1]).buffer)
    return js([]) })
  const n = log.length
  s.setCof('x', 5); await sleep(300)
  console.log('COF after typing', JSON.stringify(log.slice(n)), JSON.stringify(s.effXs), [...s.points])
  g.popVersion = { ...g.popVersion, root: 99 }; await sleep(300)
  console.log('COF after membership', JSON.stringify(log.slice(n)), JSON.stringify(s.effXs), [...s.points])
  console.log('COF gate raw 1000-5000 now', JSON.stringify(s.currentGates[0].gate), 'raw x_min', 100 * Math.sinh(s.currentGates[0].gate.x_min))
  expect(s.effXs.cofactor).toBe(5)
})
