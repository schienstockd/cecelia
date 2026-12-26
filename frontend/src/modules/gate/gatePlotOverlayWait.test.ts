// RESULT-REVIEW: result-e3b300e2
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
it('an axis switch does not wait for the old view\'s overlay layer', async () => {
  const log: string[] = []
  const js = (v: unknown) => new Response(JSON.stringify(v))
  vi.stubGlobal('fetch', vi.fn((url: string, init?: RequestInit) => {
    const u = new URL(String(url), 'http://x'), y = u.searchParams.get('y')
    if (u.pathname === '/api/gating/plotmeta') { log.push(`meta ${y}`)
      return Promise.resolve(js({ xExtent: [0, 10], yExtent: [0, y === 'area' ? 1000 : 50], xTicks: [], yTicks: [], usedX: 'linear', usedY: 'linear', gates: [] })) }
    if (u.pathname === '/api/gating/plotdata') {
      const ov = String(url).includes('imgB'); log.push((ov ? 'overlay ' : 'points ') + y)
      if (ov) return new Promise<Response>((res, rej) => { setTimeout(() => res(new Response(new Float32Array([1, 1]).buffer)), 2000)
        init?.signal?.addEventListener('abort', () => rej(new DOMException('aborted', 'AbortError'))) })
      return Promise.resolve(new Response(new Float32Array(y === 'area' ? [5, 800, 1] : [5, 30, 1]).buffer)) }
    return Promise.resolve(js([]))
  }))
  const ui: any = reactive({ x: 'mean_intensity_0', y: 'area', xt: 'linear', yt: 'linear',
    overlays: [{ imageUid: 'imgB', valueName: 'B', popType: 'flow', pop: '/A', colour: '#f00' }] })
  const node = () => ({}) as any, no = () => {}
  const { createApp } = createRenderer<any, any>({ patchProp: no, insert: no, remove: no, createElement: node, createText: node,
    createComment: node, setText: no, setElementText: no, parentNode: () => null, nextSibling: () => null })
  let inst: any
  const Panel = { ...(GatePlotPanel as any), render: () => null }
  const Host = defineComponent({ setup() {
    const g = provideGatingStore('flow'); g.imageUid = 'imgA'; g.valueName = 'B'
    g.channels = ['mean_intensity_0']; g.columns = ['mean_intensity_0', 'area', 'perimeter']
    return () => h(Panel, { ref: (r: any) => { if (r) inst = r }, index: 0, active: true, parent: 'root', highlight: [],
      gateLineWidth: 1, gateLabels: true, axisFromZero: true, dotSize: 2, ui }) } })
  const app = createApp(Host); app.use(createPinia())
  app.use(createRouter({ history: createMemoryHistory(), routes: [{ path: '/:p(.*)*', component: { render: () => null } }] }))
  app.provide(ssrContextKey, { modules: new Set() }); app.mount({})
  for (let i = 0; i < 100 && !log.some(l => l.startsWith('overlay')); i++) await sleep(10)
  ui.y = 'perimeter'
  await sleep(1000)
  const s = inst.$.setupState
  s.onDraw({ kind: 'rectangle', x_min: 1, x_max: 9, y_min: 700, y_max: 900 })
  console.log('1s after switch', JSON.stringify(log), 'points', [...s.points], 'extents', JSON.stringify(s.extents),
    '\npending gate', JSON.stringify(s.pending), '\nCSV', s.buildCsv())
  expect.soft(log).toContain('meta perimeter')
  expect.soft([...s.points]).toEqual([5, 30])
}, 15000)
