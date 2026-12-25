// RESULT-REVIEW: result-7f38f142
import { expect, it, vi } from 'vitest'
import { ssrContextKey, createRenderer, h } from 'vue'
import { createPinia, setActivePinia } from 'pinia'
import { createMemoryHistory, createRouter } from 'vue-router'
const store = { getItem: () => null, setItem: () => {}, removeItem: () => {} }
const target = () => new EventTarget() as any
const win = Object.assign(target(), { localStorage: store, sessionStorage: store, location: { origin: 'http://x', search: '', pathname: '/', href: 'http://x/', hash:'' },
  matchMedia: () => Object.assign(target(), { matches: false }), innerWidth: 1280, innerHeight: 800, setTimeout, clearTimeout })
vi.stubGlobal('window', win); vi.stubGlobal('localStorage', store); vi.stubGlobal('sessionStorage', store); vi.stubGlobal('location', win.location)
vi.stubGlobal('document', Object.assign(target(), { documentElement: { classList: { contains: () => false, toggle() {}, add() {}, remove() {} }, style: { setProperty() {} }, dataset: {} }, body: {}, querySelector: () => null, visibilityState: 'visible' }))
const sleep = (n: number) => new Promise(r => setTimeout(r, n))
const roi = (id: string, rank: number, status: string) => ({ id, rank, status, t0: 0, t1: 3, box: { x0: 0, y0: 0, x1: 9, y1: 9, z0: 0, z1: 1 }, centroid: { x: 4, y: 4, z: 0 } })
it('a record started on a fresh review, form closed at once', async () => {
  const QuickMovie = (await import('../components/QuickMovie.vue')).default as any
  const { useSettingsStore } = await import('../stores/settings')
  let r1 = 'accepted', delay = 0
  vi.stubGlobal('fetch', vi.fn(async (url: string, init?: RequestInit) => {
    if (!String(url).includes('/api/rois')) return new Response('null')
    const body = JSON.stringify({ suffix: 'default', suffixes: [], labels: [], rois: [roi('r1', 1, r1), roi('r2', 2, 'accepted')] })
    await new Promise<void>((res, rej) => { setTimeout(res, delay); init?.signal?.addEventListener('abort', () => rej(new DOMException('a', 'AbortError'))) })
    return new Response(body) }))
  const node = () => ({}) as any, no = () => {}
  const { createApp } = createRenderer<any, any>({ patchProp: no, insert: no, remove: no, createElement: node, createText: node,
    createComment: node, setText: no, setElementText: no, parentNode: () => null, nextSibling: () => null })
  const pinia = createPinia(); setActivePinia(pinia)
  const settings = useSettingsStore(); settings.viewerRoiStatus = 'accepted' as any
  let inst: any
  const app = createApp({ render: () => h({ ...QuickMovie, render: () => null }, { ref: (r: any) => { if (r) inst = r }, projectUid: 'p', setUid: 's', img: { uid: 'i1', name: 'i1', sizeT: 5 } }) })
  app.use(pinia); app.use(createRouter({ history: createMemoryHistory(), routes: [{ path: '/:p(.*)*', component: { render: () => null } }] }))
  app.provide(ssrContextKey, { modules: new Set() }); app.mount({})
  await sleep(60)
  const s = inst.$.setupState
  r1 = 'rejected'; delay = 100              // r1 rejected on the server since the form's last read
  const pick = s.currentRoiPick()
  await sleep(20); app.unmount()
  const got = (await pick)?.rows.map((r: any) => r.id)
  console.log('ROIs taken', JSON.stringify(got))
  expect(got).toEqual(['r2'])
})
