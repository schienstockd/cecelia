// RESULT-REVIEW: result-3893d809 — an edit whose reply lands after a switch to another image is not
// applied to the new image's tree, but the viewer still on the edited image must be told to redraw it.
import { describe, it, expect, vi, afterEach } from 'vitest'
import { effectScope, reactive, nextTick } from 'vue'
import { setActivePinia, createPinia } from 'pinia'
import { createGatingStore } from './gating'
import { useWsStore } from './ws'
import { parseOverlayTick, OVERLAY_TICK_KEY } from '../utils/viewer/overlayTick'

afterEach(() => { vi.unstubAllGlobals() })

const json = (body: unknown) => new Response(JSON.stringify(body), { status: 200, headers: { 'Content-Type': 'application/json' } })
const tree = (img: string) => ({ value_name: 'seg', pop_type: 'flow',
  populations: [{ name: `pop${img}`, colour: '#fff', show: true, children: [] }] })
const rect = () => ({ kind: 'rectangle', x_channel: 'a', y_channel: 'b', x_min: 0, x_max: 1, y_min: 0, y_max: 1,
  x_transform: { kind: 'linear' }, y_transform: { kind: 'linear' } })

describe('an edit reply that lands after an image switch', () => {
  it('still pings the viewer for the image the edit was made on', async () => {
    const store = new Map<string, string>()
    const sent: string[] = []
    vi.stubGlobal('localStorage', { getItem: (k: string) => store.get(k) ?? null, removeItem: (k: string) => { store.delete(k) },
      setItem: (k: string, v: string) => { store.set(k, v); if (k === OVERLAY_TICK_KEY) sent.push(parseOverlayTick(v)!.imageUid) } })
    vi.stubGlobal('window', { addEventListener() {}, removeEventListener() {} })
    let release: () => void = () => {}
    vi.stubGlobal('fetch', vi.fn((url: string, init?: { body?: string }) => {
      const u = new URL(url, 'http://x')
      if (u.pathname === '/api/gating/pop/add') {
        const img = (JSON.parse(init!.body!) as { imageUid: string }).imageUid
        return new Promise(res => { release = () => res(json({ tree: tree(`${img}edited`) })) })
      }
      const img = u.searchParams.get('imageUid') ?? ''
      if (u.pathname.endsWith('/channels')) return Promise.resolve(json({ columns: ['c'], valueNames: ['seg'], valueName: 'seg' }))
      if (u.pathname.endsWith('/pop-tree')) return Promise.resolve(json({ tree: tree(img) }))
      return Promise.resolve(json({ count: 1, pctParent: 0 }))
    }))
    setActivePinia(createPinia())
    const ws = useWsStore()
    vi.spyOn(ws, 'on').mockImplementation(() => {}); vi.spyOn(ws, 'off').mockImplementation(() => {})
    const scope = effectScope()
    const g = scope.run(() => reactive(createGatingStore('flow')))!

    await g.selectImage('A', 'seg', 'flow')
    const edit = g.addPop('Q', rect() as never, '', '#fff')
    await g.selectImage('B', 'seg', 'flow')
    await nextTick()
    sent.length = 0                                  // the switch's own pings
    release()                                        // A's edit reply lands on B's page
    await edit
    expect({ pops: g.tree.populations.map(p => p.name), sent }).toEqual({ pops: ['popB'], sent: ['A'] })
    scope.stop()
  })
})
