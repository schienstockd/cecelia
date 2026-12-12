// RESULT-REVIEW: result-1d800dfe — image A's population tree, still in flight when the page switches to
// B, must not land while B's channels are being asked for (nothing newer is queued on the tree yet).
import { describe, it, expect, vi, afterEach } from 'vitest'
import { effectScope, reactive } from 'vue'
import { setActivePinia, createPinia } from 'pinia'
import { createGatingStore } from './gating'
import { useWsStore } from './ws'

afterEach(() => { vi.unstubAllGlobals() })

const json = (body: unknown) => new Response(JSON.stringify(body), { status: 200, headers: { 'Content-Type': 'application/json' } })
const tree = (img: string) => ({ value_name: 'seg', pop_type: 'flow',
  populations: [{ name: `pop${img}`, colour: '#fff', show: true, children: [] }] })

describe('selectImage, the window before the new image asks for its tree', () => {
  it('the earlier image\'s tree reply does not land, and no counts are asked for its pops', async () => {
    vi.stubGlobal('window', { addEventListener() {}, removeEventListener() {} })
    const held: Record<string, () => void> = {}
    const stats: string[] = []
    vi.stubGlobal('fetch', vi.fn((url: string) => {
      const u = new URL(url, 'http://x')
      const img = u.searchParams.get('imageUid') ?? ''
      const hold = (key: string, body: unknown) => new Promise(res => { held[key] = () => res(json(body)) })
      if (u.pathname.endsWith('/channels')) {
        const body = { columns: ['c'], valueNames: ['seg'], valueName: 'seg' }
        return img === 'B' ? hold('channelsB', body) : Promise.resolve(json(body))
      }
      if (u.pathname.endsWith('/pop-tree')) return img === 'A' ? hold('treeA', { tree: tree('A') }) : Promise.resolve(json({ tree: tree(img) }))
      stats.push(`${img}:${u.searchParams.get('pop')}`)
      return Promise.resolve(json({ count: 1, pctParent: 0 }))
    }))
    setActivePinia(createPinia())
    const ws = useWsStore()
    vi.spyOn(ws, 'on').mockImplementation(() => {}); vi.spyOn(ws, 'off').mockImplementation(() => {})
    const scope = effectScope()
    const g = scope.run(() => reactive(createGatingStore('flow')))!

    const a = g.selectImage('A', 'seg', 'flow')
    await vi.waitFor(() => expect(held.treeA).toBeDefined())     // A's tree in flight
    const b = g.selectImage('B', 'seg', 'flow')
    await vi.waitFor(() => expect(held.channelsB).toBeDefined()) // B's channels in flight
    held.treeA()                                                  // A's tree lands now
    await a
    await new Promise(r => setTimeout(r, 20))
    const mid = { image: g.imageUid, pops: g.tree.populations.map(p => p.name), stats: [...stats] }
    held.channelsB()
    await b
    await new Promise(r => setTimeout(r, 20))
    expect({ mid, end: g.tree.populations.map(p => p.name) })
      .toEqual({ mid: { image: 'B', pops: [], stats: [] }, end: ['popB'] })
    scope.stop()
  })
})
