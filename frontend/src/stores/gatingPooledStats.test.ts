// A cluster page's population tree is mirrored to every image of the run (`mirrorUids`), so its counts
// are pooled over them (`imageUids` on /api/gating/stats). Two ways they used to show the primary
// image's alone: the mirror set is set just AFTER selectImage loaded the tree (its counts were the
// primary's), and an edit's broadcast refetched the counts before the mirrors had the edit.
import { afterEach, describe, it, expect, vi } from 'vitest'
import { effectScope, reactive } from 'vue'
import { setActivePinia, createPinia } from 'pinia'
import { createGatingStore, type PopTree } from './gating'
import { useWsStore } from './ws'

afterEach(() => { vi.unstubAllGlobals() })

const json = (body: unknown) => new Response(JSON.stringify(body), { status: 200, headers: { 'Content-Type': 'application/json' } })
const tree = (ids: number[]): PopTree => ({ value_name: 'seg', pop_type: 'clust', populations: [
  { name: 'T', colour: '#fff', show: true, children: [], filter: { measure: 'clusters.run', fun: 'in', values: ids } }] } as never)

// the server: each image's cells in /T — before and after the edit ticks another cluster into it
const CELLS: Record<string, [number, number]> = { A: [2, 4], B: [64347, 70000], C: [3566, 4000] }

function setup() {
  vi.stubGlobal('window', { addEventListener() {}, removeEventListener() {} })
  const edited = new Set<string>()
  const count = (u: string) => CELLS[u][edited.has(u) ? 1 : 0]
  let onPrimaryWrite: () => void = () => {}
  vi.stubGlobal('fetch', vi.fn((url: string, init?: { body?: string }) => {
    const u = new URL(url, 'http://x')
    if (u.pathname === '/api/gating/pop/update') {
      const b = JSON.parse(init!.body!) as { imageUid: string }
      edited.add(b.imageUid)
      if (b.imageUid === 'A') onPrimaryWrite()          // the server broadcasts before it answers
      return Promise.resolve(json({ tree: tree([1, 2]) }))
    }
    if (u.pathname.endsWith('/channels')) return Promise.resolve(json({ columns: ['c'], valueNames: ['seg'], valueName: 'seg' }))
    if (u.pathname.endsWith('/pop-tree')) return Promise.resolve(json({ tree: tree([1]) }))
    const imgs = (u.searchParams.get('imageUids') ?? '').split(',').filter(Boolean)
    const n = (imgs.length ? imgs : [u.searchParams.get('imageUid')!]).reduce((s, i) => s + count(i), 0)
    return Promise.resolve(json({ count: n, pctParent: 0 }))
  }))
  setActivePinia(createPinia())
  const ws = useWsStore()
  vi.spyOn(ws, 'on').mockImplementation(() => {})
  vi.spyOn(ws, 'off').mockImplementation(() => {})
  const scope = effectScope()
  const g = scope.run(() => reactive(createGatingStore('clust')))!
  return { g, scope, setOnPrimaryWrite: (f: () => void) => { onPrimaryWrite = f }, serverEdits: (u: string) => edited.add(u) }
}

describe('cluster-page counts pooled over the run (mirrorUids)', () => {
  it('the mirror set, set after the tree loaded, refetches the counts over every image', async () => {
    const { g, scope } = setup()
    await g.selectImage('A', 'seg', 'clust')
    await vi.waitFor(() => expect(g.stats['/T']?.count).toBe(2))          // the primary alone, for now
    g.mirrorUids = ['B', 'C']                                             // as useClusterContext sets it
    await vi.waitFor(() => expect(g.stats['/T']?.count).toBe(2 + 64347 + 3566))
    scope.stop()
  })

  it('an edit\'s counts are read after the mirrors have it, not at the primary\'s broadcast', async () => {
    const { g, scope, setOnPrimaryWrite } = setup()
    await g.selectImage('A', 'seg', 'clust')
    g.mirrorUids = ['B', 'C']
    await vi.waitFor(() => expect(g.stats['/T']?.count).toBe(2 + 64347 + 3566))
    setOnPrimaryWrite(() => g.applyBroadcast({ imageUid: 'A', valueName: 'seg', popType: 'clust', tree: tree([1, 2]) }))
    await g.updatePop('/T', { filter: { values: [1, 2] } })
    await vi.waitFor(() => expect(g.stats['/T']?.count).toBe(4 + 70000 + 4000))
    scope.stop()
  })
})

describe('a mirror\'s broadcast (a write this store did not make)', () => {
  it('recounts the pooled counts', async () => {
    const { g, scope, serverEdits } = setup()
    await g.selectImage('A', 'seg', 'clust')
    g.mirrorUids = ['B', 'C']
    await vi.waitFor(() => expect(g.stats['/T']?.count).toBe(2 + 64347 + 3566))
    // the server writes every image in turn (the observer's add-cluster-pops); C is broadcast last
    for (const u of ['A', 'B', 'C']) serverEdits(u)
    g.applyBroadcast({ imageUid: 'C', valueName: 'seg', popType: 'clust', tree: tree([1]) })
    await vi.waitFor(() => expect(g.stats['/T']?.count).toBe(4 + 70000 + 4000))
    scope.stop()
  })
})
