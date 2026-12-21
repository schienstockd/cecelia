// RESULT-REVIEW: result-7a738daa
// Two stats requests for one pop in flight, the older landing last: the count keeps the newer reply
// (per-pop latest-wins), and the "N images" note must keep the newer reply's image count with it.
import { afterEach, describe, it, expect, vi } from 'vitest'
import { effectScope, reactive } from 'vue'
import { setActivePinia, createPinia } from 'pinia'
import { createGatingStore, type PopTree } from './gating'
import { useWsStore } from './ws'

afterEach(() => { vi.unstubAllGlobals() })

const json = (body: unknown) => new Response(JSON.stringify(body), { status: 200, headers: { 'Content-Type': 'application/json' } })
const tree = (): PopTree => ({ value_name: 'seg', pop_type: 'clust', populations: [
  { name: 'T', colour: '#fff', show: true, children: [], filter: { measure: 'clusters.run', fun: 'in', values: [1] } }] } as never)

describe('the pooled note keeps the newest reply', () => {
  it('an older reply landing last moves neither the count nor the note', async () => {
    vi.stubGlobal('window', { addEventListener() {}, removeEventListener() {} })
    let hold: ((r: Response) => void) | null = null
    let holdNext = false
    vi.stubGlobal('fetch', vi.fn((url: string) => {
      const u = new URL(url, 'http://x')
      if (u.pathname.endsWith('/channels')) return Promise.resolve(json({ columns: ['c'], valueNames: ['seg'], valueName: 'seg' }))
      if (u.pathname.endsWith('/pop-tree')) return Promise.resolve(json({ tree: tree() }))
      if (holdNext) {                     // the older request: the server had only A when it counted
        holdNext = false
        return new Promise<Response>(res => { hold = res })
      }
      return Promise.resolve(json({ count: 30, pctParent: 0, imageUids: ['A', 'B', 'C'], skipped: [] }))
    }))
    setActivePinia(createPinia())
    const ws = useWsStore()
    vi.spyOn(ws, 'on').mockImplementation(() => {})
    vi.spyOn(ws, 'off').mockImplementation(() => {})
    const scope = effectScope()
    const g = scope.run(() => reactive(createGatingStore('clust')))!
    await g.selectImage('A', 'seg', 'clust')
    g.mirrorUids = ['B', 'C']
    await vi.waitFor(() => expect(g.pooledCounted).toBe(3))
    holdNext = true
    const older = g.fetchStats(new Set(['/T']))
    await vi.waitFor(() => expect(hold).not.toBeNull())
    await g.fetchStats(new Set(['/T']))           // the newer request lands first
    hold!(json({ count: 10, pctParent: 0, imageUids: ['A'], skipped: ['B', 'C'] }))
    await older
    expect(g.stats['/T']?.count).toBe(30)
    expect(g.pooledCounted).toBe(3)
    scope.stop()
  })
})
