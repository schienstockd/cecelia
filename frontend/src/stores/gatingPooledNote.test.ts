// RESULT-REVIEW: result-a2057a28
// The Populations panel's "N images" note must follow the replies that set the counts now on screen:
// a partial refresh (one edited pop) that the server pooled over fewer images (one `skipped`) must
// move the note too, not leave the last full refresh's "3 images" over a 2-image sum.
import { afterEach, describe, it, expect, vi } from 'vitest'
import { effectScope, reactive } from 'vue'
import { setActivePinia, createPinia } from 'pinia'
import { createGatingStore, type PopTree } from './gating'
import { useWsStore } from './ws'

afterEach(() => { vi.unstubAllGlobals() })

const json = (body: unknown) => new Response(JSON.stringify(body), { status: 200, headers: { 'Content-Type': 'application/json' } })
const tree = (): PopTree => ({ value_name: 'seg', pop_type: 'clust', populations: [
  { name: 'T', colour: '#fff', show: true, children: [], filter: { measure: 'clusters.run', fun: 'in', values: [1] } }] } as never)

function setup() {
  vi.stubGlobal('window', { addEventListener() {}, removeEventListener() {} })
  const lacking = new Set<string>()          // images the server skips (no /T there)
  vi.stubGlobal('fetch', vi.fn((url: string) => {
    const u = new URL(url, 'http://x')
    if (u.pathname.endsWith('/channels')) return Promise.resolve(json({ columns: ['c'], valueNames: ['seg'], valueName: 'seg' }))
    if (u.pathname.endsWith('/pop-tree')) return Promise.resolve(json({ tree: tree() }))
    const asked = (u.searchParams.get('imageUids') ?? '').split(',').filter(Boolean)
    if (!asked.length) return Promise.resolve(json({ count: 10, pctParent: 0 }))
    const counted = asked.filter(i => !lacking.has(i))
    return Promise.resolve(json({ count: 10 * counted.length, pctParent: 0, imageUids: counted,
                                  skipped: asked.filter(i => lacking.has(i)) }))
  }))
  setActivePinia(createPinia())
  const ws = useWsStore()
  vi.spyOn(ws, 'on').mockImplementation(() => {})
  vi.spyOn(ws, 'off').mockImplementation(() => {})
  const scope = effectScope()
  const g = scope.run(() => reactive(createGatingStore('clust')))!
  return { g, scope, lacking }
}

describe('the pooled note follows the counts on screen', () => {
  it('a partial refresh that pooled fewer images moves the note', async () => {
    const { g, scope, lacking } = setup()
    await g.selectImage('A', 'seg', 'clust')
    g.mirrorUids = ['B', 'C']
    await vi.waitFor(() => expect(g.stats['/T']?.count).toBe(30))
    expect(g.pooledCounted).toBe(3)
    lacking.add('C')
    await g.fetchStats(new Set(['/T']))
    expect(g.stats['/T']?.count).toBe(20)
    expect(g.pooledCounted).toBe(2)
    scope.stop()
  })
})
