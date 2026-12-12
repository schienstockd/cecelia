// RESULT-REVIEW: result-b20e8035 — a set-wide (cluster) edit whose primary reply lands after a switch
// to another set must replay to the images of the set it was made in, not to the new set's mirrors.
import { afterEach, describe, it, expect, vi } from 'vitest'
import { effectScope, reactive } from 'vue'
import { setActivePinia, createPinia } from 'pinia'
import { createGatingStore } from './gating'
import { useWsStore } from './ws'

afterEach(() => { vi.unstubAllGlobals() })

const json = (body: unknown) => new Response(JSON.stringify(body), { status: 200, headers: { 'Content-Type': 'application/json' } })
const tree = (img: string) => ({ value_name: `seg${img}`, pop_type: 'clust',
  populations: [{ name: `pop${img}`, colour: '#fff', show: true, children: [] }] })

describe('_post mirror replay across a set switch', () => {
  it('replays the edit to the mirrors it was made with, under its own segmentation', async () => {
    vi.stubGlobal('window', { addEventListener() {}, removeEventListener() {} })
    const writes: string[] = []
    let releasePrimary: () => void = () => {}
    vi.stubGlobal('fetch', vi.fn((url: string, init?: { body?: string }) => {
      const u = new URL(url, 'http://x')
      if (u.pathname === '/api/gating/pop/add') {
        const b = JSON.parse(init!.body!) as { imageUid: string; valueName: string }
        writes.push(`${b.imageUid}:${b.valueName}`)
        const body = json({ tree: tree(b.imageUid) })
        // the primary write (image A) is answered only when released
        return b.imageUid === 'A' ? new Promise(res => { releasePrimary = () => res(body) }) : Promise.resolve(body)
      }
      const img = u.searchParams.get('imageUid') ?? ''
      if (u.pathname.endsWith('/channels'))
        return Promise.resolve(json({ columns: ['c'], valueNames: [`seg${img}`], valueName: `seg${img}` }))
      if (u.pathname.endsWith('/pop-tree')) return Promise.resolve(json({ tree: tree(img) }))
      return Promise.resolve(json({ count: 1, pctParent: 0 }))
    }))
    setActivePinia(createPinia())
    const ws = useWsStore()
    vi.spyOn(ws, 'on').mockImplementation(() => {})
    vi.spyOn(ws, 'off').mockImplementation(() => {})
    const scope = effectScope()
    const g = scope.run(() => reactive(createGatingStore('clust')))!

    await g.selectImage('A', 'segA', 'clust')
    g.mirrorUids = ['A2', 'A3']                            // set S1, as the cluster page sets it
    const edit = g.addClusterPop('Q', 'run1', '#fff')
    await vi.waitFor(() => expect(writes).toEqual(['A:segA']))
    await g.selectImage('C', 'segC', 'clust')              // the user moves to another set …
    g.mirrorUids = ['C2']                                  // … whose mirrors the cluster page sets
    releasePrimary()
    await edit
    expect(writes.sort()).toEqual(['A2:segA', 'A3:segA', 'A:segA'])
    scope.stop()
  })
})
