// `selectImage` on a quick image switch A→B whose A replies land last: the store must end on B's
// channels, columns, value name and population tree — not on A's (fetchChannels / fetchPopTree are
// latest-wins; a superseded selectImage stops before asking for a tree).
import { afterEach, describe, it, expect, vi } from 'vitest'
import { effectScope, reactive } from 'vue'
import { setActivePinia, createPinia } from 'pinia'
import { createGatingStore } from './gating'
import { useWsStore } from './ws'

afterEach(() => { vi.unstubAllGlobals() })

const json = (body: unknown) => new Response(JSON.stringify(body), { status: 200, headers: { 'Content-Type': 'application/json' } })
const tree = (img: string) => ({ value_name: `seg${img}`, pop_type: 'flow',
  populations: [{ name: `pop${img}`, colour: '#fff', show: true, children: [] }] })
const rect = () => ({ kind: 'rectangle', x_channel: 'a', y_channel: 'b', x_min: 0, x_max: 1, y_min: 0, y_max: 1,
  x_transform: { kind: 'linear' }, y_transform: { kind: 'linear' } })

describe('selectImage, quick image switch', () => {
  it.each(['/api/gating/channels', '/api/gating/pop-tree'])('a slow %s reply for the earlier image does not land on the current one', async (slow) => {
    vi.stubGlobal('window', { addEventListener() {}, removeEventListener() {} })
    const held: (() => void)[] = []
    const asked: string[] = []
    vi.stubGlobal('fetch', vi.fn((url: string, init?: { signal?: AbortSignal }) => {
      const u = new URL(url, 'http://x')
      const img = u.searchParams.get('imageUid') ?? ''
      asked.push(`${u.pathname}:${img}`)
      const body = u.pathname.endsWith('/channels')
        ? { columns: [`col${img}`], channels: [`ch${img}`], valueNames: [`seg${img}`], valueName: `seg${img}` }
        : { tree: tree(img) }
      if (img !== 'A' || u.pathname !== slow) return Promise.resolve(json(body))
      // A is answered only when released — and, like a real fetch, never once its signal is aborted
      return new Promise((res, rej) => {
        held.push(() => res(json(body)))
        init?.signal?.addEventListener('abort', () => rej(new DOMException('The operation was aborted.', 'AbortError')))
      })
    }))
    setActivePinia(createPinia())
    const ws = useWsStore()
    vi.spyOn(ws, 'on').mockImplementation(() => {})
    vi.spyOn(ws, 'off').mockImplementation(() => {})
    const scope = effectScope()
    const g = scope.run(() => reactive(createGatingStore('flow')))!

    const a = g.selectImage('A', 'default', 'flow')
    await vi.waitFor(() => expect(held.length).toBe(1))    // A's slow request in flight
    const b = g.selectImage('B', 'default', 'flow')
    await b
    for (const r of held.splice(0)) r()                    // A's reply lands after B's
    await a
    await new Promise(r => setTimeout(r, 20))
    for (const r of held.splice(0)) r()                    // anything A asked for later lands too
    await new Promise(r => setTimeout(r, 20))

    expect({
      image: g.imageUid, columns: g.columns, channels: g.channels, valueName: g.valueName,
      valueNames: g.valueNames, pops: g.tree.populations.map(p => p.name),
      treeRequests: asked.filter(x => x.startsWith('/api/gating/pop-tree')).length,
    }).toEqual({
      image: 'B', columns: ['colB'], channels: ['chB'], valueName: 'segB',
      valueNames: ['segB'], pops: ['popB'],
      // a superseded selectImage stops: no tree is asked for on A's behalf after its channels
      treeRequests: slow === '/api/gating/channels' ? 1 : 2,
    })
    scope.stop()
  })

  it('an edit reply for the earlier image does not put its tree or undo flags on the current one', async () => {
    vi.stubGlobal('window', { addEventListener() {}, removeEventListener() {} })
    const held: (() => void)[] = []
    vi.stubGlobal('fetch', vi.fn((url: string, init?: { body?: string }) => {
      const u = new URL(url, 'http://x')
      if (u.pathname === '/api/gating/pop/add') {          // the edit on A: answered when released
        const img = (JSON.parse(init!.body!) as { imageUid: string }).imageUid
        const body = json({ tree: tree(`${img}edited`), canUndo: true })
        return new Promise(res => held.push(() => res(body)))
      }
      const img = u.searchParams.get('imageUid') ?? ''
      if (u.pathname.endsWith('/channels'))
        return Promise.resolve(json({ columns: ['c'], valueNames: ['seg'], valueName: 'seg' }))
      if (u.pathname.endsWith('/pop-tree')) return Promise.resolve(json({ tree: tree(img), canUndo: false }))
      return Promise.resolve(json({ count: 1, pctParent: 0 }))
    }))
    setActivePinia(createPinia())
    const ws = useWsStore()
    vi.spyOn(ws, 'on').mockImplementation(() => {})
    vi.spyOn(ws, 'off').mockImplementation(() => {})
    const scope = effectScope()
    const g = scope.run(() => reactive(createGatingStore('flow')))!

    await g.selectImage('A', 'seg', 'flow')
    const edit = g.addPop('Q', rect() as never, '', '#fff')
    await vi.waitFor(() => expect(held.length).toBe(1))    // A's edit in flight
    await g.selectImage('B', 'seg', 'flow')
    for (const r of held.splice(0)) r()                    // A's edit reply lands on B's page
    await edit
    await new Promise(r => setTimeout(r, 20))
    expect({ image: g.imageUid, pops: g.tree.populations.map(p => p.name), canUndo: g.canUndo })
      .toEqual({ image: 'B', pops: ['popB'], canUndo: false })
    scope.stop()
  })

  it('a slow stats reply for the earlier image does not put its count on a pop path both images share', async () => {
    vi.stubGlobal('window', { addEventListener() {}, removeEventListener() {} })
    const held: (() => void)[] = []
    vi.stubGlobal('fetch', vi.fn((url: string) => {
      const u = new URL(url, 'http://x')
      const img = u.searchParams.get('imageUid') ?? ''
      if (u.pathname.endsWith('/channels'))
        return Promise.resolve(json({ columns: ['c'], valueNames: ['seg'], valueName: 'seg' }))
      if (u.pathname.endsWith('/pop-tree'))   // a set-wide strategy: the same pop on both images
        return Promise.resolve(json({ tree: { value_name: 'seg', pop_type: 'flow',
          populations: [{ name: 'P', colour: '#fff', show: true, children: [] }] } }))
      const body = json({ count: img === 'A' ? 111 : 222, pctParent: 0 })
      return img === 'A' ? new Promise(res => held.push(() => res(body))) : Promise.resolve(body)
    }))
    setActivePinia(createPinia())
    const ws = useWsStore()
    vi.spyOn(ws, 'on').mockImplementation(() => {})
    vi.spyOn(ws, 'off').mockImplementation(() => {})
    const scope = effectScope()
    const g = scope.run(() => reactive(createGatingStore('flow')))!

    await g.selectImage('A', 'seg', 'flow')
    await vi.waitFor(() => expect(held.length).toBe(1))    // A's stats request in flight
    await g.selectImage('B', 'seg', 'flow')
    await vi.waitFor(() => expect(g.stats['/P']?.count).toBe(222))
    for (const r of held.splice(0)) r()                    // A's count lands after B's
    await new Promise(r => setTimeout(r, 20))
    expect({ image: g.imageUid, count: g.stats['/P']?.count }).toEqual({ image: 'B', count: 222 })
    scope.stop()
  })
})
