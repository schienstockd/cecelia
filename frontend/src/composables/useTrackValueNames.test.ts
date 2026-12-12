// `useTrackValueNames` on a quick image switch A→B whose first /api/gating/channels reply is slow: the
// segmentation picker must end on B's list, not on A's reply landing last (fanout-b99c37a3 sibling).
import { afterEach, describe, expect, it, vi } from 'vitest'
import { effectScope, ref } from 'vue'
import { useTrackValueNames } from './useTrackValueNames'

afterEach(() => { vi.unstubAllGlobals() })

const tick = (ms = 5) => new Promise(r => setTimeout(r, ms))

describe('useTrackValueNames, quick image switch', () => {
  it('a slow earlier reply does not overwrite the current image’s segmentations', async () => {
    let releaseA: () => void = () => {}
    const served = { started: 0, done: 0 }
    vi.stubGlobal('fetch', vi.fn(async (url: string) => {
      served.started++
      const img = new URL(url, 'http://x').searchParams.get('imageUid') ?? ''
      if (img === 'A') await new Promise<void>(r => { releaseA = r })
      served.done++
      return new Response(JSON.stringify({ valueNames: [`seg${img}`], trackedValueNames: [`seg${img}`], valueName: `seg${img}` }),
        { headers: { 'Content-Type': 'application/json' } })
    }))
    const scope = effectScope()
    const imageUid = ref('A')
    const t = scope.run(() => useTrackValueNames(ref('P'), imageUid, ref('')))!
    await vi.waitFor(() => expect(served.started).toBe(1))   // A in flight (held)
    imageUid.value = 'B'
    await tick(20)                     // unguarded, B is asked for (and answered) now
    releaseA()                         // A answers after B was asked for
    // both replies served and every load settled — not "B shown", which the unguarded code passes
    // through before A's reply lands
    await vi.waitFor(() => expect({ ...served, loading: t.loading.value }).toEqual({ started: 2, done: 2, loading: false }))
    await tick(20)
    expect({ all: t.valueNames.value, active: t.activeName.value }).toEqual({ all: ['segB'], active: 'segB' })
    scope.stop()
  })
})

// The track views (TrackSchemeView, TrackDiagnosticsView, TrackPathsView — which colours by `columns`) drive the load themselves — `auto: false`,
// then `await reload()` before their own request — so they read the list that answers THIS image.
describe('useTrackValueNames, caller-driven (auto: false)', () => {
  it('asks nothing on its own; an awaited reload ends on the latest image and forwards the wanted name', async () => {
    let releaseA: () => void = () => {}
    const asked: Record<string, string>[] = []
    vi.stubGlobal('fetch', vi.fn(async (url: string, init?: { signal?: AbortSignal }) => {
      const q = Object.fromEntries(new URL(url, 'http://x').searchParams)
      asked.push(q)
      if (q.imageUid === 'A') {
        // held until released — and, like a real fetch, rejected once its signal aborts
        await new Promise<void>((r, rej) => {
          releaseA = r
          init?.signal?.addEventListener('abort', () => rej(new DOMException('aborted', 'AbortError')))
        })
      }
      const img = q.imageUid
      return new Response(JSON.stringify({ valueNames: [`seg${img}`, 'other'], trackedValueNames: [`seg${img}`],
                                           valueName: q.valueName ?? `seg${img}`, columns: [`speed${img}`] }),
        { headers: { 'Content-Type': 'application/json' } })
    }))
    const scope = effectScope()
    const imageUid = ref('A')
    const t = scope.run(() => useTrackValueNames(ref('P'), imageUid, ref('other'), { auto: false }))!
    await tick(20)
    expect(asked).toEqual([])                    // no watch of its own
    const a = t.reload()
    await vi.waitFor(() => expect(asked.length).toBe(1))
    imageUid.value = 'B'
    await tick(20)
    expect(asked.length).toBe(1)                 // still no watch of its own
    const b = t.reload()
    releaseA()
    await Promise.all([a, b])
    expect({ asked: asked.map(q => [q.imageUid, q.popType, q.valueName]), all: t.valueNames.value,
             tracked: t.trackedNames.value, active: t.activeName.value, columns: t.columns.value })
      .toEqual({ asked: [['A', 'track', 'other'], ['B', 'track', 'other']], all: ['segB', 'other'],
                 tracked: ['segB'], active: 'other', columns: ['speedB'] })
    imageUid.value = ''
    await t.reload()                             // no image: the list empties
    expect([t.valueNames.value, t.trackedNames.value, t.activeName.value, t.columns.value]).toEqual([[], [], '', []])
    scope.stop()
  })
})
