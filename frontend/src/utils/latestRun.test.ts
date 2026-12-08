// `latestRun` (utils/debouncedLatest.ts) — the latest-wins guard the population pickers load through
// (ClusterMapView, PopPositionsView, GatingPlots, useSummaryData, ParamRenderer). A quick image switch
// A→B→A whose FIRST /api/plots/populations reply is slow must leave the picker on the last selection's
// populations, not on whichever reply landed last.
import { afterEach, describe, expect, it, vi } from 'vitest'
import { latestRun } from './debouncedLatest'
import { fetchSegmentationPops, type PopsQuery } from '../plots/populations'
import type { SegmentationPops } from '../plots/types'

afterEach(() => { vi.unstubAllGlobals() })

const json = (o: unknown) => new Response(JSON.stringify(o), { headers: { 'Content-Type': 'application/json' } })
const tick = (ms = 5) => new Promise(r => setTimeout(r, ms))

// /api/plots/populations stub: each reply names the image it answers for (as the population name),
// and the first request for `slowImage` is held until released.
function stub(slowImage: string) {
  let release: () => void = () => {}
  let held = false
  vi.stubGlobal('fetch', vi.fn(async (url: string) => {
    const img = new URL(url, 'http://x').searchParams.get('imageUid') ?? ''
    if (img === slowImage && !held) { held = true; await new Promise<void>(r => { release = r }) }
    return json([{ valueName: 'cyto', populations: [
      { path: `/${img}`, name: img, colour: '#ff0000', popType: 'live', uid: '', granularity: 'cell' }] }])
  }))
  return () => release()
}

const q = (img: string): PopsQuery => ({ projectUid: 'P', imageUids: [img], popType: 'live', granularity: 'cell' })

function picker() {
  let groups: SegmentationPops[] = []
  const loader = latestRun<PopsQuery>(async (query, isCurrent) => {
    const g = await fetchSegmentationPops(query)
    if (isCurrent()) groups = g
  })
  return { loader, shown: () => groups.flatMap(g => g.populations.map(p => p.name)) }
}

describe('latestRun', () => {
  it('A→B with a slow A reply: the picker ends on B', async () => {
    const release = stub('A')
    const { loader, shown } = picker()
    void loader.run(q('A'))
    await tick()                       // A in flight (held)
    const done = loader.run(q('B'))
    await tick()
    release()                          // A answers AFTER B was asked for
    await done
    await tick()                       // let any stale reply finish landing
    expect(shown()).toEqual(['B'])
  })

  it('A→B→A with the first A reply slowest: the picker ends on A, from the second request', async () => {
    const release = stub('A')
    const { loader, shown } = picker()
    void loader.run(q('A'))
    await tick()
    void loader.run(q('B'))
    const done = loader.run(q('A'))
    await tick()
    release()
    await done
    await tick()                       // let any stale reply finish landing
    expect(shown()).toEqual(['A'])
  })

  it('await run() resolves only after the LATEST call applied', async () => {
    const release = stub('A')
    const { loader, shown } = picker()
    const first = loader.run(q('A'))
    await tick()
    void loader.run(q('B'))
    release()
    await first                        // the earlier caller still sees the current answer
    expect(shown()).toEqual(['B'])
  })

  it('cancel() keeps an in-flight reply from landing, and settles pending runs', async () => {
    const release = stub('A')
    const { loader, shown } = picker()
    const p = loader.run(q('A'))
    await tick()
    loader.cancel()
    release()
    await p
    expect(shown()).toEqual([])
  })

  it('cancel() before the run starts drops it and resolves', async () => {
    stub('none')
    const { loader, shown } = picker()
    const p = loader.run(q('A'))
    loader.cancel()
    await p
    await tick()
    expect(shown()).toEqual([])
  })
})
