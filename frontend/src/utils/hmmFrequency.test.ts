// The HMM states / transitions panels' fetch, driven the way the panels drive it (through
// debouncedLatest). A run switch whose PREVIOUS run's /api/plot_data answers last must apply only the
// current run's rows — the stale reply was drawn and CSV-exported under the new run.
import { afterEach, describe, expect, it, vi } from 'vitest'
import { debouncedLatest } from './debouncedLatest'
import { fetchHmmFrequency, hmmFrequencyBody, type HmmFrequencyArgs, type HmmFrequencyResult } from './hmmFrequency'

afterEach(() => { vi.unstubAllGlobals(); vi.useRealTimers() })

const json = (o: unknown) => new Response(JSON.stringify(o), { headers: { 'Content-Type': 'application/json' } })
const base: HmmFrequencyArgs = {
  projectUid: 'p', setUid: null, imageUids: ['A'], suffix: 'runA', measure: 'live.cell.hmm.state.speed', shownPops: [],
}
const flush = () => new Promise(r => setTimeout(r, 0))

// /api/plot_data stub: the request for `clusters.<slowSuffix>` is held until released; every reply
// names its run in the cluster ids, so the applied groups say whose rows they are.
function stub(slowSuffix: string) {
  let release: () => void = () => {}
  vi.stubGlobal('fetch', vi.fn(async (_url: string, init?: RequestInit) => {
    const body = JSON.parse(String(init?.body ?? '{}'))
    const run = String(body.groupBy ?? '').replace('clusters.', '')
    if (run === slowSuffix) await new Promise<void>(r => { release = r })
    return json({ categories: ['1', '2'], series: [{ group: `${run}-1`, values: [0.25, 0.75] }] })
  }))
  return () => release()
}

describe('fetchHmmFrequency latest-request guard', () => {
  it('drops the previous run’s reply when it answers after the current run', async () => {
    const release = stub('runA')
    const applied: HmmFrequencyResult[] = []
    const sched = debouncedLatest<HmmFrequencyArgs>(async (a, isCurrent) => {
      const r = await fetchHmmFrequency(a, isCurrent)
      if (r) applied.push(r)
    }, { wait: 0 })
    sched.schedule({ ...base, suffix: 'runA' })
    await new Promise(r => setTimeout(r, 5))   // run A in flight (held)
    sched.schedule({ ...base, suffix: 'runB' })  // switch run while A is pending
    await flush()
    release()                                    // A answers LAST
    for (let i = 0; i < 50 && sched.state() !== 'idle'; i++) await new Promise(r => setTimeout(r, 5))
    expect(sched.state()).toBe('idle')
    expect(applied).toEqual([{ ok: true, categories: ['1', '2'], groups: [{ group: 'cluster runB-1', values: [0.25, 0.75] }] }])
  })

  it('returns null for a superseded reply, even an error', async () => {
    vi.stubGlobal('fetch', vi.fn(async () => new Response(JSON.stringify({ error: 'boom' }), { status: 500, headers: { 'Content-Type': 'application/json' } })))
    expect(await fetchHmmFrequency(base, () => false)).toBeNull()
    const cur = await fetchHmmFrequency(base, () => true)
    expect(cur && !cur.ok).toBe(true)
  })

  it('labels pop series from the pops the request was made with, not later ones', async () => {
    let release: () => void = () => {}
    vi.stubGlobal('fetch', vi.fn(async () => {
      await new Promise<void>(r => { release = r })
      return json({ categories: ['1'], series: [{ pop: 'seg/a/T', value_name: 'seg', values: [1] }] })
    }))
    const pops = [{ path: '/a/T', name: 'T cells' }]
    const p = fetchHmmFrequency({ ...base, shownPops: pops }, () => true)
    pops.splice(0, 1, { path: '/b/B', name: 'B cells' })   // highlight changes while in flight
    await flush(); release()
    const r = await p
    expect(r && r.ok && r.groups.map(g => g.group)).toEqual(['T cells'])
  })
})

describe('hmmFrequencyBody', () => {
  it('groups root by the run’s cluster column when no pop is shown', () => {
    expect(hmmFrequencyBody(base)).toEqual({
      projectUid: 'p', popType: 'trackclust', granularity: 'cell', chartType: 'frequency',
      measure: 'live.cell.hmm.state.speed', normalize: true, scope: 'summarised',
      pops: ['root'], groupBy: 'clusters.runA', collapseSeries: true, imageUid: 'A',
    })
  })
  it('asks per population over the set when pops are shown', () => {
    const b = hmmFrequencyBody({ ...base, setUid: 's', imageUids: ['A', 'B'], shownPops: [{ path: '/a/T', name: 'T' }] })
    expect(b.pops).toEqual(['/a/T'])
    expect(b.groupBy).toBeUndefined()
    expect(b.setUid).toBe('s'); expect(b.imageUids).toEqual(['A', 'B'])
  })
})

it('passes on the shown populations picked before their clustering was re-run', async () => {
  const stalePops = { pops: ['seg/T'], images: ['A'] }
  vi.stubGlobal('fetch', vi.fn(async () => json({ categories: ['1'], series: [], stalePops })))
  expect(await fetchHmmFrequency({ ...base, shownPops: [{ path: '/T', name: 'T' }] }, () => true)).toMatchObject({ ok: true, stalePops })
})
