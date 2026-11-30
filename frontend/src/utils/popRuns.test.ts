import { describe, it, expect } from 'vitest'
import { newestRun, popRuns, runEyeFlips, runGroupKey, runListed, shownRuns, withShownRuns } from './popRuns'

// two clustering runs on one segmentation, plus a gate — the shape `/api/plots/populations` and the
// viewer overlays send (`run` = the filter measure's suffix, "" for a gate; `runAt` = when it ran).
// `tissues_af` ran later but is listed second; ISO stamps order as strings.
const pops = [
  { path: '/qc', run: '', runAt: '' },
  { path: '/Epithelial', run: 'tissues', runAt: '2026-11-20T09:00:00' },
  { path: '/Stromal', run: 'tissues', runAt: '2026-11-20T09:00:00' },
  { path: '/Epithelial (AF)', run: 'tissues_af', runAt: '2026-11-28T14:30:00' },
  { path: '/old' },                                   // an older server: no run field
]
const both = ['tissues', 'tissues_af']

describe('popRuns', () => {
  it('lists each run once, in first-seen order, ignoring pops with no run', () => {
    expect(popRuns(pops)).toEqual(both)
    expect(popRuns([{ run: '' }, {}])).toEqual([])
  })

  it('the newest run is the one that ran last, not the one listed last', () => {
    expect(newestRun(pops)).toBe('tissues_af')
    expect(newestRun([pops[3], pops[1]])).toBe('tissues_af')
    // without stamps (runs from before them), the last one listed
    expect(newestRun([{ run: 'a' }, { run: 'b' }])).toBe('b')
    expect(newestRun([{ run: '' }])).toBeUndefined()
  })

  it('shows only the newest run until a pick is made', () => {
    expect(shownRuns({}, 'cells', 'clust', pops)).toEqual(['tissues_af'])
  })

  it('a single run is always shown', () => {
    expect(shownRuns({}, 'cells', 'clust', pops.slice(0, 3))).toEqual(['tissues'])
  })

  it('shows the picked runs, only for that segmentation and pop type', () => {
    const p = withShownRuns({}, 'cells', 'clust', pops, ['tissues'])
    expect(shownRuns(p, 'cells', 'clust', pops)).toEqual(['tissues'])
    expect(shownRuns(p, 'nuclei', 'clust', pops)).toEqual(['tissues_af'])   // another segmentation
    expect(shownRuns(p, 'cells', 'region', pops)).toEqual(['tissues_af'])   // another pop type
    expect(shownRuns(withShownRuns({}, 'cells', 'clust', pops, both), 'cells', 'clust', pops)).toEqual(both)
  })

  it('a pick holds by name: a run clustered or re-run later stays hidden until clicked', () => {
    const p = withShownRuns({}, 'cells', 'clust', pops, ['tissues'])
    const withNew = [...pops, { path: '/T (v2)', run: 'tissues_v2', runAt: '2026-11-30T08:00:00' }]
    expect(shownRuns(p, 'cells', 'clust', withNew)).toEqual(['tissues'])
    const rerun = pops.map(x => x.run === 'tissues_af' ? { ...x, runAt: '2026-11-30T08:00:00' } : x)
    expect(shownRuns(p, 'cells', 'clust', rerun)).toEqual(['tissues'])
  })

  it('a list with none of the picked runs shows its newest', () => {
    const p = withShownRuns({}, 'cells', 'clust', pops, ['tissues'])
    expect(shownRuns(p, 'cells', 'clust', [{ run: 'X', runAt: '2026-11-20T00:00:00' },
                                            { run: 'Y', runAt: '2026-11-25T00:00:00' }])).toEqual(['Y'])
  })

  it('a deleted run does not drop the pick', () => {
    const p = withShownRuns({}, 'cells', 'clust', [...pops, { run: 'gone', runAt: '2026-11-01T00:00:00' }], ['tissues'])
    expect(shownRuns(p, 'cells', 'clust', pops)).toEqual(['tissues'])
  })

  it('never hides a pop with no run', () => {
    expect(runListed(['tissues'], '')).toBe(true)
    expect(runListed(['tissues'], undefined)).toBe(true)
    expect(runListed(['tissues'], 'tissues_af')).toBe(false)
  })

  it('refuses to hide every run', () => {
    const before = { [runGroupKey('cells', 'clust')]: ['tissues'] }
    expect(withShownRuns(before, 'cells', 'clust', pops, [])).toEqual(before)
  })

})

describe('runEyeFlips', () => {
  const shownOnly = (runs: string[]) => () => runs
  const pop = (path: string, run: string, eye: boolean) => ({ vn: 'cells', popType: 'clust', path, run, eye })

  it('turns a hidden run\'s eyes off and remembers them; a gate is never touched', () => {
    const { flips, offByRuns } = runEyeFlips(
      [pop('/E', 'tissues', true), pop('/S', 'tissues', false), pop('/E (AF)', 'tissues_af', true),
       { vn: 'cells', popType: 'clust', path: '/qc', eye: true }],
      shownOnly(['tissues_af']), new Set())
    expect(flips.map(f => [f.path, f.on])).toEqual([['/E', false]])
    expect([...offByRuns]).toEqual(['cells::clust::/E'])           // /S was off already — not the filter's
  })

  it('gives back only the eyes it turned off when the run is listed again', () => {
    const { flips, offByRuns } = runEyeFlips(
      [pop('/E', 'tissues', false), pop('/S', 'tissues', false)],
      shownOnly(['tissues', 'tissues_af']), new Set(['cells::clust::/E']))
    expect(flips.map(f => [f.path, f.on])).toEqual([['/E', true]])  // /S stays off — the user's
    expect(offByRuns.size).toBe(0)
  })

  it('a remembered eye the user already turned back on is just forgotten', () => {
    const { flips, offByRuns } = runEyeFlips([pop('/E', 'tissues', true)], shownOnly(['tissues']),
                                             new Set(['cells::clust::/E']))
    expect(flips).toEqual([])
    expect(offByRuns.size).toBe(0)
  })
})
