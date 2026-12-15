// RESULT-REVIEW: result-efd597f2
// A subset re-run that skipped an image must not count an unselected image's older result as its own.
import { describe, it, expect } from 'vitest'
import { resultLine, resultVerb, resultSkipped } from './resultLine'

const clust = (fun: string) => fun.startsWith('clustTracks.')
const done = (taskId: string, at: string) => ({ fun: 'clustTracks.cluster', at, taskId })

describe('result line after a subset re-run that skipped an image', () => {
  it('does not count an unselected image\'s older result as finished by a subset re-run', () => {
    const t0 = '2026-12-14T11:00:00', t1 = '2026-12-14T12:00:00'
    const r = resultLine([
      { runLog: [done('t0', t0), done('t1', t1)] },
      { runLog: [done('t0', t0),
                 { fun: 'clustTracks.cluster', status: 'skipped', reason: 'no tracks', at: t1, taskId: 't1' }] },
      { runLog: [done('t0', t0)] },
    ], clust)!
    expect(`${resultVerb(r)} · ${resultSkipped(r)}`).toBe('finished on 1 image · 1 skipped')
  })
})
