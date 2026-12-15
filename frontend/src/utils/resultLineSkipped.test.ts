// RESULT-REVIEW: result-d89c4f0f
// An image a re-run left out must not count as finished through its OLDER run's result.
import { describe, it, expect } from 'vitest'
import { resultLine, resultVerb, resultSkipped } from './resultLine'

const clust = (fun: string) => fun.startsWith('clustTracks.')
const done = (taskId: string, at: string) => ({ fun: 'clustTracks.cluster', at, taskId })

describe('result line after a re-run that skipped an image', () => {
  it('counts the skipped image once, as skipped — not also as finished by the earlier run', () => {
    const t0 = '2026-12-14T11:00:00', t1 = '2026-12-14T12:00:00'
    const r = resultLine([
      { runLog: [done('t0', t0), done('t1', t1)] },
      { runLog: [done('t0', t0), done('t1', t1)] },
      { runLog: [done('t0', t0),
                 { fun: 'clustTracks.cluster', status: 'skipped', reason: 'no tracks', at: t1, taskId: 't1' }] },
    ], clust)!
    expect(`${resultVerb(r)} · ${resultSkipped(r)}`).toBe('finished on 2 images · 1 skipped')
  })
})
