import { describe, it, expect } from 'vitest'
import { sweepRows, sweepMarkdown, releasesBehind, suggest, STALE_AFTER, type SeenCheck } from './maturitySweep'

// as the specs have it: tracking reaches its record (track-cells) through the composite that runs it
const TASKS = [{ fun_name: 'behaviour.motif_discovery' }, { fun_name: 'tracking.bayesian_tracking' },
  { fun_name: 'tracking.bayesian_track_measures', composite: ['tracking.bayesian_tracking'] }]
const check = (fun: string, version: string, at = '2026-12-04T11:05:00'): SeenCheck =>
  ({ fun, by: 'P', at, version, project: 'p1', image: 'i1' })
const row = (rows: ReturnType<typeof sweepRows>, id: string) => rows.find(r => r.id === id)!

describe('releasesBehind', () => {
  it('counts patch releases within a minor series, and anything else as too old', () => {
    expect(releasesBehind('0.2.11', '0.2.14')).toBe(3)
    expect(releasesBehind('v0.2.14', '0.2.14')).toBe(0)
    expect(releasesBehind('0.1.9', '0.2.14')).toBe(Infinity)
    expect(releasesBehind('', '0.2.14')).toBe(Infinity)
  })
  it('with the release tags, a new minor is one release on, not a lost series', () => {
    const tags = ['v0.2.12', 'v0.2.13', 'v0.2.14', 'v0.3.0']
    expect(releasesBehind('0.2.14', '0.3.0', tags)).toBe(1)
    expect(releasesBehind('0.2.12', '0.3.0', tags)).toBe(3)
    expect(releasesBehind('0.2.14', '0.2.14', tags)).toBe(0)
  })
})

describe('sweepRows', () => {
  it('a complete checklist with a check suggests the next tier; without one it asks for the check', () => {
    expect(row(sweepRows(TASKS, [check('behaviour.motif_discovery', '0.2.14')], '0.2.14'), 'motif-discovery').suggests).toBe('→ Beta')
    expect(row(sweepRows(TASKS, [], '0.2.14'), 'motif-discovery').suggests).toBe('needs a hand check')
  })
  it('keeps the newest check of a feature', () => {
    const rows = sweepRows(TASKS, [check('behaviour.motif_discovery', '0.2.14', '2026-12-05T09:00:00'),
                                   check('behaviour.motif_discovery', '0.2.13', '2026-11-01T09:00:00')], '0.2.14')
    expect(row(rows, 'motif-discovery').last?.version).toBe('0.2.14')
  })
  it('a Beta feature whose last check is more than STALE_AFTER releases old asks for a new one', () => {
    const rows = sweepRows(TASKS, [check('tracking.bayesian_tracking', `0.2.${14 - STALE_AFTER - 1}`)], '0.2.14')
    const track = rows.find(r => r.last?.fun === 'tracking.bayesian_tracking')!
    expect(track.tier).toBe('beta')
    expect(track.suggests).toBe('check is from 0.2.10')
  })
  it('falls back to the record’s own checkedBy when no run carries a check', () => {
    const ct = row(sweepRows(TASKS, [], '0.2.14'), 'cluster-tracks')
    expect(ct.last).toMatchObject({ by: 'Maintainer', at: '2026-11', project: 'record' })
    expect(ct.suggests).toBe('check is from an unknown version')   // a check with no version can't be dated
  })
  it('a Beta feature with its checklist done and evidence is offered Tested, however old its check', () => {
    expect(suggest('beta', 2, 2, 1, check('x', '0.2.1'), '0.2.14', [])).toBe('→ Tested?')
    expect(suggest('beta', 2, 2, 1, null, '0.2.14', [])).toBe('→ Tested?')
    expect(suggest('beta', 2, 2, 0, check('x', '0.2.1'), '0.2.14', [])).toBe('check is from 0.2.1')
    expect(suggest('beta', 1, 2, 1, check('x', '0.2.14'), '0.2.14', [])).toBe('checklist 1/2')
  })
  it('lists no exempt feature', () => {
    expect(sweepRows(TASKS, [], '0.2.14').every(r => r.tier !== 'exempt')).toBe(true)
  })
})

describe('sweepMarkdown', () => {
  it('puts the rows that suggest a promotion first', () => {
    const md = sweepMarkdown(sweepRows(TASKS, [check('behaviour.motif_discovery', '0.2.14')], '0.2.14'))
    expect(md.split('\n')[2]).toMatch(/^\| Motif discovery \| experimental \| 2\/2 \| 0\.2\.14 · P · p1\/i1 · 2026-12-04 \| → Beta \|$/)
  })
})
