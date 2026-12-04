import { describe, it, expect, vi } from 'vitest'
import { sweepRows, sweepMarkdown, releasesBehind, suggest, reportFeature, unmatchedReports, STALE_AFTER, type SeenCheck, type Report } from './maturitySweep'
import { problemReportUrl } from '../lib/links'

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
    expect(ct.suggests).toBe('check has no version — stamp a run')   // can't be dated; one stamped run replaces it
  })
  it('a Beta feature with its checklist done and evidence is offered Tested, however old its check', () => {
    expect(suggest('beta', 2, 2, 1, check('x', '0.2.1'), '0.2.14', [])).toBe('→ Tested?')
    expect(suggest('beta', 2, 2, 1, null, '0.2.14', [])).toBe('→ Tested?')
    expect(suggest('beta', 2, 2, 0, check('x', '0.2.1'), '0.2.14', [])).toBe('check is from 0.2.1')
    expect(suggest('beta', 1, 2, 1, check('x', '0.2.14'), '0.2.14', [])).toBe('checklist 1/2')
  })
  it('a report still open, or made after the last check, comes before any promotion', () => {
    const rep = (number: number, open: boolean, createdAt: string): Report => ({ number, feature: 'Motif discovery', open, createdAt })
    const at = '2026-12-04T11:05:00'
    const rows = (reports: Report[]) => row(sweepRows(TASKS, [check('behaviour.motif_discovery', '0.2.14', at)], '0.2.14', [], reports), 'motif-discovery')
    expect(rows([rep(7, false, '2026-12-01T00:00:00')]).suggests).toBe('→ Beta')            // closed before the check: answered
    expect(rows([rep(7, false, '2026-12-06T00:00:00'), rep(3, true, '2026-11-01T00:00:00')]))
      .toMatchObject({ reports: [3, 7], suggests: 'read #3 #7 first' })
    expect(rows([{ ...rep(9, true, at), feature: 'Cell tracking' }]).reports).toEqual([])    // another feature's
    expect(suggest('tested', 0, 0, 2, null, '0.2.14', [], [12])).toBe('read #12 — demote?')
    expect(suggest('beta', 2, 2, 1, null, '0.2.14', [], [12])).toBe('read #12 first')        // not offered Tested
  })
  it('compares a report’s UTC time with a check’s local, zoneless one as instants', () => {
    vi.stubEnv('TZ', 'Australia/Sydney')            // 11 h east of UTC in December
    try {
      const at = '2026-12-04T09:00:00'               // a stamp: local, no zone
      const after = new Date(2026, 11, 4, 10).toISOString()   // an hour later, local → '2026-12-03T23:00:00.000Z'
      const before = new Date(2026, 11, 4, 8).toISOString()
      const rows = (createdAt: string) => row(sweepRows(TASKS, [check('behaviour.motif_discovery', '0.2.14', at)], '0.2.14', [],
        [{ number: 5, feature: 'Motif discovery', open: false, createdAt }]), 'motif-discovery').reports
      expect(rows(after)).toEqual([5])
      expect(rows(before)).toEqual([])
    } finally {
      vi.unstubAllEnvs()
    }
  })
  it('names the reports no row claims, so a renamed feature’s reports are not lost', () => {
    const rows = sweepRows(TASKS, [], '0.2.14')
    expect(unmatchedReports(rows, [{ number: 4, feature: 'Motif discovery', open: true, createdAt: '' },
                                   { number: 8, feature: 'Old name for something', open: true, createdAt: '' }])).toEqual([8])
  })
  it('reads the feature off the body a "Something wrong?" report opens with', () => {
    const url = new URL(problemReportUrl({ feature: 'Motif discovery', tier: 'Experimental', version: '0.2.14' }))
    expect(reportFeature(url.searchParams.get('what-happened')!)).toBe('Motif discovery')
    expect(reportFeature('Feature: none here')).toBeNull()
  })
  it('lists no exempt feature', () => {
    expect(sweepRows(TASKS, [], '0.2.14').every(r => r.tier !== 'exempt')).toBe(true)
  })
})

describe('sweepMarkdown', () => {
  it('escapes a cell so a pipe or a trailing backslash in it cannot split the row', () => {
    const r = { ...sweepRows(TASKS, [], '0.2.14')[0], title: 'a | b \\' }
    const line = sweepMarkdown([r]).split('\n')[2]
    expect(line.startsWith('| a \\| b \\\\ |')).toBe(true)
  })
  it('puts the rows that suggest a promotion first', () => {
    const md = sweepMarkdown(sweepRows(TASKS, [check('behaviour.motif_discovery', '0.2.14')], '0.2.14'))
    expect(md.split('\n')[2]).toMatch(/^\| Motif discovery \| experimental \| 2\/2 \| 0\.2\.14 · P · p1\/i1 · 2026-12-04 \| — \| → Beta \|$/)
  })
})
