import { describe, it, expect } from 'vitest'
import { clusterMeasurePrefix, clusterMeasure, isClusterPopType, isGatingPopType, clusterPopStale, clusterPopRunsMoved, clusterPopOutOfDate, shownPopsStale,
  claimsClusterIds, clusterPopIds, clusterRunOf } from './clusterMeasure'

describe('clusterMeasure', () => {
  it('is behaviour-preserving for the existing cluster pop types', () => {
    expect(clusterMeasurePrefix('clust')).toBe('clusters.')
    expect(clusterMeasurePrefix('trackclust')).toBe('clusters.')
    expect(clusterMeasure('clust', 'movement')).toBe('clusters.movement')
    expect(clusterMeasure('trackclust', 'default')).toBe('clusters.default')
  })

  it('uses the regions. family only for the region pop type', () => {
    expect(clusterMeasurePrefix('region')).toBe('regions.')
    expect(clusterMeasure('region', 'niches')).toBe('regions.niches')
  })

  it('recognises the cluster-style pop types (incl. region)', () => {
    expect(isClusterPopType('clust')).toBe(true)
    expect(isClusterPopType('trackclust')).toBe(true)
    expect(isClusterPopType('region')).toBe(true)
    expect(isClusterPopType('flow')).toBe(false)
    expect(isClusterPopType('live')).toBe(false)
  })
})

describe('isGatingPopType', () => {
  it('is exactly the hand-drawn pair, mirroring Julia GATING_POP_TYPES', () => {
    expect(isGatingPopType('flow')).toBe(true)
    expect(isGatingPopType('track')).toBe(true)
  })
  it('excludes the filter families and the derived pop types', () => {
    for (const pt of ['clust', 'trackclust', 'region', 'live', 'branch', ''])
      expect(isGatingPopType(pt)).toBe(false)
  })
  it('partitions the pop types — nothing is both hand-drawn and cluster-style', () => {
    for (const pt of ['flow', 'track', 'clust', 'trackclust', 'region', 'live'])
      expect(isGatingPopType(pt) && isClusterPopType(pt)).toBe(false)
  })

  it('marks a cluster population stale only when both run stamps exist and differ', () => {
    expect(clusterPopStale('2026-11-16T10:00:00', '2026-11-17T09:30:00')).toBe(true)   // re-run since
    expect(clusterPopStale('2026-11-16T10:00:00', '2026-11-16T10:00:00')).toBe(false)  // the same run
    expect(clusterPopStale(undefined, '2026-11-17T09:30:00')).toBe(false)              // picked before stamps
    expect(clusterPopStale('2026-11-16T10:00:00', undefined)).toBe(false)              // a run before stamps
    expect(clusterPopStale(null, null)).toBe(false)
  })

  // Julia `cluster_pop_stale`'s `run_ats` half: a compound pop stamps every run it reads, so a re-run of
  // its SECOND run moves it — condition 1's `runAt` alone would never show it stale.
  it('names each run a compound pop reads that was re-run since it was picked', () => {
    const picked = { a: '2026-11-16T10:00:00', b: '2026-11-17T09:30:00' }
    expect(clusterPopRunsMoved(picked, { ...picked, other: '2026-12-01T00:00:00' })).toEqual([])
    expect(clusterPopRunsMoved(picked, { ...picked, b: '2026-11-18T08:00:00' })).toEqual(['b'])
    expect(clusterPopRunsMoved(picked, { a: '2026-11-19T00:00:00', b: '2026-11-18T08:00:00' })).toEqual(['a', 'b'])
    expect(clusterPopRunsMoved(picked, { a: picked.a })).toEqual([])          // b's stamp unknown: no evidence
    expect(clusterPopRunsMoved(undefined, picked)).toEqual([])                // a one-run / legacy pop
    expect(clusterPopRunsMoved(picked, undefined)).toEqual([])
  })
})

// A cluster population owns its ids only when its filter SELECTS them (Julia `_claims_values`): a
// "Motile = clusters.movement neq 3" pop holds every cluster but 3, so it must never be drawn, ticked or
// carded as owning 3 (shownPopsFor, PopulationManager's owner check / strip).
describe('clusterPopIds', () => {
  it('an in / eq / legacy (no fun) pop owns its values', () => {
    expect(clusterPopIds({ fun: 'in', values: [1, '2'] })).toEqual([1, 2])
    expect(clusterPopIds({ fun: 'eq', values: 3 })).toEqual([3])
    expect(clusterPopIds({ values: [4] })).toEqual([4])
    expect(claimsClusterIds({ fun: 'in' }) && claimsClusterIds({})).toBe(true)
  })
  it('a neq / gt / lt pop owns none of its values — never the cluster it excludes', () => {
    for (const fun of ['neq', 'gt', 'gte', 'lt', 'lte']) {
      expect(clusterPopIds({ fun, values: [3] })).toEqual([])
      expect(claimsClusterIds({ fun })).toBe(false)
    }
  })
  it('no filter or no values owns nothing', () => {
    expect(clusterPopIds(undefined)).toEqual([])
    expect(clusterPopIds({ fun: 'in', values: null })).toEqual([])
  })
})

describe('clusterRunOf', () => {
  it('reads the run back out of a cluster filter measure', () => {
    expect(clusterRunOf('clust', 'clusters.lymphoid')).toBe('lymphoid')
    expect(clusterRunOf('region', 'regions.immune')).toBe('immune')
    expect(clusterRunOf('clust', 'regions.immune')).toBe('')
    expect(clusterRunOf('clust', undefined)).toBe('')
  })
})

describe('out-of-date shown populations', () => {
  it('a population is out of date when any run it reads was re-run', () => {
    const now = { a: '2', b: '2' }
    expect(clusterPopOutOfDate({ runAt: '1' }, '2', now)).toBe(true)
    expect(clusterPopOutOfDate({ runAt: '2', runAts: { a: '2', b: '1' } }, '2', now)).toBe(true)   // its second run
    expect(clusterPopOutOfDate({ runAt: '2', runAts: { a: '2', b: '2' } }, '2', now)).toBe(false)
  })
  it('names only the out-of-date ones, and is absent when none is', () => {
    expect(shownPopsStale([{ name: 'Slow', stale: true }, { name: 'Fast' }])).toEqual({ pops: ['Slow'], images: [] })
    expect(shownPopsStale([{ name: 'Fast' }])).toBeUndefined()
    expect(shownPopsStale(undefined)).toBeUndefined()
  })
})
