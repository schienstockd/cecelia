import { describe, it, expect } from 'vitest'
import { roundsOf, roundOpen, setRoundOpen, shownRounds, unitTitle, isStill, workbenchView, roundTime,
  threadsOf, threadOpen, setThreadOpen, threadConclusion, type Thread,
  OPENED_KEY, FOLDED_KEY, HIDDEN_KEY, VIEW_KEY } from './workbenchRounds'
import type { WorkbenchUnit } from './workbenchUnits'

const u = (id: string, at?: string, state: Record<string, unknown> = {}, ref = 'scratch'): WorkbenchUnit =>
  ({ id, kind: 'interactive', ref, state, ...(at ? { at } : {}) })

describe('roundsOf', () => {
  it('groups by the add call (one at) and puts the newest round first, units in call order', () => {
    const r = roundsOf([u('a', '2026-12-18T04:00:00Z'), u('b', '2026-12-19T01:00:00Z'), u('c', '2026-12-18T04:00:00Z')])
    expect(r.map(x => x.key)).toEqual(['2026-12-19T01:00:00Z', '2026-12-18T04:00:00Z'])
    expect(r[1].units.map(x => x.id)).toEqual(['a', 'c'])
  })
  it('puts units with no at in one round, last', () => {
    const r = roundsOf([u('a'), u('b', '2026-12-18T04:00:00Z'), u('c')])
    expect(r.map(x => x.key)).toEqual(['2026-12-18T04:00:00Z', ''])
    expect(r[1].units.map(x => x.id)).toEqual(['a', 'c'])
  })
})

describe('open, fold and hide', () => {
  it('opens the newest two by default and folds older ones', () => {
    expect([0, 1, 2].map(i => roundOpen(i, `k${i}`, {}))).toEqual([true, true, false])
  })
  it('keeps what the user opened or folded', () => {
    let shared: Record<string, unknown> = {}
    shared = { ...shared, ...setRoundOpen(shared, 'k2', true) }
    shared = { ...shared, ...setRoundOpen(shared, 'k0', false) }
    expect(roundOpen(2, 'k2', shared)).toBe(true)
    expect(roundOpen(0, 'k0', shared)).toBe(false)
    shared = { ...shared, ...setRoundOpen(shared, 'k2', false) }
    expect(shared[OPENED_KEY]).toEqual([])
    expect(shared[FOLDED_KEY]).toEqual(['k0', 'k2'])
  })
  it('hides a round from the view only', () => {
    const rounds = roundsOf([u('a', '2026-12-18T04:00:00Z'), u('b', '2026-12-19T01:00:00Z')])
    expect(shownRounds(rounds, { [HIDDEN_KEY]: ['2026-12-18T04:00:00Z'] }).map(r => r.key)).toEqual(['2026-12-19T01:00:00Z'])
  })
})

describe('units', () => {
  it('titles a unit by its heading, else its file name, else its view', () => {
    expect(unitTitle(u('a', undefined, { title: 'Snug setting', file: 's/x.png' }))).toBe('Snug setting')
    expect(unitTitle(u('a', undefined, { file: 'sess/trim_compare.png' }))).toBe('trim_compare.png')
    expect(unitTitle(u('a', undefined, {}, 'popTree'))).toBe('popTree')
  })
  it('counts only a scratch image as a still', () => {
    expect(isStill(u('a', undefined, { file: 's/x.png' }))).toBe(true)
    expect(isStill(u('a', undefined, { file: 's/x.csv' }))).toBe(false)
    expect(isStill(u('a', undefined, { file: 's/x.png' }, 'keptAnalysis'))).toBe(false)
  })
  it('reads the view from shared, canvas unless rounds', () => {
    expect(workbenchView({})).toBe('canvas')
    expect(workbenchView({ [VIEW_KEY]: 'rounds' })).toBe('rounds')
    expect(workbenchView({ [VIEW_KEY]: 'other' })).toBe('canvas')
  })
  it('shows the date only for a round not from today', () => {
    const now = new Date('2026-12-19T12:00:00')
    expect(roundTime(new Date('2026-12-19T09:30:00').toISOString(), now)).not.toMatch(/Dec/)
    expect(roundTime(new Date('2026-12-18T09:30:00').toISOString(), now)).toMatch(/18/)
    expect(roundTime('')).toBe('Undated')
  })
})

describe('threads (P2)', () => {
  const entry = (entryId: string, status: 'open' | 'parked' | 'resolved', content: string, updatedAt = '2026-12-01T00:00:00') =>
    ({ entryId, title: entryId, status, content, updatedAt })
  const tu = (id: string, at: string, e?: string, s?: string): WorkbenchUnit =>
    ({ id, kind: 'interactive', ref: 'scratch', at, state: { file: `s/${id}.png` }, ...(e ? { entry: e, section: s } : {}) })
  const content = 'Which threshold?\n\n### s01 · 0.05 vs 0.40\n- q1\n\n### s02 · seed 5 um\n- q2\n\n### s03 · merge off\n- q3\n'

  it('puts each round under the section it named, and the rest in Loose', () => {
    const units = [tu('a', '2026-12-17T01:00:00Z', 'E', 's01'), tu('b', '2026-12-18T01:00:00Z', 'E', 's02'),
                   tu('c', '2026-12-18T02:00:00Z'), tu('d', '2026-12-18T03:00:00Z', 'GONE', 's01')]
    const { threads, loose } = threadsOf(units, new Map([['E', entry('E', 'open', content)]]))
    expect(threads).toHaveLength(1)
    const th = threads[0]!
    expect(th.intro).toBe('Which threshold?')
    expect(th.sections.map(s => [s.id, s.rounds.map(r => r.units[0]!.id)])).toEqual([['s01', ['a']], ['s02', ['b']], ['s03', []]])
    expect(loose.map(r => r.units[0]!.id)).toEqual(['d', 'c'])          // a deleted entry's round is loose
    expect(th.latest).toBe('2026-12-18T01:00:00Z')
    expect(threadConclusion(th)).toBe('merge off')
  })
  it('puts a linked round in its link\'s section; its own entry wins while it exists, else the newest live link', () => {
    const linked = (id: string, at: string, links: { entry: string; section: string }[], e?: string, s?: string): WorkbenchUnit =>
      ({ ...tu(id, at, e, s), links })
    const units = [linked('a', '2026-12-17T01:00:00Z', [{ entry: 'B', section: 's02' }]),
                   linked('b', '2026-12-18T01:00:00Z', [{ entry: 'B', section: 's01' }], 'E', 's01'),
                   linked('c', '2026-12-18T02:00:00Z', [{ entry: 'B', section: 's01' }, { entry: 'GONE', section: 's03' }], 'GONE', 's01')]
    const es = new Map([['E', entry('E', 'open', content)], ['B', entry('B', 'open', content)]])
    const { threads, loose } = threadsOf(units, es)
    const sec = (eid: string) => threads.find(t => t.entry.entryId === eid)!.sections.map(x => [x.id, x.rounds.map(r => r.units[0]!.id)])
    expect(sec('B')).toEqual([['s01', ['c']], ['s02', ['a']], ['s03', []]])
    expect(sec('E')).toEqual([['s01', ['b']], ['s02', []], ['s03', []]])
    expect(loose).toEqual([])
  })
  it('keeps a round whose section was removed from the text, as stray', () => {
    const { threads } = threadsOf([tu('a', '2026-12-17T01:00:00Z', 'E', 's09')], new Map([['E', entry('E', 'open', content)]]))
    expect(threads[0]!.stray.map(r => r.units[0]!.id)).toEqual(['a'])
  })
  it('orders open threads first, then parked, then resolved, newest activity first in each', () => {
    const units = [tu('a', '2026-12-10T00:00:00Z', 'R', 's01'), tu('b', '2026-12-11T00:00:00Z', 'O1', 's01'),
                   tu('c', '2026-12-12T00:00:00Z', 'P', 's01'), tu('d', '2026-12-13T00:00:00Z', 'O2', 's01')]
    const es = new Map(['R', 'O1', 'P', 'O2'].map(id => [id, entry(id, id === 'R' ? 'resolved' : id === 'P' ? 'parked' : 'open', content)]))
    expect(threadsOf(units, es).threads.map(t => t.entry.entryId)).toEqual(['O2', 'O1', 'P', 'R'])
  })
  it('folds a parked or resolved thread unless the user opened it; an open one stays open unless folded', () => {
    const { threads } = threadsOf([tu('a', '2026-12-10T00:00:00Z', 'R', 's01'), tu('b', '2026-12-11T00:00:00Z', 'O', 's01')],
      new Map([['R', entry('R', 'resolved', content)], ['O', entry('O', 'open', content)]]))
    const [open, resolved] = threads as [Thread, Thread]
    expect([threadOpen(open, {}), threadOpen(resolved, {})]).toEqual([true, false])
    let shared: Record<string, unknown> = {}
    shared = { ...shared, ...setThreadOpen(shared, 'R', true) }
    shared = { ...shared, ...setThreadOpen(shared, 'O', false) }
    expect([threadOpen(open, shared), threadOpen(resolved, shared)]).toEqual([false, true])
  })
})
