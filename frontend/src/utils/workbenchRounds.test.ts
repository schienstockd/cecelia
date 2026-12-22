import { describe, it, expect } from 'vitest'
import { roundsOf, shownRounds, unitTitle, isStill, workbenchView, roundTime,
  threadsOf, threadConclusion, threadRows, splitQuestion, looseRows, openRowKey, setOpenRow, openThreadId, setOpenThread,
  newestRow, newestOpenRound, HIDDEN_KEY, VIEW_KEY } from './workbenchRounds'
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

describe('one open row, and hide', () => {
  const T0 = '2026-12-18T04:00:00Z', T1 = '2026-12-19T01:00:00Z', T2 = '2026-12-20T01:00:00Z'
  const rows = (us: WorkbenchUnit[], shared: Record<string, unknown> = {}) => looseRows(roundsOf(us), shared)
  it('opens the newest round only', () => {
    const rs = rows([u('a', T0), u('b', T1)])
    expect(openRowKey(rs, T1, {})).toBe(T1)
  })
  it('keeps the round the user opened, or none when they folded it', () => {
    const rs = rows([u('a', T0), u('b', T1)])
    expect(openRowKey(rs, T1, setOpenRow(T0, T1))).toBe(T0)
    expect(openRowKey(rs, T1, setOpenRow(null, T1))).toBe(null)
  })
  it('opens a newer add over the user pick, so a new round shows itself', () => {
    const rs = rows([u('a', T0), u('b', T1), u('c', T2)])
    expect(openRowKey(rs, T2, setOpenRow(T0, T1))).toBe(T2)
  })
  it('keeps the pick when the newest round is hidden (newest counts hidden rounds too)', () => {
    const shared = { ...setOpenRow(T0, T2), [HIDDEN_KEY]: [T2] }
    const rs = rows([u('a', T0), u('b', T1), u('c', T2)], shared)
    expect(openRowKey(rs, T2, shared)).toBe(T0)
  })
  it('falls back to the newest when the picked round is hidden', () => {
    const shared = { ...setOpenRow(T0, T1), [HIDDEN_KEY]: [T0] }
    const rs = rows([u('a', T0), u('b', T1)], shared)
    expect(openRowKey(rs, T1, shared)).toBe(T1)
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
  it('opens one thread: the one holding the open row, else the first open one; never a parked or resolved one by default', () => {
    const T = '2026-12-11T00:00:00Z'
    const es = new Map([['R', entry('R', 'resolved', content)], ['O', entry('O', 'open', content)]])
    const { threads, loose } = threadsOf([tu('a', '2026-12-10T00:00:00Z', 'R', 's01'), tu('b', T, 'O', 's02'), u('c', '2026-12-09T00:00:00Z')], es)
    const all = [...threads.flatMap(th => threadRows(th, {})), ...looseRows(loose, {})]
    const row = openRowKey(all, T, {})
    expect(row).toBe('O#s02')                                         // the section the newest round answers
    expect(openThreadId(threads, row, T, {})).toBe('O')
    expect(openThreadId(threads, '2026-12-09T00:00:00Z', T, {})).toBe('O')         // a loose row open: the first open thread
    const onlyResolved = threads.filter(t => t.entry.entryId === 'R')
    expect(openThreadId(onlyResolved, null, T, {})).toBe(null)
    expect(openThreadId(onlyResolved, 'R#s01', T, {})).toBe(null)     // a resolved thread holding the newest round stays folded
    expect(openThreadId(threads, 'R#s01', T, {})).toBe('O')
  })
  it('opens the newest round of an open thread or the loose ones by default, not a resolved one, nor a hidden one', () => {
    const T = '2026-12-11T00:00:00Z'
    const es = new Map([['R', entry('R', 'resolved', content)], ['O', entry('O', 'open', content)]])
    const { threads, loose } = threadsOf([tu('a', T, 'R', 's01'), tu('b', '2026-12-10T00:00:00Z', 'O', 's02'),
                                          u('c', '2026-12-09T00:00:00Z')], es)
    const rowsOf = (shared: Record<string, unknown>) => {
      const all = [...threads.flatMap(th => threadRows(th, shared)), ...looseRows(loose, shared)]
      const open = [...threads.filter(th => th.entry.status === 'open').flatMap(th => threadRows(th, shared)), ...looseRows(loose, shared)]
      return [all, open] as const
    }
    const [all, open] = rowsOf({})
    expect(openRowKey(all, T, {}, open)).toBe('O#s02')               // the newest round is in R: R stays folded
    // a thread with old rounds first, newer loose rounds after: hiding the newest opens the next newest
    const { threads: th2, loose: l2 } = threadsOf([tu('a', '2026-12-01T00:00:00Z', 'O', 's01'),
      u('b', '2026-12-05T00:00:00Z'), u('c', T)], new Map([['O', entry('O', 'open', content)]]))
    const shared = { [HIDDEN_KEY]: [T] }
    const rows = [...th2.flatMap(th => threadRows(th, shared)), ...looseRows(l2, shared)]
    expect(openRowKey(rows, T, shared)).toBe('2026-12-05T00:00:00Z')
  })
  it('makes a pick against the newest round that could open: an add to a resolved thread, or a hidden one, still counts as not newer', () => {
    const T0 = '2026-12-09T00:00:00Z', T1 = '2026-12-10T00:00:00Z', T2 = '2026-12-12T00:00:00Z'
    const es = new Map([['R', entry('R', 'resolved', content)], ['O', entry('O', 'open', content)]])
    const { threads, loose } = threadsOf([tu('a', T2, 'R', 's01'), tu('b', T1, 'O', 's02'), u('c', T0)], es)
    expect(newestOpenRound(threads, loose)).toBe(T1)                  // R's newer add does not count
    const { threads: t2, loose: l2 } = threadsOf([tu('b', T1, 'O', 's02'), u('c', T2)], es)
    expect(newestOpenRound(t2, l2)).toBe(T2)                          // a loose round does, hidden or not
  })
  it('keeps a pick when newest moves back, as when the thread holding it is resolved', () => {
    const T1 = '2026-12-10T00:00:00Z', T2 = '2026-12-11T00:00:00Z'
    const rs = looseRows(roundsOf([u('a', T1)]), {})
    expect(openRowKey(rs, T1, setOpenRow(null, T2))).toBe(null)
    const { threads } = threadsOf([tu('b', T1, 'O', 's01')], new Map([['O', entry('O', 'open', content)]]))
    expect(openThreadId(threads, null, T1, {})).toBe('O')                         // the default
    expect(openThreadId(threads, null, T1, setOpenThread(null, null, T2))).toBe(null)   // the fold holds
  })
  it('opens a thread on its newest row, not its first section', () => {
    const T1 = '2026-12-10T00:00:00Z', T2 = '2026-12-11T00:00:00Z'
    // a newer add answers the earlier section s01: the rows go s03, s02, s01 by section
    const { threads } = threadsOf([tu('a', T1, 'E', 's02'), tu('b', T2, 'E', 's01')], new Map([['E', entry('E', 'open', content)]]))
    expect(newestRow(threadRows(threads[0]!, {}))?.key).toBe('E#s01')
  })
  it('keeps the thread the user opened, opening its newest row with it, until a newer add', () => {
    const T = '2026-12-11T00:00:00Z'
    const es = new Map([['R', entry('R', 'resolved', content)], ['O', entry('O', 'open', content)]])
    const { threads } = threadsOf([tu('a', '2026-12-10T00:00:00Z', 'R', 's01'), tu('b', T, 'O', 's02')], es)
    const shared = setOpenThread('R', 'R#s01', T, true)                   // opened while resolved: it holds
    expect(openThreadId(threads, openRowKey(threads.flatMap(th => threadRows(th, shared)), T, shared), T, shared)).toBe('R')
    expect(openRowKey(threads.flatMap(th => threadRows(th, shared)), T, shared)).toBe('R#s01')
    expect(openThreadId(threads, null, '2026-12-12T00:00:00Z', shared)).toBe('O')   // a newer add outranks the pick
  })
  it('lets a pick made in an open thread lapse when the thread is resolved, so it folds to its conclusion', () => {
    const T = '2026-12-11T00:00:00Z'
    const units = [tu('a', '2026-12-10T00:00:00Z', 'E', 's01'), tu('b', T, 'O', 's02')]
    const before = threadsOf(units, new Map([['E', entry('E', 'open', content)], ['O', entry('O', 'open', content)]])).threads
    const after = threadsOf(units, new Map([['E', entry('E', 'resolved', content)], ['O', entry('O', 'open', content)]])).threads
    const rowsAndOpen = (threads: typeof before) => [threads.flatMap(th => threadRows(th, {})),
      threads.filter(th => th.entry.status === 'open').flatMap(th => threadRows(th, {}))] as const
    for (const shared of [setOpenRow('E#s01', T), setOpenThread('E', 'E#s01', T)]) {    // by its row, or by its header
      const [rs, open] = rowsAndOpen(before)
      const row = openRowKey(rs, T, shared, open)
      expect([row, openThreadId(before, row, T, shared)]).toEqual(['E#s01', 'E'])
      const [rs2, open2] = rowsAndOpen(after)
      const row2 = openRowKey(rs2, T, shared, open2)
      expect([row2, openThreadId(after, row2, T, shared)]).toEqual(['O#s02', 'O'])  // the default again
    }
    // a pick made inside a closed thread holds
    const [rs, open] = rowsAndOpen(after)
    const held = setOpenRow('E#s01', T, true)
    expect(openRowKey(rs, T, held, open)).toBe('E#s01')
  })
  it('makes a row per section, newest first, titled by its heading; a section whose rounds are all hidden goes', () => {
    const T1 = '2026-12-10T00:00:00Z', T2 = '2026-12-11T00:00:00Z'
    const { threads } = threadsOf([tu('a', T1, 'E', 's01'), tu('b', T2, 'E', 's02')], new Map([['E', entry('E', 'open', content)]]))
    const th = threads[0]!
    expect(threadRows(th, {}).map(r => [r.key, r.when, r.title])).toEqual(
      [['E#s03', '', 'merge off'], ['E#s02', T2, 'seed 5 um'], ['E#s01', T1, '0.05 vs 0.40']])
    expect(threadRows(th, { [HIDDEN_KEY]: [T2] }).map(r => r.key)).toEqual(['E#s03', 'E#s01'])
  })
})

describe('splitQuestion', () => {
  it('keeps the quoted ask with the heading, the rest is the verdict', () => {
    expect(splitQuestion('### s03 · Watershed\n\n> check watershed\n> with merge\n\nGo with watershed.\n'))
      .toEqual(['### s03 · Watershed\n\n> check watershed\n> with merge', 'Go with watershed.'])
  })
  it('takes the heading alone when no quote follows it', () => {
    expect(splitQuestion('### s01 · 0.05 vs 0.40\n- too loose\n')).toEqual(['### s01 · 0.05 vs 0.40', '- too loose'])
  })
})
