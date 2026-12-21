import { describe, it, expect } from 'vitest'
import { roundsOf, roundOpen, setRoundOpen, shownRounds, unitTitle, isStill, workbenchView, roundTime,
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
