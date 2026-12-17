import { describe, expect, it } from 'vitest'
import { PLOT_NOTE_MAX, isClaudeNote, noteToSend, notesForPanel, panelUnitIds, parsePlotNotes, replacesOf, unitChain, type PlotNote } from './plotNotes'

const note = (p: Partial<PlotNote>): PlotNote => ({ entryId: 'e', text: 't', status: 'open', ...p })

describe('plot notes', () => {
  it('parses the route reply, dropping rows that are not notes', () => {
    const raw = { notes: [{ entryId: 'a', text: 'x', status: 'open' }, { entryId: 'b', text: 'y', status: 'weird' }, null, { text: 'z', status: 'open' }] }
    expect(parsePlotNotes(raw).map(n => n.entryId)).toEqual(['a'])
    const [c] = parsePlotNotes({ notes: [{ entryId: 'c', text: 'x', status: 'parked', plotId: 'summary:m:S:1', createdBy: { profile: 'default', via: 'claude' } }] })
    expect(c).toMatchObject({ status: 'parked', plotId: 'summary:m:S:1', createdBy: { profile: 'default', via: 'claude' } })
    expect(c.unitId).toBeUndefined()
    expect(parsePlotNotes(null)).toEqual([])
    expect(parsePlotNotes({ notes: 'no' })).toEqual([])
  })

  it('follows a unit back through its redraws, and stops on a loop', () => {
    expect(unitChain('u3', { u3: 'u2', u2: 'u1' })).toEqual(['u3', 'u2', 'u1'])
    expect(unitChain('a', { a: 'b', b: 'a' })).toEqual(['a', 'b'])
    expect(unitChain(undefined, { a: 'b' })).toEqual([])
  })

  it('a panel shows notes on its plotId and on any unit in its chain, open first', () => {
    const notes = [
      note({ entryId: '5', plotId: 'summary:m:S:1', status: 'resolved' }),
      note({ entryId: '4', unitId: 'u1' }),
      note({ entryId: '3', plotId: 'summary:m:S:2' }),
      note({ entryId: '2', unitId: 'other' }),
      note({ entryId: '1', plotId: 'summary:m:S:1' }),
    ]
    expect(notesForPanel(notes, 'summary:m:S:1', ['u2', 'u1']).map(n => n.entryId)).toEqual(['4', '1', '5'])
    expect(notesForPanel(notes, 'summary:m:S:1', []).map(n => n.entryId)).toEqual(['1', '5'])
  })

  it('panelUnitIds keys each placed unit by plotId; replacesOf lists redraw links', () => {
    expect(panelUnitIds('summary:wb:S', [{ id: 1, state: { unitId: 'u1' } }, { id: 2, state: {} }, { id: 3, state: { unitId: '' } }]))
      .toEqual({ 'summary:wb:S:1': 'u1' })
    expect(replacesOf([{ id: 'u2', replaces: 'u1' }, { id: 'u1' }])).toEqual({ u2: 'u1' })
  })

  it('marks Claude notes and trims or refuses what the box would send', () => {
    expect(isClaudeNote(note({ createdBy: { profile: 'default', via: 'claude' } }))).toBe(true)
    expect(isClaudeNote(note({ createdBy: { profile: 'dom', via: 'app' } }))).toBe(false)
    expect(noteToSend('  hi  ')).toBe('hi')
    expect(noteToSend('   ')).toBeNull()
    expect(noteToSend('x'.repeat(PLOT_NOTE_MAX))).toHaveLength(PLOT_NOTE_MAX)
    expect(noteToSend('x'.repeat(PLOT_NOTE_MAX + 1))).toBeNull()
  })
})
