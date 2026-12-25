// Edit mode's gestures against a stand-in server: what each tool sends, and what the panel state is
// after. The pixels themselves are the server's (`api/test/suite/label_edits_api.jl`).
import { describe, expect, it, vi } from 'vitest'
import { nextTick } from 'vue'
import { at, circle, click, done, json, key, settle, setup, srv, state, useLabelEditServer } from '../test/browser/labelEditServer'

describe('Edit', () => {
  useLabelEditServer()
  it('Draw sends the outline with the log position it saw, and selects the cell it made', async () => {
    const { e } = await setup()
    circle(e)
    expect(e.stroke.value).not.toBeNull()          // stays on screen until the server answers
    await settle(e)
    expect(srv.sent).toHaveLength(1)
    expect(srv.sent[0]).toMatchObject({ action: 'draw', seq: 4, t: 0, z: 2, selected: 0, keepNeighbours: true })
    expect(srv.sent[0].points).toEqual([[10, 10], [30, 10], [30, 30], [10, 30]])
    expect(e.selected.value).toEqual([9])
    expect(e.stroke.value).toBeNull()
    expect(srv.seqs.at(-1)).toBe(5)                     // the mask's URL moves on, so the old one can't come back
  })

  it('an outline closed exactly where it began is a drawing, not a click', async () => {
    const { e } = await setup()
    e.down(at(10, 10))
    for (const [x, y] of [[30, 10], [30, 30], [10, 30], [10, 10]]) e.move(at(x, y))
    e.up(at(10, 10, {}, 'pointerup'))
    await settle(e)
    expect(srv.sent.map(b => b.action)).toEqual(['draw'])
  })

  it('two quick strokes go one after the other, the second on what the first left', async () => {
    const { e } = await setup()
    circle(e); circle(e)
    await settle(e)
    expect(srv.sent.map(b => [b.seq, b.selected])).toEqual([[4, 0], [5, 9]])
  })

  it('a click picks, Shift+click adds and takes out, and Merge keeps the first', async () => {
    const { e } = await setup('select')
    click(e, 7); await vi.waitFor(() => expect(e.selected.value).toEqual([7]))
    expect(e.onPlane.value).toBe(true)
    click(e, 9, true); await vi.waitFor(() => expect(e.selected.value).toEqual([7, 9]))
    expect(e.onKey(key('m'))).toBe(true)
    await settle(e)
    expect(srv.sent.at(-1)).toMatchObject({ action: 'merge', ids: [7, 9], into: 7 })
    click(e, 9); await vi.waitFor(() => expect(e.selected.value).toEqual([9]))
    click(e, 9, true); await vi.waitFor(() => expect(e.selected.value).toEqual([]))
    expect(e.onKey(key('Delete'))).toBe(true)
    expect(srv.sent.at(-1)!.action).toBe('merge')       // nothing selected, nothing sent
  })

  it('the ghost is the selected cell on its nearest plane, only where the cell is not', async () => {
    const { e, z } = await setup('select')
    click(e, 7); await vi.waitFor(() => expect(e.cell.value?.cell).toBe(7))
    expect(e.ghost.value).toBeNull()
    z.value = 4
    expect(e.ghost.value?.z).toBe(2)
  })

  it('an edit made in another window is adopted, not overwritten', async () => {
    const { e } = await setup()
    srv.reply = () => json({ error: 'This mask was edited in another window', state: state({ seq: 11 }) }, 409)
    circle(e); await settle(e)
    expect(e.note.value).toMatchObject({ bad: true, text: 'This mask was edited in another window' })
    expect(srv.seqs.at(-1)).toBe(11)
    srv.seq = 11; srv.reply = () => done('new', 9)
    circle(e); await settle(e)
    expect(srv.sent.at(-1)!.seq).toBe(11)
  })

  it('Esc drops the stroke before the selection, and a new timepoint clears both', async () => {
    const { e, t } = await setup()
    click(e, 7); await vi.waitFor(() => expect(e.selected.value).toEqual([7]))
    e.down(at(10, 10)); e.move(at(30, 30))
    e.onKey(key('Escape'))
    expect(e.stroke.value).toBeNull()
    expect(e.selected.value).toEqual([7])
    e.up(at(30, 30, {}, 'pointerup'))
    expect(srv.sent).toHaveLength(0)
    t.value = 1; await nextTick()
    expect(e.selected.value).toEqual([])
  })

  it('Delete, undo and redo each send their one action', async () => {
    const { e } = await setup('select')
    click(e, 7); await vi.waitFor(() => expect(e.selected.value).toEqual([7]))
    srv.reply = () => json(state({ seq: ++srv.seq, outcome: 'delete', cell: 0, pending: 1, undo: 'delete', redo: 'draw' }))
    e.onKey(key('Delete')); await settle(e)
    expect(srv.sent.at(-1)).toMatchObject({ action: 'delete', ids: [7] })
    expect(e.selected.value).toEqual([])
    e.onKey(key('z', { ctrlKey: true })); await settle(e)
    e.onKey(key('Z', { ctrlKey: true, shiftKey: true })); await settle(e)
    expect(srv.sent.map(b => b.action)).toEqual(['delete', 'undo', 'redo'])
  })

  it('takes over an edit another window made, never an older one', async () => {
    const { e } = await setup()
    e.onEdited(state({ seq: 9, pending: 3 })); expect(e.state.value).toMatchObject({ seq: 9, pending: 3 })
    e.onEdited(state({ seq: 6, pending: 1 })); expect(e.state.value?.seq).toBe(9)
    e.onEdited(state({ seq: 12, valueName: 'other' })); expect(e.state.value?.seq).toBe(9)
  })
})
