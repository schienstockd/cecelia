// Edit mode's gestures against a stand-in server: what each tool sends, and what the panel state is
// after. The pixels themselves are the server's (`api/test/suite/label_edits_api.jl`).
import { describe, expect, it, vi } from 'vitest'
import { nextTick } from 'vue'
import { at, circle, click, done, drag, json, key, settle, setup, srv, state, useLabelEditServer } from '../test/browser/labelEditServer'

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
    delete srv.cells[7]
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

  it('Paint goes onto the one selected cell, else makes one, and the next stroke goes on with it', async () => {
    const { e, brush } = await setup('paint')
    brush.value = 6
    drag(e, [[10, 10], [30, 10]]); drag(e, [[30, 10], [30, 30]])
    expect(e.strokes.value).toHaveLength(2)             // both stay on screen until answered
    await settle(e)
    expect(e.strokes.value).toHaveLength(0)
    expect(srv.sent.map(b => [b.action, b.selected, b.size, b.z, b.points])).toEqual([
      ['paint', 0, 6, 2, [[10, 10], [30, 10]]], ['paint', 9, 6, 2, [[30, 10], [30, 30]]]])
    expect(srv.sent[0].keepNeighbours).toBe(true)
  })

  it('a click with a brush is a dab; with Split it picks', async () => {
    const { e } = await setup('paint')
    drag(e, [[12, 14]]); await settle(e)
    expect(srv.sent).toMatchObject([{ action: 'paint', points: [[12, 14]] }])
    e.onKey(key('s')); click(e, 7)
    await vi.waitFor(() => expect(e.selected.value).toEqual([7]))
    expect(srv.sent).toHaveLength(1)
  })

  it('Erase, or Alt while painting, takes from the selected cells and keeps them selected', async () => {
    const { e } = await setup('select')
    click(e, 7); await vi.waitFor(() => expect(e.selected.value).toEqual([7]))
    click(e, 9, true); await vi.waitFor(() => expect(e.selected.value).toEqual([7, 9]))
    srv.reply = () => done('erase', 0)
    e.onKey(key('e')); drag(e, [[10, 10], [30, 10]]); await settle(e)
    e.onKey(key('b')); e.move(at(10, 10)); expect(e.brushAt.value).toMatchObject({ size: 8, erase: false })
    expect(e.onKey(key('Alt', { altKey: true }))).toBe(true); expect(e.brushAt.value?.erase).toBe(true)
    drag(e, [[10, 10], [30, 10]], { altKey: true }); await settle(e)
    expect(srv.sent.map(b => [b.action, b.ids])).toEqual([['erase', [7, 9]], ['erase', [7, 9]]])
    expect(e.selected.value).toEqual([7, 9])
  })

  it('Split sends the line from press to release, selects both parts, and one again after undo', async () => {
    const { e } = await setup('split')
    click(e, 7); await vi.waitFor(() => expect(e.selected.value).toEqual([7]))
    srv.reply = () => json(state({ seq: ++srv.seq, outcome: 'split', cell: 9, from: 7, pending: 1, undo: 'split' }))
    drag(e, [[0, 10], [15, 40], [40, 10]]); await settle(e)
    expect(srv.sent).toMatchObject([{ action: 'split', selected: 7, points: [[0, 10], [40, 10]] }])
    expect(e.selected.value).toEqual([7, 9])
    srv.reply = () => { delete srv.cells[9]; return json(state({ seq: ++srv.seq, outcome: 'undo', cell: 9, redo: 'split' })) }
    e.onKey(key('z', { ctrlKey: true })); await settle(e)
    expect(e.selected.value).toEqual([7])
  })

  it('a cell erased whole keeps Erase to itself until Esc', async () => {
    const { e } = await setup('select')
    click(e, 7); await vi.waitFor(() => expect(e.selected.value).toEqual([7]))
    e.setTool('erase'); srv.reply = () => { delete srv.cells[7]; return done('erase', 0) }
    drag(e, [[10, 10], [30, 10]]); await settle(e)
    expect(e.gone.value).toBe(true)
    drag(e, [[10, 10], [30, 10]]); await settle(e)
    e.onKey(key('Escape')); expect(e.gone.value).toBe(false)
    drag(e, [[10, 10], [30, 10]]); await settle(e)
    expect(srv.sent.map(b => b.ids)).toEqual([[7], [7], []])
  })

  it('undoing the erase selects the cell again', async () => {
    const { e } = await setup('select')
    click(e, 7); await vi.waitFor(() => expect(e.selected.value).toEqual([7]))
    const was = srv.cells[7]
    e.setTool('erase'); srv.reply = () => { delete srv.cells[7]; return done('erase', 0) }
    drag(e, [[10, 10], [30, 10]]); await settle(e); expect(e.selected.value).toEqual([])
    srv.reply = () => { srv.cells[7] = was; return done('undo', 0) }
    e.onKey(key('z', { ctrlKey: true })); await settle(e)
    expect([e.selected.value, e.gone.value]).toEqual([[7], false])
  })

  it('a stroke for a cell deleted meanwhile still names it; after a click that failed nothing is sent', async () => {
    const { e } = await setup('select')
    click(e, 7); await vi.waitFor(() => expect(e.selected.value).toEqual([7]))
    srv.reply = b => { if (b.action === 'delete') delete srv.cells[7]; return done(b.action === 'delete' ? 'delete' : 'new', 0) }
    e.onKey(key('Delete'))
    for (const k of ['e', 's', 'd']) { e.onKey(key(k)); drag(e, [[10, 10], [30, 10], [30, 30]]) }
    await settle(e)
    expect(srv.sent.map(b => [b.action, b.ids ?? b.selected])).toEqual([['delete', [7]], ['erase', [7]], ['split', 7], ['draw', 0]])
    // after it, Erase means any cell again
    e.clear(); e.onKey(key('e')); drag(e, [[10, 10], [30, 10]]); await settle(e)
    expect(srv.sent.at(-1)).toMatchObject({ action: 'erase', ids: [] })
    srv.cellReply = () => json({ error: 'no' }, 422)
    e.setTool('select'); click(e, 9); e.setTool('erase'); drag(e, [[10, 10], [30, 10]]); await settle(e)
    expect(srv.sent).toHaveLength(5)
  })

  it('F fills for the one selected cell, with the neighbour setting', async () => {
    const { e } = await setup('select')
    e.onKey(key('f')); await settle(e); expect(srv.sent).toHaveLength(0)
    click(e, 7); await vi.waitFor(() => expect(e.selected.value).toEqual([7]))
    srv.reply = () => done('fill', 7)
    e.onKey(key('f')); await settle(e)
    expect(srv.sent).toMatchObject([{ action: 'fill', selected: 7, keepNeighbours: true }])
    expect([e.selected.value, e.note.value?.bad]).toEqual([[7], undefined])
  })

  it('[ and ] size the brush, within its limits, and the circle shows it only with a brush', async () => {
    const { e, brush } = await setup('erase')
    e.move(at(20, 25)); expect(e.brushAt.value).toEqual({ at: [20, 25], size: 8, erase: true })
    e.onKey(key(']')); expect(brush.value).toBe(9)
    for (let i = 0; i < 60; i++) e.onKey(key(']')); expect(brush.value).toBe(100)
    for (let i = 0; i < 90; i++) e.onKey(key('[')); expect(brush.value).toBe(1)
    e.onKey(key('d')); expect(e.brushAt.value).toBeNull()
  })

  it('Esc drops only the stroke in hand, not one already sent', async () => {
    const { e } = await setup('paint')
    drag(e, [[10, 10], [30, 10]])
    e.down(at(40, 40)); e.move(at(60, 40)); e.onKey(key('Escape'))
    expect(e.strokes.value.map(s => s.pts[0])).toEqual([[10, 10]])
    e.up(at(60, 40, {}, 'pointerup')); await settle(e)
    expect(srv.sent).toHaveLength(1)
  })
})
