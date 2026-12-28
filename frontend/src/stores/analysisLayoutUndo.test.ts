// The Analysis board's undo history (stores/analysisLayout.ts): it holds the arrangement and references
// to the plots, never a plot's settings.
import { beforeEach, describe, expect, it, vi } from 'vitest'
import { createPinia, setActivePinia } from 'pinia'
import { useAnalysisLayoutStore, type SlotContent } from './analysisLayout'
import { uniform } from '../plots/layoutTemplates'
import { makePopPathRemap, remapPopKeys } from '../utils/popRenameRemap'

vi.mock('./projectMeta', () => ({ useProjectMetaStore: () => ({ current: null }) }))
vi.mock('./ws', () => ({ useWsStore: () => ({ on: () => {} }) }))

const KEY = 'analysis:P:tab:1'
const plot = (ref: string): SlotContent => ({ kind: 'summary', ref, state: { title: ref, sel: ['live::T/old'] } })
let board: ReturnType<typeof useAnalysisLayoutStore>
const refs = () => board.entries[KEY].contents.map(c => c?.ref ?? null)
const grid = () => [board.entries[KEY].cols, board.entries[KEY].rows]
/** Undo to the end, counting: the number of steps recorded. */
const steps = () => { let n = 0; while (board.canUndo(KEY)) { board.undo(KEY); n++ } return n }

beforeEach(() => {
  setActivePinia(createPinia())
  board = useAnalysisLayoutStore()
  board.applyTemplate(KEY, uniform(3, 1))
  for (const [i, r] of ['a', 'b', 'c'].entries()) board.setContent(KEY, i, plot(r))
  board.clearHistory(KEY)
})

describe('undo on the Analysis board', () => {
  it('a shrink comes back with its plots, and what was set in them since stays', () => {
    board.setActive(KEY, 2)
    board.applyTemplate(KEY, uniform(1, 1))
    expect(refs()).toEqual(['a'])
    board.entries[KEY].contents[0]!.state.title = 'renamed after'
    board.undo(KEY)
    expect(refs()).toEqual(['a', 'b', 'c'])
    expect(grid()).toEqual([3, 1])
    expect(board.entries[KEY].activeIndex).toBe(2)
    expect(board.entries[KEY].contents[0]!.state.title).toBe('renamed after')
    board.entries[KEY].contents[0]!.state.title = 'and again'      // the plot on the board IS the one in the history
    board.redo(KEY); board.undo(KEY)
    expect(board.entries[KEY].contents[0]!.state.title).toBe('and again')
  })
  it('add, remove and swap each undo and redo', () => {
    board.setContent(KEY, 1, null)
    board.swap(KEY, 0, 2)
    board.setContent(KEY, 1, plot('d'))
    expect(refs()).toEqual(['c', 'd', 'a'])
    const seen: unknown[] = []
    while (board.canUndo(KEY)) { board.undo(KEY); seen.push(refs()) }
    expect(seen).toEqual([['c', null, 'a'], ['a', null, 'c'], ['a', 'b', 'c']])
    while (board.canRedo(KEY)) board.redo(KEY)
    expect(refs()).toEqual(['c', 'd', 'a'])
  })
  it('a call that changes nothing adds no step and keeps the redo', () => {
    board.setContent(KEY, 1, null)
    board.undo(KEY)
    board.applyTemplate(KEY, uniform(3, 1))
    board.setContent(KEY, 0, board.entries[KEY].contents[0])
    board.swap(KEY, 1, 1)
    board.setActive(KEY, 2)
    expect(board.canUndo(KEY)).toBe(false)
    expect(board.canRedo(KEY)).toBe(true)
  })
  it('one slider drag is one step', () => {
    for (const cols of [4, 5, 2]) board.resizeLive(KEY, uniform(cols, 1))
    expect(refs()).toEqual(['a', 'b'])                       // live, while it moves
    board.endResize(KEY)
    board.undo(KEY)
    expect(refs()).toEqual(['a', 'b', 'c'])
    expect(board.canUndo(KEY)).toBe(false)
  })
  it('a drag through a smaller grid and back loses nothing and adds no step', () => {
    board.setActive(KEY, 2)
    board.setContent(KEY, 1, null); board.undo(KEY)          // something to redo
    for (const cols of [2, 1, 2, 3]) board.resizeLive(KEY, uniform(cols, 1))
    board.endResize(KEY)
    expect(refs()).toEqual(['a', 'b', 'c'])
    expect(board.entries[KEY].activeIndex).toBe(2)
    expect(board.canUndo(KEY)).toBe(false)
    expect(board.canRedo(KEY)).toBe(true)
  })
  it('a drag whose release never arrived ends at the next edit, as its own step', () => {
    // the browser fires no `change` when a slider is released on the value it started from
    for (const cols of [1, 3]) board.resizeLive(KEY, uniform(cols, 1))
    board.setContent(KEY, 1, plot('d'))
    board.resizeLive(KEY, uniform(4, 1)); board.endResize(KEY)
    expect(refs()).toEqual(['a', 'd', 'c', null])
    expect(steps()).toBe(2)
  })
  it('each board has its own history; closing, reloading or changing project drops it', () => {
    const other = 'analysis:P:tab:2'
    const change = () => { board.setContent(KEY, 1, null); expect(board.canUndo(KEY)).toBe(true) }
    change()
    expect(board.canUndo(other)).toBe(false)
    board.drop(KEY);  expect(board.canUndo(KEY)).toBe(false)
    board.applyTemplate(KEY, uniform(2, 1)); board.setContent(KEY, 1, plot('x')); change()
    board.load('analysis:P', JSON.parse(JSON.stringify({ 'tab:1': board.entries[KEY] })))
    expect(board.canUndo(KEY)).toBe(false)
    board.setContent(KEY, 1, plot('y')); change()
    board.clear();    expect(board.canUndo(KEY)).toBe(false)
  })
  it('a population renamed while its plot is off the board comes back under the new name', () => {
    board.applyTemplate(KEY, uniform(1, 1))
    const remap = makePopPathRemap([{ key: 'live::T/old', uid: 'u1' }], [{ key: 'live::T/new', uid: 'u1' }])
    for (const c of board.contentsAndHistory(KEY)) c.state.sel = remapPopKeys(c.state.sel as string[], remap)
    board.undo(KEY)
    expect(board.entries[KEY].contents.map(c => c!.state.sel)).toEqual([['live::T/new'], ['live::T/new'], ['live::T/new']])
  })
})
