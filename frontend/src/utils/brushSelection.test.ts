import { describe, expect, it } from 'vitest'
import { clickDot, clickIds, selectedCount, selectionOutline, sourcesSelection, type BrushDot } from './brushSelection'

const dot = (id: number, over: Partial<BrushDot> = {}): BrushDot => ({ imageUid: 'A', valueName: 'T', pop: '/B', id, ...over })

describe('clickDot', () => {
  it('a click selects that dot alone', () => {
    expect(clickDot({ 'A|T|/B': [1, 2] }, dot(3), false)).toEqual({ 'A|T|/B': [3] })
    expect(clickDot({ 'A|T|/B': [1, 2] }, dot(1), false)).toEqual({ 'A|T|/B': [1] })
  })
  it('a click on the only selected dot clears', () => {
    expect(clickDot({ 'A|T|/B': [3] }, dot(3), false)).toEqual({})
  })
  it('the same id in another image, segmentation or population is another dot', () => {
    for (const other of [dot(3, { imageUid: 'B' }), dot(3, { valueName: 'U' }), dot(3, { pop: '/C' })]) {
      expect(Object.values(clickDot({ 'A|T|/B': [3] }, other, false))).toEqual([[3]])   // moved there, not cleared
      const both = clickDot({ 'A|T|/B': [3] }, other, true)
      expect(Object.keys(both)).toHaveLength(2)
      expect(clickDot(both, other, true)).toEqual({ 'A|T|/B': [3] })
    }
  })
  it('additive puts a dot in and takes it out, and leaves the rest', () => {
    const two = clickDot({ 'A|T|/B': [1] }, dot(2), true)
    expect(two).toEqual({ 'A|T|/B': [1, 2] })
    expect(clickDot(two, dot(1), true)).toEqual({ 'A|T|/B': [2] })
    expect(clickDot({ 'A|T|/B': [2] }, dot(2), true)).toEqual({})
  })
  it('a selection made without a population lights its dots too, so they toggle in it', () => {
    expect(clickDot({ 'A|T': [1, 2] }, dot(1), true)).toEqual({ 'A|T': [2] })
    expect(clickDot({ 'A|T': [1] }, dot(1), false)).toEqual({})
  })
})

describe('sourcesSelection', () => {
  it('keeps each id under its own source; no sources is no selection', () => {
    expect(sourcesSelection([{ imageUid: 'A', valueName: 'T', pop: '/B', ids: [1, 1, 2] },
                             { imageUid: 'A', valueName: 'T', pop: '/C', ids: [1] }]))
      .toEqual({ 'A|T|/B': [1, 2], 'A|T|/C': [1] })
    expect(sourcesSelection([])).toEqual({})
    expect(sourcesSelection([{ imageUid: 'A', valueName: 'T', pop: '/B', ids: [] }])).toEqual({})
  })
})

describe('selectedCount', () => {
  it('counts dots, not distinct ids', () => {
    expect(selectedCount({ ids: [1, 2], perSource: { 'A|T|/B': [1, 2], 'B|T|/B': [1] } })).toBe(3)
    expect(selectedCount({ ids: [1, 2] })).toBe(2)
    expect(selectedCount(null)).toBe(0)
  })
})

describe('clickIds', () => {
  const pair = { imageUid: 'A', valueName: 'T', pop: '', ids: [1, 2] }
  it('a pair goes in and out together', () => {
    expect(clickIds({ 'B|T|/B': [7] }, pair, false)).toEqual({ 'A|T': [1, 2] })
    const both = clickIds({ 'A|T': [2, 9] }, pair, true)
    expect(both['A|T'].sort()).toEqual([1, 2, 9])
    expect(clickIds(both, pair, true)).toEqual({ 'A|T': [9] })
  })
})

describe('selectionOutline', () => {
  const sel = { 'A|T|/B': [1, 2, 3], 'B|T|/B': [4], 'B|U|/B': [5, 6], 'B|U|/C': [6, 7] }
  it('outlines the open image, in the segmentation holding most of it', () => {
    expect(selectionOutline(sel, 'B')).toEqual({ imageUid: 'B', valueName: 'U', ids: [5, 6, 7] })
  })
  it('without the open image in it, one that is', () => {
    expect(selectionOutline(sel, 'Z')?.imageUid).toMatch(/^[AB]$/)
  })
  it('dots that name no image outline nothing', () => {
    expect(selectionOutline({ '|T|/B': [1] }, 'A')).toBeUndefined()
    expect(selectionOutline({}, 'A')).toBeUndefined()
  })
})
