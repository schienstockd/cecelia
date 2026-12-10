import { describe, it, expect } from 'vitest'
import { toggleValue, toggleInPlace, inPlaceOrder, mergeOrder, moveItem, selectAllState, syncGroupOrder, chipTree, visibleChips } from './chipSelect'

describe('toggleValue', () => {
  it('appends a new value at the end (pick order)', () => {
    expect(toggleValue([], 'a')).toEqual(['a'])
    expect(toggleValue(['a', 'b'], 'c')).toEqual(['a', 'b', 'c'])
  })
  it('removes an existing value in place', () => {
    expect(toggleValue(['a', 'b', 'c'], 'b')).toEqual(['a', 'c'])
  })
  it('does not mutate the input', () => {
    const src = ['a']
    toggleValue(src, 'b')
    expect(src).toEqual(['a'])
  })
})

describe('in-place reordering (multiple + reorderable)', () => {
  const opts = ['a', 'b', 'c', 'd']

  it('a chip switched off stays put, and switched on is back in its own place', () => {
    // the user had dragged d to the front: d a b c, all picked
    const order = inPlaceOrder(opts, ['d', 'a', 'b', 'c'], ['d', 'a', 'b', 'c'])
    expect(order).toEqual(['d', 'a', 'b', 'c'])
    const off = toggleInPlace(order, ['d', 'a', 'b', 'c'], 'a')
    expect(off).toEqual(['d', 'b', 'c'])
    expect(inPlaceOrder(opts, order, off)).toEqual(['d', 'a', 'b', 'c'])      // a did not go to the back
    expect(toggleInPlace(order, off, 'a')).toEqual(['d', 'a', 'b', 'c'])      // nor does it come back there
  })

  it('with no memory, picked chips follow the selection and the rest keep option order', () => {
    expect(inPlaceOrder(opts, [], ['c', 'a'])).toEqual(['c', 'b', 'a', 'd'])
  })

  it('a pick made outside the control takes its slot from the selection order', () => {
    expect(inPlaceOrder(opts, ['a', 'b', 'c', 'd'], ['d', 'b'])).toEqual(['a', 'd', 'c', 'b'])
  })

  it('drops remembered values that are no longer options', () => {
    expect(inPlaceOrder(['a', 'b'], ['x', 'b', 'a'], [])).toEqual(['b', 'a'])
  })
})

describe('mergeOrder', () => {
  it('slots an option the memory has never seen in after its option-order predecessor', () => {
    // b follows a, d follows c — wherever those were moved
    expect(mergeOrder(['a', 'b', 'c', 'd'], ['c', 'a'])).toEqual(['c', 'd', 'a', 'b'])
    expect(mergeOrder(['a', 'b'], ['b'])).toEqual(['a', 'b'])     // no placed predecessor → front
  })

  it('keeps remembered values that are not options', () => {
    expect(mergeOrder(['a'], ['z', 'a'])).toEqual(['z', 'a'])
  })
})

describe('moveItem', () => {
  it('moves forward and backward', () => {
    expect(moveItem(['a', 'b', 'c'], 0, 2)).toEqual(['b', 'c', 'a'])
    expect(moveItem(['a', 'b', 'c'], 2, 0)).toEqual(['c', 'a', 'b'])
  })
  it('is a no-op for equal / out-of-range indices', () => {
    expect(moveItem(['a', 'b'], 1, 1)).toEqual(['a', 'b'])
    expect(moveItem(['a', 'b'], -1, 0)).toEqual(['a', 'b'])
    expect(moveItem(['a', 'b'], 0, 5)).toEqual(['a', 'b'])
  })
  it('does not mutate the input', () => {
    const src = ['a', 'b', 'c']
    moveItem(src, 0, 2)
    expect(src).toEqual(['a', 'b', 'c'])
  })
})

describe('selectAllState', () => {
  const opts = [{ value: 'a' }, { value: 'b' }, { value: 'c' }]

  it('fills from empty', () => {
    const r = selectAllState(opts, [], false)
    expect(r.state).toBe('none')
    expect(r.next).toEqual(['a', 'b', 'c'])
  })

  it('with fill first, completes a partial selection instead of clearing it', () => {
    const r = selectAllState(opts, ['b'], false)
    expect(r.state).toBe('some')
    expect(r.next).toEqual(['b', 'a', 'c'])   // kept first — the array is in PICK order
  })

  it('with clear first (the default), a partial selection clears', () => {
    const r = selectAllState(opts, ['b'], true)
    expect(r.state).toBe('some')
    expect(r.fills).toBe(false)
    expect(r.next).toEqual([])
    expect(selectAllState(opts, [], true).next).toEqual(['a', 'b', 'c'])   // empty still fills
  })

  it('clears only when everything is already selected', () => {
    const r = selectAllState(opts, ['a', 'b', 'c'], false)
    expect(r.state).toBe('all')
    expect(r.next).toEqual([])
  })

  it('ignores disabled options in both the tally and the fill', () => {
    // Counting an unpickable option would strand the toggle at 'some' with no way to reach 'all',
    // and filling it would select something the user cannot deselect one by one.
    const withDisabled = [{ value: 'a' }, { value: 'b', disabled: true }, { value: 'c' }]
    const r = selectAllState(withDisabled, ['a', 'c'], false)
    expect(r.state).toBe('all')
    expect(r.next).toEqual([])
    expect(selectAllState(withDisabled, [], false).next).toEqual(['a', 'c'])
  })

  it('reports disabled when there is nothing pickable', () => {
    expect(selectAllState([], [], false).enabled).toBe(false)
    expect(selectAllState([{ value: 'a', disabled: true }], [], false).enabled).toBe(false)
  })

  it('drops stale values that are no longer options', () => {
    // Channel lists change with the image selection; a leftover value must not survive a fill.
    expect(selectAllState(opts, ['gone', 'b'], false).next).toEqual(['b', 'a', 'c'])
  })
})

describe('syncGroupOrder', () => {
  it('appends an entry that was just added, switched on', () => {
    expect(syncGroupOrder(['0'], ['0', '1'], ['0'])).toEqual(['0', '1'])
  })

  it('drops an entry that was removed, wherever it sat', () => {
    expect(syncGroupOrder(['0', '1', '2'], ['0', '2'], ['2', '1', '0'])).toEqual(['2', '0'])
  })

  it('does not re-enable an entry the user switched off', () => {
    // the case that makes the before/after comparison necessary: '1' is off, '2' is new
    expect(syncGroupOrder(['0', '1'], ['0', '1', '2'], ['0'])).toEqual(['0', '2'])
  })

  it('keeps the run order across an unrelated edit', () => {
    expect(syncGroupOrder(['0', '1'], ['0', '1'], ['1', '0'])).toEqual(['1', '0'])
  })

  it('leaves an empty selection empty', () => {
    expect(syncGroupOrder(['0'], ['0'], [])).toEqual([])
  })

  it('is a no-op when nothing about the group changed', () => {
    const sel = ['1', '0']
    expect(syncGroupOrder(['0', '1'], ['0', '1'], sel)).toEqual(sel)
  })
})

describe('chipTree', () => {
  const o = (path: string) => ({ value: path, path: path.split('/') })
  it('puts leaves inline after their parent and parents on deeper lines', () => {
    const rows = chipTree(['B', 'B/qc', 'B/qc/cd169', 'B/qc/cd169/mac', 'B/qc/cd169/macfrag', 'B/qc/x', 'S'].map(o))
    expect(rows.map(r => [r.depth, typeof r.head === 'string' || r.head === null ? r.head : r.head.value,
                           r.leaves.map(l => l.value)])).toEqual([
      [0, null, ['S']],
      [0, 'B', []],
      [1, 'B/qc', ['B/qc/x']],
      [2, 'B/qc/cd169', ['B/qc/cd169/mac', 'B/qc/cd169/macfrag']],
    ])
  })
  it('renders a parent that is not itself an option as a text head', () => {
    const rows = chipTree([o('B/_tracked'), o('B/t/a')])
    expect(rows.map(r => [r.depth, r.head, r.leaves.map(l => l.value)])).toEqual([
      [0, 'B', ['B/_tracked']],
      [1, 't', ['B/t/a']],
    ])
  })
})

describe('visibleChips', () => {
  const opts = [{ value: 'a', label: 'Alpha' }, { value: 'b', label: 'Beta', path: ['B', 'kat'] }, { value: 'c' }]
  it('collapsed shows only the picked options, in option order', () => {
    expect(visibleChips(opts, ['c', 'a'], { expanded: false, filter: '' }).map(o => o.value)).toEqual(['a', 'c'])
  })
  it('expanded shows everything', () => {
    expect(visibleChips(opts, [], { expanded: true, filter: '' })).toHaveLength(3)
  })
  it('a filter matches label, value or path segment, any case, and overrides collapse', () => {
    expect(visibleChips(opts, [], { expanded: false, filter: 'KAT' }).map(o => o.value)).toEqual(['b'])
    expect(visibleChips(opts, [], { expanded: false, filter: 'alp' }).map(o => o.value)).toEqual(['a'])
  })
  it('a filter of several words needs each one somewhere (textQuery, the one list-search rule)', () => {
    expect(visibleChips(opts, [], { expanded: false, filter: 'beta kat' }).map(o => o.value)).toEqual(['b'])
    expect(visibleChips(opts, [], { expanded: false, filter: 'beta alp' })).toEqual([])
  })
})
