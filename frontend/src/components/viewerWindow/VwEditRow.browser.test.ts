// Edit's bar and the row under it: one row at a 900 px window whatever is selected, and each button does its one thing.
import { describe, expect, it, vi } from 'vitest'
import { h, reactive } from 'vue'
import VwEditBar from './VwEditBar.vue'
import VwEditRow from './VwEditRow.vue'
import VwUpdateMeasures from './VwUpdateMeasures.vue'
import { mountInto } from '../../test/browser/mount'
import { EDIT_TOOLS } from '../../utils/viewer/labelEdit'
import { TRACK_TOOLS } from '../../utils/viewer/trackEdit'

const NARROW = 900
const flags = { state: 'known', left: 1213, at: 1112, canStep: true, canFine: true, canTakeBack: false, answering: false }
const none = { ready: true, blocked: '', foreign: 0, stale: 0, canRetire: false, saving: false, updating: false, selected: [], cell: null, stack: true, brush: null,
               track: 0, colour: '#30a0ff', cells: [], here: false, offer: null, loose: null, touching: false, flags }
const cells = { ...none, strip: 'cells', tools: EDIT_TOOLS, tool: 'select' }
const tracks = { ...none, strip: 'tracks', tools: TRACK_TOOLS.filter(t => t.value !== 'select'), tool: 'select' }
const long = Array.from({ length: 40 }, (_, t) => ({ t }))
const cell = (...zs: number[]) => ({ selected: [1234], cell: { cell: 1234, planes: zs.map(z => ({ z, runs: [] })) } })
const track = { ...tracks, track: 1115, cells: long, here: true }

type Host = HTMLElement
const find = (host: Host, name: string) => [...host.querySelectorAll('button')].find(b => [b.textContent, b.getAttribute('aria-label')].some(x => x?.trim().startsWith(name)))
function row(over: object, on: object = {}) {
  const host = mountInto({ render: () => h('div', { style: `width:${NARROW}px` }, [h(VwEditRow, { ...over, ...on } as never)]) })
  return { host, button: (name: string) => find(host, name) }
}
/** everything on one line, and nothing cut off or on top of its neighbour */
function onOneRow(host: Host) {
  const parts = [...host.querySelector('.cc-row')!.children].map(e => e.getBoundingClientRect()).filter(r => r.width)
  const edge = host.firstElementChild!.getBoundingClientRect().right
  const middle = (r: DOMRect) => r.top + r.height / 2
  expect(Math.max(...parts.map(middle)) - Math.min(...parts.map(middle))).toBeLessThan(3)
  expect(parts.at(-1)!.right).toBeLessThanOrEqual(edge)
  parts.slice(1).forEach((r, i) => expect(r.left).toBeGreaterThanOrEqual(parts[i].right - 0.5))
}

describe('VwEditRow', () => {
  it.each([
    ['nothing selected', cells], ['a cell that skips a plane, with a brush', { ...cells, ...cell(1, 2, 3, 7, 8, 9), tool: 'paint', brush: 100 }],
    ['several cells', { ...cells, selected: [1, 2, 3], tool: 'erase', brush: 12 }],
    ['no track', tracks], ['a track', track], ['a flag about two cells in one outline', { ...track, touching: true }],
    ['a Fine to take back', { ...track, flags: { ...flags, canTakeBack: true } }],
    ['the end offered back', { ...track, offer: { trackId: 1128, other: 1115 } }],
    ['a cell in no track', { ...tracks, loose: { label: 12345, track: 1115, taken: false } }],
    ['one the track has no room for', { ...track, loose: { label: 12345, track: 1115, taken: true } }],
    ['a failed scan', { ...track, flags: { ...flags, state: 'failed' } }],
    ['old track edits', { ...track, stale: 12, canRetire: true }],
    ['edits on an older mask', { ...cells, foreign: 12 }],
  ])('is one row at 900 px: %s', (_, p) => onOneRow(row(p).host))

  it('Merge needs several cells, and Fill planes takes its place for a cell that skips one', () => {
    const done: string[] = [], on = { onMerge: () => { done.push('merge') }, onFill: () => { done.push('fill') } }
    row({ ...cells, selected: [12, 40] }, on).button('Merge')!.click()
    const gap = row({ ...cells, ...cell(3, 6) }, on)
    gap.button('Fill planes')!.click()
    expect(done).toEqual(['merge', 'fill']); expect(gap.button('Merge')).toBeUndefined()
    for (const c of [cell(3, 4, 5), cell(3)]) {
      const r = row({ ...cells, ...c })
      expect([r.button('Fill planes'), r.button('Merge')!.disabled]).toEqual([undefined, true])
    }
  })
  it('the brush size is there with a brush only', () => {
    const sizes: number[] = []
    const range = row({ ...cells, brush: 8 }, { 'onUpdate:brush': (v: number) => { sizes.push(v) } }).host.querySelector<HTMLInputElement>('input[type=range]')!
    range.value = '12'; range.dispatchEvent(new Event('input'))
    expect(sizes).toEqual([12])
    expect(row(cells).host.querySelector('input[type=range]')).toBeNull()
  })
  it('an offer leaves the action that still works', () => {
    const names = (p: object) => ['Take out cell', 'Remove track', 'Add to track', 'Start a track', 'Give track'].filter(n => row(p).button(n))
    expect(names(track)).toEqual(['Take out cell', 'Remove track'])
    expect(names({ ...track, offer: { trackId: 3, other: 2 } })).toEqual(['Take out cell', 'Remove track', 'Give track'])
    expect(names({ ...track, loose: { label: 9, track: 1115, taken: true } })).toEqual(['Take out cell', 'Remove track', 'Start a track'])
    expect(names({ ...tracks, loose: { label: 9, track: 1115, taken: false } })).toEqual(['Add to track', 'Start a track'])
  })
  it('greyed while the mask takes no edits, and says why when it can\'t be edited at all', () => {
    const off = row({ ...track, ready: false, flags: { ...flags, canStep: false } })
    expect(['Link', 'Break here', 'Draw cell', 'Take out cell', 'Remove track', 'Next'].filter(n => !off.button(n)!.disabled)).toEqual([])
    const { host, button } = row({ ...cells, blocked: 'Show a segmentation to edit it' })
    expect(host.textContent).toContain('Show a segmentation to edit it'); expect(button('Select')).toBeUndefined()
  })
  it('edits from an older mask take two clicks to remove', () => {
    let gone = 0
    const { button } = row({ ...cells, foreign: 3 }, { onDiscard: () => { gone++ } })
    button('Remove')!.click(); expect(gone).toBe(0)
    button('Remove')!.click(); expect(gone).toBe(1)
  })
})

describe('Update measures, in the bar', () => {
  const state = { valueName: 'x', seq: 3, pending: 2, undo: 'draw', redo: null, foreign: 0, alsoMasks: [], blocked: null }
  function bar(over: object = {}, on: object = {}) {
    const host = mountInto({ render: () => h('div', { style: `width:${NARROW}px` }, [
      h(VwEditBar, { canUndo: true, canRedo: false, undoes: 'Undo: draw', redoes: '', strip: 'cells', timed: true } as never, { default: () =>
        h(VwUpdateMeasures, { state, updating: false, saving: false, canRetire: false, question: null, stack: true,
                              images: ['default', 'a_smoothed_version_with_a_long_name'], image: 'default', ...over, ...on } as never) })]) })
    const popover = () => document.querySelector<HTMLElement>('.cc-popover')
    return { host, popover, button: (n: string) => find(host, n) ?? (popover() ? find(popover()!, n) : undefined) }
  }
  it.each([['waiting', {}], ['running', { updating: true }], ['saving', { saving: true }]])('is one row at 900 px: %s', (_, p) => onOneRow(bar(p).host))
  it('Undo and Redo follow the log', () => {
    expect([...bar().host.querySelectorAll('button')].filter(b => b.disabled).map(b => b.textContent!.trim())).toEqual(['Redo'])
  })
  it('asks for the settings only when there is no record of them, at the button', async () => {
    const asked: unknown[] = [], on = { onUpdate: (s: unknown) => { asked.push(s) } }
    const known = bar({ state: { ...state, measured: { intensityMeasure: 'median' } } }, on)
    known.button('Update measures')!.click()
    expect([asked, known.popover()]).toEqual([[undefined], null])
    const not = bar({ state: { ...state, measured: null, tableIntensity: 'median' } }, on)
    not.button('Update measures')!.click()
    await vi.waitFor(() => expect(not.popover()).not.toBeNull())
    const box = not.popover()!
    expect(box.scrollWidth).toBeLessThanOrEqual(box.clientWidth + 1); expect(asked).toHaveLength(1)
    not.button('Update now')!.click()
    expect(asked[1]).toEqual({ intensityValueName: 'default', intensityMeasure: 'median', gaussianFilter: 0, extendedMeasures: false })
    await vi.waitFor(() => expect(not.popover()).toBeNull())
  })
  it('is there only with something to update, and not while it runs', () => {
    expect(bar({ state: { ...state, pending: 0 } }).button('Update measures')).toBeUndefined()
    const running = bar({ updating: true })
    expect(running.button('Update measures')).toBeUndefined(); expect(running.host.textContent).toContain('Updating the measures')
  })
  it.each([['checking', 0], [2, 1]])('a click beside the question goes back, but not while it is still checked: %s', async (question, times) => {
    let back = 0
    const asked = reactive({ question: null as unknown })
    const { popover } = bar(asked, { onGoBack: () => { back++ } })
    asked.question = question
    await vi.waitFor(() => expect(popover()).not.toBeNull()); await new Promise(r => setTimeout(r, 50))
    document.body.dispatchEvent(new PointerEvent('pointerdown', { bubbles: true }))
    expect(back).toBe(times)
  })
})
