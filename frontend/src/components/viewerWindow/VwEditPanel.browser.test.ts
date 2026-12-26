// The Edit panel at the rail's narrow width: nothing runs past its edge, and each button does its one thing.
import { describe, expect, it } from 'vitest'
import { h } from 'vue'
import VwEditBar from './VwEditBar.vue'
import VwEditPanel from './VwEditPanel.vue'
import { mountInto } from '../../test/browser/mount'

const RAIL_PX = 220
const base = {
  valueName: 'a_rather_long_segmentation_name', keepNeighbours: true, brush: 100, blocked: '',
  state: { valueName: 'x', seq: 3, pending: 2, undo: 'draw', redo: null, foreign: 0, alsoMasks: [], blocked: null },
  selected: [12, 40], cell: null, stack: true, note: null,
  images: ['default', 'a_smoothed_version_with_a_long_name'], image: 'default', updating: false, saving: false,
}
function mount(over: object = {}, on: object = {}) {
  const host = mountInto({ render: () => h('div', { style: `width:${RAIL_PX}px` }, [h(VwEditPanel, { ...base, ...over, ...on } as never)]) })
  const button = (name: string) => [...host.querySelectorAll('button')].find(b =>
    (b.getAttribute('aria-label') ?? b.textContent ?? '').trim().startsWith(name))
  return { host, button }
}

describe('VwEditPanel', () => {
  it.each([undefined, null])('fits a narrow rail (settings on record: %s)', measured => {
    const { host } = mount({ state: { ...base.state, measured, alsoMasks: ['halo'] } })
    const edge = host.firstElementChild!.getBoundingClientRect().right
    const past = [...host.querySelectorAll('button, span, label, select, input')].filter(e => e.getBoundingClientRect().right > edge + 0.5)
    expect(past.map(e => e.outerHTML.slice(0, 80))).toEqual([])
  })
  it('Merge shows for several cells only', () => {
    let merged = 0
    mount({}, { onMerge: () => { merged++ } }).button('Merge')!.click()
    expect(merged).toBe(1)
    expect(mount({ selected: [12] }).button('Merge')).toBeUndefined()
  })
  it('Update measures asks for the settings only when there is no record of them', () => {
    const asked: unknown[] = []
    const on = { onUpdate: (s: unknown) => { asked.push(s) } }
    const known = mount({ state: { ...base.state, measured: { intensityMeasure: 'median' } } }, on)
    expect(known.host.querySelector('select')).toBeNull()
    known.button('Update measures')!.click()
    mount({ state: { ...base.state, measured: null, tableIntensity: 'median' } }, on).button('Update measures')!.click()
    expect(asked).toEqual([undefined, { intensityValueName: 'default', intensityMeasure: 'median', gaussianFilter: 0, extendedMeasures: false }])
  })
  it('says that nucleus and halo outlines follow later, for a mask that has them', () => {
    const text = (alsoMasks: string[]) => mount({ state: { ...base.state, alsoMasks } }).host.textContent
    expect(text(['nuc'])).toContain('halo outlines follow')
    expect(text([])).not.toContain('halo outlines follow')
  })
  it('Update measures is there only with something to update, and not while it runs', () => {
    expect(mount({ state: { ...base.state, pending: 0 } }).button('Update measures')).toBeUndefined()
    const running = mount({ updating: true })
    expect(running.button('Update measures')).toBeUndefined()
    expect(running.host.textContent).toContain('Updating the measures')
  })
  it('Fill planes between shows only for a cell that skips a plane', () => {
    const cell = (...zs: number[]) => ({ selected: [12], cell: { cell: 12, planes: zs.map(z => ({ z, runs: [] })) } })
    let filled = 0
    mount(cell(3, 6), { onFill: () => { filled++ } }).button('Fill planes between')!.click()
    expect(filled).toBe(1)
    for (const c of [cell(3, 4, 5), cell(3), { selected: [12, 40] }]) expect(mount(c).button('Fill planes between')).toBeUndefined()
  })
  it('the brush size is there with a brush only', () => {
    const sizes: number[] = []
    const range = mount({ brush: 8 }, { 'onUpdate:brush': (v: number) => { sizes.push(v) } }).host.querySelector<HTMLInputElement>('input[type=range]')!
    range.value = '12'; range.dispatchEvent(new Event('input'))
    expect(sizes).toEqual([12])
    expect(mount({ brush: null }).host.querySelector('input[type=range]')).toBeNull()
  })
  it('Undo and Redo follow the log', () => {
    const host = mountInto({ render: () => h(VwEditBar, { pending: 2, saving: false, canUndo: true, canRedo: false, strip: 'cells', timed: true }) })
    const off = [...host.querySelectorAll('button')].filter(b => b.disabled).map(b => b.textContent!.trim())
    expect(off).toEqual(['Redo'])
    expect(host.textContent).toContain('Saved')
  })
  it('says why a mask can\'t be edited in place of the tools', () => {
    const { host, button } = mount({ blocked: 'Show a segmentation to edit it' })
    expect(host.textContent).toContain('Show a segmentation to edit it')
    expect(button('Deselect')).toBeUndefined()
  })
  it('edits from an older mask take two clicks to remove', () => {
    let gone = 0
    const { button } = mount({ state: { ...base.state, foreign: 3 } }, { onDiscard: () => { gone++ } })
    button('Remove')!.click()
    expect(gone).toBe(0)
    button('Remove')!.click()
    expect(gone).toBe(1)
  })
})
