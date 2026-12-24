// The Edit panel at the rail's narrow width: nothing runs past its edge, and each button does its one thing.
import { describe, expect, it } from 'vitest'
import { h } from 'vue'
import VwEditBar from './VwEditBar.vue'
import VwEditPanel from './VwEditPanel.vue'
import { mountInto } from '../../test/browser/mount'

const RAIL_PX = 220
const base = {
  valueName: 'a_rather_long_segmentation_name', keepNeighbours: true, blocked: '',
  state: { valueName: 'x', seq: 3, pending: 2, undo: 'draw', redo: null, foreign: 0, blocked: null },
  selected: [12, 40], cell: null, stack: true, note: null,
}
function mount(over: object = {}, on: object = {}) {
  const host = mountInto({ render: () => h('div', { style: `width:${RAIL_PX}px` }, [h(VwEditPanel, { ...base, ...over, ...on } as never)]) })
  const button = (name: string) => [...host.querySelectorAll('button')].find(b =>
    (b.getAttribute('aria-label') ?? b.textContent ?? '').trim().startsWith(name))
  return { host, button }
}

describe('VwEditPanel', () => {
  it('fits a narrow rail', () => {
    const { host } = mount()
    const edge = host.firstElementChild!.getBoundingClientRect().right
    const past = [...host.querySelectorAll('button, span, label')].filter(e => e.getBoundingClientRect().right > edge + 0.5)
    expect(past.map(e => e.outerHTML.slice(0, 80))).toEqual([])
  })
  it('Merge shows for several cells only', () => {
    let merged = 0
    mount({}, { onMerge: () => { merged++ } }).button('Merge')!.click()
    expect(merged).toBe(1)
    expect(mount({ selected: [12] }).button('Merge')).toBeUndefined()
  })
  it('Undo and Redo follow the log', () => {
    const host = mountInto({ render: () => h(VwEditBar, { pending: 2, saving: false, canUndo: true, canRedo: false }) })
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
