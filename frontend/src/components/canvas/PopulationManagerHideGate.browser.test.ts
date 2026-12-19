// Populations ⋯ → Hide gate / Show gate: the gate OUTLINE is its own switch, apart from the colour eye.
// Turning the eye back on used to be the only lever and coloured the population too, so the manager
// must ask the host to hide the outline without touching the highlight, mark the row, and offer
// Show gate to undo it. The filter itself is utils/hiddenGates.test.ts; GateMontage's browser test
// pins that a hidden outline is not painted.
import { describe, expect, it } from 'vitest'
import { defineComponent, h, ref } from 'vue'
import { userEvent } from 'vitest/browser'
import PopulationManager from './PopulationManager.vue'
import { provideGatingStore, type PopNode } from '../../stores/gating'
import { frames, mountInto } from '../../test/browser/mount'

const gate = { kind: 'rectangle', x_channel: 'a', y_channel: 'b', x_min: 0, x_max: 1, y_min: 0, y_max: 1 } as never
const node = (name: string, withGate = true): PopNode =>
  ({ name, colour: '#888', show: true, uid: name, children: [], ...(withGate ? { gate } : {}) })

function mount() {
  const hidden = ref<string[]>([])
  const highlighted = ref<string[]>(['/A'])
  const calls: [string[], boolean][] = []
  const toggled: string[] = []
  const host = mountInto(defineComponent({
    setup() {
      const g = provideGatingStore('flow' as never)
      g.tree = { value_name: 'default', pop_type: 'flow',
                 populations: [node('A'), node('B'), { ...node('F', false), filter: { measure: 'm', op: '>', value: 1 } as never }] }
      return () => h(PopulationManager, { selected: '', highlighted: highlighted.value, scope: 'global', lineWidth: 1,
        gateLabels: true, axisFromZero: true, docked: true, popType: 'flow', hiddenGates: hidden.value,
        onSetGatesHidden: (paths: string[], on: boolean) => {
          calls.push([paths, on])
          hidden.value = on ? [...hidden.value, ...paths] : hidden.value.filter(p => !paths.includes(p))
        },
        onToggleHighlight: (p: string) => toggled.push(p) })
    },
  }))
  return { host, hidden, calls, toggled }
}

const row = (host: HTMLElement, name: string) => [...host.querySelectorAll<HTMLElement>('.pm-row:not(.pm-allrow)')]
  .find(r => r.querySelector('.pm-name')?.textContent === name)!
const menuItem = (label: RegExp) =>
  [...document.querySelectorAll<HTMLElement>('.pm-actions .cc-actions-item')].find(b => label.test(b.textContent ?? ''))
async function openMenu(host: HTMLElement, name: string) {
  await userEvent.click(row(host, name).querySelector<HTMLElement>('.pm-actions-btn')!)
  await frames()
}

describe('PopulationManager Hide gate', () => {
  it('hides the outline from the ⋯ menu, marks the row, and never touches the colour eye', async () => {
    const { host, calls, toggled } = mount()
    await frames()
    expect(row(host, 'A').querySelector('.pm-gate-hidden')).toBeNull()
    await openMenu(host, 'A')
    await userEvent.click(menuItem(/Hide gate/)!)
    await frames()
    expect(calls).toEqual([[['/A'], true]])
    expect(row(host, 'A').querySelector('.pm-gate-hidden')).toBeTruthy()
    expect(row(host, 'B').querySelector('.pm-gate-hidden')).toBeNull()
    expect(toggled).toEqual([])                                  // colour highlight untouched
    // and back: the same item now reads Show gate
    await openMenu(host, 'A')
    expect(menuItem(/Hide gate/)).toBeUndefined()
    await userEvent.click(menuItem(/Show gate/)!)
    await frames()
    expect(calls[1]).toEqual([['/A'], false])
    expect(row(host, 'A').querySelector('.pm-gate-hidden')).toBeNull()
    expect(toggled).toEqual([])
  })

  it('offers nothing on a population with no gate', async () => {
    const { host } = mount()
    await frames()
    await openMenu(host, 'F')
    expect(menuItem(/(Hide|Show) gate/)).toBeUndefined()
  })
})
