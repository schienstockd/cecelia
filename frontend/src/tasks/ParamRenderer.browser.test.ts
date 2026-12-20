// A collapsible section whose every entry is ruled out by `showIf` is not drawn at all — the neighbour
// graph's "Advanced" (only `perTimepoint`) under Fixed windows used to sit there as an empty heading.
// Real DOM, the real task spec.
import { describe, expect, it } from 'vitest'
import { h, ref } from 'vue'
import ParamRenderer from './ParamRenderer.vue'
import { frames, mountInto } from '../test/browser/mount'
import type { ParamDef, TaskDef } from './types'
import cellNeighbours from '../../../app/src/tasks/spatialAnalysis/cellNeighbours.json'

const advanced = (cellNeighbours as unknown as TaskDef).params.find(p => p.key === 'advanced') as ParamDef

async function render(param: ParamDef, values: Record<string, unknown>) {
  const host = mountInto({
    render: () => h(ParamRenderer, { param, modelValue: undefined, context: { images: [], values } }),
  })
  await frames()
  return host
}

describe('ParamRenderer — empty sections', () => {
  it('draws no Advanced heading under Fixed windows', async () => {
    const host = await render(advanced, { neighbourMethod: 'windows' })
    expect(host.querySelector('.section-toggle')).toBeNull()
  })

  it('draws it for Delaunay, where Per timepoint applies', async () => {
    const host = await render(advanced, { neighbourMethod: 'delaunay' })
    expect(host.querySelector('.section-toggle')?.textContent?.trim()).toBe('Advanced')
  })

  it('a section inside a group entry follows that entry’s own values', async () => {
    const group = {
      key: 'passes', label: 'Passes', type: 'group', params: [
        { key: 'mode', label: 'Mode', type: 'select', default: 'a',
          options: [{ value: 'a', label: 'A' }, { value: 'b', label: 'B' }] },
        { key: 'adv', label: 'More', type: 'section', params: [
          { key: 'k', label: 'K', type: 'int', default: 1, showIf: { mode: 'b' } },
        ] },
      ],
    } as unknown as ParamDef
    const host = mountInto({
      render: () => h(ParamRenderer, {
        param: group, modelValue: { 0: { mode: 'a' }, 1: { mode: 'b' } },
        context: { images: [], values: {} },
      }),
    })
    await frames()
    expect(host.querySelectorAll('.group-section-toggle').length).toBe(1)
  })
})

// Every int/float has a number box, not just µm ones — a 0.05-step slider can't land on 0.32. A plain
// number's spec range is a bound (`_validate_range`), so a typed value outside it is clamped; a length
// keeps a typed value past its slider span.
describe('ParamRenderer — number box', () => {
  async function typeInto(param: ParamDef, text: string) {
    const value = ref<unknown>(param.default)
    const host = mountInto({
      render: () => h(ParamRenderer, {
        param, modelValue: value.value, 'onUpdate:modelValue': (v: unknown) => { value.value = v },
        context: { images: [], values: {} },
      }),
    })
    await frames()
    const box = host.querySelector<HTMLInputElement>('input.slider-num')
    expect(box).not.toBeNull()
    box!.value = text
    box!.dispatchEvent(new Event('input'))
    box!.dispatchEvent(new Event('change'))
    await frames()
    return { value: () => value.value, box: box! }
  }
  const threshold = { key: 'probThreshold', label: 'Seed / growth threshold', type: 'float',
                      min: 0.05, max: 0.95, step: 0.05, default: 0.3 } as ParamDef
  const iters = { key: 'iters', label: 'Iterations', type: 'int', min: 1, max: 10, default: 3 } as ParamDef

  it('takes an off-step value for a unitless float', async () => {
    const r = await typeInto(threshold, '0.32')
    expect(r.value()).toBe(0.32)
  })
  it('clamps a unitless value into its spec range and shows the clamped value', async () => {
    const r = await typeInto(threshold, '1.5')
    expect(r.value()).toBe(0.95)
    expect(r.box.value).toBe('0.95')
  })
  it('gives an int a box too', async () => {
    const r = await typeInto(iters, '7')
    expect(r.value()).toBe(7)
  })
  it('keeps a length typed past its slider span', async () => {
    const r = await typeInto({ ...threshold, key: 'w', unit: 'um', min: 5, max: 50, step: 1, default: 10 } as ParamDef, '80')
    expect(r.value()).toBe(80)
  })
})
