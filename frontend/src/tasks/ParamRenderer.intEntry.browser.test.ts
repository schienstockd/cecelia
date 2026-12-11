// RESULT-REVIEW: result-7ce5d714 — a typed int is rounded, not truncated: `2.7` is 3, not parseInt's 2.
// `1e3` already arrived as 1000 (v-model on a number input casts it); kept as a guard.
import { describe, expect, it } from 'vitest'
import { h, ref } from 'vue'
import ParamRenderer from './ParamRenderer.vue'
import { frames, mountInto } from '../test/browser/mount'
import type { ParamDef } from './types'

const count = { key: 'n', label: 'Count', type: 'int', min: 1, max: 2000, default: 10 } as ParamDef

async function typeInto(text: string): Promise<unknown> {
  const value = ref<unknown>(count.default)
  const host = mountInto({
    render: () => h(ParamRenderer, {
      param: count, modelValue: value.value, 'onUpdate:modelValue': (v: unknown) => { value.value = v },
      context: { images: [], values: {} },
    }),
  })
  await frames()
  const box = host.querySelector<HTMLInputElement>('input.slider-num')!
  box.value = text
  box.dispatchEvent(new Event('input'))
  box.dispatchEvent(new Event('change'))
  await frames()
  return value.value
}

describe('ParamRenderer — typed int', () => {
  it('reads exponent notation in full', async () => {
    expect(await typeInto('1e3')).toBe(1000)
  })
  it('rounds a fractional entry instead of truncating it', async () => {
    expect(await typeInto('2.7')).toBe(3)
  })
})
