// The section verdict control (SectionVerdict.vue): a draft verdict and its note outlive a reload that hands
// the same outcome as a new object (the Workbench and the Blackboard reload on every tick), and clear
// when the outcome itself changes.
import { describe, expect, it } from 'vitest'
import { defineComponent, h, shallowRef } from 'vue'
import SectionVerdict from './SectionVerdict.vue'
import type { SectionOutcome } from '../../utils/blackboardApi'
import { frames, mountInto } from '../../test/browser/mount'

const PROPOSAL: SectionOutcome = { verdict: 'good', note: '', at: '2026-12-19T05:01:00Z', by: { profile: 'default', via: 'claude' } }

describe('Section verdict', () => {
  it('keeps a half-typed note across a reload of the same outcome, and clears it when the outcome changes', async () => {
    const outcome = shallowRef<SectionOutcome>({ ...PROPOSAL })
    const host = mountInto(defineComponent({ setup: () => () => h(SectionVerdict, { outcome: outcome.value }) }))
    await frames(2)
    host.querySelector<HTMLElement>('.sv-bad')!.click()
    await frames(2)
    const note = () => host.querySelector<HTMLInputElement>('.sv-note-input')
    note()!.value = 'too snug'
    note()!.dispatchEvent(new Event('input'))
    outcome.value = { ...PROPOSAL, by: { profile: 'default', via: 'claude' } }           // a reload: equal, not the same object
    await frames(2)
    expect(note()?.value).toBe('too snug')
    outcome.value = { ...PROPOSAL, verdict: 'unsure' }                  // marked elsewhere: the draft goes
    await frames(2)
    expect(note()).toBeNull()
  })
})
