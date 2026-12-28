// A Find leads entry: the order and marking of its findings, a decision and its undo, a drop that needs a reason,
// and that nothing runs out of a narrow panel.
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest'
import { h } from 'vue'
import { userEvent } from 'vitest/browser'
import { frames, mountInto } from '../../test/browser/mount'
import { leadItem, leadsMeta } from '../../test/leadsFixtures'
import { profileStorage } from '../../utils/profileStorage'
import type { LeadsMeta } from '../../utils/leadsApi'

const api = vi.hoisted(() => ({ decide: vi.fn() }))
vi.mock('../../utils/leadsApi', async orig => ({ ...await orig<object>(), decideLead: api.decide }))

import LeadsEntry from './LeadsEntry.vue'

const onDecided = vi.fn()
async function mount(leads: LeadsMeta = leadsMeta(), width = 800) {
  const host = mountInto({ render: () => h('div', { style: `width:${width}px` },
    h(LeadsEntry, { projectUid: 'P1', entryId: 'bb-1', leads, onDecided }, { default: () => 'every check, as written' })) })
  await frames(3)
  return host
}
const item = (host: HTMLElement, id: string) => host.querySelector<HTMLElement>(`[data-lead="${id}"]`)!
const button = (el: HTMLElement, label: string) => [...el.querySelectorAll('button')].find(b => b.textContent!.trim() === label)

beforeEach(() => { api.decide.mockReset().mockResolvedValue({ ok: true }); onDecided.mockReset() })
afterEach(() => { profileStorage.removeItem('cc.blackboard.leadsFilter'); profileStorage.removeItem('cc.blackboard.leadsSection') })

describe('Find leads entry', () => {
  it('leads first, maybes marked as possible chance, and what failed folded away', async () => {
    const host = await mount()
    expect([...host.querySelectorAll('h3')].map(e => e.textContent)).toEqual(['Leads', 'Maybes: could be chance'])
    expect(item(host, 'L1').textContent).toContain('adjusted p = 0.0024')
    // its own animals, not all 8 of the set: the comparison left some out
    expect(item(host, 'L1').textContent).toContain('Found and checked on the same 3 mice')
    expect(item(host, 'L2').textContent).toContain('Only one panel here')
    expect(item(host, 'L2').textContent).toContain('No plot to open: The two populations share tracks')
    expect(item(host, 'L1').querySelectorAll('circle').length).toBe(6)
    const failed = () => host.querySelector('.le-failed')!
    expect(failed().checkVisibility()).toBe(false)
    await userEvent.click([...host.querySelectorAll('button')].find(b => b.textContent!.includes('Did not hold up'))!)
    await frames(3)
    expect(failed().checkVisibility()).toBe(true)
    expect(failed().textContent).toContain('only near the edge')
  })

  it('claims at once', async () => {
    const host = await mount()
    await userEvent.click(button(item(host, 'L1'), 'Claim')!)
    expect(api.decide).toHaveBeenCalledWith('P1', 'bb-1', 'L1', { value: 'claim' })
    await vi.waitFor(() => expect(onDecided).toHaveBeenCalledTimes(1))
  })

  it('drops only with a reason, and sends the note', async () => {
    const host = await mount()
    const l1 = item(host, 'L1')
    await userEvent.click(button(l1, 'Drop')!)
    await frames()
    expect(button(l1, 'Drop')!.disabled).toBe(true)
    await userEvent.type(l1.querySelector('input')!, 'dim movies{Enter}')
    expect(api.decide).not.toHaveBeenCalled()
    await userEvent.click(button(l1, 'Artefact')!)
    await userEvent.click(button(l1, 'Drop')!)
    expect(api.decide).toHaveBeenCalledWith('P1', 'bb-1', 'L1', { value: 'dropped', reason: 'artefact', note: 'dim movies' })
  })

  it('shows a decision with its reason, and undoes it', async () => {
    const host = await mount(leadsMeta({ leads: [leadItem({ decision: { value: 'dropped', reason: 'known', note: 'seen before' } })] }))
    const l1 = item(host, 'L1')
    expect(l1.textContent).toContain('Already known')
    expect(l1.textContent).toContain('seen before')
    expect(button(l1, 'Claim')).toBeUndefined()
    await userEvent.click(button(l1, 'Undo')!)
    expect(api.decide).toHaveBeenCalledWith('P1', 'bb-1', 'L1', { value: 'open' })
  })

  it('keeps an undecided item undecided when the save fails', async () => {
    api.decide.mockRejectedValue(new Error('offline'))
    const host = await mount()
    await userEvent.click(button(item(host, 'L1'), 'Claim')!)
    await frames()
    expect(onDecided).not.toHaveBeenCalled()
    expect(button(item(host, 'L1'), 'Claim')!.disabled).toBe(false)
  })

  it('says when nothing held up, and when nobody took a second look', async () => {
    expect((await mount(leadsMeta({ leads: [] }))).textContent).toContain('Nothing held up')
    expect((await mount(leadsMeta({ secondLook: { done: false, error: 'limit' } }))).textContent).toContain('No second look')
  })

  it('fits a 320 px panel, also while dropping', async () => {
    const host = await mount(leadsMeta(), 320)
    await userEvent.click(button(item(host, 'L1'), 'Drop')!)
    await frames()
    const right = host.firstElementChild!.getBoundingClientRect().right
    const out = [...host.querySelectorAll<HTMLElement>('button, input, h4, .le-plot, .le-notes > *')].filter(e => e.getBoundingClientRect().right > right + 1)
    expect(out.map(e => e.outerHTML.slice(0, 80))).toEqual([])
  })
})
