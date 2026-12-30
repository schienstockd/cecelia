// A Find leads entry: the order and marking of its findings, a decision and its undo, a drop that needs a reason,
// and that nothing runs out of a narrow panel.
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest'
import { h } from 'vue'
import { createMemoryHistory, createRouter } from 'vue-router'
import { userEvent } from 'vitest/browser'
import { frames, mountInto } from '../../test/browser/mount'
import { leadItem, leadsMeta } from '../../test/leadsFixtures'
import { profileStorage } from '../../utils/profileStorage'
import type { LeadsMeta } from '../../utils/leadsApi'

const api = vi.hoisted(() => ({ decide: vi.fn(), open: vi.fn(), pick: vi.fn() }))
vi.mock('../../utils/leadsApi', async orig => ({ ...await orig<object>(), decideLead: api.decide, openLeadPlot: api.open }))
vi.mock('../../utils/boardNav', () => ({ pickBoardTab: api.pick }))

import LeadsEntry from './LeadsEntry.vue'
import { useLeadsStore } from '../../stores/leads'
import { useProjectStore } from '../../stores/project'

let router: ReturnType<typeof createRouter>

const onDecided = vi.fn()
async function mount(leads: LeadsMeta = leadsMeta(), width = 800) {
  router = createRouter({ history: createMemoryHistory(), routes: [{ path: '/:p(.*)*', component: { render: () => null } }] })
  const host = mountInto({ render: () => h('div', { style: `width:${width}px` },
    h(LeadsEntry, { projectUid: 'P1', entryId: 'bb-1', leads, onDecided }, { default: () => 'every check, as written' })) }, app => app.use(router))
  await frames(3)
  return host
}
const item = (host: HTMLElement, id: string) => host.querySelector<HTMLElement>(`[data-lead="${id}"]`)!
const button = (el: HTMLElement, label: string) => [...el.querySelectorAll('button')].find(b => b.textContent!.trim() === label)

beforeEach(() => { api.decide.mockReset().mockResolvedValue({ ok: true }); api.pick.mockReset().mockResolvedValue(true)
  api.open.mockReset().mockResolvedValue({ ok: true, board: 'Lead · speed', created: true }); onDecided.mockReset() })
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

  const section = (host: HTMLElement, label: string) => [...host.querySelectorAll('button')].find(b => b.textContent!.includes(label))
  it('what could not be tested is folded away, a line each, with nothing to claim', async () => {
    const host = await mount(leadsMeta({ couldNotTest: ['Do cells on the right carry more CD69?'], gapsAsked: { done: true, error: '' },
      leads: [leadItem({ fewerImages: ['low mix is on 9 of 16 images'] })] }))
    expect(item(host, 'L1').textContent).toContain('low mix is on 9 of 16 images')
    const line = () => [...host.querySelectorAll('li')].find(li => li.textContent!.includes('CD69'))!
    expect(line().checkVisibility()).toBe(false)
    await userEvent.click(section(host, 'Couldn’t test · 1')!)
    await frames(3)
    expect(line().checkVisibility()).toBe(true)
    expect(line().querySelector('button')).toBeNull()          // a question, not a finding: nothing to claim
  })
  it('says so when no missing data was reported, and when Claude could not be asked', async () => {
    const host = await mount(leadsMeta({ couldNotTest: [], gapsAsked: { done: false, error: 'You’ve hit your limit' } }))
    await userEvent.click(section(host, 'Couldn’t test')!)
    await frames(3)
    expect(host.textContent).toContain('No missing data reported')
    expect(host.textContent).toContain('Claude’s own list is missing')
  })
  it('has no such section on an entry from before it was asked', async () => {
    expect(section(await mount(), 'Couldn’t test')).toBeUndefined()
  })

  it('what the run compared is folded away, a line per pair', async () => {
    const host = await mount(leadsMeta({ leads: [], notHeld: [], lookedAt: [{ of: 'left vs right', measures: ['speed', 'area'] }] }))
    const line = () => [...host.querySelectorAll('li')].find(li => li.textContent!.includes('left vs right'))!
    expect(line().checkVisibility()).toBe(false)
    await userEvent.click(section(host, 'Looked at')!)
    await frames(3)
    expect(line().checkVisibility()).toBe(true)
    expect(line().textContent).toContain('speed, area')
  })
  it('has no such section on an entry from before it was kept', async () => {
    expect(section(await mount(), 'Looked at')).toBeUndefined()
  })

  const plot = { plot: 'track_measures' }
  const withSet = () => {
    const project = useProjectStore()
    project.sets = [{ uid: 'S1', name: 'Set 1', images: [{ uid: 'a' }, { uid: 'b', included: false }, { uid: 'c' }] }] as never
    return project
  }

  it('claims, then opens the lead’s own plot over its set, claim box due', async () => {
    const host = await mount(leadsMeta({ leads: [leadItem({ plot })] }))
    const project = withSet()
    await userEvent.click(button(item(host, 'L1'), 'Claim')!)
    await vi.waitFor(() => expect(api.pick).toHaveBeenCalledWith('P1', 'Lead · speed'))
    expect(api.decide).toHaveBeenCalledWith('P1', 'bb-1', 'L1', { value: 'claim' })
    expect(api.open).toHaveBeenCalledWith('P1', 'bb-1', 'L1')
    expect(router.currentRoute.value.path).toBe('/analysis')
    expect(useLeadsStore().claiming).toEqual({ entryId: 'bb-1', leadId: 'L1' })
    await vi.waitFor(() => expect(project.getImageSelection('analysis', 'S1')).toEqual(['a', 'c']))
  })

  it('has a way back to the plot of one already marked, and to its claim', async () => {
    const claim = { entryId: 'bb-9', title: 'Mine' }
    const host = await mount(leadsMeta({ leads: [leadItem({ plot, claim, decision: { value: 'claim' } }), leadItem({ id: 'L2', decision: { value: 'claim' } })] }))
    withSet()
    expect(button(item(host, 'L2'), 'Open plot')).toBeUndefined()          // it has none
    expect(item(host, 'L2').querySelector('.le-claim')).toBeNull()
    expect(item(host, 'L2').textContent).toContain('To claim')
    expect(item(host, 'L1').textContent).toContain('Claimed')
    await userEvent.click(button(item(host, 'L1'), 'Open plot')!)
    await vi.waitFor(() => expect(router.currentRoute.value.path).toBe('/analysis'))
    expect(api.decide).not.toHaveBeenCalled()
    await userEvent.click(button(item(host, 'L1'), 'Your claim: Mine')!)
    await vi.waitFor(() => expect(router.currentRoute.value.fullPath).toBe('/blackboard?entry=bb-9'))
  })

  it('stays here when the decision is not saved or the plot does not open', async () => {
    const host = await mount(leadsMeta({ leads: [leadItem({ plot })] }))
    withSet()
    api.decide.mockRejectedValueOnce(new Error('offline'))
    await userEvent.click(button(item(host, 'L1'), 'Claim')!)
    await frames()
    expect(api.open).not.toHaveBeenCalled()
    api.open.mockRejectedValue(new Error('gone'))
    await userEvent.click(button(item(host, 'L1'), 'Claim')!)
    await vi.waitFor(() => expect(api.open).toHaveBeenCalled())
    await frames()
    expect(router.currentRoute.value.path).not.toBe('/analysis')
    expect(useLeadsStore().claiming).toBeNull()
  })

  it('claims at once, with no plot to open', async () => {
    const host = await mount()
    await userEvent.click(button(item(host, 'L1'), 'Claim')!)
    expect(api.decide).toHaveBeenCalledWith('P1', 'bb-1', 'L1', { value: 'claim' })
    await vi.waitFor(() => expect(onDecided).toHaveBeenCalledTimes(1))
    expect(api.open).not.toHaveBeenCalled()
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
    const claim = { entryId: 'bb-9', title: 'Type 2 cells are faster than type 1 cells wherever they are in the tissue' }
    const meta = leadsMeta()
    const host = await mount({ ...meta, leads: [...meta.leads, leadItem({ id: 'L3', plot, claim, decision: { value: 'claim' } })] }, 320)
    await userEvent.click(button(item(host, 'L1'), 'Drop')!)
    await frames()
    const right = host.firstElementChild!.getBoundingClientRect().right
    const out = [...host.querySelectorAll<HTMLElement>('button, input, h4, .le-plot, .le-notes > *')].filter(e => e.getBoundingClientRect().right > right + 1)
    expect(out.map(e => e.outerHTML.slice(0, 80))).toEqual([])
  })

  it('group names under the small plot stay apart, and the measure’s name fits beside it', async () => {
    const cases = [{ sides: ['slow', 'long migrating'] as [string, string], measureLabel: 'ellipticity prolate (track mean)' }, { sides: ['Meandering', 'Directed'] as [string, string] },
                   { sides: ['Population 2', 'Population 1'] as [string, string] }]
    for (const c of cases) {
      const host = await mount(leadsMeta({ leads: [leadItem(c)] }), 420)
      const box = (e: Element) => e.getBoundingClientRect(), plot = box(host.querySelector('.le-plot')!)
      const [a, b] = [...host.querySelectorAll('.le-plot [aria-label="x-axis tick label"] text')].map(box)
      expect(a.right, c.sides.join()).toBeLessThan(b.left)
      const title = box(host.querySelector('.le-plot [aria-label="y-axis label"] text')!)
      expect([title.top >= plot.top, title.bottom <= plot.bottom, title.left >= plot.left - 1]).toEqual([true, true, true])
    }
  })
})
