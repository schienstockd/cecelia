import { describe, expect, it } from 'vitest'
import { validateScratchPlot } from '../plots/scratchPlot'
import { leadItem, leadsMeta, leadsStatus, runningLeads } from '../test/leadsFixtures'
import { parseLeadsCounts, parseLeadsMeta, type LeadsBlock } from './leadsApi'
import {
  leadNumbers, leadPlotSpec, leadsCountText, leadsFilterOptions, leadsFix, leadsGroupText, leadsLastProblem, leadsRunLine,
  leadsSections, leadsStartedMs, leadsSteps, leadsToast, leadsView, noPlotText, plotLeadCount, plotLeadText, pText,
} from './leads'

describe('Find leads popover state', () => {
  it('tells a run here from one on another set, and both from blocked and ready', () => {
    expect(leadsView(leadsStatus({ running: runningLeads() }), 'S1')).toBe('running')
    expect(leadsView(leadsStatus({ running: runningLeads({ setUid: 'S2' }) }), 'S1')).toBe('elsewhere')
    expect(leadsView(leadsStatus({ canStart: false, reason: 'busy' }), 'S1')).toBe('blocked')
    expect(leadsView(leadsStatus(), 'S1')).toBe('ready')
  })

  it('names a fix for every block the user can meet', () => {
    const blocks: LeadsBlock[] = ['aiOff', 'noAgent', 'noImages', 'noDesign', 'notConfirmed', 'noReplicate', 'tooFewReplicates', 'busy']
    for (const b of blocks) expect(leadsFix(b)?.label, b).toBeTruthy()
    expect(leadsFix('notConfirmed')?.action).toBe('design')
    expect(leadsFix('busy')?.action).toBe('kiwi')
    expect(leadsFix(null)).toBeNull()
  })

  it('has one step under way at every stage', () => {
    expect(leadsSteps('finding').map(s => s.state)).toEqual(['now', 'todo', 'todo', 'todo'])
    expect(leadsSteps('judging').map(s => s.state)).toEqual(['done', 'now', 'todo', 'todo'])
    expect(leadsSteps('checking').map(s => s.state)).toEqual(['done', 'now', 'todo', 'todo'])
    expect(leadsSteps('asking').map(s => s.state)).toEqual(['done', 'done', 'now', 'todo'])
    expect(leadsSteps('writing').map(s => s.state)).toEqual(['done', 'done', 'done', 'now'])
  })

  it('writes counts and groups in words', () => {
    expect(leadsCountText(1, 4)).toBe('1 lead, 4 maybes')
    expect(leadsCountText(0, 1)).toBe('1 maybe')
    expect(leadsCountText(0, 0)).toBe('No leads')
    expect(leadsGroupText(leadsStatus())).toBe('Panel: A (5), B (3)')
    expect(leadsGroupText(leadsStatus({ group: { attrs: [], name: '', values: [] } }))).toBe('')
  })

  it('says how the last run went only when it brought no entry', () => {
    const last = (state: 'done' | 'failed' | 'stopped' | 'interrupted') => leadsLastProblem(leadsStatus({
      lastRun: { runId: 'r', state, startedAt: '', endedAt: null, count: 3, entryId: null, error: state === 'failed' ? 'Usage limit' : '' } }))
    expect(last('done')).toBeNull()
    expect(last('failed')).toMatchObject({ severity: 'fail', detail: 'Usage limit' })
    expect(last('interrupted')?.severity).toBe('warn')
    expect(last('stopped')?.severity).toBeUndefined()
  })

  it('has a toast for a run that ended by itself, none for one the user stopped', () => {
    const e = { setName: 'Set 1', error: '', counts: { leads: 2, maybes: 0 } }
    expect(leadsToast({ ...e, state: 'done' })?.summary).toBe('Find leads: 2 leads · Set 1')
    expect(leadsToast({ ...e, state: 'failed', error: 'Usage limit' })?.detail).toContain('Usage limit')
    expect(leadsToast({ ...e, state: 'stopped' })).toBeNull()
  })

  it('counts elapsed time from the server’s seconds, not its clock', () => {
    expect(leadsStartedMs(runningLeads({ seconds: 60, startedAt: '1999-01-01T00:00:00' }), 100_000)).toBe(40_000)
  })
})

describe('Find leads entry', () => {
  const items = [leadItem({ id: 'L1', verdict: 'maybe' }), leadItem({ id: 'L2' }), leadItem({ id: 'L3', decision: { value: 'dropped', reason: 'known' } })]

  it('puts leads before maybes and leaves an empty kind out', () => {
    expect(leadsSections(items, 'all').map(s => [s.verdict, s.items.map(x => x.id)])).toEqual([['lead', ['L2', 'L3']], ['maybe', ['L1']]])
    expect(leadsSections(items, 'dropped').map(s => s.verdict)).toEqual(['lead'])
    expect(leadsSections(items, 'claim')).toEqual([])
    expect(leadsFilterOptions(items).map(o => o.badge)).toEqual([3, 2, 0, 1])
  })

  it('writes p without claiming more than it says', () => {
    expect(pText(0.0024)).toBe('p = 0.0024')
    expect(pText(0.0000004)).toBe('p < 0.001')
    expect(pText(0.998)).toBe('p = 1')
    expect(pText(null)).toBe('p not computed')
  })

  it('counts replicates on their group’s side when the two sides are different animals', () => {
    const r = { many: 'mice' }
    expect(leadNumbers(leadItem(), r)).toEqual({ percent: '4.9 % higher', agree: '3 of 3 mice agree', p: 'adjusted p = 0.0024' })
    expect(leadNumbers(leadItem({ pairing: 'unpaired' }), r).agree).toBe('3 of 3 mice on their group’s side')
    expect(leadNumbers(leadItem({ percent: null, pAdjusted: null }), r)).toMatchObject({ percent: '', p: '' })
  })

  it('says why there is no plot, once', () => {
    expect(noPlotText(leadItem({ plotReason: 'No plot shows area yet' }))).toBe('No plot shows area yet')
    expect(noPlotText(leadItem({ plotReason: 'The two share tracks' }))).toBe('No plot to open: The two share tracks')
    expect(noPlotText(leadItem())).toBe('')
  })

  it('says beside a claim what the plot was opened for, a maybe as a maybe', () => {
    const l = { entryId: 'e', leadId: 'L1', verdict: 'maybe' as const, sentence: 'A is faster than B.', leads: 1, maybes: 4, count: 69, measure: 'live.cell.speed', populations: ['T/a', 'T/b'], groupAttrs: [], attrs: ['Mouse'] }
    expect(plotLeadText(l)).toBe('From a maybe: A is faster than B.')
    expect(plotLeadCount(l)).toBe('1 lead, 4 maybes from 69 comparisons and checks')
  })

  it('says how many comparisons the set has had in all', () => {
    expect(leadsRunLine(leadsMeta())).toBe('37 comparisons and checks (69 over 3 runs on this set) · sonnet · 3 min')
    expect(leadsRunLine(leadsMeta({ runs: 1, countRun: 1, seconds: 5 }))).toBe('1 comparison or check · sonnet · 1 min')
  })

  it('plots one dot per replicate and side, joined only when paired, without those left out', () => {
    const paired = leadPlotSpec(leadItem({ replicatesLeftOut: ['m3'] }))
    expect(validateScratchPlot(paired)).toEqual([])
    expect(paired.data).toHaveLength(4)
    expect(paired.marks.map(m => m.mark)).toEqual(['line', 'dot'])
    expect(leadPlotSpec(leadItem({ pairing: 'unpaired' })).marks.map(m => m.mark)).toEqual(['dot'])
  })

  it('breaks long names onto a second line, with the room for it, and keeps two alike ones apart', () => {
    const spec = leadPlotSpec(leadItem({ sides: ['slow', 'long migrating'], measureLabel: 'ellipticity prolate (track mean)' }))
    expect(spec.x).toMatchObject({ domain: ['slow', 'long\nmigrating'] })
    expect(spec.y).toMatchObject({ label: 'ellipticity prolate\n(track mean)' })
    const short = leadPlotSpec(leadItem())
    expect([Number(spec.marginBottom) > Number(short.marginBottom), Number(spec.marginLeft) > Number(short.marginLeft)]).toEqual([true, true])
    const alike: [string, string] = ['CD4_naive_Aa_tracked', 'CD4_naive_Bb_tracked']
    expect(leadPlotSpec(leadItem({ sides: alike })).x).toMatchObject({ domain: alike })
  })
})

describe('the leads meta of an entry', () => {
  it('is taken only when it has the lists the view reads', () => {
    expect(parseLeadsMeta(leadsMeta())?.leads).toHaveLength(2)
    expect(parseLeadsMeta({ leads: 1, maybes: 0 })).toBeUndefined()
    expect(parseLeadsMeta(null)).toBeUndefined()
    expect(parseLeadsCounts({ leads: 1, maybes: 0, undecided: 1 })?.leads).toBe(1)
    expect(parseLeadsCounts(leadsMeta())).toBeUndefined()
  })
})
