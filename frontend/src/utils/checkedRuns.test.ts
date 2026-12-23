import { describe, it, expect } from 'vitest'
import { checkCell, checkItems, checkScopeOf, pageFullyChecked, pageRuns, type CheckableRun, type ImageChecks } from './checkedRuns'

const LABEL: Record<string, string> = {
  'cleanupImages.driftCorrect': 'Drift correction', 'cleanupImages.afCorrect': 'AF correction',
  'cleanupImages.smooth': 'Smooth', 'segment.cellposeMeasure': 'Cellpose + measure',
}
const label = (f: string) => LABEL[f] ?? f
const run = (fun: string, state: CheckableRun['state'] = 'unchecked', over: Partial<CheckableRun> = {}): CheckableRun => ({
  fun, name: fun.split('.')[1], ns: '', taskId: `t-${fun}-${over.name ?? ''}`, at: '2026-12-23T10:00:00', state,
  ...(state === 'checked' ? { by: 'Sam', checkedAt: '2026-12-23T11:00:00' } : {}), ...over })
const checks = (...runs: CheckableRun[]): ImageChecks => ({ runs, ran: runs.map(r => r.fun) })
const drift = 'cleanupImages.driftCorrect', af = 'cleanupImages.afCorrect', smooth = 'cleanupImages.smooth'

describe('checkCell', () => {
  it('names the newest unchecked result, how many more there are, and how many are checked', () => {
    // newest first, as the backend serves them
    expect(checkCell(checks(run(af), run(smooth), run(drift, 'checked')), 'cleanup', label)).toEqual({ kind: 'lines', lines: [
      { checked: false, text: 'AF correction', more: '+1 more' }, { checked: true, text: '1 checked' }] })
  })
  it('keeps a checked older step in sight when only a newer one is unchecked', () => {
    expect(checkCell(checks(run(af), run(drift, 'checked')), 'cleanup', label)).toEqual({ kind: 'lines', lines: [
      { checked: false, text: 'AF correction' }, { checked: true, text: '1 checked' }] })
  })
  it('has one line when nothing, or everything, is checked', () => {
    expect(checkCell(checks(run(drift)), 'cleanup', label)).toEqual(
      { kind: 'lines', lines: [{ checked: false, text: 'Drift correction' }] })
    expect(checkCell(checks(run(drift, 'checked')), 'cleanup', label)).toEqual(
      { kind: 'lines', lines: [{ checked: true, text: 'Drift correction' }] })
    expect(checkCell(checks(run(af, 'checked'), run(drift, 'checked')), 'cleanup', label)).toEqual(
      { kind: 'lines', lines: [{ checked: true, text: 'All 2 checked' }] })
  })
  it('a lapsed tick is something left to check', () => {
    for (const s of ['inputChanged', 'laterStopped'] as const)
      expect(checkCell(checks(run(af, s)), 'cleanup', label)).toMatchObject({ lines: [{ checked: false }] })
  })
  it('counts only the page it is on', () => {
    const c = checks(run('segment.cellposeMeasure'), run(drift, 'checked'))
    expect(pageRuns(c, 'cleanup').map(r => r.fun)).toEqual([drift])
    expect(pageFullyChecked(c, 'cleanup')).toBe(true)
    expect(pageFullyChecked(c, 'segment')).toBe(false)
  })
  it('tells a page that ran but left nothing to tick from one where nothing ran', () => {
    expect(checkCell({ runs: [], ran: [drift] }, 'cleanup', label)).toEqual({ kind: 'ran' })
    expect(checkCell({ runs: [], ran: ['segment.cellposeMeasure'] }, 'cleanup', label)).toEqual({ kind: 'none' })
    expect(checkCell(undefined, 'cleanup', label)).toEqual({ kind: 'none' })
    expect(pageFullyChecked({ runs: [], ran: [drift] }, 'cleanup')).toBe(false)
  })
})

describe('checkItems', () => {
  const when = (iso: string) => iso.slice(8, 10)
  it('says who and when, or what a click does, or why a tick lapsed', () => {
    const notes = (r: CheckableRun) => checkItems([r], label, when)[0].note
    expect(notes(run(drift, 'checked'))).toBe('Sam, 23')
    expect(notes(run(drift))).toBe('Mark checked')
    expect(notes(run(drift, 'inputChanged'))).toBe('Input changed')
    expect(notes(run(drift, 'laterStopped'))).toBe('Later run stopped')
    expect(notes(run(drift, 'checked', { active: true }))).toBe('Running')
  })
  it('names the output only where two lines share a function', () => {
    const cp = 'segment.cellposeMeasure'
    expect(checkItems([run(cp, 'unchecked', { name: 'B' }), run(cp, 'unchecked', { name: 'T' }), run('segment.ridges')], label, when)
      .map(i => i.output)).toEqual(['B', 'T', ''])
  })
})

it('only Cleanup and Segment have results to check', () => {
  expect(checkScopeOf('/cleanup')).toBe('cleanup')
  expect(checkScopeOf('/segment')).toBe('segment')
  for (const r of ['/track', '/gate', '/analysis', '/metadata']) expect(checkScopeOf(r), r).toBeNull()
})
