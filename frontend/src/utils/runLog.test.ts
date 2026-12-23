import { describe, it, expect } from 'vitest'
import {
  handCheckRuns,
  runStatus, lastRun, lastSuccessfulRun, funsRun, funsRunAcross, wasProcessedWith,
  funCategory, funModuleLabel, type RunLogEntry,
} from './runLog'

const e = (fun: string, at: string, status?: string): RunLogEntry => ({ fun, at, status })

// oldest→newest, like the backend ships it
const log: RunLogEntry[] = [
  e('importImages.omezarr',        '2026-07-10T09:00:00'),
  e('cleanupImages.smooth', '2026-07-11T10:00:00'),
  e('segment.cellpose',            '2026-07-12T11:00:00', 'failed'),
]

describe('runStatus', () => {
  it('defaults a missing/empty status to done (legacy entries)', () => {
    expect(runStatus(e('a', 'x'))).toBe('done')
    expect(runStatus(e('a', 'x', ''))).toBe('done')
    expect(runStatus(e('a', 'x', 'failed'))).toBe('failed')
  })
})

describe('lastRun', () => {
  it('returns the newest (last) entry', () => {
    expect(lastRun(log)?.fun).toBe('segment.cellpose')
  })
  it('handles empty/nullish', () => {
    expect(lastRun([])).toBeUndefined()
    expect(lastRun(undefined)).toBeUndefined()
    expect(lastRun(null)).toBeUndefined()
  })
})

describe('lastSuccessfulRun', () => {
  it('skips a failed newest run and returns the last non-failed one', () => {
    // newest entry (segment.cellpose) failed → falls back to cleanupImages.smooth
    expect(lastSuccessfulRun(log)?.fun).toBe('cleanupImages.smooth')
  })
  it('returns the newest when it succeeded', () => {
    const l2: RunLogEntry[] = [e('importImages.omezarr', '2026-07-10T09:00:00'),
                               e('cleanupImages.smooth', '2026-07-11T10:00:00')]
    expect(lastSuccessfulRun(l2)?.fun).toBe('cleanupImages.smooth')
  })
  it('undefined when nothing succeeded / empty', () => {
    expect(lastSuccessfulRun([e('segment.cellpose', 'x', 'failed')])).toBeUndefined()
    expect(lastSuccessfulRun([])).toBeUndefined()
    expect(lastSuccessfulRun(undefined)).toBeUndefined()
  })
})

describe('funsRun', () => {
  it('collects funs, dropping failed runs by default', () => {
    expect([...funsRun(log)].sort()).toEqual(['cleanupImages.smooth', 'importImages.omezarr'])
  })
  it('includes failed runs when succeededOnly=false', () => {
    expect(funsRun(log, false).has('segment.cellpose')).toBe(true)
  })
  it('is empty for no log', () => {
    expect(funsRun(undefined).size).toBe(0)
  })
})

describe('funsRunAcross', () => {
  it('unions across images and sorts', () => {
    const other: RunLogEntry[] = [e('tracking.bayesian_tracking', '2026-07-13T09:00:00')]
    expect(funsRunAcross([log, other, undefined])).toEqual([
      'cleanupImages.smooth', 'importImages.omezarr', 'tracking.bayesian_tracking',
    ])
  })
})

describe('wasProcessedWith', () => {
  it('ever: matches any non-failed run', () => {
    expect(wasProcessedWith(log, 'cleanupImages.smooth', 'ever')).toBe(true)
    expect(wasProcessedWith(log, 'importImages.omezarr', 'ever')).toBe(true)
  })
  it('ever: a failed-only run does not count as processed (by default)', () => {
    expect(wasProcessedWith(log, 'segment.cellpose', 'ever')).toBe(false)
    expect(wasProcessedWith(log, 'segment.cellpose', 'ever', false)).toBe(true)
  })
  it('last: only matches when the newest run is that fun', () => {
    // newest run here is segment.cellpose, but it failed → not "processed" by default
    expect(wasProcessedWith(log, 'segment.cellpose', 'last')).toBe(false)
    expect(wasProcessedWith(log, 'segment.cellpose', 'last', false)).toBe(true)
    expect(wasProcessedWith(log, 'cleanupImages.smooth', 'last')).toBe(false)
  })
  it('last: matches a successful newest run', () => {
    const l2: RunLogEntry[] = [e('importImages.omezarr', '2026-07-10T09:00:00'),
                               e('cleanupImages.smooth', '2026-07-11T10:00:00')]
    expect(wasProcessedWith(l2, 'cleanupImages.smooth', 'last')).toBe(true)
    expect(wasProcessedWith(l2, 'importImages.omezarr', 'last')).toBe(false)
  })
  it('empty fun or empty log never matches', () => {
    expect(wasProcessedWith(log, '', 'ever')).toBe(false)
    expect(wasProcessedWith(undefined, 'segment.cellpose', 'ever')).toBe(false)
  })
})

describe('a skipped entry is not a run', () => {
  // `skip_run_log!`: the run was asked for on this (excluded) image and never dispatched.
  const withSkip: RunLogEntry[] = [...log.slice(0, 2), e('segment.cellpose', '2026-07-12T11:00:00', 'skipped')]
  it('is passed over by lastRun / lastSuccessfulRun', () => {
    expect(lastRun(withSkip)?.fun).toBe('cleanupImages.smooth')
    expect(lastSuccessfulRun(withSkip)?.fun).toBe('cleanupImages.smooth')
    expect(lastRun([e('a', 'x', 'skipped')])).toBeUndefined()
  })
  it('does not count as processed, even with succeededOnly=false', () => {
    expect(funsRun(withSkip, false).has('segment.cellpose')).toBe(false)
    expect(wasProcessedWith(withSkip, 'segment.cellpose', 'ever', false)).toBe(false)
    expect(wasProcessedWith(withSkip, 'cleanupImages.smooth', 'last')).toBe(true)
  })
})

describe('funCategory / funModuleLabel', () => {
  it('splits the category off the fun_name', () => {
    expect(funCategory('cleanupImages.smooth')).toBe('cleanupImages')
    expect(funCategory('segment.cellpose')).toBe('segment')
    expect(funCategory('')).toBe('')
  })
  it('names the sidebar page, not the internal module key', () => {
    expect(funModuleLabel('cleanupImages.smooth')).toBe('Cleanup')
    expect(funModuleLabel('importImages.omezarr')).toBe('Manage images')
    expect(funModuleLabel('segment.cellpose')).toBe('Segment')
    expect(funModuleLabel('clustPops.cluster')).toBe('Cluster cells')
    expect(funModuleLabel('opticalFlow.trainSupportDenoise')).toBe('Model training')
  })
  it('names a custom module as its custom page does', () => {
    expect(funModuleLabel('myLabTools.thing')).toBe('My Lab Tools')
    expect(funModuleLabel('myImages.thing')).toBe('My Images')
    expect(funModuleLabel('')).toBe('')
  })
})

describe('handCheckRuns', () => {
  const log: RunLogEntry[] = [
    { fun: 'tracking.bayesian_tracking', at: '1', status: 'done', taskId: 'a', valueName: 'A' },
    { fun: 'tracking.bayesian_tracking', at: '2', taskId: 'b', valueName: 'B' },           // legacy: no status = done
    { fun: 'tracking.bayesian_tracking', at: '3', status: 'done', taskId: 'c', valueName: 'A' },
    { fun: 'tracking.bayesian_tracking', at: '4', status: 'failed', taskId: 'd', valueName: 'B' },
    { fun: 'segment.cellpose', at: '5', status: 'done', taskId: 'e', valueName: 'A' },
  ]
  it('offers the newest done run of each output, newest first', () => {
    expect(handCheckRuns(log, 'tracking.bayesian_tracking').map(e => e.taskId)).toEqual(['c', 'b'])
  })
  it('keys an output by outputValueName when the run wrote a new one', () => {
    const l: RunLogEntry[] = [{ fun: 'f', at: '1', valueName: 'A', outputValueName: 'X' },
                              { fun: 'f', at: '2', valueName: 'A', outputValueName: 'Y' }]
    expect(handCheckRuns(l, 'f').map(e => e.at)).toEqual(['2', '1'])
  })
  it('leaves out a run whose label set is gone and its name another set\'s', () => {
    const l: RunLogEntry[] = [{ fun: 'f', at: '1', valueName: 'A', taskId: 'real' },
                              { fun: 'f', at: '2', valueName: 'A', taskId: 'gone', outputGone: true }]
    expect(handCheckRuns(l, 'f').map(e => e.taskId)).toEqual(['real'])
  })
  it('has nothing to check without a done run', () => {
    expect(handCheckRuns(log.slice(3, 4), 'tracking.bayesian_tracking')).toEqual([])
    expect(handCheckRuns(undefined, 'segment.cellpose')).toEqual([])
  })
})
