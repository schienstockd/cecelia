// RESULT-REVIEW: result-7f2953ee
// Continue asks only about the images and steps it runs.
import { describe, it, expect } from 'vitest'
import { chainRunsToCheck, continuedSteps, type PastChainRun } from './chainPreflight'

const run = (over: Partial<PastChainRun> = {}): PastChainRun => ({
  nodes: [{ id: 'gate', fn: 'gate.manual_gate' }, { id: 'tr', fn: 'tracking.bayesian_tracking' }],
  imageStates: {
    a: { gate: 'waiting', tr: 'pending' }, b: { gate: 'waiting', tr: 'pending' }, c: { gate: 'failed', tr: 'skipped' },
  }, ...over,
})
const asked = (r: PastChainRun, ids: string[], uid?: string) =>
  chainRunsToCheck('p', r, continuedSteps(r, ids, uid)).map(x => [x.funName, x.imageUids])

describe('continuedSteps', () => {
  it('one image: that image only', () => {
    expect(asked(run(), ['gate'], 'a')).toEqual([['tracking.bayesian_tracking', ['a']]])
  })
  it('all: the images parked there, not one that failed', () => {
    expect(asked(run(), ['gate'])).toEqual([['tracking.bayesian_tracking', ['a', 'b']]])
  })
})
