// RESULT-REVIEW: result-8a779f1d
// An image runs its steps one at a time (`_execute_image_chain!`), so its parked step also holds back a
// tracking step on another branch, and Continue releases it.
import { describe, it, expect } from 'vitest'
import { chainRunsToCheck, continuedSteps, type PastChainRun } from './chainPreflight'

describe('continuedSteps, more than one branch', () => {
  it('asks about a tracking step beside the parked one', () => {
    const run: PastChainRun = {
      nodes: [{ id: 'seg', fn: 's' }, { id: 'gate', fn: 'g' }, { id: 'tr', fn: 't' }],
      imageStates: { a: { seg: 'done', gate: 'waiting', tr: 'pending' } },
    }
    expect(chainRunsToCheck('p', run, continuedSteps(run, ['gate'], 'a')).map(r => [r.funName, r.imageUids]))
      .toEqual([['t', ['a']]])
  })
})
