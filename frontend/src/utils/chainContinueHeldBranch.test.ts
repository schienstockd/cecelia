// RESULT-REVIEW: result-e286e343
// An image waiting for a set step waits with all its later steps, on any branch.
import { describe, it, expect } from 'vitest'
import { chainRunsToCheck, continuedSteps, type PastChainRun } from './chainPreflight'

describe('continuedSteps, another image held at a set step', () => {
  it('asks about its tracking on another branch', () => {
    const run: PastChainRun = {
      nodes: [{ id: 'seg', fn: 's' }, { id: 'gate', fn: 'g' }, { id: 'x', fn: 'x' }, { id: 'cl', fn: 'c', scope: 'set' },
        { id: 'tr', fn: 't' }],
      imageStates: {
        a: { seg: 'done', gate: 'waiting', x: 'pending', cl: 'pending', tr: 'pending' },
        b: { seg: 'done', gate: 'done', x: 'done', cl: 'pending', tr: 'pending' },
      },
    }
    expect(chainRunsToCheck('p', run, continuedSteps(run, ['gate'], 'a')).at(-1)).toMatchObject({
      funName: 't', imageUids: ['a', 'b'] })
  })
})
