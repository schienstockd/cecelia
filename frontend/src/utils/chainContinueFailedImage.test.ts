// RESULT-REVIEW: result-938a8d3a
// A step that runs once for all images takes one that failed earlier too (barrier policy `all`, the
// default), so what follows it runs on that image as well.
import { describe, it, expect } from 'vitest'
import { chainRunsToCheck, continuedSteps, type PastChainRun } from './chainPreflight'

describe('continuedSteps, before a set step', () => {
  it('asks about every image, one that failed at the parked step included', () => {
    const run: PastChainRun = {
      nodes: [{ id: 'gate', fn: 'g' }, { id: 'cl', fn: 'c', scope: 'set' }, { id: 'tr', fn: 't' }],
      imageStates: {
        a: { gate: 'waiting', cl: 'pending', tr: 'pending' },
        b: { gate: 'done', cl: 'pending', tr: 'pending' },
        c: { gate: 'failed', cl: 'pending', tr: 'pending' },
      },
    }
    expect(chainRunsToCheck('p', run, continuedSteps(run, ['gate'], 'a')).at(-1)).toMatchObject({
      funName: 't', imageUids: ['a', 'b', 'c'] })
  })
})
