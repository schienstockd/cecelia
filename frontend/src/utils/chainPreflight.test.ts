import { describe, it, expect } from 'vitest'
import { chainRunsToCheck, groupByImage, type PreflightProblem } from './chainPreflight'

const p = (imageUid: string, level: 'fail' | 'warn', message = 'x'): PreflightProblem =>
  ({ imageUid, nodeId: 'n', fn: 'f', level, message })

describe('groupByImage', () => {
  it('groups per image and puts images with a failure first', () => {
    const g = groupByImage([p('a', 'warn'), p('b', 'fail'), p('a', 'warn', 'y')], u => `img-${u}`)
    expect(g.map(x => x.name)).toEqual(['img-b', 'img-a'])
    expect(g[1].problems.map(x => x.message)).toEqual(['x', 'y'])
    expect(g[0].fails).toBe(true)
  })
  it('is empty with nothing to report', () => {
    expect(groupByImage([])).toEqual([])
  })
})

describe('chainRunsToCheck', () => {
  const run = {
    nodes: [{ id: 'n1', fn: 'tracking.bayesian_tracking', params: { valueName: 'B' } }, { id: 'n2', fn: 'x.y' }],
    imageStates: { a: { n1: 'done', n2: 'done' }, b: { n1: 'failed' } },
  }
  it('takes only the steps and images that run again', () => {
    expect(chainRunsToCheck('p', run, (_, status) => status !== 'done').map(r => [r.funName, r.imageUids]))
      .toEqual([['tracking.bayesian_tracking', ['b']], ['x.y', ['b']]])
    expect(chainRunsToCheck('p', run, () => false)).toEqual([])
  })
  it('checks what the step ran with, not the bare step', () => {
    const [r] = chainRunsToCheck('p', { ...run, nodeParams: { n1: { valueName: 'T' } } }, id => id === 'n1')
    expect(r).toEqual({ funName: 'tracking.bayesian_tracking', params: { valueName: 'T' }, projectUid: 'p', imageUids: ['a', 'b'] })
    expect(chainRunsToCheck('p', { ...run, nodeParams: null }, id => id === 'n1')[0].params).toEqual({ valueName: 'B' })
  })
})
