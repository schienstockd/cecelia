// RESULT-REVIEW: result-a35b0f84
// At sigma 0 an average over the window loses signal on sparse integer counts too: a lone count over
// 3 frames is 0.33 and is stored as 0. So the form warns for the averaging statistics, not only Median.
import { describe, it, expect } from 'vitest'
import { spatialSigmaAdvisory } from './paramAdvisors'

describe('spatial sigma 0 with an averaging statistic', () => {
  it('warns for mean and farneback', () => {
    expect(Math.round(1 / 3)).toBe(0)
    for (const stat of ['mean', 'farneback'])
      expect(spatialSigmaAdvisory(0, stat, 3)?.severity).toBe('warn')
  })
})
