import { describe, it, expect } from 'vitest'
import { niceStep, roundTicks } from './niceStep'

describe('niceStep', () => {
  it('the 1/2/5 × 10^k at or above x', () => {
    expect([0.7, 1, 1.5, 2, 3, 5, 7.4, 10, 11, 199, 201].map(niceStep))
      .toEqual([1, 1, 2, 2, 5, 5, 10, 10, 20, 200, 500])
    expect(niceStep(0.03)).toBeCloseTo(0.05)
    expect([0, -3, NaN, Infinity].map(niceStep)).toEqual([1, 1, 1, 1])
  })
})

describe('roundTicks', () => {
  it('round ticks: decimals follow the step, a flat range is its one value', () => {
    // 1 / 4 = 0.25 → step 0.5, one decimal
    expect(roundTicks([0, 1], 4).map(t => t.label)).toEqual(['0.0', '0.5', '1.0'])
    // 0.3 / 3 = 0.1 → step 0.1; positions exact, not 0.30000000000000004
    expect(roundTicks([0.1, 0.4], 3).map(t => t.pos)).toEqual([0.1, 0.2, 0.3, 0.4])
    expect(roundTicks([7, 7], 4)).toEqual([{ pos: 7, label: '7' }])
  })
  it('a floor on the step: a count of 2 never gets half-cells', () => {
    expect(roundTicks([0, 2], 5, 1).map(t => t.label)).toEqual(['0', '1', '2'])
  })
})
