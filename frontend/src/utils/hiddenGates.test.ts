import { describe, expect, it } from 'vitest'
import { visibleGates } from './hiddenGates'

const gates = [
  { path: 'T', colour: '#f00' },
  { path: 'T/CD4', colour: '#0f0' },
  { path: 'T/CD8', colour: '#00f' },
]

describe('visibleGates', () => {
  it('draws every gate when none is hidden', () => {
    expect(visibleGates(gates, []).map(g => g.path)).toEqual(['T', 'T/CD4', 'T/CD8'])
    expect(visibleGates(gates, undefined).map(g => g.path)).toEqual(['T', 'T/CD4', 'T/CD8'])
  })
  it('drops exactly the hidden paths, keeping the order of the rest', () => {
    expect(visibleGates(gates, ['T/CD4']).map(g => g.path)).toEqual(['T', 'T/CD8'])
  })
  it('matches a path whole — hiding a parent leaves its children drawn', () => {
    expect(visibleGates(gates, ['T']).map(g => g.path)).toEqual(['T/CD4', 'T/CD8'])
  })
  it('ignores a hidden path that is not on this plot', () => {
    expect(visibleGates(gates, ['B']).map(g => g.path)).toEqual(['T', 'T/CD4', 'T/CD8'])
  })
})
