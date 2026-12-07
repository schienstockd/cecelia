import { describe, expect, it } from 'vitest'
import { pairedLinkRows, pairedLinksOn } from './pairedLinks'
import type { PlotDataResponse } from './types'

const dot = (unit: string, xi: number, value: number) => ({ unit, xi, xj: xi + 0.1, value })

describe('paired links', () => {
  it('one line per unit, in series order, only units in two or more series', () => {
    const rows = pairedLinkRows([dot('img2', 1, 5), dot('img1', 2, 3), dot('img1', 0, 1), dot('img2', 0, 4),
                                 dot('img3', 2, 9), dot('', 1, 7)])
    expect(rows.map(r => `${r.unit}@${r.xi}`)).toEqual(['img2@0', 'img2@1', 'img1@0', 'img1@2'])
  })

  it('draws only when the server ran the test paired, and not across facets', () => {
    const r = (paired?: boolean) => ({ series: [], comparisons: { paired } }) as unknown as PlotDataResponse
    const o = { statsEnabled: true, statsPaired: true }
    expect(pairedLinksOn(r(true), o)).toBe(true)
    expect(pairedLinksOn(r(false), o)).toBe(false)                       // fell back to unpaired
    expect(pairedLinksOn(r(true), { ...o, statsPaired: false })).toBe(false)
    expect(pairedLinksOn(r(true), { ...o, statsEnabled: false })).toBe(false)
    expect(pairedLinksOn(r(true), { ...o, facetBy: 'series' })).toBe(false)
  })
})
