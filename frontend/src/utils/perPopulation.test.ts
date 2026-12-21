import { describe, expect, it } from 'vitest'
import { canDividePerPopulation, imageTotalOffered, perKey, splitPerTarget } from './perPopulation'

const specks = { valueName: 'specs', pop: '/specs/contact', popType: 'flow' }
const nuclei = { valueName: 'nuclei', pop: '/nuc', popType: 'flow' }
const base = { hasMeasure: false, chartType: 'boxplot', normalize: false, canStatUnit: false,
               statUnit: 'individual' as const, imageAgg: 'mean' as const, nTargets: 2, nPopTypes: 1 }

describe('canDividePerPopulation', () => {
  it('offers it for an image count (population summary) on the per-image charts', () => {
    expect(canDividePerPopulation(base)).toBe(true)
    expect(canDividePerPopulation({ ...base, chartType: 'count' })).toBe(false)     // a bar per pop × image, not a point per image
    expect(canDividePerPopulation({ ...base, normalize: true })).toBe(false)        // a proportion is already a ratio
  })
  it('offers it for a measure only as each image total', () => {
    const m = { ...base, hasMeasure: true, canStatUnit: true, statUnit: 'image' as const }
    expect(canDividePerPopulation({ ...m, imageAgg: 'sum' })).toBe(true)
    expect(canDividePerPopulation({ ...m, imageAgg: 'mean' })).toBe(false)          // a mean per nucleus means nothing
    expect(canDividePerPopulation({ ...m, imageAgg: 'sum', statUnit: 'individual' })).toBe(false)
    expect(canDividePerPopulation({ ...m, imageAgg: 'sum', statUnit: 'replicate' })).toBe(true)
  })
  it('needs a second population to divide by', () => {
    expect(canDividePerPopulation({ ...base, nTargets: 1 })).toBe(false)
  })
  it('not across population families (each family is its own request)', () => {
    expect(canDividePerPopulation({ ...base, nPopTypes: 2 })).toBe(false)
  })
})

describe('splitPerTarget', () => {
  it('takes the denominator out of the drawn series', () => {
    const r = splitPerTarget([specks, nuclei], perKey(nuclei), true)
    expect(r.per).toBe(nuclei)
    expect(r.plotted).toEqual([specks])
  })
  it('draws everything when the option does not apply or names no picked population', () => {
    expect(splitPerTarget([specks, nuclei], perKey(nuclei), false)).toEqual({ plotted: [specks, nuclei], per: null })
    expect(splitPerTarget([specks, nuclei], 'other/x', true)).toEqual({ plotted: [specks, nuclei], per: null })
    expect(splitPerTarget([specks, nuclei], undefined, true).per).toBeNull()
  })
})

describe('imageTotalOffered', () => {
  const count = { hasMeasure: false, normalize: false, chartType: 'boxplot', eligible: true,
                  series: [specks, nuclei], perPop: perKey(nuclei) }
  it('withholds "total" from a count divided per a picked population, and from a share', () => {
    expect(imageTotalOffered(count)).toBe(false)
    expect(imageTotalOffered({ ...count, perPop: undefined, normalize: true })).toBe(false)
    expect(imageTotalOffered({ ...count, perPop: undefined })).toBe(true)
  })
  it('offers it while a stale perPop divides nothing the request sends', () => {
    expect(imageTotalOffered({ ...count, series: [specks] })).toBe(true)              // its population unpicked
    expect(imageTotalOffered({ ...count, perPop: 'other/x' })).toBe(true)             // names no picked population
    expect(imageTotalOffered({ ...count, chartType: 'count' })).toBe(true)            // a chart without the option
    expect(imageTotalOffered({ ...count, eligible: false })).toBe(true)               // image metric / composition
    expect(imageTotalOffered({ ...count, series: [specks, { ...nuclei, popType: 'live' }] })).toBe(true)
  })
  it('always offers it for a measure', () => {
    expect(imageTotalOffered({ ...count, hasMeasure: true })).toBe(true)
  })
})
