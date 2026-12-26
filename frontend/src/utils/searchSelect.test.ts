import { describe, it, expect } from 'vitest'
import { filterGroups, flatOptions, labelFor, measurePickGroups, foldGroups, hasChildren, popPickGroups } from './searchSelect'

const GROUPS = [
  { options: [{ value: '', label: 'density' }] },
  { title: 'Intensity', options: [
    { value: 'mean_intensity_0', label: 'DAPI' },
    { value: 'mean_intensity_1', label: 'CD206' },
    { value: 'mean_intensity_2', label: 'halo_CD206' },
    { value: 'mean_intensity_3', label: 'MUC6' },
  ] },
  { title: 'Shape', options: [{ value: 'area' }, { value: 'centroid_x' }] },
]

describe('filterGroups', () => {
  it('returns everything for an empty or blank query', () => {
    expect(flatOptions(filterGroups(GROUPS, '  ')).length).toBe(7)
  })
  it('matches a label case-insensitively, anywhere in it, keeping list order', () => {
    expect(flatOptions(filterGroups(GROUPS, 'cd206')).map(o => o.label)).toEqual(['CD206', 'halo_CD206'])
  })
  it('matches the value when the label differs (a raw column name)', () => {
    expect(flatOptions(filterGroups(GROUPS, 'intensity_3')).map(o => o.label)).toEqual(['MUC6'])
  })
  it('matches an unlabelled option by its value', () => {
    expect(flatOptions(filterGroups(GROUPS, 'centr')).map(o => o.value)).toEqual(['centroid_x'])
  })
  it('drops a group with no match and keeps the title of one that has', () => {
    const r = filterGroups(GROUPS, 'muc')
    expect(r).toHaveLength(1)
    expect(r[0].title).toBe('Intensity')
  })
  it('needs every word somewhere in the label or value', () => {
    expect(flatOptions(filterGroups(GROUPS, 'halo cd2')).map(o => o.label)).toEqual(['halo_CD206'])
  })
  it('returns no groups when nothing matches', () => {
    expect(filterGroups(GROUPS, 'zzz')).toEqual([])
  })
})

describe('labelFor', () => {
  it('names the picked option, falling back to its value', () => {
    expect(labelFor(GROUPS, 'mean_intensity_3')).toBe('MUC6')
    expect(labelFor(GROUPS, 'area')).toBe('area')
    expect(labelFor(GROUPS, '')).toBe('density')
  })
  it('is blank for a value not in the list', () => {
    expect(labelFor(GROUPS, 'gone')).toBe('')
  })
})

describe('measurePickGroups', () => {
  it('labels each column and puts the leading options first, untitled', () => {
    const r = measurePickGroups([{ title: 'Intensity', cols: ['m0', 'm1'] }], c => c.toUpperCase(),
      [{ value: '', label: 'density' }])
    expect(r).toEqual([
      { options: [{ value: '', label: 'density' }] },
      { title: 'Intensity', options: [{ value: 'm0', label: 'M0' }, { value: 'm1', label: 'M1' }] },
    ])
  })
})


// the population tree of the mock: qc > OTI > OTI s2, qc > non-OTI > gBT > gBT s2
const POPS = [
  { path: '/qc', name: 'qc', colour: '#a3e635', depth: 0 },
  { path: '/qc/OTI', name: 'OTI', colour: '#f472b6', depth: 1 },
  { path: '/qc/OTI/OTI s2', name: 'OTI s2', colour: '#facc15', depth: 2 },
  { path: '/qc/non-OTI', name: 'non-OTI', colour: '#22d3ee', depth: 1 },
  { path: '/qc/non-OTI/gBT', name: 'gBT', colour: '#818cf8', depth: 2 },
  { path: '/qc/non-OTI/gBT/gBT s2', name: 'gBT s2', colour: '#3b82f6', depth: 3 },
]
const COUNTS: Record<string, number> = { '/qc': 41003, '/qc/OTI/OTI s2': 5511 }

describe('popPickGroups — one tree for every population dropdown', () => {
  const [g] = popPickGroups(POPS, { root: { value: 'root', label: 'all cells' }, count: p => COUNTS[p] })
  it('lists all cells first, then the tree in order, each at its depth with its colour', () => {
    expect(g.options.map(o => [o.value, o.label, o.depth, o.swatch])).toEqual([
      ['root', 'all cells', 0, undefined],
      ['/qc', 'qc', 0, '#a3e635'], ['/qc/OTI', 'OTI', 1, '#f472b6'], ['/qc/OTI/OTI s2', 'OTI s2', 2, '#facc15'],
      ['/qc/non-OTI', 'non-OTI', 1, '#22d3ee'], ['/qc/non-OTI/gBT', 'gBT', 2, '#818cf8'],
      ['/qc/non-OTI/gBT/gBT s2', 'gBT s2', 3, '#3b82f6']])
  })
  it('names the ancestors of each population, for a search match, and counts where known', () => {
    const at = (v: string) => g.options.find(o => o.value === v)!
    expect(at('/qc/non-OTI/gBT/gBT s2').path).toBe('qc / non-OTI / gBT')
    expect(at('/qc').path).toBeUndefined()
    expect(at('/qc').count).toBe('41,003')
    expect(at('/qc/OTI').count).toBeUndefined()
  })
  it('a search for "s2" finds both s2s, told apart by their paths', () => {
    expect(flatOptions(filterGroups([g], 's2')).map(o => o.path)).toEqual(['qc / OTI', 'qc / non-OTI / gBT'])
  })
  it('takes the value from the caller (the overlay picker keys by pop type too)', () => {
    const [h] = popPickGroups(POPS.slice(0, 1), { value: r => `flow|${r.path}` })
    expect(h.options.map(o => o.value)).toEqual(['flow|/qc'])
  })
})

describe('popPickGroups — a population left out of the list', () => {
  // a track plot: /debris and /qc/OTI are tracked, /qc is not, so /qc has no row
  const [g] = popPickGroups([
    { path: '/debris/_tracked', name: 'debris', depth: 0 },
    { path: '/qc/OTI/_tracked', name: 'OTI', depth: 1 },
    { path: '/qc/OTI/s2/_tracked', name: 's2', depth: 2 },
  ])
  it('its child is not put under, or folded with, the branch before it', () => {
    expect(g.options.map(o => [o.label, o.depth])).toEqual([['debris', 0], ['OTI', 0], ['s2', 1]])
    expect(foldGroups([g], new Set(['/debris/_tracked']))[0].options.map(o => o.label)).toEqual(['debris', 'OTI', 's2'])
  })
  it('search still names every ancestor, listed or not', () => {
    expect(g.options.map(o => o.path)).toEqual([undefined, 'qc', 'qc / OTI'])
  })
})

describe('foldGroups / hasChildren — folding a branch of the tree', () => {
  const [g] = popPickGroups(POPS, { root: { value: 'root', label: 'all cells' } })
  it('a population with deeper ones after it has children; a leaf and all cells do not', () => {
    const kids = g.options.map((_, i) => hasChildren(g.options, i))
    expect(kids).toEqual([false, true, true, false, true, true, false])
  })
  it('folding non-OTI hides its whole subtree and nothing after it', () => {
    const [f] = foldGroups([g], new Set(['/qc/non-OTI']))
    expect(f.options.map(o => o.label)).toEqual(['all cells', 'qc', 'OTI', 'OTI s2', 'non-OTI'])
  })
  it('folding OTI keeps its sibling branch', () => {
    const [f] = foldGroups([g], new Set(['/qc/OTI']))
    expect(f.options.map(o => o.label)).toEqual(['all cells', 'qc', 'OTI', 'non-OTI', 'gBT', 'gBT s2'])
  })
  it('a fold inside a folded branch stays hidden with it', () => {
    const [f] = foldGroups([g], new Set(['/qc', '/qc/non-OTI/gBT']))
    expect(f.options.map(o => o.label)).toEqual(['all cells', 'qc'])
  })
})
