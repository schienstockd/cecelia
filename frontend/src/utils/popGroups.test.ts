import { describe, it, expect } from 'vitest'
import { filterGroupRuns, groupPopulations, singlePopType } from './popGroups'

describe('groupPopulations', () => {
  const groups = [{
    valueName: 'B',
    populations: [
      { path: '/', name: 'all', granularity: 'cell', category: 'gated' },
      { path: '/qc', name: 'qc', granularity: 'cell', category: 'gated' },
      { path: '/myeloid', name: 'myeloid', granularity: 'cell', category: 'clustered' },
      { path: '/r0', name: 'r0', granularity: 'cell', category: 'region' },
      { path: '/qc/_aggregated', name: '_aggregated', granularity: 'cell', category: 'aggregated' },
      { path: '/qc/_tracked', name: '_tracked', granularity: 'track', category: 'tracked' },
      { path: '/TEST', name: 'TEST', granularity: 'track', category: 'gated' },
      { path: '/clusterA', name: 'clusterA', granularity: 'track', category: 'clustered' },
    ],
  }]

  it('orders headers cells-before-tracks and by category', () => {
    const g = groupPopulations(groups)
    expect(g.map(x => x.title)).toEqual([
      'Cells · Gated', 'Cells · Clustered', 'Cells · Regions', 'Cells · Aggregated',
      'Tracks · Gated', 'Tracks · Tracked', 'Tracks · Clustered',
    ])
  })

  it('value_name-prefixes paths and labels the all-cells root', () => {
    const g = groupPopulations(groups)
    const cellsGated = g.find(x => x.title === 'Cells · Gated')!
    expect(cellsGated.opts.map(o => o.value)).toEqual(['B/', 'B/qc'])
    expect(cellsGated.opts[0].label).toBe('B · all')
    expect(cellsGated.opts[1].label).toBe('B/qc')
  })

  it('places the auto-created aggregated pop under Cells · Aggregated', () => {
    const agg = groupPopulations(groups).find(x => x.title === 'Cells · Aggregated')!
    expect(agg.opts.map(o => o.value)).toEqual(['B/qc/_aggregated'])
  })

  it('defaults untagged pops to Cells · Gated and never drops unknown combos', () => {
    const g = groupPopulations([{ valueName: 'C', populations: [
      { path: '/x', name: 'x' },                                   // untagged → cell:gated
      { path: '/y', name: 'y', granularity: 'track', category: 'weird' },
    ] }])
    expect(g.find(x => x.title === 'Cells · Gated')!.opts[0].value).toBe('C/x')
    expect(g.some(x => x.opts.some(o => o.value === 'C/y'))).toBe(true)   // appended, not lost
  })

  it('omits empty groups', () => {
    const g = groupPopulations([{ valueName: 'C', populations: [
      { path: '/x', name: 'x', granularity: 'cell', category: 'clustered' },
    ] }])
    expect(g).toHaveLength(1)
    expect(g[0].title).toBe('Cells · Clustered')
  })

  it('surfaces branch pops under Branches · Gated, after cells and tracks', () => {
    const g = groupPopulations([{
      valueName: 'stroma',
      populations: [
        { path: '/qc', name: 'qc', granularity: 'cell', category: 'gated' },
        { path: '/endpoint-to-endpoint', name: 'endpoint-to-endpoint',
          granularity: 'branch', category: 'gated' },
        { path: '/junction-to-junction', name: 'junction-to-junction',
          granularity: 'branch', category: 'gated' },
      ],
    }])
    expect(g.map(x => x.title)).toEqual(['Cells · Gated', 'Branches · Gated'])
    const branches = g.find(x => x.title === 'Branches · Gated')!
    expect(branches.opts.map(o => o.value)).toEqual([
      'stroma/endpoint-to-endpoint', 'stroma/junction-to-junction',
    ])
  })
})

describe('singlePopType', () => {
  it('maps the one accepts token to the map the single picker reads', () => {
    expect(singlePopType({ accepts: ['live'] })).toBe('flow')
    expect(singlePopType({ accepts: ['flow'] })).toBe('flow')
    expect(singlePopType({ accepts: ['clust'] })).toBe('clust')
    expect(singlePopType({ accepts: ['track'] })).toBe('track')
  })
  it('honours an explicit popType over accepts', () => {
    expect(singlePopType({ popType: 'live', accepts: ['live'] })).toBe('live')
  })
  it('keeps the legacy popScope mapping for custom modules', () => {
    expect(singlePopType({ popScope: 'cells' })).toBe('flow')
    expect(singlePopType({ popScope: 'tracks' })).toBe('live')
  })
  it('defaults to the flow gate map', () => {
    expect(singlePopType({})).toBe('flow')
  })
})

describe('groupPopulations — tree path', () => {
  it('gives each option its value_name-rooted path segments', () => {
    const g = groupPopulations([{ valueName: 'B', populations: [
      { path: '/', name: 'all' }, { path: '/kat-/frag', name: 'frag' } ] }])
    expect(g[0].opts.map(o => o.path)).toEqual([['B'], ['B', 'kat-', 'frag']])
  })
})

describe('filterGroupRuns', () => {
  // a task picker's "Cells · Clustered" group: two runs on one segmentation, one on another
  const raw = [{ valueName: 'cells', populations: [
    { path: '/Lymphoid', name: 'Lymphoid', popType: 'clust', granularity: 'cell', category: 'clustered', run: 'tissues', runAt: '2026-11-18T17:18:37.030' },
    { path: '/Lymphoid (AF)', name: 'Lymphoid (AF)', popType: 'clust', granularity: 'cell', category: 'clustered', run: 'tissues_af', runAt: '2026-11-25T13:59:14.554' },
    { path: '/qc', name: 'qc', popType: 'live', granularity: 'cell', category: 'gated', run: '' },
  ] }, { valueName: 'nuc', populations: [
    { path: '/N', name: 'N', popType: 'clust', granularity: 'cell', category: 'clustered', run: 'only', runAt: '2026-11-01T00:00:00' },
  ] }]
  const values = (gs: { opts: { value: string }[] }[]) => gs.flatMap(g => g.opts.map(o => o.value))

  it('lists the newest run until one is picked, with a runs row only where there are two', () => {
    const gs = filterGroupRuns(groupPopulations(raw), {}, [])
    expect(values(gs)).toEqual(['cells/qc', 'cells/Lymphoid (AF)', 'nuc/N'])
    const clustered = gs.find(g => g.title === 'Cells · Clustered')!
    expect(clustered.runs?.map(r => [r.vn, r.all, r.shown])).toEqual([['cells', ['tissues', 'tissues_af'], ['tissues_af']]])
    expect(gs.find(g => g.title === 'Cells · Gated')!.runs).toBeUndefined()
  })

  it('follows the shared pick', () => {
    const gs = filterGroupRuns(groupPopulations(raw), { 'cells::clust': ['tissues'] }, [])
    expect(values(gs)).toEqual(['cells/qc', 'cells/Lymphoid', 'nuc/N'])
  })

  it('keeps a selected population of a hidden run listed', () => {
    const gs = filterGroupRuns(groupPopulations(raw), {}, ['cells/Lymphoid'])
    expect(values(gs)).toEqual(['cells/qc', 'cells/Lymphoid', 'cells/Lymphoid (AF)', 'nuc/N'])
  })
})
