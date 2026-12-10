import { describe, it, expect } from 'vitest'
import { allColourBy, colourByColumns, colourByGroups } from './colourByColumns'

const cols = (cells: string[], markers: string[] = [], afMarkers: string[] = [], trackClusters: string[] = []) =>
  ({ cells, trackClusters, markers, afMarkers })

describe('colourByColumns', () => {
  it('cell obs columns; the track clusterings apart (not already a cell column); markers apart', () => {
    expect(colourByColumns({ obsColumns: ['hmm', 'clusters.a'], trackColourColumns: ['clusters.a', 'clusters.t'],
                             markerColumns: ['CD4', 'nuc_CD4', 'af_CD4'],
                             channels: ['mean_intensity_0', 'nuc_mean_intensity_0', 'af_mean_intensity_0'] }))
      .toEqual({ cells: ['hmm', 'clusters.a'], trackClusters: ['clusters.t'], markers: ['CD4', 'nuc_CD4'], afMarkers: ['af_CD4'] })
    expect(colourByColumns({})).toEqual({ cells: [], trackClusters: [], markers: [], afMarkers: [] })
  })
  it('AF-corrected is decided on the RAW column, not the name', () => {
    // a channel literally named `af_tag` is a measured marker; a raw `af_` column is a corrected one
    expect(colourByColumns({ markerColumns: ['af_tag', 'af_CD8'], channels: ['mean_intensity_3', 'af_mean_intensity_1'] }))
      .toMatchObject({ markers: ['af_tag'], afMarkers: ['af_CD8'] })
  })
  it('a marker named like a cell column is offered once, as the cell column', () => {
    expect(colourByColumns({ obsColumns: ['area'], markerColumns: ['area', 'CD8'] }).markers).toEqual(['CD8'])
  })
  it('every column, track clusterings first', () => {
    expect(allColourBy(cols(['hmm'], ['CD4'], ['af_CD4'], ['clusters.t']))).toEqual(['clusters.t', 'hmm', 'CD4', 'af_CD4'])
  })
})

describe('colourByGroups', () => {
  const titles = (g: ReturnType<typeof colourByGroups>) => g.map(x => x.title)
  it('the default, track clusters, lens scores, the measure families, the markers', () => {
    const g = colourByGroups(cols(['area', 'spatial.lens.lens1', 'live.cell.hmm.state.movement_3', 'clusters.cells'],
                                  ['CD4'], ['af_CD4'], ['clusters.tracks']))
    expect(titles(g)).toEqual([undefined, 'Track clusters', 'Lens scores', 'Behaviour', 'Clusters', 'Other measures',
                               'Markers', 'AF-corrected markers'])
    expect(g[0]!.options).toEqual([{ value: '', label: 'Populations' }])
    expect(g[2]!.options).toEqual([{ value: 'spatial.lens.lens1', label: 'lens1' }])
    expect(g[5]!.options).toEqual([{ value: 'area', label: 'area' }])
    expect(colourByGroups(cols([]), {}, 'population')[0]!.options).toEqual([{ value: '', label: 'population' }])
  })
  it('track clusterings by run name, their column on hover', () => {
    const g = colourByGroups(cols([], [], [], ['clusters.tracks', 'clusters.motility']))
    expect(g[1]!.options).toEqual([{ value: 'clusters.tracks', label: 'tracks', hint: 'clusters.tracks' },
                                   { value: 'clusters.motility', label: 'motility', hint: 'clusters.motility' }])
  })
  it('one group per region run: the region, then each population nearby', () => {
    const g = colourByGroups(cols(['regions.default', 'spatial.comp.Tcells_fast_straight.default',
                                   'regions.A', 'spatial.comp.Tcells_qc_OTI__tracked.A', 'spatial.comp.cells_per_window']))
    expect(titles(g)).toEqual([undefined, 'Regions · default', 'Regions · A', 'Regions'])
    expect(g[1]!.options).toEqual([
      { value: 'regions.default', label: 'Region', hint: 'regions.default' },
      { value: 'spatial.comp.Tcells_fast_straight.default', label: 'Tcells_fast_straight nearby',
        hint: 'spatial.comp.Tcells_fast_straight.default' }])
    expect(g[2]!.options.map(o => o.label)).toEqual(['Region', 'Tcells_qc_OTI__tracked nearby'])
    // not a run's: after the runs, as stored
    expect(g[3]!.options).toEqual([{ value: 'spatial.comp.cells_per_window', label: 'spatial.comp.cells_per_window' }])
  })
  it('a run name that ends another is not mistaken for it', () => {
    const g = colourByGroups(cols(['regions.A', 'regions.BA', 'spatial.comp.T.BA']))
    expect(g.find(x => x.title === 'Regions · BA')!.options.map(o => o.value)).toEqual(['regions.BA', 'spatial.comp.T.BA'])
    expect(g.find(x => x.title === 'Regions · A')!.options.map(o => o.value)).toEqual(['regions.A'])
  })
  it('a per-cell measure reads in words, its stored name on hover, and stays the value', () => {
    const g = colourByGroups(cols(['flow.cell.edge_dist#regions.loc', 'live.cell.min_distance#flow.T_qc']))
    expect(g[1]!.title).toBe('Contacts & distances')
    expect(g[1]!.options).toEqual([
      { value: 'flow.cell.edge_dist#regions.loc', label: 'Edge distance · regions.loc', hint: 'flow.cell.edge_dist#regions.loc' },
      { value: 'live.cell.min_distance#flow.T_qc', label: 'Distance to T_qc (tracked)', hint: 'live.cell.min_distance#flow.T_qc' }])
  })
  it('a renamed lens is listed by the name it was given', () => {
    const g = colourByGroups(cols(['spatial.lens.lens1', 'spatial.lens.lens2']), { 'spatial.lens.lens1': 'test1' })
    expect(g[1]!.options).toEqual([{ value: 'spatial.lens.lens1', label: 'test1' }, { value: 'spatial.lens.lens2', label: 'lens2' }])
  })
})
