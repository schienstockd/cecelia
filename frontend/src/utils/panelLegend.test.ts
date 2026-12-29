import { describe, it, expect } from 'vitest'
import { summaryLegend, viewLegend, measureWords, boardLegendsMarkdown, panelLetters, stripDisplayLine, type SummaryLegendFacts } from './panelLegend'

// Board 1 of a real project: straightness of three track-cluster populations, a boxplot per track, no test
const facts = (o: Partial<SummaryLegendFacts> = {}): SummaryLegendFacts => ({
  plot: 'Track measures', measure: 'live.track.straightness', chart: 'boxplot',
  series: [
    { pop: 'Tcells/slow', uID: 'a', n: 40 }, { pop: 'Tcells/slow', uID: 'b', n: 2 },
    { pop: 'Tcells/directed', uID: 'a', n: 10 }, { pop: 'Tcells/long migrating', uID: 'b', n: 7 },
  ],
  pointKind: 'track', statUnit: 'individual', imageAgg: 'mean', unitNoun: { one: 'image', many: 'images' }, test: '',
  ...o,
})

describe('summaryLegend', () => {
  it('states the measure in words, the populations, the images pooled, the chart, n and the test', () => {
    expect(summaryLegend('B', facts())).toBe(
      '**B — Track measures.** Straightness of slow, directed and long migrating tracks, 2 images pooled. ' +
      'Boxes show the median and interquartile range, whiskers 1.5 × IQR. ' +
      'Each point is a track (n = slow 42, directed 10 and long migrating 7 tracks). No statistical test.')
  })
  it('names the panel by its own title and the test it drew', () => {
    const l = summaryLegend('A', facts({ title: 'Straightness', test: 'Kruskal-Wallis' }))
    expect(l.startsWith('**A — Straightness.**')).toBe(true)
    expect(l.endsWith('Kruskal-Wallis.')).toBe(true)
  })
  it('says when a shared cell counts in each population', () => {
    expect(summaryLegend('A', facts({ whole: 'tracks' }))).toContain(' Shared tracks count in each population. No statistical test.')
    expect(summaryLegend('A', facts())).not.toContain('Shared')
  })
  it('says how many images were left out for lacking a population', () => {
    expect(summaryLegend('A', facts({ leftOut: 2 }))).toContain(' 2 images without every group left out. No statistical test.')
    expect(summaryLegend('A', facts({ leftOut: 0 }))).not.toContain('left out')
  })
  it('says which populations were picked before their clustering was re-run', () => {
    expect(summaryLegend('A', facts({ stale: { pops: ['B/T'], images: ['x'] } }))).toContain(' Clusters of B/T picked before a re-run. No statistical test.')
    expect(summaryLegend('A', facts())).not.toContain('re-run')
  })
  it('at the image level a point is an image mean, n is images', () => {
    const l = summaryLegend('A', facts({ statUnit: 'image', series: [{ pop: 'Tcells/slow', n: 16 }] }))
    expect(l).toContain('Each point is the mean of an image (n = slow 16 images).')
  })
  it('an image total is named a total', () => {
    const l = summaryLegend('A', facts({ statUnit: 'image', imageAgg: 'sum', series: [{ pop: 'Tcells/slow', n: 16 }] }))
    expect(l).toContain('Each point is the total of an image (n = slow 16 images).')
  })
  // the T cell board: dots are images, so the response carries no per-point kind
  it('names tracked populations as the plot does when the dots are images', () => {
    const l = summaryLegend('A', facts({ pointKind: undefined, tracks: true, statUnit: 'image', series: [
      { pop: 'Tcells/qc/OTI/_tracked', n: 4 }, { pop: 'Tcells/qc/non-OTI/gBT/_tracked', n: 4 }] }))
    expect(l).toContain('Straightness of OTI and gBT.')
    expect(l).toContain('(n = OTI 4 and gBT 4 images)')
  })
  it('stacked bars have no points and no n of 0', () => {
    const l = summaryLegend('C', facts({ chart: 'stacked100', pointKind: undefined, measure: 'live.cell.hmm.state.movement_3',
      series: [{ pop: 'Tcells/slow', n: 0 }, { pop: 'Tcells/directed', n: 0 }] }))
    expect(l).toBe('**C — Track measures.** HMM states of slow and directed. ' +
      'Each bar is one population, split into the share in each movement state. No statistical test.')
  })
  it('says what a stacked bar is split by', () => {
    const by = (measure: string) => /split by (.*?)\./.exec(summaryLegend('C', facts({ chart: 'stacked', measure })))?.[1]
    expect(['clusters.default', 'regions.win50', 'some_category'].map(by)).toEqual(['cluster', 'region', 'category'])
  })
  it('only a chart that draws points says "each point"', () => {
    expect(summaryLegend('A', facts({ chart: 'violin' }))).toContain('Each value is a track (n =')
    expect(summaryLegend('A', facts({ chart: 'strip' }))).toContain('Each point is a track (n =')
  })
  it('a blank title falls back to the plot type', () => {
    expect(summaryLegend('A', facts({ title: ' ' })).startsWith('**A — Track measures.**')).toBe(true)
    expect(viewLegend('B', { label: 'Viewer', title: ' ' })).toBe('**B — Viewer.**')
  })
})

describe('viewLegend', () => {
  it('names the view and its label set', () => {
    expect(viewLegend('A', { label: 'Gating strategy', valueName: 'Tcells' }))
      .toBe('**A — Gating strategy.** Gating strategy of the Tcells segmentation.')
  })
  it('names tracked populations by the one they track, on a track view', () => {
    const pops = ['Tcells/qc/OTI/_tracked', 'Tcells/qc/non-OTI/gBT/_tracked']
    expect(viewLegend('B', { label: 'Tracks', pops, tracks: true })).toBe('**B — Tracks.** Tracks of OTI and gBT.')
    expect(viewLegend('B', { label: 'Tracks', pops: pops.slice(0, 1), tracks: true })).toBe('**B — Tracks.** Tracks of OTI.')
  })
  it('names the whole tracked set as the axis does, and two segmentations apart', () => {
    expect(viewLegend('B', { label: 'Tracks', pops: ['Tcells/_tracked'], tracks: true })).toContain('Tracks of All tracks.')
    expect(viewLegend('B', { label: 'Cells', pops: ['A/qc', 'B/qc'] })).toContain('Cells of A qc and B qc.')
  })
  it('says which populations were picked before their clustering was re-run', () => {
    expect(viewLegend('A', { label: 'Heatmap', stale: { pops: ['B/T'], images: ['x'] } }))
      .toBe('**A — Heatmap.** Clusters of B/T picked before a re-run.')
  })
  it('a view with nothing to name is just its label', () => {
    expect(viewLegend('C', { label: 'Viewer' })).toBe('**C — Viewer.**')
  })
})

describe('helpers', () => {
  it('says a measure in words, as the Methods report does', () => {
    expect(measureWords('live.track.meanTurningAngle')).toBe('mean turning angle')
    expect(measureWords('live.cell.hmm.state.movement_3')).toBe('HMM states (movement_3)')
    expect(measureWords('surface_to_volume')).toBe('surface-to-volume ratio')
  })
  it('says a per-cell obs measure as cellMeasureLabel does, never as a mangled column', () => {
    expect(measureWords('flow.cell.edge_dist#tissue')).toBe('Edge distance · tissue')
    expect(measureWords('flow.cell.min_distance#flow.T_qc')).toBe('Distance to T_qc')
    expect(measureWords('live.cell.contact#flow.T')).toBe('Contact · T (tracked)')
    expect(summaryLegend('C', facts({ measure: 'flow.cell.edge_dist#tissue', pointKind: 'cell' })))
      .toContain('Edge distance · tissue of slow, directed and long migrating cells')
  })
  it('puts the legends under one heading', () => {
    expect(boardLegendsMarkdown('Board 1', ['x', 'y'])).toBe('## Board 1 — legends\n\nx\n\ny\n')
  })
})

// The letter drawn on a panel and the one its legend starts with are the same numbering: A, B, C… over the
// FILLED slots in slot order, so an empty slot between two plots does not leave a gap in the letters.
describe('panelLetters', () => {
  it('letters filled slots in order and skips empty ones', () => {
    expect(panelLetters([{}, null, {}, {}, null])).toEqual(['A', null, 'B', 'C', null])
  })
  it('runs past Z the way spreadsheet columns do', () => {
    const l = panelLetters(Array.from({ length: 28 }, () => ({})))
    expect([l[25], l[26], l[27]]).toEqual(['Z', 'AA', 'AB'])
  })
  it('is empty for an empty board', () => {
    expect(panelLetters([null, null])).toEqual([null, null])
  })
})

describe('stripDisplayLine — how an image strip displayed its intensities', () => {
  const frame = (cd4: [number, number], extra: Record<string, unknown> = {}) =>
    ({ snapshot: { layers: { CD4: { contrast_limits: cd4, visible: true }, ...extra } } })
  it('names each shown channel range and says every frame matched', () => {
    const hidden = { SHG: { contrast_limits: [0, 50], visible: false } }
    expect(stripDisplayLine([frame([120, 3400.4], hidden), frame([120, 3400.4], hidden)]))
      .toBe('Display ranges (linear): CD4 120–3400, the same in every frame.')
  })
  it('says the range was set per frame when frames differ', () => {
    expect(stripDisplayLine([frame([0, 1000]), frame([0, 2000])]))
      .toBe('Display ranges (linear): CD4 0–1000 / 0–2000, set per frame.')
  })
  it('keeps small normalised limits and leaves out the frames clause for one frame', () => {
    expect(stripDisplayLine([frame([0.01234, 0.5])])).toBe('Display ranges (linear): CD4 0.0123–0.5.')
  })
  it('is empty when no frame carries a range', () => {
    expect(stripDisplayLine([{}, { snapshot: { layers: {} } }])).toBe('')
  })
})
