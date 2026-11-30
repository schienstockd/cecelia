import { describe, it, expect } from 'vitest'
import { cellMeasureLabel, cellMeasureKind, parseCellMeasure, rawNameTip } from './cellMeasureLabel'

// Real column names as the writers produce them (regionEdge.jl, cellContacts.jl / contact_targets.jl,
// aggregate_runs.jl, track_measures.jl, track_windows.jl, hmm_states.jl, hmm_transitions.jl). Expected
// labels follow the rule: the measure in words, then its run / target (a contact target without its
// `flow.`/`live.` namespace), `(tracked)` only on a spatial measure banked under `live.`.
const TABLE: [string, string][] = [
  ['flow.cell.edge_dist#regions.loc',            'Edge distance · regions.loc'],
  ['live.cell.edge_dist#regions.loc',            'Edge distance · regions.loc (tracked)'],
  ['flow.cell.inside#tissue',                    'Inside · tissue'],
  ['live.cell.min_distance#flow.T_qc',           'Distance to T_qc (tracked)'],
  ['flow.cell.min_distance#flow.T_qc',           'Distance to T_qc'],
  ['flow.cell.contact#flow.B_T',                 'Contact · B_T'],
  ['live.cell.contact#live.T_qc_tracked',        'Contact · T_qc_tracked (tracked)'],
  ['flow.cell.contact#flow.B_DC+B_T',            'Contact · B_DC+B_T'],
  ['flow.cell.contact_id#flow.B_T',              'Contact ID · B_T'],
  ['live.cell.approach#flow.B_T',                'Approach · B_T (tracked)'],
  ['flow.cell.contained_by#flow.B_T',            'Enclosed by B_T'],
  ['flow.cell.contains_n#flow.B_T',              'Contains · B_T'],
  ['flow.cell.is.aggregate',                     'Aggregated'],
  ['flow.cell.is.aggregate#clumps',              'Aggregated · clumps'],
  ['live.cell.is.isolated#clumps',               'Isolated · clumps (tracked)'],
  ['flow.cell.aggregate.id#clumps',              'Aggregate ID · clumps'],
  ['live.cell.hmm.state.movement_3',             'HMM state · movement_3'],
  ['live.cell.hmm.transitions.movement',         'HMM transitions · movement'],
  ['live.cell.speed',                            'Speed'],
  ['live.cell.angle',                            'Angle'],
  ['live.cell.window.straightness',              'Window straightness'],
]

describe('cellMeasureLabel', () => {
  it.each(TABLE)('%s → %s', (col, want) => {
    expect(cellMeasureLabel(col)).toBe(want)
  })

  it('never shows the words flow or live', () => {
    for (const [col] of TABLE) expect(cellMeasureLabel(col)).not.toMatch(/\b(flow|live)\b/)
  })

  it('falls back to the raw name for anything it does not know', () => {
    for (const col of ['area', 'mean_intensity_2', 'clusters.leiden', 'regions.immune', 'track_id',
                       'live.track.speed', 'flow.cell.something_new', 'live.cell.hmm.state.',
                       'spatial.lens.blob', 'CD4'])
      expect(cellMeasureLabel(col)).toBe(col)
  })
})

describe('cellMeasureKind / parseCellMeasure', () => {
  it('sorts spatial readouts from behaviour whatever the namespace', () => {
    expect(cellMeasureKind('live.cell.contact#flow.B_T')).toBe('spatial')
    expect(cellMeasureKind('flow.cell.edge_dist#x')).toBe('spatial')
    expect(cellMeasureKind('live.cell.speed')).toBe('behaviour')
    expect(cellMeasureKind('live.cell.hmm.state.movement')).toBe('behaviour')
    expect(cellMeasureKind('clusters.leiden')).toBeNull()
  })

  it('says whether the measure was computed over tracked cells', () => {
    expect(parseCellMeasure('live.cell.min_distance#flow.T_qc')?.tracked).toBe(true)
    expect(parseCellMeasure('flow.cell.min_distance#flow.T_qc')?.tracked).toBe(false)
  })
})

describe('rawNameTip', () => {
  it('shows the stored name only when the label hides it', () => {
    expect(rawNameTip('live.cell.speed', 'Speed')).toBe('live.cell.speed')
    expect(rawNameTip('area', 'area')).toBe('')
  })
})
