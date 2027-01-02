// RESULT-REVIEW: result-27cc39e0
// With one curve per image the median is over the images' own medians, so the text handed to Claude names them.
import { describe, it, expect } from 'vitest'
import { plotSummaryText } from './plotSummary'
import type { PlotDataResponse } from '../plots/types'

describe('plot summary of bout durations', () => {
  // four bouts of 1 min in one image, one of 10 and one of 5 in two others: pooled 1 min, per image 5
  const curve = (unit: string, median: number, n: number) =>
    ({ unit, time: [median], survival: [0], atRisk: [n], events: [n], cutAt: [], median, followed: median, n })
  const r = { chartType: 'survival', measure: 'live.cell.contact#dc./qc', scope: 'summarised', statUnit: 'image',
              series: [{ pop: 'B/A', value_name: 'B', n: 6, nUnits: 3, nLeftOut: 0, median: 5, followed: 10,
                         boutCurves: [curve('u1', 1, 4), curve('u2', 10, 1), curve('u3', 5, 1)] }] } as unknown as PlotDataResponse
  it('names the unit behind the median', () => {
    expect(plotSummaryText(r)).toContain("median 5 min (6 bouts, 3 images), the median of the images' own medians")
    expect(plotSummaryText(r, u => u, { one: 'mouse', many: 'mice' })).toContain('(6 bouts, 3 mice)')
  })
  it('does not when bouts are pooled', () => {
    expect(plotSummaryText({ ...r, statUnit: 'individual' })).not.toContain('images)')
  })
})
