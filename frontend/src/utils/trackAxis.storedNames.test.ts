// RESULT-REVIEW: result-428c0d4a
// A quadrant gate's child population names are STORED in the pop tree. Built from the display label,
// a cell obs measure's words ("Distance to T_qc (tracked)") replaced the column, dropping the run and
// namespace it was cut on (`flow.…#flow.T_qc` and `flow.…#live.T_qc` read the same). The naming label
// (`cellMeasureWords: false`, the gating store's `nameLabel`) keeps the stored column name.
import { describe, expect, it } from 'vitest'
import { measureColumnLabel } from './trackAxis'
import { quadrantRegions } from '../plots/splitGeometry'

const ctx = { channels: ['mean_intensity_0'], channelNames: ['CD4'] }
const name = (c: string) => measureColumnLabel(c, { ...ctx, cellMeasureWords: false }) ?? c

describe('stored quadrant names keep the measure column', () => {
  it('a cell obs measure names its quadrants by its stored column; a channel still by its name', () => {
    const x = 'live.cell.min_distance#flow.T_qc'
    expect(quadrantRegions(name(x), name('area')).map(r => r.name))
      .toEqual(expect.arrayContaining([`${x}+ area+`, `${x}- area-`]))
    expect(name('mean_intensity_0')).toBe('CD4')
    expect(name('flow.cell.min_distance#live.T_qc')).not.toBe(name('flow.cell.min_distance#flow.T_qc'))
  })
  it('the display label still reads in words', () => {
    expect(measureColumnLabel('live.cell.min_distance#flow.T_qc', ctx)).toBe('Distance to T_qc (tracked)')
  })
})
