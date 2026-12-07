import { describe, it, expect } from 'vitest'
import { plotDataToCsv, plotStatsToCsv, type CsvImageMeta } from './plot'
import type { PlotDataResponse, ComparisonsResult } from './types'

describe('plotDataToCsv — raw datapoint export', () => {
  it('emits one tidy row per datapoint with identity + the measure column', () => {
    const r: PlotDataResponse = {
      chartType: 'raw', measure: 'live.cell.speed', granularity: 'cell', series: [],
      rows: [
        { uID: 'img1', label: '1', value_name: 'A', pop: '/p', value: 1.5 },
        { uID: 'img1', label: '2', value_name: 'A', pop: '/p', value: 2.5 },
      ],
    }
    const csv = plotDataToCsv(r)
    const lines = csv.split('\n')
    expect(lines[0]).toBe('uID,label,value_name,pop,live.cell.speed')
    expect(lines[1]).toBe('img1,1,A,/p,1.5')
    expect(lines[2]).toBe('img1,2,A,/p,2.5')
    expect(lines).toHaveLength(3)
  })

  it('writes a replicate row as its replicate + images, never its key as a uID', () => {
    // per-replicate unit: two mice, mouse 2 imaged twice; the backend sends uID "" + the pooled images
    const r: PlotDataResponse = {
      chartType: 'raw', measure: 'speed', granularity: 'track', series: [],
      rows: [
        { uID: '', replicate: 'D1 × 1', imageUids: ['a'], n_images: 1, value_name: 'B', pop: '/p', value: 3 },
        { uID: '', replicate: 'D1 × 2', imageUids: ['b', 'c'], n_images: 2, value_name: 'B', pop: '/p', value: 5 },
      ],
    }
    const imgs: Record<string, { name: string; attr: Record<string, string> }> = {
      a: { name: 'img a', attr: { Date: 'D1', Mouse: '1', Geno: 'WT' } },
      b: { name: 'img b', attr: { Date: 'D1', Mouse: '2', Geno: 'KO' } },
      c: { name: 'img c', attr: { Date: 'D1', Mouse: '2', Geno: 'KO' } },
    }
    const meta: CsvImageMeta = { lookup: uid => imgs[uid] }
    expect(plotDataToCsv(r).split('\n')).toEqual([
      'replicate,n_images,value_name,pop,speed', 'D1 × 1,1,B,/p,3', 'D1 × 2,2,B,/p,5'])
    // the attributes the replicate's images share are one value; names list every image
    expect(plotDataToCsv(r, meta).split('\n')).toEqual([
      'replicate,n_images,image,Date,Geno,Mouse,value_name,pop,speed',
      'D1 × 1,1,img a,D1,WT,1,B,/p,3',
      'D1 × 2,2,img b; img c,D1,KO,2,B,/p,5'])
  })

  it('accepts a raw payload with `rows` but no `series` (backends before the empty `series` key)', () => {
    // plot_data.jl's raw branch used to return {chartType, measure, measureType, granularity, groupBy, rows}
    const r = {
      chartType: 'raw', measure: 'm', granularity: 'track', groupBy: null,
      rows: [{ uID: 'img1', label: '', track_id: 3, value_name: 'A', pop: '/p', value: 2 }],
    } as unknown as PlotDataResponse
    const meta: CsvImageMeta = { lookup: () => ({ name: 'Image 1', attr: { Treatment: 'X' } }) }
    expect(plotDataToCsv(r).split('\n')).toEqual(['uID,track_id,value_name,pop,m', 'img1,3,A,/p,2'])
    expect(plotDataToCsv(r, meta).split('\n')[1]).toBe('img1,Image 1,X,3,A,/p,2')
  })

  it('adds the groupBy column (named after it) only when groupBy is set', () => {
    const r: PlotDataResponse = {
      chartType: 'raw', measure: 'm', granularity: 'cell', groupBy: 'live.cell.hmm.state', series: [],
      rows: [{ uID: 'x', label: '7', value_name: 'A', pop: '/p', group: '2', value: 3 }],
    }
    const csv = plotDataToCsv(r)
    const [header, row] = csv.split('\n')
    expect(header).toBe('uID,label,value_name,pop,live.cell.hmm.state,m')
    expect(row).toBe('x,7,A,/p,2,3')
  })

  it('adds a track_id column only when a row carries one', () => {
    const r: PlotDataResponse = {
      chartType: 'raw', measure: 'live.track.speed', granularity: 'track', series: [],
      rows: [{ uID: 'x', track_id: '4', value_name: 'A', pop: '/_tracked', value: 9 }],
    }
    const header = plotDataToCsv(r).split('\n')[0]
    expect(header).toBe('uID,track_id,value_name,pop,live.track.speed')
  })

  it('drops identity columns that are empty for every row (no dead columns)', () => {
    // single image (uID all empty), track table (no label), groupBy present but never applied (group empty)
    const r: PlotDataResponse = {
      chartType: 'raw', measure: 'live.track.speed', granularity: 'track', groupBy: 'live.cell.hmm.state', series: [],
      rows: [
        { uID: '', track_id: '4', value_name: 'A', pop: '/_tracked', group: '', value: 9 },
        { uID: '', track_id: '5', value_name: 'A', pop: '/_tracked', group: '', value: 8 },
      ],
    }
    const lines = plotDataToCsv(r).split('\n')
    expect(lines[0]).toBe('track_id,value_name,pop,live.track.speed')   // uID + group dropped, no label
    expect(lines[1]).toBe('4,A,/_tracked,9')
  })

  it('population summary: empty label is dropped, keeping only useful columns', () => {
    const r: PlotDataResponse = {
      chartType: 'raw', measure: 'count', granularity: 'cell', series: [],
      rows: [
        { uID: 'x', value_name: 'A', pop: '/p', value: 12 },
        { uID: 'y', value_name: 'A', pop: '/p', value: 8 },
      ],
    }
    expect(plotDataToCsv(r).split('\n')[0]).toBe('uID,value_name,pop,count')
  })

  it('falls back to just the value column when there are no rows', () => {
    const r: PlotDataResponse = { chartType: 'raw', measure: '', granularity: 'cell', series: [], rows: [] }
    expect(plotDataToCsv(r)).toBe('value')
  })
})

describe('plotStatsToCsv — between-group hypothesis test sidecar', () => {
  const twoGroupCmp: ComparisonsResult = {
    test: 'mannwhitney', groups: ['WT', 'KO'], n: [8, 7],
    means: [4.2, 6.1], medians: [4.0, 6.3],
    statistic: 12.0, pValue: 0.003, significance: '**',
    methodNote: 'Mann-Whitney U (two-sided)',
    comparisonPairs: [],
  }
  const threeGroupCmp: ComparisonsResult = {
    test: 'kruskal', groups: ['A', 'B', 'C'], n: [10, 12, 11],
    means: [1.0, 3.0, 5.0], medians: [1.0, 3.0, 5.0],
    statistic: 15.5, pValue: 0.0004, significance: '***',
    methodNote: 'Kruskal-Wallis',
    comparisonPairs: [
      { a: 'A', b: 'B', pAdj: 0.02, significance: '*' },
      { a: 'A', b: 'C', pAdj: 0.0001, significance: '***' },
      { a: 'B', b: 'C', pAdj: 0.03, significance: '*' },
    ],
  }

  it('per-population letters say their scope — the CSV has no colour to tell the families apart', () => {
    const cmp: ComparisonsResult = { ...threeGroupCmp, groups: ['1 · OTI', '2 · OTI', '1 · gBT', '2 · gBT'],
      n: [5, 5, 5, 5], means: [1, 2, 3, 4], medians: [1, 2, 3, 4], statistic: NaN, pValue: NaN, significance: '',
      comparisonPairs: [], letters: ['a', 'b', 'a', 'a'], lettersScope: 'population' }
    const lines = plotStatsToCsv({ chartType: 'boxplot', measure: 'm', granularity: 'cell', series: [], comparisons: cmp }).split('\n')
    expect(lines).toContain('# Letters compare groups within each population only')
    expect(lines).toContain('name,n,mean,median,letter_within_population')
    expect(lines).toContain('1 · gBT,5,3,3,a')
    // one family: the plain letter column, no scope line
    const one = plotStatsToCsv({ chartType: 'boxplot', measure: 'm', granularity: 'cell', series: [],
      comparisons: { ...threeGroupCmp, letters: ['a', 'b', 'c'] } }).split('\n')
    expect(one).toContain('name,n,mean,median,letter')
    expect(one.some(l => l.includes('within each population'))).toBe(false)
  })

  it('a sliced metric names the value it held — two exports at different bands are not the same test', () => {
    const base = { chartType: 'boxplot' as const, measure: 'm', granularity: 'cell' as const, series: [], comparisons: twoGroupCmp }
    expect(plotStatsToCsv({ ...base, compare: 'pops', at: '-15 to 0' }).split('\n')).toContain('# Held band: -15 to 0')
    expect(plotStatsToCsv({ ...base, compare: 'slices', at: 'OTI' }).split('\n')).toContain('# Held population: OTI')
    expect(plotStatsToCsv(base).includes('# Held')).toBe(false)
  })

  it('emits nothing when the response carries no comparisons', () => {
    const r: PlotDataResponse = { chartType: 'boxplot', measure: 'live.cell.speed', granularity: 'cell', series: [] }
    expect(plotStatsToCsv(r)).toBe('')
  })

  it('two-group test: header block + summary + omnibus, no pairwise section', () => {
    const r: PlotDataResponse = { chartType: 'boxplot', measure: 'live.cell.speed', granularity: 'cell', series: [], comparisons: twoGroupCmp }
    const csv = plotStatsToCsv(r)
    // header comment block (metadata)
    expect(csv).toMatch(/^# Cecelia — between-group hypothesis test/)
    expect(csv).toContain('# Chart: boxplot / live.cell.speed')
    expect(csv).toContain('# Test: Mann-Whitney U (two-sided)')
    expect(csv).toContain('# Groups: 2')
    // group summary block
    expect(csv).toContain('# Group summary\nname,n,mean,median\nWT,8,4.2,4\nKO,7,6.1,6.3')
    // omnibus block
    expect(csv).toContain('# Omnibus\nstatistic,p_value,significance\n12,0.003,**')
    // no pairwise (2-group case)
    expect(csv).not.toContain('# Pairwise')
  })

  it('multi-group test: pairwise block appears with Bonferroni-adjusted rows', () => {
    const r: PlotDataResponse = { chartType: 'boxplot', measure: 'm', granularity: 'cell', series: [], comparisons: threeGroupCmp }
    const csv = plotStatsToCsv(r)
    expect(csv).toContain('# Group summary\nname,n,mean,median\nA,10,1,1\nB,12,3,3\nC,11,5,5')
    expect(csv).toContain('# Pairwise (Bonferroni-adjusted)\na,b,p_adj,significance\nA,B,0.02,*\nA,C,0.0001,***\nB,C,0.03,*')
  })

  it('escapes labels that contain commas / quotes / newlines', () => {
    const cmp: ComparisonsResult = {
      test: 'mannwhitney', groups: ['a,b', 'c "d"'], n: [3, 3],
      means: [1, 2], medians: [1, 2], statistic: 1, pValue: 0.5, significance: 'ns',
      methodNote: 'Mann-Whitney U (two-sided)',
      comparisonPairs: [],
    }
    const r: PlotDataResponse = { chartType: 'boxplot', measure: 'm', granularity: 'cell', series: [], comparisons: cmp }
    const csv = plotStatsToCsv(r)
    expect(csv).toContain('"a,b",3,1,1')
    expect(csv).toContain('"c ""d""",3,2,2')
  })

  it('leaves numeric fields blank rather than emitting NaN when missing', () => {
    const cmp: ComparisonsResult = {
      test: 'ttest', groups: ['x', 'y'], n: [5, 5],
      means: [1, 2], medians: [1, 2], statistic: NaN, pValue: 0.5, significance: 'ns',
      methodNote: "Welch's t-test (two-sided)", comparisonPairs: [],
    }
    const r: PlotDataResponse = { chartType: 'boxplot', measure: 'm', granularity: 'cell', series: [], comparisons: cmp }
    const csv = plotStatsToCsv(r)
    // statistic missing → blank column, still comma-separated
    expect(csv).toContain('# Omnibus\nstatistic,p_value,significance\n,0.5,ns')
  })
})

describe('plotDataToCsv — image name + attributes (CsvImageMeta)', () => {
  const images: Record<string, { name: string; attr?: Record<string, string> }> = {
    a: { name: 'M1_WT', attr: { Treatment: 'WT', Mouse: '1' } },
    b: { name: 'M2_KO', attr: { Treatment: 'KO', Day: '3' } },
    c: { name: 'Clash', attr: { pop: 'x' } },
  }
  const meta: CsvImageMeta = { lookup: uid => images[uid] }

  it('raw: puts image + the sorted union of attributes right after uID; missing values blank', () => {
    const r: PlotDataResponse = {
      chartType: 'raw', measure: 'm', granularity: 'cell', series: [],
      rows: [
        { uID: 'a', label: '1', value_name: 'A', pop: '/p', value: 1 },
        { uID: 'b', label: '2', value_name: 'A', pop: '/p', value: 2 },
      ],
    }
    const lines = plotDataToCsv(r, meta).split('\n')
    expect(lines[0]).toBe('uID,image,Day,Mouse,Treatment,label,value_name,pop,m')
    expect(lines[1]).toBe('a,M1_WT,,1,WT,1,A,/p,1')
    expect(lines[2]).toBe('b,M2_KO,3,,KO,2,A,/p,2')
  })

  it('without meta the table is unchanged (the toggle off)', () => {
    const r: PlotDataResponse = {
      chartType: 'raw', measure: 'm', granularity: 'cell', series: [],
      rows: [{ uID: 'a', label: '1', value_name: 'A', pop: '/p', value: 1 }],
    }
    expect(plotDataToCsv(r).split('\n')[0]).toBe('uID,label,value_name,pop,m')
  })

  it('single image: rows without uID resolve via defaultUid, image block leads', () => {
    const r: PlotDataResponse = {
      chartType: 'raw', measure: 'm', granularity: 'track', series: [],
      rows: [{ uID: '', track_id: '4', value_name: 'A', pop: '/t', value: 9 }],
    }
    const lines = plotDataToCsv(r, { ...meta, defaultUid: 'a' }).split('\n')
    expect(lines[0]).toBe('image,Mouse,Treatment,track_id,value_name,pop,m')
    expect(lines[1]).toBe('M1_WT,1,WT,4,A,/t,9')
  })

  it('no uID resolves → no dead image columns', () => {
    const r: PlotDataResponse = {
      chartType: 'raw', measure: 'm', granularity: 'cell', series: [],
      rows: [{ uID: 'zzz', value_name: 'A', pop: '/p', value: 1 }],
    }
    expect(plotDataToCsv(r, meta).split('\n')[0]).toBe('uID,value_name,pop,m')
  })

  it('an attribute named like an identity column is prefixed attr_', () => {
    const r: PlotDataResponse = {
      chartType: 'raw', measure: 'm', granularity: 'cell', series: [],
      rows: [{ uID: 'c', value_name: 'A', pop: '/p', value: 1 }],
    }
    expect(plotDataToCsv(r, meta).split('\n')[0]).toBe('uID,image,attr_pop,value_name,pop,m')
  })

  it('an attribute named like a value column is prefixed too (aggregate + raw)', () => {
    const m: CsvImageMeta = { lookup: uid => uid === 'v' ? { name: 'V', attr: { Count: 'x', m: 'y' } } : null }
    const agg = { chartType: 'count', granularity: 'cell',
                  series: [{ uID: 'v', value_name: 'A', pop: '/p', value: 3 }] } as PlotDataResponse
    expect(plotDataToCsv(agg, m).split('\n')[0]).toBe('uID,image,attr_Count,m,value_name,pop,count')
    const raw: PlotDataResponse = { chartType: 'raw', measure: 'm', granularity: 'cell', series: [],
                                    rows: [{ uID: 'v', value_name: 'A', pop: '/p', value: 1 }] }
    expect(plotDataToCsv(raw, m).split('\n')[0]).toBe('uID,image,Count,attr_m,value_name,pop,m')
  })

  it('aggregated charts carry the same block per series', () => {
    const r = {
      chartType: 'count', granularity: 'cell',
      series: [{ uID: 'a', value_name: 'A', pop: '/p', value: 5 }, { uID: 'b', value_name: 'A', pop: '/p', value: 7 }],
    } as unknown as PlotDataResponse
    const lines = plotDataToCsv(r, meta).split('\n')
    expect(lines[0]).toBe('uID,image,Day,Mouse,Treatment,value_name,pop,count')
    expect(lines[2]).toBe('b,M2_KO,3,,KO,A,/p,7')
  })
})
