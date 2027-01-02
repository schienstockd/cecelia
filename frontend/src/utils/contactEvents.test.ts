import { describe, expect, it } from 'vitest'
import { contactFlags, eventAxisLabel, eventEmptyText, eventLines, eventNote, eventTitle, eventView, withMovement,
         type EventCount } from './contactEvents'
import { buildPlotOptions, plotDataToCsv, superplotCellsCut } from '../plots/plot'
import { summaryLegend } from './panelLegend'
import { plotSummaryText } from './plotSummary'
import type { PlotDataResponse } from '../plots/types'

const count = (o: Partial<EventCount> = {}): EventCount => ({ pop: 'B/_tracked', value_name: 'B', uID: '', phase: 'before', n: 8, nTracks: 7, nImages: 4,
  leftOut: { otherBout: 15, startUnseen: 84, notMeasured: 9 }, value: 7.09, reference: 5.87, speed: 7.09, ...o })
const reply = (o: Partial<PlotDataResponse> = {}): PlotDataResponse => ({ chartType: 'boxplot', measure: 'speed', granularity: 'track', eventView: 'before',
  eventReadout: 'value', spans: [2, 2], series: [], eventCounts: [count()], ...o } as PlotDataResponse)

describe('what the panel says', () => {
  it('states the contacts shown and, most common first, why the others are not', () => {
    expect(eventLines(reply())).toEqual(['8 contacts, 7 tracks, 4 images',
      '108 left out: 84 start not seen, 15 another contact nearby, 9 window not fully measured'])
  })
  it('says what is left out of each group, as groups can lose unequal shares', () => {
    const r = reply({ eventCounts: [count({ uID: 'WT', n: 1, nTracks: 1, nImages: 1, leftOut: { startUnseen: 3 } }),
                                    count({ uID: 'KO', leftOut: { startUnseen: 1, tooShort: 1 } })] })
    expect(eventLines(r)).toEqual(['WT: 1 contact, 1 track, 1 image · 3 left out', 'KO: 8 contacts, 7 tracks, 4 images · 2 left out',
      '5 left out: 4 start not seen, 1 too short'])
    expect(eventNote(r)).toContain('WT: 1 contact, 1 track, 1 image, 3 left out (start not seen)')
  })
  it('names populations as the axis does when there are several', () => {
    const r = reply({ eventCounts: [count({ pop: 'B/qc/A' }), count({ pop: 'B/qc/C', leftOut: {} })] })
    expect(eventLines(r)[0]).toBe('A: 8 contacts, 7 tracks, 4 images · 108 left out')
  })
  it('counts a contact once when its phases stand side by side', () => {
    const r = reply({ eventView: 'phases', eventCounts: (['before', 'during', 'after'] as const).map(phase => count({ phase, n: 2, leftOut: { endUnseen: 3 } })) })
    expect(eventLines(r)).toEqual(['2 contacts, 7 tracks, 4 images', '3 left out: end not seen'])
    expect(eventNote(r)).toContain('contacts with every phase only')
  })
  it('gives the plain values behind a difference, and the speeds straightness is read with', () => {
    expect(eventLines(reply({ eventReadout: 'difference' })).at(-1)).toBe('Mean with vs without contact: 7.09 vs 5.87')
    expect(eventLines(reply({ measure: 'straightness' })).at(-1)).toBe('Mean speed (µm/min): 7.09')
    expect(eventLines(reply()).join()).not.toContain('Mean')
  })
  it('gives totals when there are too many groups for a line each', () => {
    const r = reply({ eventCounts: [1, 2, 3, 4, 5].map(i => count({ uID: `g${i}`, n: 1, leftOut: {} })) })
    expect(eventLines(r)).toEqual(['5 contacts shown'])
  })
  it('says why nothing can be shown', () => {
    expect(eventEmptyText(null, false)).toContain('Run Cell contacts first')
    expect(eventEmptyText(reply({ eventCounts: [count({ n: 0 })] }), true)).toBe('None of 108 contacts can be shown: 84 start not seen, ' +
      '15 another contact nearby, 9 window not fully measured. Most contacts outlast their track; a smaller contact distance can show more whole ones.')
    expect(eventEmptyText(reply({ eventCounts: [count({ n: 0, leftOut: { notMeasured: 3, startUnseen: 1 } })] }), true)).toContain('A shorter Around shows more.')
    expect(eventEmptyText(reply({ eventCounts: [] }), true)).toBe('These cells have no contacts.')
    // the setting took every image out: the cells do have contacts
    expect(eventEmptyText(reply({ eventCounts: [], unevenImages: { images: ['a', 'b'], leftOut: true } }), true)).toContain('Shared images only')
  })
  it('says when some images are read in 2D and others in 3D', () => {
    expect(eventNote(reply({ nInPlane: 4, nIn3D: 3 }))).toContain('4 images in 2D, 3 in 3D')
    expect(eventNote(reply({ nInPlane: 4, nIn3D: 0 }))).not.toContain('2D')
  })
  it('notes the minutes measured, which whole frames can change', () => {
    expect(eventNote(reply({ spans: [1.8, 2.1] }))).toContain('1.8–2.1 min around')
    expect(eventNote(reply({ eventView: 'during' }))).not.toContain('around')
  })
})

describe('what is offered', () => {
  it('has no during for straightness', () => {
    expect(eventView('during', 'straightness')).toBe('before')
    expect(eventView('during', 'speed')).toBe('during')
    expect(eventView('phases', 'straightness')).toBe('phases')
    expect(eventView(undefined, 'speed')).toBe('before')
  })
  it('offers the contact flags only, not their ids or distances', () => {
    expect(contactFlags(['live.cell.contact_id#live./T', 'live.cell.contact#live./T', 'live.cell.min_distance#live./T', 'track_id'])).toEqual(['live.cell.contact#live./T'])
  })
  it('puts movement in front of the image columns', () => {
    const g = withMovement([{ title: 'Channels', options: [{ value: 'CD4' }] }], ['speed'], () => 'Speed')
    expect(g.map(x => x.title)).toEqual(['Movement', 'Channels'])
    expect(withMovement(null, ['speed'], () => 'Speed')).toHaveLength(1)
  })
  it('names the axis by phase and unit, and the side-by-side plot by what it holds', () => {
    expect(eventAxisLabel('speed', 'Speed', 'value', 'before')).toBe('Speed before contact (µm/min)')
    expect(eventAxisLabel('CD4', 'CD4', 'difference', 'phases')).toBe('CD4 difference')
    expect(eventTitle('Around a contact', 'phases')).toBe('Around a contact: complete contacts only')
    expect(eventTitle('Around a contact', 'after')).toBe('Around a contact')
  })
})

describe('what it exports', () => {
  const r = reply({ chartType: 'raw', eventRows: [
    { uID: 'u1', value_name: 'B', pop: 'B/_tracked', track_id: 3, event: 1, first: 5, last: 9, phase: 'before', lo: 0, hi: 4, value: 2.5, reference: 2, n_reference: 6, reason: '' },
    { uID: 'u1', value_name: 'B', pop: 'B/_tracked', track_id: 4, event: 1, first: 0, last: 9, phase: 'before', lo: 0, hi: 0, value: null, reference: null, n_reference: 0, reason: 'startUnseen' }] } as never)
  it('writes every contact, the left-out ones with their reason', () => {
    const [head, a, b] = plotDataToCsv(r, { lookup: () => ({ name: 'M1', attr: { Mouse: 'a' } }) as never, defaultUid: null }).split('\n')
    expect(head).toBe('uID,image,Mouse,value_name,pop,track_id,contact,contact_first_frame,contact_last_frame,phase,from_frame,to_frame,speed,speed_without_contact,tracks_without_contact,left_out')
    expect(a).toBe('u1,M1,a,B,B/_tracked,3,1,5,9,before,0,4,2.5,2,6,')
    expect(b).toMatch(/,start not seen$/)
  })
  it('tells an assistant and a figure legend what is drawn and left out', () => {
    const series = [{ pop: 'B/_tracked', value_name: 'B', uID: '', n: 4, median: 1 }] as never
    expect(plotSummaryText(reply({ series, eventReadout: 'difference' }))).toContain('before a contact, difference from tracks without contact: 8 contacts')
    const f = { plot: 'Around a contact', measure: 'Speed', chart: 'boxplot', series: [{ pop: 'B/_tracked', n: 4 }], pointKind: 'track' as const,
                statUnit: 'image' as const, imageAgg: 'mean' as const, unitNoun: { one: 'image', many: 'images' }, test: '' }
    expect(summaryLegend('A', { ...f, events: { note: '8 contacts', view: 'before', difference: true } }))
      .toContain('Before each contact, minus the tracks without contact at the same time: 8 contacts.')
  })
  it('keeps zero on the axis of a difference that is all below it', async () => {
    const Plot = await import('@observablehq/plot')
    const series = [{ pop: 'B/_tracked', value_name: 'B', uID: '', group: '', n: 2, mean: -4, median: -4, q1: -5, q3: -3, lower: -5, upper: -3, points: [-5, -3] }]
    const o = (buildPlotOptions as unknown as (p: unknown, r: unknown, o: unknown) => { y: { domain: number[] } })(Plot, reply({ series } as never),
      { chartType: 'boxplot', byImage: false, normalize: false, errorMetric: 'sd', colorOf: () => '#000', nonNegative: false, zeroLine: true, yMin: '', yMax: '', legend: false })
    expect(o.y.domain[0]).toBeLessThanOrEqual(-5)
    expect(o.y.domain[1]).toBe(0)
  })
  it('keeps the whole error bar and every image mean of a difference on the axis', async () => {
    const Plot = await import('@observablehq/plot')
    const opts = { byImage: false, normalize: false, errorMetric: 'sd', colorOf: () => '#000', nonNegative: false, zeroLine: true, yMin: '', yMax: '', legend: false }
    const domain = (s: object, o: object) => (buildPlotOptions as unknown as (p: unknown, r: unknown, o: unknown) => { y: { domain: number[] } })(Plot,
      reply({ series: [{ pop: 'B/_tracked', value_name: 'B', uID: '', group: '', n: 2, ...s }] } as never), { ...opts, ...o }).y.domain
    expect(domain({ value: -0.4, sd: 1 }, { chartType: 'bar' })[0]).toBe(-1.4)
    const mice = { mean: 2, median: 2, q1: 1, q3: 3, lower: 1, upper: 3, points: [1, 3], pointUnits: ['a', 'b'], cellPoints: [-8, 10, 1, 12], cellUnits: ['a', 'a', 'b', 'b'] }
    const d = domain(mice, { chartType: 'boxplot' })
    expect(d[0]).toBe(-8)
    expect(d[1]).toBeGreaterThan(12)
    expect(superplotCellsCut(reply({ series: [mice] } as never), { ...opts, chartType: 'boxplot' } as never)).toBe(false)
  })
})
