// "Bout duration" (plot spec bout_duration, chartType 'survival'): the pure halves of the panel and the
// renderer — the steps the chart draws, the line under it and the CSV. The server estimates the curves
// (Kaplan-Meier, app/src/plotting/bout_duration.jl); nothing is estimated here.

import type { PlotDataResponse, PlotSeries } from '../plots/types'
import { sig3 } from './tissueExtent'

/** One curve: a series' pooled bouts, or one image's / replicate's. Times in minutes. */
export interface BoutCurve {
  /** '' for the pooled curve, else the image or replicate */
  unit: string
  time: number[]; survival: number[]; atRisk: number[]; events: number[]
  /** durations of bouts whose end was not seen */
  cutAt: number[]
  /** null = the curve never reaches one half */
  median: number | null
  /** the longest any bout was followed; null without bouts */
  followed: number | null
  n: number
}

export interface BoutStep { series: string; group: string; curve: string; x: number; y: number }

const drawn = (s: PlotSeries): BoutCurve[] => (s.boutCurves ?? []).filter(c => c.n > 0)

/** The share still going at time `t` (after the bouts that ended at `t`). */
export function survivalAt(c: Pick<BoutCurve, 'time' | 'survival'>, t: number): number {
  let y = 1
  for (let i = 0; i < c.time.length && c.time[i]! <= t; i++) y = c.survival[i]!
  return y
}

/** Points for a step-after line: from (0, 1), a drop at each end, held to the longest time followed. */
export function boutSteps(series: readonly PlotSeries[], keyOf: (s: PlotSeries) => string): BoutStep[] {
  const rows: BoutStep[] = []
  series.forEach((s, si) => drawn(s).forEach(c => {
    const at = { series: keyOf(s), group: s.group ?? '', curve: `${si}|${c.unit}` }
    rows.push({ ...at, x: 0, y: 1 })
    c.time.forEach((t, i) => rows.push({ ...at, x: t, y: c.survival[i]! }))
    const last = c.time[c.time.length - 1] ?? 0
    if (c.followed != null && c.followed > last) rows.push({ ...at, x: c.followed, y: survivalAt(c, c.followed) })
  }))
  return rows
}

/** A tick where bouts were cut short, on their own curve. */
export function boutCuts(series: readonly PlotSeries[], keyOf: (s: PlotSeries) => string): BoutStep[] {
  return series.flatMap((s, si) => drawn(s).flatMap(c => c.cutAt.map(t =>
    ({ series: keyOf(s), group: s.group ?? '', curve: `${si}|${c.unit}`, x: t, y: survivalAt(c, t) }))))
}

const min = (x: number) => `${sig3(x)} min`

/** "median 3 min", or how far the bouts were followed when the median was not reached. */
export function boutMedianText(s: PlotSeries): string {
  if (!drawn(s).length) return 'no bout with a seen start'
  if (s.median != null) return `median ${min(s.median)}`
  return s.followed == null ? 'median not reached' : `median not reached by ${min(s.followed)}`
}

/** One series as the line under the plot states it, with what its curve leaves out. */
export function boutSeriesText(s: PlotSeries, noun: { one: string; many: string } | null): string {
  const n = s.n ?? 0, out = s.nLeftOut ?? 0
  const units = noun ? `, ${s.nUnits ?? 0} ${s.nUnits === 1 ? noun.one : noun.many}` : ''
  const cut = out ? `, ${out} left out: start not seen` : ''
  return `${boutMedianText(s)} (${n} ${n === 1 ? 'bout' : 'bouts'}${units}${cut})`
}

/** The line under the plot: every series, named when there is more than one. `noun` = the unit, null when bouts are pooled. */
export function boutNote(r: Pick<PlotDataResponse, 'series'> | null | undefined, labels: readonly string[],
                         noun: { one: string; many: string } | null): string {
  const ss = r?.series ?? []
  return ss.map((s, i) => (ss.length > 1 ? `${labels[i] ?? s.pop}: ` : '') + boutSeriesText(s, noun)).join(' · ')
}

/** How many bouts the curves rest on and how many they leave out, over all series: shown without hovering,
 *  since most can be left out where contacts outlast the tracks. */
export function boutCountText(r: Pick<PlotDataResponse, 'series'> | null | undefined): string {
  const sum = (of: (s: PlotSeries) => number | null | undefined) => (r?.series ?? []).reduce((a, s) => a + (of(s) ?? 0), 0)
  const n = sum(s => s.n), out = sum(s => s.nLeftOut)
  return `${n} ${n === 1 ? 'bout' : 'bouts'}${out ? ` · ${out} left out: already running when the track started` : ''}`
}

/** The CSV of what the chart drew: one row per curve × drop, or one with no time for a curve that has none. */
export function boutDurationCsv(r: PlotDataResponse): { header: string[]; rows: unknown[][] } {
  return {
    header: ['uID', 'value_name', 'pop', 'level', 'unit', 'time_min', 'share_still_going', 'at_risk', 'ended',
             'curve_median_min', 'curve_followed_min', 'curve_bouts', 'series_median_min', 'series_bouts_left_out'],
    rows: r.series.flatMap(s => (s.boutCurves ?? []).flatMap(c => {
      const id = [s.uID ?? '', s.value_name, s.pop, s.group ?? '', c.unit]
      const tail = [c.median, c.followed, c.n, s.median ?? null, s.nLeftOut ?? 0]
      return c.time.length
        ? c.time.map((t, i) => [...id, t, c.survival[i], c.atRisk[i], c.events[i], ...tail])
        : [[...id, null, null, null, null, ...tail]]
    })),
  }
}
