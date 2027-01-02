// "Around a contact" (plot spec contact_events): the pure halves of the panel. Which phase a plot shows, the words
// for what is on it and what is left out, and the CSV. The server finds the events and averages them
// (app/src/plotting/contact_events.jl); docs/TRACKING.md → *Around a contact* has the rules.

import type { PlotDataResponse } from '../plots/types'
import { discoverObsMeasures } from '../plots/obsMeasures'
import { popRowLabels } from './popName'
import type { SearchGroup } from './searchSelect'
import { sig3 } from './tissueExtent'

export type EventPhase = 'before' | 'during' | 'after'
export type EventView = EventPhase | 'phases'
export type EventReadout = 'value' | 'difference'
export type EventLeftOut = 'startUnseen' | 'endUnseen' | 'otherBout' | 'notMeasured' | 'tooShort' | 'noReference'

/** What stands behind one series and phase (the response's `eventCounts`), those with nothing drawn included. */
export interface EventCount {
  pop: string; value_name: string; uID?: string; phase: EventPhase
  /** contacts shown, and the tracks and images they are of */
  n: number; nTracks: number; nImages: number
  leftOut: Partial<Record<EventLeftOut, number>>
  /** the plain mean over the same units as the dots, the tracks without a contact beside it, and the speed; null = none */
  value: number | null; reference: number | null; speed: number | null
}

/** One contact in one phase (`raw: true` → `eventRows`), for the CSV. */
export type EventRow = Record<string, string | number | null>

export const EVENT_VIEWS: { value: EventView; label: string }[] = [
  { value: 'before', label: 'Before' }, { value: 'during', label: 'During' }, { value: 'after', label: 'After' },
  { value: 'phases', label: 'All phases' }]

const UNITS: Record<string, string> = { speed: 'µm/min', turningAngle: '°' }

/** Straightness falls with length and contacts differ in length, so it has no value during one. */
export const hasDuring = (measure: string): boolean => measure !== 'straightness'

/** The view drawn: the picked one, or *before* where the measure has no *during*. */
export const eventView = (picked: EventView | undefined, measure: string): EventView =>
  picked === 'during' && !hasDuring(measure) ? 'before' : picked ?? 'before'

/** The y axis: the measure, the phase when the plot has one, and the unit. */
export function eventAxisLabel(measure: string, label: string, readout: EventReadout, view: EventView): string {
  return label + (readout === 'difference' ? ' difference' : '') + (view === 'phases' ? '' : ` ${view} contact`) +
    (UNITS[measure] ? ` (${UNITS[measure]})` : '')
}

/** With the phases side by side the title says that only contacts with all of them are in it. */
export const eventTitle = (title: string, view: EventView): string => (view === 'phases' ? `${title}: complete contacts only` : title)

const WHY: Record<EventLeftOut, string> = {
  startUnseen: 'start not seen', endUnseen: 'end not seen', otherBout: 'another contact nearby',
  notMeasured: 'window not fully measured', tooShort: 'too short', noReference: 'no track without contact to compare' }

const many = (n: number, one: string) => `${n} ${one}${n === 1 ? '' : 's'}`
const leftOutOf = (c: EventCount) => Object.values(c.leftOut).reduce((a, n) => a + n, 0)

/** One entry per series: with the phases side by side each series' phases hold the same contacts. */
function perSeries(r: Pick<PlotDataResponse, 'eventCounts'>): EventCount[] {
  const seen = new Set<string>()
  return (r.eventCounts ?? []).filter(c => {
    const k = [c.value_name, c.pop, c.uID].join('|')
    return !seen.has(k) && !!seen.add(k)
  })
}

const reasons = (cs: readonly EventCount[]): string => {
  const sum = new Map<EventLeftOut, number>()
  for (const c of cs) for (const [k, n] of Object.entries(c.leftOut) as [EventLeftOut, number][]) sum.set(k, (sum.get(k) ?? 0) + n)
  // one reason covers them all: its count would repeat the total in front of it
  return [...sum].sort((a, b) => b[1] - a[1]).map(([k, n]) => (sum.size > 1 ? `${n} ${WHY[k]}` : WHY[k])).join(', ')
}

const shown = (c: EventCount): string => `${many(c.n, 'contact')}, ${many(c.nTracks, 'track')}, ${many(c.nImages, 'image')}`
/** What tells a series apart: its group, and its population (named as on the axis) when there is more than one. */
function nameOf(c: EventCount, all: readonly EventCount[]): string {
  const group = new Set(all.map(x => x.uID ?? '')).size > 1 ? c.uID : ''
  const pops = [...new Map(all.map(x => [x.pop, { vn: x.value_name, path: x.pop.slice(x.value_name.length) }]))]
  const pop = pops.length > 1 ? popRowLabels(pops.map(p => p[1]), { tracks: true })[pops.findIndex(p => p[0] === c.pop)] : ''
  return [group, pop].filter(Boolean).join(' ')
}

// past this many series the lines would crowd out the chart, so the totals stand there and the footer has each
const MAX_LINES = 4

/** The lines under the chart, always shown: most contacts can be left out where tracks are short, and unequally
 *  between groups. Straightness comes with the speeds, a difference with the plain values behind it. */
export function eventLines(r: PlotDataResponse | null | undefined): string[] {
  const all = r ? perSeries(r) : []
  if (!r || !all.length) return []
  const name = (c: EventCount) => (nameOf(c, all) ? `${nameOf(c, all)}: ` : '')
  const out = all.reduce((a, c) => a + leftOutOf(c), 0)
  const lines = all.length > MAX_LINES
    ? [`${all.reduce((a, c) => a + c.n, 0)} contacts shown`]
    : all.map(c => `${name(c)}${shown(c)}${all.length > 1 ? ` · ${leftOutOf(c)} left out` : ''}`)
  if (out) lines.push(`${out} left out: ${reasons(all)}`)
  return [...lines, ...eventValues(r)]
}

/** The speeds straightness is read with, or the plain values behind a difference. */
export function eventValues(r: PlotDataResponse): string[] {
  const cs = (r.eventCounts ?? []).filter(c => c.n > 0), all = perSeries(r)
  const at = (c: EventCount) => [nameOf(c, all), r.eventView === 'phases' ? c.phase : ''].filter(Boolean).join(' ')
  const list = (of: (c: EventCount) => string | null) => cs.map(c => { const v = of(c); return v && `${at(c)} ${v}`.trim() }).filter(Boolean).join(', ')
  const out: string[] = []
  if (r.eventReadout === 'difference') {
    const v = list(c => (c.value == null || c.reference == null ? null : `${sig3(c.value)} vs ${sig3(c.reference)}`))
    if (v) out.push(`Mean with vs without contact: ${v}`)
  }
  if (r.measure === 'straightness') {
    const v = list(c => (c.speed == null ? null : sig3(c.speed)))
    if (v) out.push(`Mean speed (µm/min): ${v}`)
  }
  return out
}

/** Every series with its own reasons, for the footer, the export and the figure legend. */
export function eventNote(r: PlotDataResponse | null | undefined): string {
  const all = r ? perSeries(r) : []
  if (!r || !all.length) return ''
  const head = r.eventView === 'phases' ? 'contacts with every phase only' : ''
  const per = all.map(c => `${nameOf(c, all) ? `${nameOf(c, all)}: ` : ''}${shown(c)}${leftOutOf(c) ? `, ${leftOutOf(c)} left out (${reasons([c])})` : ''}`)
  return [head, ...per, ...eventValues(r), eventSpan(r), eventDimsNote(r)?.text].filter(Boolean).join(' · ')
}

/** Movement read in the plane on some images and in 3D on others: a speed in the plane is the lower one. */
export const eventDimsNote = (r: Pick<PlotDataResponse, 'nInPlane' | 'nIn3D'> | null | undefined): { text: string; tip: string } | null =>
  r?.nInPlane && r.nIn3D ? { text: `${many(r.nInPlane, 'image')} in 2D, ${r.nIn3D} in 3D`,
                             tip: '2D tracks read slower. Re-run Track measures on all images with one setting' } : null

/** The minutes before and after that were measured: whole frames, so images can differ from what was asked. */
export function eventSpan(r: Pick<PlotDataResponse, 'spans' | 'eventView'>): string {
  if (r.eventView === 'during' || !r.spans?.length) return ''
  const [lo, hi] = r.spans as [number, number]
  return `${lo === hi ? sig3(lo) : `${sig3(lo)}–${sig3(hi)}`} min around`
}

/** Why there is nothing to draw, and what would change it; '' while that is not known. */
export function eventEmptyText(r: PlotDataResponse | null | undefined, hasFlag: boolean): string {
  if (!hasFlag) return 'No contacts on these images yet. Run Cell contacts first.'
  if (!r) return ''        // not answered yet
  const all = perSeries(r)
  const out = all.reduce((a, c) => a + leftOutOf(c), 0)
  if (!out && r.unevenImages?.leftOut) return 'No image has contacts of every population. Turn Shared images only off to see them.'
  if (!out) return r.nSkipped ? 'No contacts of this kind on the other images.' : 'These cells have no contacts.'
  const of = (...ks: EventLeftOut[]) => all.reduce((a, c) => a + ks.reduce((b, k) => b + (c.leftOut[k] ?? 0), 0), 0)
  const cut = of('startUnseen', 'endUnseen'), around = of('otherBout', 'notMeasured')
  const tip = cut >= around && cut > out / 2 ? ' Most contacts outlast their track; a smaller contact distance can show more whole ones.'
    : around > out / 2 ? ' A shorter Around shows more.' : ''
  return `None of ${many(out, 'contact')} can be shown: ${reasons(all)}.${tip}`
}

/** The CSV: one row per contact and phase, left-out ones with their reason. */
export function contactEventsCsv(r: PlotDataResponse): { header: string[]; rows: unknown[][]; uids: string[] } {
  const ev = r.eventRows ?? []
  const speed = ev.some(e => 'speed' in e)
  const m = r.measure || 'value'
  const keys = ['uID', 'value_name', 'pop', 'track_id', 'event', 'first', 'last', 'phase', 'lo', 'hi', 'value', 'reference', 'n_reference',
                ...(speed ? ['speed'] : []), 'reason']
  return {
    header: ['uID', 'value_name', 'pop', 'track_id', 'contact', 'contact_first_frame', 'contact_last_frame', 'phase', 'from_frame', 'to_frame',
             m, `${m}_without_contact`, 'tracks_without_contact', ...(speed ? ['speed'] : []), 'left_out'],
    rows: ev.map(e => keys.map(k => (k === 'reason' ? WHY[e[k] as EventLeftOut] ?? '' : e[k] ?? null))),
    uids: ev.map(e => String(e.uID ?? '')),
  }
}

/** The movement measures, in front of the image's shape and intensity measures (which are its own columns). */
export const withMovement = (groups: readonly SearchGroup[] | null, options: readonly string[], label: (m: string) => string): SearchGroup[] =>
  [{ title: 'Movement', options: options.map(m => ({ value: m, label: label(m) })) }, ...(groups ?? [])]

/** The contact flags on the images, for the picker. */
export const contactFlags = (obsCols: string[]): string[] => discoverObsMeasures(obsCols, [{ match: '.cell.contact#' }])
