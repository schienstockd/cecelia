// The SUMMARY LEVEL of a summary plot: is one datapoint each cell/track ('individual'), or each
// image collapsed to one value ('image' — the pseudoreplication-safe view)? `imageAgg` says how that
// collapse is done, and is meaningless without it.
//
// Why this is persisted EXPLICITLY rather than left to a `?? 'individual'` fallback at each reader:
// the pair is written by one producer (SummaryPanel) and read by three consumers — the plot request,
// the board export, and `board_summaries` on the Julia side, which the observer reads back. A default
// resolved at the point of USE has to be copied into each of them, and the Julia copy cannot even be
// correct: whether a slot HAS a summary level depends on live panel state (a measure is selected, the
// chart is one of the each-dot types, the scope spans images) that the persisted board never records.
// So the producer resolves it once and stores the answer, and every consumer just reads a field.
//
// The same argument covers CLEARING it. Nothing used to remove the pair when the level stopped being
// settable — switch a boxplot to a histogram and a stale `statUnit: 'image'` stayed on disk — so a
// reader could not tell a real setting from a leftover. Presence now means "this slot has a summary
// level, and it is this one"; absence means "this slot has no summary level".

import type { StalePops, UnevenImages } from '../plots/types'

// replicate: the set's design names it (its parents); unit: the design's unit within them (e.g. location)
// — utils/experimentDesign.ts. The test always runs on the drawn points, whichever level they are.
export type StatUnit = 'individual' | 'image' | 'replicate' | 'unit'
// sum = the image's TOTAL (summed area of its specks), the value a "per nucleus" ratio divides
export type ImageAgg = 'mean' | 'median' | 'sum'
/** How a collapsed point is named in prose: "image means", "image totals". */
export const IMAGE_AGG_WORD: Record<ImageAgg, { one: string; many: string }> = {
  mean: { one: 'mean', many: 'means' }, median: { one: 'median', many: 'medians' }, sum: { one: 'total', many: 'totals' },
}

export interface StatUnitState {
  statUnit?: StatUnit
  imageAgg?: ImageAgg
}

export const DEFAULT_STAT_UNIT: StatUnit = 'individual'

/** The charts whose points can be a summary level (each dot a cell, an image, a mouse). */
export const STAT_UNIT_CHARTS = ['boxplot', 'violin', 'strip', 'bar'] as const

/**
 * Does a plot have a summary level? A distribution chart across images, unless each point is already
 * fixed by the plot: a per-image metric, or a categorical measure's per-image composition. A plot with
 * NO measure (the population summary: each image's count or share) has one too: its points are images,
 * and the design's replicate pools them, so n counts mice as on every other plot.
 */
export function statUnitApplies(o: { crossImage: boolean; imageMetric: boolean; composition: boolean; chartType: string }): boolean {
  // a survival curve has no points, but its bouts are pooled or kept per image all the same
  return o.crossImage && !o.imageMetric && !o.composition &&
    (o.chartType === 'survival' || (STAT_UNIT_CHARTS as readonly string[]).includes(o.chartType))
}
export const DEFAULT_IMAGE_AGG: ImageAgg = 'mean'

/**
 * What the persisted pair SHOULD be for a slot, given whether the level is settable there.
 * `{}` when it is not — the fields are removed rather than left at a stale value.
 */
export function resolveStatUnitState(ui: StatUnitState, settable: boolean): StatUnitState {
  if (!settable) return {}
  return {
    statUnit: ui.statUnit ?? DEFAULT_STAT_UNIT,
    imageAgg: ui.imageAgg ?? DEFAULT_IMAGE_AGG,
  }
}

/**
 * Bring `ui` in line with `resolveStatUnitState`, in place. Returns whether anything changed, so a
 * caller can drive this from a reactive effect without looping: applying it twice is a no-op.
 */
export function applyStatUnitState(ui: StatUnitState, settable: boolean): boolean {
  const next = resolveStatUnitState(ui, settable)
  let changed = false
  for (const key of ['statUnit', 'imageAgg'] as const) {
    const want = next[key]
    if (want === undefined) {
      if (key in ui) { delete ui[key]; changed = true }
    } else if (ui[key] !== want) {
      (ui[key] as StatUnit | ImageAgg) = want
      changed = true
    }
  }
  return changed
}

/**
 * The n per group, as the plot footer and the design dialog's sketch both state it: one count per
 * group ("n = 5 vs 3 mice"), "n = 5 mice" for one, a range past four groups ("n = 3–5 mice per
 * group"), where a list stops being readable. '' when there is nothing to count. `noun` names the point.
 */
export function unitCountLabel(ns: number[], noun: { one: string; many: string }): string {
  const xs = ns.filter(n => Number.isFinite(n) && n > 0)
  if (!xs.length) return ''
  const name = xs.every(n => n === 1) ? noun.one : noun.many
  if (xs.length === 1) return `n = ${xs[0]} ${name}`
  if (xs.length <= 4) return `n = ${xs.join(' vs ')} ${name}`
  const lo = Math.min(...xs), hi = Math.max(...xs)
  return `n = ${lo === hi ? lo : `${lo}–${hi}`} ${name} per group`
}

/**
 * The line an exported summary plot carries under it, as a figure legend states it (Lord et al. 2020,
 * SuperPlots, J Cell Biol 219(6):e202001064, doi:10.1083/jcb.202001064): the n, what each point is, and
 * what the test ran on — "n = 5 vs 3 mice · mouse means, cells beneath · Mann-Whitney U (two-sided) on
 * the mouse means". '' when each point is a cell or track (`nLabel` is '' then): no unit to state.
 * `whole`: the plot keeps a cell (or track) in every population that holds it (`ui.wholePops`), said for any unit.
 * `stale`: plotted populations whose clusters were picked before a re-run, said for any unit.
 * `leftOut`: how many images are left out for holding only some of a replicate's populations.
 * `cellsBeneath`: the SuperPlot cell layer is drawn (box/strip, toggle on) — not whenever the unit is a replicate.
 * `beneath`: what its points are when they are not cells.
 */
export function plotCaption(o: {
  nLabel: string; statUnit: StatUnit; imageAgg: ImageAgg; noun: { one: string; many: string }; test?: string
  cellsBeneath?: boolean
  beneath?: string
  whole?: 'cells' | 'tracks'
  leftOut?: number
  stale?: StalePops
}): string {
  const whole = o.whole ? `shared ${o.whole} in each population` : ''
  const stale = o.stale ? stalePopsWords(o.stale) : ''
  if (!o.nLabel || o.statUnit === 'individual') return [whole, stale].filter(Boolean).join(' · ')
  const points = `${o.noun.one} ${IMAGE_AGG_WORD[o.imageAgg].many}`
  const parts = [o.nLabel, o.cellsBeneath ? `${points}, ${o.beneath ?? 'cells'} beneath` : points]
  if (o.test) parts.push(`${o.test} on the ${points}`)
  if (whole) parts.push(whole)
  if (o.leftOut) parts.push(leftOutWords(o.leftOut))
  if (stale) parts.push(stale)
  return parts.join(' · ')
}

/** What the caption, the figure legend and Kiwi's text say of populations picked before their clustering was re-run. */
export const stalePopsWords = (s: StalePops): string => `clusters of ${s.pops.join(', ')} picked before a re-run`

/** …as an export's caption line: '' when nothing is out of date. */
export const stalePopsCaption = (s: StalePops | null | undefined): string => (s?.pops.length ? stalePopsWords(s) : '')

/** The same, as a footer notice. */
export function stalePopsNote(s: StalePops | null | undefined): { text: string; tip: string } | null {
  if (!s?.pops.length) return null
  return { text: 'Clustering re-run since', tip: `Check the clusters of ${s.pops.join(', ')}: they may now be other groups` }
}

/** A plot asks once per population type: every population any of the answers names. */
export function mergeStalePops(ss: (StalePops | undefined)[]): StalePops | undefined {
  const some = ss.filter(s => s !== undefined)
  return some.length ? { pops: [...new Set(some.flatMap(s => s.pops))], images: [...new Set(some.flatMap(s => s.images))] } : undefined
}

/** What the caption and the figure legend say of images left out for not holding every compared series. */
export const leftOutWords = (n: number): string => `${n} ${n === 1 ? 'image' : 'images'} without every group left out`

/** Images that hold only some of a replicate's populations (or "Split by" levels) and are still drawn, as a footer notice. */
export function unevenImagesNote(u: UnevenImages | null, noun: { one: string }, split = false): { text: string; tip: string } | null {
  if (!u || u.leftOut) return null
  const n = u.images.length, what = split ? 'a population or category' : 'a population'
  return { text: n === 1 ? `1 image lacks ${what}` : `${n} images lack ${what}`,
           tip: `The groups of a ${noun.one} are averaged over different images; Shared images only leaves these out` }
}

/** A plot asks once per population type: the images any of the answers names. */
export function mergeUnevenImages(us: (UnevenImages | undefined)[]): UnevenImages | undefined {
  const some = us.filter(u => u !== undefined)
  return some.length ? { images: [...new Set(some.flatMap(u => u.images))], leftOut: some[0]!.leftOut } : undefined
}
