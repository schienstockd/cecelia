// A board panel's figure legend: what it plots, of which populations, what a point is, n and the test —
// written from the panel's own state, so it says what the panel shows now. The dataset's processing is
// the Methods report's (docs/ANALYSIS.md → *Methods report*); a legend is per figure. The line under an
// exported plot (`plotCaption`) is the short form of the same facts.
import { popRowLabels } from './popName'
import { isClusterColumn } from './clusterMeasure'
import { POINT_CHARTS } from '../plots/plot'
import { listWords } from './acqCheck'
import { parseCellMeasure } from './cellMeasureLabel'
import { leftOutWords, stalePopsWords, IMAGE_AGG_WORD, type StatUnit, type ImageAgg } from './statUnitState'
import type { StalePops } from '../plots/types'
import cellMeasureRules from '../lib/cellMeasureRules.json'
import { columnLetters } from './gridOverlay'

/** Each slot's panel letter — A, B, C… over the FILLED slots in slot order; null for an empty slot. ONE
 *  numbering for the letter drawn on the board, the one in the PDF / SVG export and the Legends' "B." */
export function panelLetters(contents: readonly unknown[]): (string | null)[] {
  let n = 0
  return contents.map(c => (c ? columnLetters(n++) : null))
}

/** What a summary panel tells its legend (`SummaryPanel` → `legendFacts()`). */
export interface SummaryLegendFacts {
  /** The plot type's label ("Track measures") and the panel's own title, when it has one. */
  plot: string
  title?: string
  /** The measure column (`live.track.straightness`), or its spec label when the spec names it. */
  measure: string
  chart: string
  /** One row per drawn series: its population (manager path), source image ('' = pooled) and n. */
  series: { pop: string; uID?: string; n: number }[]
  /** 'track' | 'cell' — what one point is at the individual level. */
  pointKind?: 'track' | 'cell'
  /** A track plot or a track family: a `_tracked` population goes by the one it tracks. */
  tracks?: boolean
  statUnit: StatUnit
  imageAgg: ImageAgg
  /** The replicate noun ("mouse"/"mice") at the replicate level, else image/images. */
  unitNoun: { one: string; many: string }
  /** The test the plot drew (`comparisons.methodNote`), or '' — none drawn. */
  test: string
  /** The plot keeps a cell (or track) in every population that holds it. */
  whole?: 'cells' | 'tracks'
  /** Images left out for holding only some of a replicate's populations. */
  leftOut?: number
  /** Plotted populations whose clusters were picked before a re-run. */
  stale?: StalePops
  /** A survival plot: each series' median, bouts and what was left out (`boutNote`). */
  bouts?: string
  /** …of a contact per partner: what it leaves out (`partnerLeftOut`). */
  partners?: string[]
  /** Around a contact: what was drawn, and the contacts shown and left out (`eventNote`). */
  events?: { note: string; view?: string; difference: boolean }
}

const CHART_WORDS: Record<string, string> = {
  boxplot: 'Boxes show the median and interquartile range, whiskers 1.5 × IQR',
  bar: 'Bars show the mean',
  violin: 'Violins show the distribution',
  histogram: 'Histogram',
  survival: 'Kaplan-Meier curves of the share still going, from bouts whose start was seen; ticks mark bouts cut short',
}

/** What a stacked bar is split by, as a reader says it. A run's own name (`movement_3`) stays in the
 *  Methods report, which has to tell two runs apart. */
const levelWord = (col: string): string =>
  /\.hmm\.state\./.test(col) ? 'movement state' : /\.hmm\.transitions\./.test(col) ? 'state transition'
    : isClusterColumn(col) ? (col.startsWith('regions.') ? 'region' : 'cluster') : 'category'

/** Population names as the plot shows them, by manager id (`Tcells/qc/OTI`: segmentation, then path). */
function legendNames(pops: readonly string[], tracks: boolean): Map<string, string> {
  const rows = pops.map(p => ({ vn: p.split('/')[0]!, path: p.slice(p.split('/')[0]!.length) }))
  return new Map(popRowLabels(rows, { tracks }).map((l, i) => [pops[i]!, l]))
}

// Measure columns a reader recognises: the few whose key is not already their name
// (`lib/cellMeasureRules.json`, which the Methods report's `methods_measure_phrase` reads too)
const MEASURE_WORDS = cellMeasureRules.measureWords as Record<string, string>

/** A measure column as words: `live.track.meanTurningAngle` → "mean turning angle"; a per-cell obs
 *  measure by `cellMeasureLabel`. */
export function measureWords(col: string): string {
  const hmm = /^live\.cell\.hmm\.(state|transitions)\.(.+)$/.exec(col)
  if (hmm) return `HMM ${hmm[1] === 'state' ? 'states' : 'transitions'} (${hmm[2]})`
  // any other per-cell obs measure reads as on its axis (`flow.cell.edge_dist#tissue` → "Edge distance · tissue")
  const cell = parseCellMeasure(col)
  if (cell) return cell.label
  const s = col.replace(/^live\.(track|cell)\./, '').replace(/^live\./, '')
  if (MEASURE_WORDS[s]) return MEASURE_WORDS[s]
  return s.replace(/([a-z0-9])([A-Z])/g, '$1 $2').replace(/_/g, ' ').toLowerCase()
}

/** One summary panel's legend, prefixed with its panel letter. */
export function summaryLegend(letter: string, f: SummaryLegendFacts): string {
  const pops = [...new Set(f.series.map(s => s.pop))]
  const names = legendNames(pops, f.tracks || f.pointKind === 'track')
  const name = (p: string) => names.get(p) ?? p
  const images = new Set(f.series.map(s => s.uID ?? '').filter(Boolean)).size
  const m = f.measure.includes('.') || f.measure.includes('_') ? measureWords(f.measure).replace(/^(HMM \w+) \(.*\)$/, '$1') : f.measure
  const objects = f.pointKind === 'track' ? ' tracks' : f.pointKind === 'cell' ? ' cells' : ''
  const head = `**${letter} — ${f.title?.trim() || f.plot}.** ${m[0]?.toUpperCase() ?? ''}${m.slice(1)} of ${listWords(pops.map(name))}${objects}` +
    (images > 1 ? `, ${images} images pooled` : '') + '.'
  const parts = [head]
  const chart = f.chart === 'stacked' ? `Each bar is one population, split by ${levelWord(f.measure)}`
    : f.chart === 'stacked100' ? `Each bar is one population, split into the share in each ${levelWord(f.measure)}`
    : CHART_WORDS[f.chart]
  if (chart) parts.push(`${chart}.`)
  // what a point is and n per population
  const noun = f.statUnit === 'individual'
    ? (f.pointKind === 'track' ? { one: 'track', many: 'tracks' } : { one: 'cell', many: 'cells' })
    : f.unitNoun
  const nOf = (p: string) => f.series.filter(s => s.pop === p).reduce((a, s) => a + s.n, 0)
  const ns = pops.map(p => `${name(p)} ${nOf(p)}`)
  const a = (w: string) => (/^[aeiou]/i.test(w) ? 'an ' : 'a ') + w
  // on a chart that draws no dots the legend must not say "each point"
  const one = POINT_CHARTS.has(f.chart) ? 'Each point' : 'Each value'
  const point = f.statUnit === 'individual' ? `${one} is ${a(noun.one)}`
    : `${one} is the ${IMAGE_AGG_WORD[f.imageAgg].one} of ${a(noun.one)}`
  // a composition (stacked bars) carries no per-series n: say nothing rather than "n = 0"
  if (f.bouts) parts.push(`${f.bouts[0]!.toUpperCase()}${f.bouts.slice(1)}.`)
  if (f.partners) parts.push('Each target cell touched counts on its own.', ...f.partners.map(t => `${t}.`))
  if (!f.bouts && f.series.some(s => s.n > 0)) parts.push(`${point} (n = ${listWords(ns)} ${noun.many}).`)
  if (f.events) {
    const when = f.events.view === 'phases' ? 'Before, during and after each contact' : `${f.events.view![0]!.toUpperCase()}${f.events.view!.slice(1)} each contact`
    parts.push(`${when}${f.events.difference ? ', minus the tracks without contact at the same time' : ''}: ${f.events.note}.`)
  }
  if (f.whole) parts.push(`Shared ${f.whole} count in each population.`)
  if (f.leftOut) parts.push(`${leftOutWords(f.leftOut)}.`)
  if (f.stale) parts.push(staleSentence(f.stale))
  parts.push(f.test ? `${f.test}.` : 'No statistical test.')
  return parts.join(' ')
}

const staleSentence = (s: StalePops): string => `${stalePopsWords(s).replace(/^c/, 'C')}.`

/** A view with no summary facts (gating strategy, a viewer, a heatmap): what it is, of what. */
export function viewLegend(letter: string, o: { label: string; title?: string; valueName?: string; pops?: readonly string[]; tracks?: boolean; stale?: StalePops }): string {
  const pops = o.pops?.length ? [...legendNames([...new Set(o.pops)], !!o.tracks).values()] : []
  const of = [o.valueName ? `the ${o.valueName} segmentation` : '', pops.length ? listWords(pops) : '']
    .filter(Boolean).join(', ')
  return `**${letter} — ${o.title?.trim() || o.label}.**` + (of ? ` ${o.label} of ${of}.` : '') +
    (o.stale ? ` ${staleSentence(o.stale)}` : '')
}

/** The board's legends as Markdown, one paragraph per filled panel. */
export function boardLegendsMarkdown(board: string, legends: readonly string[]): string {
  return [`## ${board} — legends`, '', ...legends.flatMap(l => [l, ''])].join('\n')
}

/**
 * An image strip's display settings, for its legend: each shown channel's display range (the viewer
 * maps lo–hi linearly onto its colour), and whether every frame used the same — QUAREP-LiMi image
 * checklist, Recommended: state the intensity adjustment (Schmied et al. 2024,
 * doi:10.1038/s41592-023-01987-9). Read from each frame's captured snapshot; '' when none carries one.
 */
// a display limit as written: raw intensities are whole numbers past 10, a normalised one keeps 3 digits
const fmtLimit = (v: number) => Math.abs(v) >= 10 ? String(Math.round(v)) : String(Number(v.toPrecision(3)))

export function stripDisplayLine(cells: readonly { snapshot?: Record<string, unknown> | null }[]): string {
  const ranges = new Map<string, string[]>()
  const framed = cells.filter(c => c.snapshot)
  for (const c of framed) {
    const layers = (c.snapshot!.layers ?? {}) as Record<string, { contrast_limits?: unknown; visible?: boolean }>
    for (const [name, l] of Object.entries(layers)) {
      const cl = l?.contrast_limits
      if (l?.visible === false || !Array.isArray(cl) || cl.length !== 2 || !cl.every(Number.isFinite)) continue
      const r = `${fmtLimit(cl[0] as number)}–${fmtLimit(cl[1] as number)}`
      ;(ranges.get(name) ?? ranges.set(name, []).get(name)!).push(r)
    }
  }
  if (!ranges.size) return ''
  const per = [...ranges].map(([name, rs]) => new Set(rs).size === 1 ? `${name} ${rs[0]}` : `${name} ${[...new Set(rs)].join(' / ')}`)
  // a channel hidden in some frames is not a change of range: only differing ranges are
  const same = [...ranges.values()].every(rs => new Set(rs).size === 1)
  const frames = framed.length < 2 ? '' : same ? ', the same in every frame' : ', set per frame'
  return `Display ranges (linear): ${per.join('; ')}${frames}.`
}
