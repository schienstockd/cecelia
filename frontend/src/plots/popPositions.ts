/**
 * Pure logic for the population positions plot (`components/plots/PopPositionsView.vue`): where each
 * population's cells sit on the image, frame by frame. The data is `GET /api/plots/pop-positions` —
 * Float32 `[x, y, t, popIdx, value]` per cell, `popIdx` the index of the requested population the cell is
 * coloured by — the deepest it is in (-1 = none) — and `value` its colour-by column (NaN = none). This
 * module turns it into the layers a `GateScatterCell` draws: every cell of the frame as the base (shaded
 * by its value when colouring by one), each population's cells as a coloured layer on top.
 */
import type { SeriesTarget } from './types'
import { categoricalColours } from './plot'
import { isTrackFamily } from './popTypeRegistry'
import { popRowLabels } from '../utils/popName'
import { roundTicks } from '../utils/niceStep'

/** Floats per cell on the wire: x, y, t, popIdx, value. */
export const POS_STRIDE = 5

/** One population a tile colours: the request token, its legend name and its colour. */
export interface PosPop { token: string; label: string; colour: string }

/** The wire token for a population (`popType~valueNamePrefixedPath`), as `/api/plots/cluster-map` and
 *  `/api/plots/pop-positions` read it (Julia `pop_index_by_label`). */
export const popWireToken = (t: SeriesTarget): string => `${t.popType}~${t.valueName}${t.pop}`

/**
 * The populations to colour, in request order (the order is the colour order; a cell in
 * several takes the deepest — server-side, `pop_index_by_label`).
 *
 * Two sources, one per host: the population RAIL's picks (`series`, already narrowed to this plot's
 * family) on the board and the summary pages, or — on a Cluster / Region page, which has its own manager
 * — the populations that manager has switched on (`shownPops`, bare paths under `popType`). A
 * population keeps its own colour where it has one; the rest take the population palette in order.
 */
export function positionPops(input: {
  series?: readonly SeriesTarget[]
  shownPops?: readonly { path: string; name: string; colour?: string }[]
  popType: string
  /** the colour a rail population carries in its gating map, when known */
  colourOf?: (t: SeriesTarget) => string | undefined
}): PosPop[] {
  // named like the summary plots' series: `_tracked` by its population, parents where two names clash
  const names = popRowLabels((input.series ?? []).map(t => ({ vn: t.valueName, path: t.pop })), { tracks: isTrackFamily(input.popType) })
  const raw: { token: string; label: string; colour?: string }[] = input.series?.length
    ? input.series.map((t, i) => ({ token: popWireToken(t), label: names[i]!,
                               colour: input.colourOf?.(t) }))
    : (input.shownPops ?? []).map(p => ({ token: `${input.popType}~${p.path}`, label: p.name, colour: p.colour }))
  const fallback = categoricalColours(raw.length)
  return raw.map((p, i) => ({ ...p, colour: p.colour || fallback[i]! }))
}

/**
 * The Colour picker's "every cell in plain grey" pick (panel state `colourBy`): the populations over a
 * flat neutral backdrop instead of the all-cells density heatmap, so the picked populations stand out.
 * Not a column, so it is never sent as one (`colourColumn`). The `:` cannot start a cell column.
 */
export const GREY_BASE = ':grey'

/** The cell column to colour by on the wire: '' for both population colourings (density or grey). */
export const colourColumn = (colourBy: string): string => (colourBy === GREY_BASE ? '' : colourBy)

/** The distinct frames in one image's data, ascending. */
export function framesIn(buf: Float32Array): number[] {
  const s = new Set<number>()
  for (let i = 2; i < buf.length; i += POS_STRIDE) s.add(buf[i]!)
  return [...s].sort((a, b) => a - b)
}

/**
 * One image's cells as drawable layers: `base` = every cell of `frame` as xy pairs (null = every frame),
 * `pops[k]` = the cells of population `k` among them. A cell sits in at most one population layer
 * (the server picks which), so the colours never stack. `valuesInPopsOnly`: a colour-by value only on
 * the cells of a picked population (NaN elsewhere, drawn as missing) — the measure for those populations.
 */
export function positionLayers(buf: Float32Array, frame: number | null, nPops: number, valuesInPopsOnly = false):
    { base: Float32Array; values: Float32Array; pops: Float32Array[]; n: number } {
  const base: number[] = [], values: number[] = []
  const pops: number[][] = Array.from({ length: nPops }, () => [])
  for (let i = 0; i + POS_STRIDE <= buf.length; i += POS_STRIDE) {
    if (frame !== null && buf[i + 2] !== frame) continue
    const x = buf[i]!, y = buf[i + 1]!, k = buf[i + 3]!
    const inPop = k >= 0 && k < nPops
    base.push(x, y); values.push(valuesInPopsOnly && !inPop ? NaN : buf[i + 4]!)
    if (inPop) pops[k]!.push(x, y)
  }
  return { base: Float32Array.from(base), values: Float32Array.from(values),
           pops: pops.map(p => Float32Array.from(p)), n: base.length / 2 }
}

/** ONE colour scale over every tile, so one colour is one value on every image: the span of the tiles'
 *  ranges (a lens score's is fixed server-side, so every tile already agrees), with ONE set of round ticks
 *  over that span — never the tiles' own ticks merged: each tile spaced its six over its own range, and
 *  their union crowds the montage's short bar into one run of digits. The scale is linear (the route's
 *  `LinearTransform`), so a tick's position is its value. null when no tile has values. */
export function sharedValueScale(metas: readonly { valueRange?: [number, number] | null }[], target = 4):
    { extent: [number, number]; ticks: { pos: number; label: string }[] } | null {
  const rs = metas.map(m => m.valueRange).filter((r): r is [number, number] => !!r)
  if (!rs.length) return null
  const extent: [number, number] = [Math.min(...rs.map(r => r[0])), Math.max(...rs.map(r => r[1]))]
  return { extent, ticks: roundTicks(extent, target) }
}

/** The frame a tile shows: the persisted pick when the data has it, else the first frame; null = all. */
export function resolveFrame(want: number | null | undefined, frames: readonly number[]): number | null {
  if (want === null) return null
  if (want !== undefined && frames.includes(want)) return want
  return frames.length > 1 ? (frames[0] ?? null) : null    // a still has nothing to step through
}

/**
 * The largest box of aspect `aspect` (width / height) that fits a `w × h` cell — `object-fit: contain`
 * in numbers, so a map is never stretched and a bigger panel always means a bigger map.
 */
export function containBox(w: number, h: number, aspect: number): { w: number; h: number } {
  if (!(w > 0 && h > 0)) return { w: 0, h: 0 }
  const a = aspect > 0 && Number.isFinite(aspect) ? aspect : 1
  return w / h > a ? { w: h * a, h } : { w: w, h: w / a }
}

/**
 * The axis room `GateScatterCell` puts around its dots (its `.plot-capture` padding, left+right and
 * top+bottom), full-size, `compact`, and `bare` (`hideAxisLabels`, a grid with shared axis names). Mirrors that CSS; `PopPositionsView.browser.test.ts` measures
 * the real cell and fails when the two drift.
 */
export const GATE_CELL_PAD = { full: { x: 84 + 22, y: 18 + 50 }, compact: { x: 30 + 8, y: 10 + 20 },
                               bare: { x: 12 + 6, y: 6 + 10 } } as const

/**
 * The axis names a grid of maps shows ONCE (under the grid and down its left), not on every tile: every
 * tile's axes are the same image distance, so nine "X (µm)" say nothing a single one doesn't. Null —
 * each tile keeps its own — for a single map, or when the images disagree on the unit (µm beside px).
 */
export function sharedAxisNames(units: string[]): { x: string; y: string } | null {
  if (units.length < 2 || new Set(units).size !== 1) return null
  return { x: `X (${units[0]})`, y: `Y (${units[0]})` }
}

/**
 * A map tile's box in a `w × h` cell: the DOTS at the image's `aspect`, as large as fit once the axis
 * room `pad` is set aside, plus that room. Fitting the whole tile at the image's aspect instead left
 * the cell's axis padding (wider than tall) as a blank band under a portrait map.
 */
export function tileBox(w: number, h: number, aspect: number, pad: { x: number; y: number }):
  { w: number; h: number; dots: { w: number; h: number } } {
  const dots = containBox(w - pad.x, h - pad.y, aspect)
  return dots.w > 0 ? { w: dots.w + pad.x, h: dots.h + pad.y, dots } : { w: 0, h: 0, dots }
}
