import type { GateSpec, TransformSpec } from '../stores/gating'
import { largestSquareCols } from '../utils/tileGrid'
import { isSplitGate, transposeSplit } from './splitGeometry'

// ── Gate MONTAGE model ────────────────────────────────────────────────────────────────────────────
// A montage is a grid of read-only gate scatters. Each tile renders ONE parent population's cells as a
// density scatter on a channel pair (xChan × yChan), with the child gate outlines that define
// populations on that pair. This model + query builders are shared by the two montage producers — the
// read-only gating-strategy plot (tree-derived tiles) and the channel-pairs matrix (channel-product
// tiles) — so both feed the ONE renderer, GateMontage.vue (feedback_use_existing_framework). Kept as a
// plain .ts (no Vue) so the pure logic — orientation/transpose reuse — is unit-tested (docs/DEV.md).

export interface PanelChild { path: string; name: string; colour: string; gate: GateSpec }
// A tile is a scatter (fetches + renders the point cloud), the matrix diagonal (a labelled cell, no
// fetch), or a correlation cell (upper triangle of the pairs matrix — shows Pearson r reused from its
// mirror scatter's points, no fetch). Tree-derived montages (gating strategy) leave it unset → scatter.
export type TileRole = 'scatter' | 'diagonal' | 'corr'
export interface PanelDef {
  key: string                    // stable tile id (unique within a montage)
  parentPath: string             // population whose cells are the density backdrop ('root' = all events)
  parentName: string
  xChan: string; yChan: string   // the tile's axes (raw column names)
  xt: TransformSpec; yt: TransformSpec
  children: PanelChild[]         // gate outlines already oriented to (xChan,yChan)
  role?: TileRole                // default 'scatter'
}

export interface MontageId { projectUid: string; imageUid: string; valueName: string; popType: string }
export interface Ext { xMin: number; xMax: number; yMin: number; yMax: number }
export interface Tick { pos: number; label: string }

// A montage's colour-by ("z"): the third measure painted onto every tile's dots, and the scale its ramp
// uses. One setting for the whole grid — the tiles differ in their axes, not in what the colour means —
// so it travels beside the tile defs rather than inside them.
export interface ColourBy { col: string; t: TransformSpec }

// axis-transform → query params (the single plot, GatePlotPanel, uses it too). A parameter the spec leaves out is left
// out of the query, and plotmeta derives it from the channel's own data (logicle top = its max, asinh
// cofactor from its spread — `_auto_params`) and reports it back as xSpec/ySpec/zSpec. `z` is the colour
// ramp, which takes a transform exactly like an axis.
export function axisQ(p: 'x' | 'y' | 'z', ts: TransformSpec): string {
  let q = `&${p}t=${ts.kind}`
  if (ts.kind === 'logicle' && ts.T !== undefined) q += `&${p}T=${ts.T}&${p}W=${ts.W ?? 0.5}&${p}M=${ts.M ?? 4.5}&${p}A=${ts.A ?? 0}`
  if (ts.kind === 'asinh' && ts.cofactor !== undefined) q += `&${p}cof=${ts.cofactor}`
  if (ts.kind === 'log' && ts.floor !== undefined) q += `&${p}floor=${ts.floor}`
  return q
}
export function idQ(id: MontageId): string {
  return `projectUid=${id.projectUid}&imageUid=${id.imageUid}&valueName=${encodeURIComponent(id.valueName)}&popType=${id.popType}`
}
// fromZero (default true) → x0=1/y0=1: fixed whole-dataset axis per side, so the parent density + child
// gates align across tiles. false → x0=0/y0=0: autoscale each axis to the population. Alignment holds
// either way because a tile's x-range depends only on (x-channel, pop) and its y-range only on
// (y-channel, pop) — never on the OTHER axis — so a matrix column (shared x) and row (shared y) still
// line up when autoscaled. Mirrors GatePlotPanel's axisFromZero → x0/y0 flag.
// `ref` — the BASE plot this query is a layer of (a population of another image / segmentation drawn on
// its axes): xc/yc are named on the base, and the server reads the layer's column for the same channel
// name, positions in the base's unit, or answers why it can't (docs/POPULATION.md → *Overlays on a
// gating plot*). Sent on every layer, also when it equals the layer's own ids.
export function plotQ(id: MontageId, pop: string, xc: string, yc: string, xt: TransformSpec, yt: TransformSpec,
                      fromZero = true, autoLinear = false, colour: ColourBy | null = null, ref: RefIds | null = null): string {
  const z = fromZero ? 1 : 0
  return `${idQ(id)}&x=${encodeURIComponent(xc)}&y=${encodeURIComponent(yc)}&pop=${encodeURIComponent(pop)}${axisQ('x', xt)}${axisQ('y', yt)}&x0=${z}&y0=${z}${autoLinear ? '&autoLinear=1' : ''}` +
    (colour ? `&z=${encodeURIComponent(colour.col)}${axisQ('z', colour.t)}` : '') +
    (ref ? `&refImageUid=${ref.imageUid}&refValueName=${encodeURIComponent(ref.valueName)}&refPopType=${ref.popType}` : '')
}
/** The base plot a layer is drawn on: its image, segmentation and pop type (`plotQ`'s `ref`). */
export type RefIds = Omit<MontageId, 'projectUid'>

// ── Auto-linearise + server-projected gates (montage side) ──────────────────────────────────────────
// plotmeta (with autoLinear=1) may substitute linear for a transform that would collapse a bounded
// measure, reporting the transform it actually USED — with every parameter, incl. the ones it derived
// from the data (`reported`, plotmeta's xSpec…). effSpec turns that report into the spec for the plotdata
// fetch so points + extent + gates all agree.
export function effSpec(used: string | undefined, requested: TransformSpec, reported?: TransformSpec): TransformSpec {
  if (reported && (!used || reported.kind === used)) return reported
  return !used || used === requested.kind ? requested : { kind: used as TransformSpec['kind'] }
}
// A gate outline the server projected into the current display transform (display coords), canonical
// orientation. Transposed for the mirror tile like points/extents.
export type SrvGate = { path: string; colour: string } & Pick<GateSpec,
  'kind' | 'x_min' | 'x_max' | 'y_min' | 'y_max' | 'vertices' | 'side' | 'centre' | 'arms' | 'quadrant' | 'group' |
  'lo' | 'hi' | 'cut' | 'rule' | 'rule_ok' | 'rule_peak' | 'lo_rule' | 'hi_rule' | 'lo_rule_ok' | 'hi_rule_ok'>
export function transposeGate(g: SrvGate): SrvGate {
  if (isSplitGate(g)) return transposeSplit(g)
  const peak = g.rule_peak ? { rule_peak: [g.rule_peak[1], g.rule_peak[0]] as [number, number] } : {}
  return g.kind === 'rectangle'
    ? { ...g, ...peak, x_min: g.y_min, x_max: g.y_max, y_min: g.x_min, y_max: g.x_max }
    : { ...g, ...peak, vertices: (g.vertices ?? []).map(([x, y]) => [y, x] as [number, number]) }
}
// A server outline → an editable gate on these axes: its geometry as projected, plus the plot's channels
// and the transforms it is displayed in (a drag-edit is re-stored in that space).
export function outlineToGate(s: SrvGate, x_channel: string, y_channel: string,
                              x_transform: TransformSpec, y_transform: TransformSpec): GateSpec {
  const { path: _p, colour: _c, ...geom } = s
  return { ...geom, x_channel, y_channel, x_transform, y_transform }
}

// ── Transpose reuse ─────────────────────────────────────────────────────────────────────────────
// The pairs matrix renders BOTH (a,b) and (b,a) tiles. Their point clouds are the same data with the
// two axes swapped, so we fetch ONE canonical orientation (channels in sorted order) per (parent,pair,
// transforms) and TRANSPOSE it for the mirror tile — halving the fetches for the N×N matrix. The
// gating-strategy montage has one def per sorted pair already, so it fetches exactly as before.

// interleaved [x0,y0,x1,y1,…] → [y0,x0,y1,x1,…]
export function transposePoints(pts: Float32Array): Float32Array {
  const out = new Float32Array(pts.length)
  for (let i = 0; i + 1 < pts.length; i += 2) { out[i] = pts[i + 1]; out[i + 1] = pts[i] }
  return out
}
export const transposeExt = (e: Ext): Ext => ({ xMin: e.yMin, xMax: e.yMax, yMin: e.xMin, yMax: e.xMax })

// Pearson correlation of an interleaved [x0,y0,x1,y1,…] point cloud (the pairs matrix shows this in the
// upper triangle, ggpairs-style). Computed on the PLOTTED coords (post-transform) since that's what the
// user sees; orientation-invariant so it doesn't matter which tile of a mirror pair supplies the points.
// null when undefined (fewer than 2 points, or a degenerate axis with zero variance).
export function pearson(points: Float32Array): number | null {
  const n = Math.floor(points.length / 2)
  if (n < 2) return null
  let sx = 0, sy = 0
  for (let i = 0; i < n; i++) { sx += points[2 * i]; sy += points[2 * i + 1] }
  const mx = sx / n, my = sy / n
  let cxy = 0, cxx = 0, cyy = 0
  for (let i = 0; i < n; i++) {
    const dx = points[2 * i] - mx, dy = points[2 * i + 1] - my
    cxy += dx * dy; cxx += dx * dx; cyy += dy * dy
  }
  const d = Math.sqrt(cxx * cyy)
  return d > 0 ? cxy / d : null
}

export interface Orient { a: string; b: string; ta: TransformSpec; tb: TransformSpec; swap: boolean; groupKey: string }
// Canonical (sorted-channel) orientation for a tile + whether the tile is the mirror of it. `groupKey`
// identifies the shared fetch: same parent + same unordered channel pair + same transforms → one fetch.
export function canonicalOrient(d: Pick<PanelDef, 'parentPath' | 'xChan' | 'yChan' | 'xt' | 'yt'>): Orient {
  const swap = d.xChan > d.yChan
  const a = swap ? d.yChan : d.xChan
  const b = swap ? d.xChan : d.yChan
  const ta = swap ? d.yt : d.xt
  const tb = swap ? d.xt : d.yt
  return { a, b, ta, tb, swap, groupKey: `${d.parentPath}|${a}${axisQ('x', ta)}|${b}${axisQ('y', tb)}` }
}

// ── WRAP layout: how many columns fit the slot best ──────────────────────────────────────────────────
// Each tile's dots are a square, so the best grid is the one whose square is LARGEST. For each column
// count, the square is the smaller of the tile's width and height once the tile's own chrome (title
// strip + axis-name padding) is taken off. Three tiles in a wide, short panel → one row of three, not a
// 2 × 2 with an empty corner; the same three in a tall, narrow panel → one column.
export interface GridFit { gap: number; pad: number; chromeW: number; chromeH: number }
// .gm-grid gap/padding, compact .plot-capture padding + cell border, and the title strip — see GateMontage
export const WRAP_FIT: GridFit = { gap: 8, pad: 6, chromeW: 40, chromeH: 54 }
export function fitGridCols(n: number, w: number, h: number, fit: GridFit = WRAP_FIT): number {
  if (n <= 1) return 1
  // not measured yet (first paint, hidden page): fall back to the near-square shape
  if (!(w > 0 && h > 0)) return Math.ceil(Math.sqrt(n))
  return largestSquareCols(n, (c, r) => Math.min(
    (w - 2 * fit.pad - (c - 1) * fit.gap) / c - fit.chromeW,
    (h - 2 * fit.pad - (r - 1) * fit.gap) / r - fit.chromeH)).cols
}
