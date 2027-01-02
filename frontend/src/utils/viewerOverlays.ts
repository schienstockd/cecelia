// The h5ad-derived overlays for the browser volume viewer (docs/todo/WEB_VIEWER_PLAN.md → P3):
// population points now, tracks next. Pure — the GPU half is in `lib/webgpu/`.
//
// ONE FETCH FOR THE WHOLE MOVIE. `/api/viewer/overlays` answers every cell's centroid at once because
// it is small: measured on the dev projects, the largest cell table is 98,610 cells (2.0 MB) and the
// typical one 6,547 (0.13 MB) — comparable to a SINGLE 2D slab. So there is no per-timepoint request
// path here and no cache to keep coherent, which is what P3's "measure first" was for.
//
// THE BUFFER IS SORTED BY TIMEPOINT, and that is the whole design. Drawing timepoint `t` then means one
// instanced draw over a contiguous RANGE — no per-frame filtering, no per-frame allocation, and no
// upload when the timepoint changes. The alternative (rebuild a buffer per frame) costs an allocation
// and an upload on every step of a scrub, which is exactly what the timepoint cache exists to avoid.

import type { ViewerMeta } from './volumeViewer'
import { BLUE_HEAT_RGB } from '../plots/flowColors'
import palettesJson from '../plots/palettes.json'
import SHADER_CONSTANTS from '../lib/webgpu/shaders/constants.json'
import { parseOverlays } from './overlayLayers'
import { channelLegend, type LegendItem } from './viewLegend'
import { WHITE, OVERLAY_GREY, TRACK_JUMP } from '../plots/fixedColours'
import { categoryColours, categoryKey, compareCategories } from '../plots/categoryColours'
import { postJson, tryApi } from './api'

// ── Capture-view legend (shared: analysis-board strip + movie title card) ───────
// The ONE path that turns a captured viewState snapshot into legend pieces: channels from the
// snapshot's layer colormaps (channelLegend), populations + colour-by from the canonical
// /api/viewer/overlay-legend (overlay pops parsed from the snapshot's layer names). Both the board
// strip (ImageStripView) and the single-record movie card go through this, so their legends match.
export interface CapturedViewLegend {
  channels: LegendItem[]
  /** `colour` null = no one swatch is true (tracks coloured by track id or speed). */
  populations: { name: string; colour: string | null }[]
  /** `range` = [lo, hi] of a continuous column (a ramp, so no items). */
  colourBy?: { column: string; items: { value: string; colour: string; label: string }[]; range?: [number, number] | null }
}
export async function captureViewLegend(
  projectUid: string, imageUid: string,
  snapshot: { layers?: Record<string, unknown> } | null | undefined,
  colourBy: string, colourOverrides: Record<string, string> = {},
): Promise<CapturedViewLegend> {
  const layers = (snapshot?.layers ?? {}) as Record<string, { colormap?: string; visible?: boolean }>
  const channels = channelLegend(layers)
  const overlayPops = parseOverlays(snapshot?.layers as Record<string, unknown>)
    .map(o => ({ valueName: o.valueName, popType: o.popType, path: o.path,
                 ...(o.colour !== undefined ? { colour: o.colour } : {}) }))
  let populations: CapturedViewLegend['populations'] = []
  let cby: CapturedViewLegend['colourBy'] | undefined
  const r = await tryApi(postJson<CapturedViewLegend | null>('/api/viewer/overlay-legend',
    { projectUid, imageUid, colourBy, overlayPops, colourOverrides }))
  if (r.ok) {
    populations = r.data?.populations ?? []
    cby = r.data?.colourBy
  }
  return { channels, populations, colourBy: cby }
}

/** One population as the gating engine resolved it — the shape the viewer's points overlay reads. */
export interface OverlayPop {
  path: string
  name: string
  colour: string
  show: boolean
  /** TYPED flag — was this pop authored as a track-family pop (`pop_type == "track"`)?
   *  `TrackSchemeView` + the analysis board's registry entries key off this, so its meaning stays
   *  narrow. Use `isTrack || hasTracks` to decide whether to DRAW a pop as a ribbon. */
  isTrack: boolean
  /** DATA flag — does this pop hold any cell with `track_id > 0` right now?
   *  Set true for e.g. a flow gate over cells that a per-pop tracking run has since populated. See
   *  docs/todo/MULTI_POP_TRACKING_PLAN.md Decision 2. Absent on payloads from older servers → false. */
  hasTracks?: boolean
  /** Pop UID — pairs with `cells.trackSource` for per-pop ribbon filtering
   *  (see `filterPayloadByTrackSource`). Absent on payloads from older servers → the caller falls
   *  back to labels-only filtering. */
  uid?: string
  /** The clustering run a cluster pop picks from ("" or absent for a gate) — the run filter (`utils/popRuns.ts`). */
  run?: string
  /** When that run ran — the filter shows the newest run by default. */
  runAt?: string
  labels: number[]
}

/** Whether a pop gets a Tracks row (and so can draw a ribbon) — data eligibility only, `isTrack` OR
 *  `hasTracks` (MULTI_POP_TRACKING_PLAN.md Decision 2). NOT the manager's `show`: that only seeds the
 *  ribbon eye (`utils/viewer/popEyes.ts`), the way it seeds the point eye, so the viewer can override it. */
export function isTrackDrawable(p: Pick<OverlayPop, 'labels' | 'isTrack' | 'hasTracks'>): boolean {
  return !!p.labels?.length && (p.isTrack || !!p.hasTracks)
}

export interface OverlayPayload {
  nCells: number
  nDropped: number
  axes: string[]
  hasT: boolean
  cells: {
    label?: number[]
    t?: number[]
    x?: number[]
    y?: number[]
    z?: number[]
    track?: number[]
    /** Authoring `track_source` per row — a pop UID (see MULTI_POP_TRACKING_ORPHANS_PLAN.md → P1),
     *  the sentinel `"whole_seg"` for whole-segmentation tracking, or `""` for legacy/unmarked.
     *  Empty on payloads from older servers → `filterPayloadByTrackSource` becomes a no-op. */
    trackSource?: string[]
    /** With waiting track edits laid on (`withTrackChanges`): the track each cell has in the table, which `track` then
     *  isn't. An id from anywhere else (the timeline, a plot, a selection) is of these. */
    storedTrack?: number[]
  }
  pops: OverlayPop[]
  colourColumns: string[]
  colourBy: string | null
  /** How to colour by it — the SERVER decides, through the same `_is_categorical_col` rule the plots
   *  use, so the viewer and a plot of the same column never disagree about its type. */
  valueKind?: 'categorical' | 'numeric' | 'track' | null
  /** Distinct values, for `categorical`. */
  valueLevels?: (number | string)[] | null
  /** a cluster column with cluster populations: each claimed id → its population's colour (an id in
   *  none draws "no value") — the server's `cluster_pop_colours`, which the movie draws too */
  valueColours?: Record<string, string> | null
  /** those populations, for the legend: one per name, in the ids' order */
  valueGroups?: { name: string; colour: string }[] | null
  /** `[lo, hi]`, for `numeric`. */
  valueRange?: [number, number] | null
  values: (number | string | null)[] | null
  valueName?: string
  popType?: string
  note?: string
  /** names the stored tracks (`track_stamp`), null when there are none */
  trackStamp?: string | null
}

/** `/api/viewer/overlays?part=pops` — the populations alone, for a viewer that holds the cells. */
export interface OverlayPopsPayload { pops: OverlayPop[]; valueName?: string; popType?: string }

export function overlaysUrl(q: {
  projectUid: string; imageUid: string; valueName?: string
  popType?: string; colourBy?: string
  /** `pops`: the populations alone (`OverlayPopsPayload`) — no cells, no table read */
  part?: 'pops'
}): string {
  const p = new URLSearchParams({ projectUid: q.projectUid, imageUid: q.imageUid })
  if (q.valueName) p.set('valueName', q.valueName)
  if (q.popType) p.set('popType', q.popType)
  if (q.colourBy) p.set('colourBy', q.colourBy)
  if (q.part) p.set('part', q.part)
  return '/api/viewer/overlays?' + p.toString()
}

/** Tracks on a segmentation whose population was deleted (`orphan_track_sources`): no pop can draw
 *  them until tracking is re-run. `path` = where that pop last was, null when the history doesn't say. */
export interface OrphanTracks { valueName: string; path: string | null; cells: number }
/** `/api/viewer/pop-types` — which stored pop types this image has pops of, and whether any of its
 *  segmentations is tracked. What the "On the image" switches are filtered by (`onImageSwitches`).
 *  `orphanTracks` is absent from a server older than it. */
export interface PresentPopTypes { popTypes: string[]; tracked: boolean; orphanTracks?: OrphanTracks[] }
/** The Tracks section's line for orphaned tracks — the problem; `orphanTracksTip` is the fix. No
 *  population's ribbon draws them, but the segmentation's own tracks button (On the image) draws
 *  every track it has, theirs included; re-tracking gives them to a current population. */
export function orphanTracksLine(o: OrphanTracks): string {
  return `${o.valueName} tracks came from ${o.path ?? 'a population'} — deleted since`
}
export function orphanTracksTip(o: OrphanTracks): string {
  return `Show them with the ${o.valueName} tracks button under On the image, or re-run tracking`
}
export function popTypesUrl(q: { projectUid: string; imageUid: string }): string {
  return '/api/viewer/pop-types?' + new URLSearchParams({ projectUid: q.projectUid, imageUid: q.imageUid }).toString()
}

/** `/api/viewer/skeletons` — a skeleton's branch polylines as segments, µm, `t` -1 = every frame. */
export interface SkeletonPayload {
  valueName: string
  flat: boolean
  nSegments: number
  t: number[]
  /** the plane each segment draws on, -1 = every plane (server-computed — never floor µm back) */
  plane: number[]
  /** each segment's branch's skan `branch-type` (0–3, -1 = none) — what `SKELETON_BY_TYPE` colours by */
  type: number[]
  x0: number[]; y0: number[]; z0: number[]
  x1: number[]; y1: number[]; z1: number[]
  note?: string
}

export function skeletonsUrl(q: { projectUid: string; imageUid: string; valueName: string }): string {
  return '/api/viewer/skeletons?' + new URLSearchParams(q).toString()
}

/** `/api/viewer/spatial-graphs` — a neighbour graph's edges as segments, the skeleton payload's shape
 *  and units (`spatial_graph_segments`). `nCrossFrame` / `nUnplaced`: edges it could not draw. */
export interface SpatialGraphPayload {
  suffix: string
  flat: boolean
  nSegments: number
  /** the whole graph's edges — `nSegments` is the window's */
  nTotal?: number
  /** the frames this reply holds (with the every-frame lines); null = every frame */
  tLo?: number | null; tHi?: number | null
  t: number[]
  plane: number[]
  x0: number[]; y0: number[]; z0: number[]
  x1: number[]; y1: number[]; z1: number[]
  nCrossFrame: number
  nUnplaced: number
  /** a mask was re-segmented after the graph: its labels may name other cells now */
  stale: boolean
  /** each segment's two cells: `(vns[aVn[i]], aLabel[i])` and `(vns[bVn[i]], bLabel[i])` */
  vns: string[]
  aVn: number[]; aLabel: number[]
  bVn: number[]; bLabel: number[]
  note?: string
}

/** `t`: only the frames around it that fit one reply (`tLo`..`tHi`) — a time-lapse graph runs to
 *  millions of edges. */
export function spatialGraphsUrl(q: { projectUid: string; imageUid: string; suffix: string; t?: number }): string {
  const { t, ...rest } = q
  return '/api/viewer/spatial-graphs?' + new URLSearchParams(t === undefined ? rest : { ...rest, t: String(t) }).toString()
}

/** Does `g` hold frame `t`'s edges — a reply with no window holds every frame. */
export function graphCoversFrame(g: Pick<SpatialGraphPayload, 'tLo' | 'tHi'>, t: number): boolean {
  return g.tLo == null || g.tHi == null || (t >= g.tLo && t <= g.tHi)
}

/** `g` with only the edges whose two cells are both in `cells` (segmentation → labels) — "only between
 *  shown populations". A fixed-window graph's tile borders join no cells (segmentation "") and are
 *  always kept. The movie keeps the same edges (`spatial_graph_between`). */
export function graphEdgesBetween(g: SpatialGraphPayload, cells: ReadonlyMap<string, ReadonlySet<number>>): LinePayload {
  const inA = g.vns.map(vn => cells.get(vn))
  const keep: number[] = []
  for (let i = 0; i < g.nSegments; i++)
    if (g.vns[g.aVn[i]] === '' || (inA[g.aVn[i]]?.has(g.aLabel[i]) && inA[g.bVn[i]]?.has(g.bLabel[i]))) keep.push(i)
  const pick = (a: number[]) => keep.map(i => a[i])
  return { nSegments: keep.length, t: pick(g.t), plane: pick(g.plane),
           x0: pick(g.x0), y0: pick(g.y0), z0: pick(g.z0), x1: pick(g.x1), y1: pick(g.y1), z1: pick(g.z1) }
}

/** A neighbour graph's line colour until one is picked — the movie's `SPATIAL_GRAPH_COLOUR` too. */
export const SPATIAL_GRAPH_COLOUR = WHITE
/** Its lines' width until one is picked, in the tail width's units (image px in the viewer) — a quarter
 *  of the default tail: a graph has ~3 lines per cell. `shaders/constants.json`, which the movie reads too. */
export const SPATIAL_GRAPH_WIDTH: number = SHADER_CONSTANTS.SPATIAL_GRAPH_WIDTH

/** `/api/viewer/region-edges` — a region's boundary (`spatialAnalysis.regionEdge`) as segments, the
 *  skeleton payload's shape and units (`region_edge_segments`). The image frame is never part of it. */
export interface RegionEdgePayload {
  suffix: string
  flat: boolean
  nSegments: number
  t: number[]
  plane: number[]
  x0: number[]; y0: number[]; z0: number[]
  x1: number[]; y1: number[]; z1: number[]
  note?: string
}

export function regionEdgesUrl(q: { projectUid: string; imageUid: string; suffix: string }): string {
  return '/api/viewer/region-edges?' + new URLSearchParams(q).toString()
}

/** A region boundary's line colour until one is picked — `palettes.json` → `regionEdge`, which the
 *  movie reads too. Yellow: it must stand apart from white graph edges and grey tails. */
export const REGION_EDGE_COLOUR: string = palettesJson.regionEdge
/** Its width until one is picked, in the tail width's units — `shaders/constants.json`, which the movie
 *  reads too. Twice a graph edge's: one outline per region, so it can be bolder without burying cells. */
export const REGION_EDGE_WIDTH: number = SHADER_CONSTANTS.REGION_EDGE_WIDTH

/** A static line's end-timepoint lane: -1 (drawn unfaded, at the tail width), or -(1 + width) for a
 *  line with its own width (`lineWidth` in `shaders/overlay_quads.wgsl`; the movie's `static_line_t1`). */
export const staticLineTEnd = (width?: number): number =>
  width !== undefined && width > 0 ? -(1 + width) : -1

/** Static lines `appendSkeletonLines` draws: a skeleton (coloured per segment by `type`) or a
 *  neighbour graph (one colour, no `type`). */
export type LinePayload = Pick<SkeletonPayload, 'nSegments' | 't' | 'plane' | 'x0' | 'y0' | 'z0' | 'x1' | 'y1' | 'z1'>
  & { type?: number[] }

/** A skeleton's colour meaning "by branch type" — what the viewer draws and `viewerLook` sends as the
 *  look's `skeletons` colour; the movie reads it the same way (`branch_type_colour`). A hex instead
 *  draws every line in that colour. */
export const SKELETON_BY_TYPE = 'branchType'

/** A skeleton line's colour by its branch's skan type (0 endpoint-to-endpoint, 1 endpoint-to-junction,
 *  2 junction-to-junction, 3 isolated cycle) — `palettes.json`, the list the movie reads too. */
export const BRANCH_TYPE_COLOURS: readonly string[] = palettesJson.branchTypeColours
export const branchTypeColour = (type: number): string => BRANCH_TYPE_COLOURS[type] ?? WHITE
/** The key the viewer shows beside them, in type order — the branching task's pop names
 *  (`_BRANCH_TYPE_POP_NAME`, pinned to this JSON by the API suite). */
export const BRANCH_TYPE_NAMES: readonly string[] = palettesJson.branchTypeNames

/**
 * The z PLANE a µm z coordinate sits on: plane k covers [k, k+1) voxels, the convention the slab
 * route indexes with and the movie renderer floors native voxel z by. Not a bare
 * `Math.floor(zUm / vz)`: centroids arrive as `voxel z × voxelUm[2]` (`scale_centroids!`), and
 * dividing back is not exact — `(3 × 0.7) / 0.7` is 2.9999…, which floors one plane low, so a cell
 * on plane 3 drew on plane 2 in the viewer and on plane 3 in a recorded movie. A quotient within
 * `PLANE_SNAP` of an integer is that integer; anything else floors.
 */
const PLANE_SNAP = 1e-3
export function zPlaneOf(zUm: number, vz: number): number {
  const q = zUm / (vz || 1)
  const k = Math.round(q)
  return Math.abs(q - k) < PLANE_SNAP ? k : Math.floor(q)
}

/** Floats per point instance: x, y, z (µm), r, g, b, plane. */
export const POINT_STRIDE = 7

export interface PointBuffer {
  /** Instance data, `POINT_STRIDE` floats each, ordered by timepoint. */
  data: Float32Array
  /** timepoint → `[firstInstance, instanceCount]`. Absent when a timepoint has no points. */
  ranges: Map<number, [number, number]>
  /** Instances in total — `data.length / POINT_STRIDE`. */
  count: number
}

const EMPTY: PointBuffer = { data: new Float32Array(0), ranges: new Map(), count: 0 }

/**
 * Instance data for every visible population's points, ordered by timepoint.
 *
 * A cell in several populations is emitted ONCE PER POPULATION, which is deliberate rather than lazy:
 * viewer draws one Points layer per population, so a cell in `/A` and in `/A/B` is visible in both and
 * takes the colour of whichever is on top. Collapsing to one entry would mean picking a winner here,
 * silently, and the population hierarchy means the overlap is the normal case rather than the odd one.
 * The cost is bounded by the hierarchy depth (~2-3x the cells), not by the number of populations.
 *
 * `plane` rides along per instance so the 2D view can hide the points that are not on the plane being
 * shown WITHOUT a rebuild — the shader collapses those quads. A CPU filter would mean a new buffer and
 * an upload on every z step, and the z slider is a continuous control.
 */
export function buildPointBuffer(
  payload: OverlayPayload | null, meta: ViewerMeta | null, hidden: ReadonlySet<string> = new Set(),
  palette: readonly string[] = [],
): PointBuffer {
  return payload ? buildPointBufferLayers([{ payload, hidden }], meta, palette) : EMPTY
}

/** One population layer — a (segmentation, pop type) payload and the pop paths hidden in it. */
export interface PointLayer {
  payload: OverlayPayload
  hidden?: ReadonlySet<string>
  /** dim the dots of cells with no track ("Tracked only", `UNTRACKED_DIM`) */
  dimUntracked?: boolean
  /** drop the dots of cells with no track instead (Untracked: hide) — wins over `dimUntracked` */
  hideUntracked?: boolean
  /** The viewer's pick selection as it applies to this layer (`pickLayerSelection`): absent = no
   *  selection, every dot as usual; a set = dim every dot whose label is NOT in it (`PICK_DIM`). */
  selected?: ReadonlySet<number>
  /** a colour per payload row that wins over the pop colour and colour-by (`trackHeadLayer`) */
  rowRgb?: (row: number) => [number, number, number] | null
}

/** How much of its colour an untracked cell's dot keeps under "Tracked only" — dimmed, not hidden, so
 *  a gated cell the tracker missed stays visible. The movie dims by the same factor
 *  (`UNTRACKED_DIM`, api/src/overlay_author.jl). docs/todo/TRACK_SUBPOP_GATING_PLAN.md (Decision 9). */
export const UNTRACKED_DIM = 0.35

/** What the viewer does with an untracked cell's dot while its segmentation's tracks are drawn: dim it
 *  ("Tracked only", the default), drop it, or draw it as usual. */
export type UntrackedDots = 'dim' | 'hide' | 'show'

/** How much of its colour a dot OUTSIDE the viewer's pick selection keeps while one is active — the
 *  linked-brushing convention (select in one view, dim the rest), so the picked cells stand out in
 *  their own colour. Dimmer than `UNTRACKED_DIM`: the two stack, and a selection is the louder ask.
 *  Viewer-only: the movie never sees a transient selection. */
export const PICK_DIM = 0.25

/** A payload row's cell is in a track (the overlays route sends -1 for none). */
export const isTrackedRow = (track: readonly number[] | undefined, r: number): boolean =>
  !!track && track[r] > 0

/** How many of `labels` are tracked cells of `payload` — a population's "tracked of gated". 0 when the
 *  segmentation carries no tracks. */
export function trackedLabelCount(payload: OverlayPayload, labels: readonly number[]): number {
  const { label, track } = payload.cells
  if (!label || !track || !track.length) return 0
  const row = labelRows(label)
  let n = 0
  for (const l of labels) { const r = row(l); if (r >= 0 && track[r] > 0) n++ }
  return n
}

/**
 * Every layer's points in ONE instance buffer, ordered by timepoint. The viewer draws the
 * populations of every segmentation and every pop type that is on at once — a layer per
 * (segmentation, pop type) — and the renderer has one points buffer, so they merge here.
 */
export function buildPointBufferLayers(
  layers: readonly PointLayer[], meta: ViewerMeta | null, palette: readonly string[] = [],
): PointBuffer {
  if (!meta || !layers.length) return EMPTY
  const vz = meta.voxelUm[2] || 1
  // one colour-by scale over every layer that draws — the same value is the same colour on every segmentation
  const scale = drawnColourScale(layers)

  // Emit (layer, row, colour) triples first, into typed arrays sized for every shown member, so the
  // sort has something small to work on.
  let cap = 0
  for (const { payload, hidden } of layers) {
    for (const pop of payload.pops) if (!hidden?.has(pop.path)) cap += pop.labels.length
  }
  if (cap === 0) return EMPTY
  const lay = new Int32Array(cap)
  const rows = new Int32Array(cap)
  const cols = new Float32Array(cap * 3)
  let k = 0
  for (let li = 0; li < layers.length; li++) {
    const { payload, hidden, dimUntracked, hideUntracked, selected, rowRgb } = layers[li]
    const { label, x, y, track } = payload.cells
    const hasTracks = !!track && track.length > 0
    const dim = !!dimUntracked && hasTracks
    const hide = !!hideUntracked && hasTracks
    if (!label || !x || !y || label.length === 0) continue
    const row = labelRows(label)
    const byValue = colourByValue(payload, palette, scale)
    for (const pop of payload.pops) {
      // `hidden` is the ONLY authority here. The payload's `show` is the gating manager's flag, and it
      // seeds `hidden` once when the overlays are fetched — testing it again would mean a population the
      // user switched on in the viewer still drew nothing, with a toggle that says it is on.
      if (hidden?.has(pop.path)) continue
      const popRgb = hexToUnit(pop.colour)
      for (const l of pop.labels) {
        const r = row(l)
        if (r < 0) continue                    // membership can name a cell the table no longer holds
        if (hide && !isTrackedRow(track, r)) continue
        lay[k] = li
        rows[k] = r
        // Colour-by wins over the population colour when it is on, which is what makes it useful: the
        // populations are still what SELECTS the cells, the column is what shades them.
        const rgb = rowRgb?.(r) ?? (byValue ? byValue(r) : popRgb)
        const f = (dim && !isTrackedRow(track, r) ? UNTRACKED_DIM : 1) *
                  (selected && !selected.has(l) ? PICK_DIM : 1)
        cols[k * 3] = rgb[0] * f; cols[k * 3 + 1] = rgb[1] * f; cols[k * 3 + 2] = rgb[2] * f
        k++
      }
    }
  }
  if (k === 0) return EMPTY

  // Ordered by timepoint, stable, which is what buys the contiguous per-frame range the whole design
  // rests on: no rebuild and no upload when the timepoint changes. A COUNTING sort over the frame
  // index — linear, where the comparator sort it replaced was n log n with a closure per compare:
  // measured on a 608k-cell movie (~1.3M instances) it took seconds on the main thread, which the
  // viewer popup shares with the app, so every gate edit froze both.
  const tp = (i: number) => {
    const t = layers[lay[i]].payload.cells.t
    return t && t.length ? Math.round(t[rows[i]]) : 0
  }
  const order = timeOrder(k, tp)

  const data = new Float32Array(k * POINT_STRIDE)
  const ranges = new Map<number, [number, number]>()
  let cur = NaN
  for (let n = 0; n < k; n++) {
    const i = order[n]
    const r = rows[i]
    const { x, y, z } = layers[lay[i]].payload.cells
    const o = n * POINT_STRIDE
    data[o] = x![r]
    data[o + 1] = y![r]
    data[o + 2] = z && z.length ? z[r] : 0
    data[o + 3] = cols[i * 3]
    data[o + 4] = cols[i * 3 + 1]
    data[o + 5] = cols[i * 3 + 2]
    // Which z PLANE this centroid sits on, so the 2D view can match it against the plane on screen.
    // Floor, not round — a plane covers [k, k+1) voxels — through `zPlaneOf`, which undoes the µm
    // round trip first.
    data[o + 6] = z && z.length ? zPlaneOf(z[r], vz) : 0
    const key = tp(i)
    if (key !== cur) { cur = key; ranges.set(key, [n, 0]) }
    const range = ranges.get(key)!
    range[1]++
  }
  return { data, ranges, count: k }
}

/** label → its row in `label`, -1 when absent. Cell labels are small non-negative integers, so a dense
 *  table answers it (a `Map` of 600k entries was a third of a large movie's build); anything else —
 *  a negative, a fraction, labels far sparser than the rows — keeps the `Map`. */
export function labelRows(label: readonly number[]): (l: number) => number {
  let max = -1, dense = true
  for (const l of label) {
    if (!Number.isInteger(l) || l < 0) { dense = false; break }
    if (l > max) max = l
  }
  if (dense && max < 4 * label.length + 1024) {
    const at = new Int32Array(max + 1).fill(-1)
    for (let i = 0; i < label.length; i++) at[label[i]] = i
    return l => (Number.isInteger(l) && l >= 0 && l <= max ? at[l] : -1)
  }
  const m = new Map<number, number>()
  for (let i = 0; i < label.length; i++) m.set(label[i], i)
  return l => m.get(l) ?? -1
}

/** Indices `0..n-1` ordered by `key(i)` ascending, ties in index order (a stable sort). Integer
 *  keys over a modest span take a counting sort; anything else (a non-integer, a span past 4M) the
 *  comparator sort, which gives the same order. */
export function timeOrder(n: number, key: (i: number) => number): Int32Array {
  const keys = new Float64Array(n)
  let lo = Infinity, hi = -Infinity, ints = true
  for (let i = 0; i < n; i++) {
    const v = key(i); keys[i] = v
    if (!Number.isInteger(v)) ints = false
    else { if (v < lo) lo = v; if (v > hi) hi = v }
  }
  const order = new Int32Array(n)
  if (!ints || hi - lo > 4_000_000) {
    const idx = Array.from({ length: n }, (_, i) => i)
    idx.sort((a, b) => keys[a] - keys[b] || a - b)
    order.set(idx)
    return order
  }
  const start = new Int32Array(hi - lo + 2)
  for (let i = 0; i < n; i++) start[keys[i] - lo + 1]++
  for (let b = 1; b < start.length; b++) start[b] += start[b - 1]
  for (let i = 0; i < n; i++) order[start[keys[i] - lo]++] = i
  return order
}

/** `[first, count]` for one timepoint, or `null` when nothing is drawn there. */
export function timepointRange(buf: PointBuffer, t: number): [number, number] | null {
  return buf.ranges.get(Math.round(t)) ?? null
}

export { OVERLAY_GREY }

/** `#rrggbb` → three floats in 0..1. Unknown or malformed → white, never invisible: a point that is
 *  there but the wrong colour is a bug you can see, one that is not drawn looks like missing data. */
export function hexToUnit(hex: string | null | undefined): [number, number, number] {
  const m = /^#?([0-9a-f]{6})$/i.exec((hex ?? '').trim())
  if (!m) return [1, 1, 1]
  const v = parseInt(m[1], 16)
  return [((v >> 16) & 255) / 255, ((v >> 8) & 255) / 255, (v & 255) / 255]
}

/**
 * Whether an overlay payload has anything to draw at all.
 *
 * Separate from `nCells` because they answer different questions: a segmented image with no gating has
 * thousands of cells and no populations, and the panel should say "no populations" rather than show an
 * empty overlay and let the user wonder which of the two failed.
 */
export function overlaySummary(p: OverlayPayload | null): {
  cells: number; pops: number; visible: number; tracked: number; dropped: number
} {
  if (!p) return { cells: 0, pops: 0, visible: 0, tracked: 0, dropped: 0 }
  const track = p.cells.track ?? []
  let tracked = 0
  for (const v of track) if (v > 0) tracked++
  return {
    cells: p.nCells,
    pops: p.pops.length,
    visible: p.pops.filter(q => q.show).length,
    tracked,
    dropped: p.nDropped ?? 0,
  }
}

/** `overlaySummary` over several population layers. A segmentation's cells count once, however many
 *  of its pop types are on (each layer carries the same cell table). */
export function overlayLayersSummary(layers: readonly { vn: string; payload: OverlayPayload }[]): {
  cells: number; pops: number; visible: number; tracked: number; dropped: number
} {
  const out = { cells: 0, pops: 0, visible: 0, tracked: 0, dropped: 0 }
  const seen = new Set<string>()
  for (const { vn, payload } of layers) {
    const one = overlaySummary(payload)
    out.pops += one.pops
    out.visible += one.visible
    if (seen.has(vn)) continue
    seen.add(vn)
    out.cells += one.cells
    out.tracked += one.tracked
    out.dropped += one.dropped
  }
  return out
}

// ── Filtering ────────────────────────────────────────────────────────────────────
// Narrow one `cells.*` column to the `keep` rows. An EMPTY column is an axis the table does not have —
// `cells.z` on a 2D segmentation is `[]` — and stays empty: mapping it would give `keep.length`
// undefineds, which every reader's `z.length ? z[r] : 0` takes as present and writes as NaN.
function pickRows<T>(arr: T[] | undefined, keep: number[]): T[] | undefined {
  if (!arr) return undefined
  return arr.length ? keep.map(i => arr[i]) : arr
}

// Given a payload and a population's cell labels, return a NEW payload whose `cells.*` arrays only
// carry rows whose `label` is in the set. The pops list, colour-by columns and the flags are
// carried across unchanged — this only narrows the row axis. Used for gated-track-pop ribbons and
// track-cluster ribbons (VIEWER_CONTROLS_SPLIT_PLAN.md → P7 tail): each pop feeds a filtered
// payload to `buildMultiTrackBuffer` as its own source, so a pop's tracks draw in the pop's colour
// rather than the palette cycle.
//
// A payload with no `cells.label` array cannot be filtered (nothing to match against). We return
// an empty payload rather than the original — the pop's job here is to REDUCE, and if the reducer
// cannot match rows the pop contributes nothing rather than everything.
/**
 * Same shape as `filterPayloadByLabels`, but keys off the track each cell has in the table — for the
 * "highlight ONLY these track ids on the viewer" primitive that restores the pre-napari-retire
 * behaviour of `showTracksInNapari` (removed with napari, without a browser-viewer replacement).
 *
 * A payload with no `cells.track` array cannot be filtered (nothing to match), so we return an
 * empty payload — same reducer discipline as the label version. An empty `trackIds` set means "no
 * highlight" and the caller should pass the ORIGINAL payload rather than call this; the check
 * lives at the call site so this function's contract stays "reduce".
 */
export function filterPayloadByTracks(payload: OverlayPayload, trackIds: ReadonlySet<number>)
  : OverlayPayload {
  const tracks = payload.cells.storedTrack ?? payload.cells.track
  if (!tracks || !trackIds.size) {
    return { ...payload, nCells: 0, cells: { label: [], t: [], x: [], y: [], z: [], track: [] } }
  }
  const keep: number[] = []
  for (let i = 0; i < tracks.length; i++) if (trackIds.has(tracks[i])) keep.push(i)
  const pick = <T>(arr: T[] | undefined): T[] | undefined => pickRows(arr, keep)
  return {
    ...payload,
    nCells: keep.length,
    cells: {
      label: pick(payload.cells.label),
      t:     pick(payload.cells.t),
      x:     pick(payload.cells.x),
      y:     pick(payload.cells.y),
      z:     pick(payload.cells.z),
      track: pick(payload.cells.track),
    },
    values: payload.values ? keep.map(i => payload.values![i]) : payload.values,
  }
}

export function filterPayloadByLabels(payload: OverlayPayload, labels: ReadonlySet<number>)
  : OverlayPayload {
  const labs = payload.cells.label
  if (!labs || !labels.size) {
    return { ...payload, nCells: 0, cells: { label: [], t: [], x: [], y: [], z: [], track: [] } }
  }
  const keep: number[] = []
  for (let i = 0; i < labs.length; i++) if (labels.has(labs[i])) keep.push(i)
  const pick = <T>(arr: T[] | undefined): T[] | undefined => pickRows(arr, keep)
  return {
    ...payload,
    nCells: keep.length,
    cells: {
      label:       pick(payload.cells.label),
      t:           pick(payload.cells.t),
      x:           pick(payload.cells.x),
      y:           pick(payload.cells.y),
      z:           pick(payload.cells.z),
      track:       pick(payload.cells.track),
      trackSource: pick(payload.cells.trackSource),
      storedTrack: pick(payload.cells.storedTrack),
    },
    // values are per-row (like cells.*), so they must be picked too when present.
    values: payload.values ? keep.map(i => payload.values![i]) : payload.values,
  }
}

/** The sentinel Julia writes for whole-segmentation tracking — pairs with `WHOLE_SEG_TRACK_SOURCE`
 *  in `app/src/gating/popmanager/types.jl`. Kept as a string constant so the two sides stay in sync
 *  in review even though the value never leaves each side's own reader. */
export const WHOLE_SEG_TRACK_SOURCE = 'whole_seg'

/** May the population `popUid` draw a track of `source`? Its own, one of the whole segmentation, or an unmarked one. */
export const drawsTracksOf = (source: string, popUid: string): boolean =>
  source === '' || source === WHOLE_SEG_TRACK_SOURCE || source === popUid

/**
 * Restrict a payload to rows whose `track_source` is authored by `popUid` — mirrors the Julia
 * attribution rule in `_pop_has_authored_tracks` (`app/src/gating/popmanager/allow_list.jl`):
 *
 *   - `""` (unmarked / legacy / no `track_source` column on disk) → keep (everyone's row)
 *   - `WHOLE_SEG_TRACK_SOURCE` → keep (prime-everything whole-seg tracking)
 *   - `popUid` → keep (this pop authored it)
 *   - anything else → drop (a sibling pop authored it)
 *
 * The bug this fixes: a cell in `/qc/test`'s gate whose `track_id` was authored by an earlier
 * `/qc/CD169-` tracking run has both `label ∈ /qc/test.labels` AND `track_source == /qc/CD169-`.
 * `filterPayloadByLabels` alone lets the CD169- track ribbon draw under /qc/test's colour. This
 * helper is the missing second half — the caller composes both so ribbons only show cells that
 * are BOTH in the pop AND authored by (or unattributed under) this pop.
 *
 * A payload with no `cells.trackSource` (legacy backend, pre-orphan-guard ship) — return unchanged
 * so old servers keep behaving as they did. Empty `popUid` — same fallback, since there's nothing
 * to match against; the caller should skip this filter rather than call with an empty uid.
 */
export function filterPayloadByTrackSource(payload: OverlayPayload, popUid: string): OverlayPayload {
  const sources = payload.cells.trackSource
  if (!sources || !sources.length || !popUid) return payload
  const keep: number[] = []
  for (let i = 0; i < sources.length; i++) if (drawsTracksOf(sources[i], popUid)) keep.push(i)
  const pick = <T>(arr: T[] | undefined): T[] | undefined => pickRows(arr, keep)
  return {
    ...payload,
    nCells: keep.length,
    cells: {
      label:       pick(payload.cells.label),
      t:           pick(payload.cells.t),
      x:           pick(payload.cells.x),
      y:           pick(payload.cells.y),
      z:           pick(payload.cells.z),
      track:       pick(payload.cells.track),
      trackSource: pick(payload.cells.trackSource),
      storedTrack: pick(payload.cells.storedTrack),
    },
    values: payload.values ? keep.map(i => payload.values![i]) : payload.values,
  }
}

// ── Track tails ──────────────────────────────────────────────────────────────────

/** Floats per segment instance: ax, ay, az, bx, by, bz, r, g, b, plane, end timepoint. The end
 *  timepoint is what the shader fades a tail by (`tailAlpha` in `shaders/overlay_quads.wgsl`). */
export const SEG_STRIDE = 11

export interface SegmentBuffer {
  /** Segment instances, `SEG_STRIDE` floats each, ordered by the segment's END timepoint. */
  data: Float32Array
  /** First instance whose end timepoint is `>= t`, for t in `0..nT`. Monotonic, so a tail is O(1). */
  firstAt: Int32Array
  /** One past the last instance whose end timepoint is `<= t`. */
  endAt: Int32Array
  count: number
  /** Skeleton lines appended after the track segments (`appendSkeletonLines`): `[start, n)` holds the
   *  lines drawn on every frame, then each frame's in frame order — `linesFirstAt[t]`..`linesEndAt[t]`.
   *  Absent = no skeletons. */
  lines?: { start: number; allCount: number; firstAt: Int32Array; endAt: Int32Array }
}

const EMPTY_SEG: SegmentBuffer = {
  data: new Float32Array(0), firstAt: new Int32Array(1), endAt: new Int32Array(1), count: 0,
}

/**
 * One instance per track SEGMENT — a line from a cell's position at one timepoint to the same track's
 * position at the next — ordered by the segment's end timepoint.
 *
 * That order is what makes a TAIL one draw. A tail of L frames ending at `t` is every segment whose end
 * timepoint falls in `[t - L, t]`, and in this order that is a contiguous slice; `firstAt`/`endAt` are
 * monotonic prefix indexes, so finding it is two array reads rather than a scan over L timepoints. The
 * alternative — rebuilding a buffer per frame — is an allocation and an upload on every playback tick.
 *
 * Colour cycles the population palette by track id rather than running the viewer's turbo ramp, because the
 * job here is telling ADJACENT tracks apart, not reading a value off them: no continuous colormap exists
 * in this repo yet (see the plan's open questions), and a categorical cycle does that job exactly.
 *
 * Segments are only made between CONSECUTIVE timepoints of the same track. A track with a gap gets no
 * segment across it — btrack can link across a missed detection, and drawing a straight line over the
 * gap would assert a path the tracker never claimed.
 */
export function buildTrackBuffer(
  payload: OverlayPayload | null, meta: ViewerMeta | null, palette: readonly string[],
): SegmentBuffer {
  if (!payload || !meta) return EMPTY_SEG
  const { t, x, y, z, track } = payload.cells
  if (!t || !x || !y || !track || track.length === 0) return EMPTY_SEG

  const vz = meta.voxelUm[2] || 1
  const nT = Math.max(1, meta.nT)

  // Group row indices by track, then order each track in time. Sorting the whole table once by
  // (track, t) would do the same; grouping first keeps the comparisons inside a track.
  const byTrack = new Map<number, number[]>()
  for (let i = 0; i < track.length; i++) {
    const id = track[i]
    if (id <= 0) continue
    const g = byTrack.get(id)
    g ? g.push(i) : byTrack.set(id, [i])
  }
  if (byTrack.size === 0) return EMPTY_SEG

  const segs: { a: number; b: number; end: number; rgb: [number, number, number] }[] = []
  for (const [id, rows] of byTrack) {
    if (rows.length < 2) continue                     // a single detection is a point, not a path
    rows.sort((p, q) => t[p] - t[q])
    const rgb = hexToUnit(trackIdHex(id, palette))
    for (let k = 1; k < rows.length; k++) {
      const a = rows[k - 1], b = rows[k]
      if (Math.round(t[b]) - Math.round(t[a]) !== 1) continue    // a gap the tracker bridged
      segs.push({ a, b, end: Math.round(t[b]), rgb })
    }
  }
  if (segs.length === 0) return EMPTY_SEG

  segs.sort((p, q) => p.end - q.end)
  const data = new Float32Array(segs.length * SEG_STRIDE)
  for (let n = 0; n < segs.length; n++) {
    const { a, b, rgb } = segs[n]
    const o = n * SEG_STRIDE
    data[o] = x[a]; data[o + 1] = y[a]; data[o + 2] = z && z.length ? z[a] : 0
    data[o + 3] = x[b]; data[o + 4] = y[b]; data[o + 5] = z && z.length ? z[b] : 0
    data[o + 6] = rgb[0]; data[o + 7] = rgb[1]; data[o + 8] = rgb[2]
    // The plane of the segment's END, so the 2D view keeps a tail that arrives on the plane you are
    // looking at. Judging by the start instead would drop the segment that brought the cell here.
    data[o + 9] = z && z.length ? zPlaneOf(z[b], vz) : 0
    data[o + 10] = segs[n].end
  }

  // Prefix indexes over timepoints. Built once; two reads per frame afterwards.
  const firstAt = new Int32Array(nT + 2)
  const endAt = new Int32Array(nT + 2)
  let s = 0
  for (let k = 0; k <= nT + 1; k++) {
    while (s < segs.length && segs[s].end < k) s++
    firstAt[k] = s
  }
  let e = 0
  for (let k = 0; k <= nT + 1; k++) {
    while (e < segs.length && segs[e].end <= k) e++
    endAt[k] = e
  }
  return { data, firstAt, endAt, count: segs.length }
}

/** How track ribbons are coloured. Set per set in the viewer (settings.getTrackColorMode). The
 *  names live in `palettes.json` — same file the Julia offline renderer reads, so a mode
 *  the browser knows is a mode the movie renderer accepts. The union type is authored explicitly
 *  because a JSON import comes in as `string[]`; the parity test in `palettes.test.ts` asserts the
 *  array matches the union so a JSON edit that adds/removes/renames a mode still fails a test
 *  rather than silently mismatching the type. */
export type TrackColorMode = 'track' | 'speed' | 'solid' | 'pop' | 'cell' | 'subpop' | 'class'
export const TRACK_COLOR_MODES: readonly TrackColorMode[] =
  palettesJson.trackColorModes as readonly TrackColorMode[]

/** A step that looks like a jump to another cell: the track, the frame it arrives in, its length in µm. */
export type TrackJump = [track: number, t: number, um: number]
/** Is the step into frame `t` of `track`, `um` long, still that jump? The length says so: a mended step has another. */
export function jumpTest(jumps: readonly TrackJump[]): (track: number, t: number, um: number) => boolean {
  const at = new Map(jumps.map(([track, t, um]) => [`${track}:${t}`, um]))
  return (track, t, um) => { const was = at.get(`${track}:${t}`); return was !== undefined && Math.abs(was - um) < 0.01 * was }
}

/** What the viewer needs to draw ribbons AND label the legend. `sources` mirrors the ticked track
 *  eyes (one entry per input payload that actually contributed segments), so the panel can print a
 *  vn → colour swatch key. `speedRange` is µm per hop (Δt = 1 frame), or null when the mode is not
 *  speed or nothing has speed. */
export interface MultiTrackResult {
  segments: SegmentBuffer
  sources: { vn: string; hex: string; count: number; drawn: string | null }[]
  speedRange: [number, number] | null
  /** Per input payload, for a source asked for `heads`: payload row → its head dot's colour, the hop
   *  arriving at the cell (a track's first cell: its first hop's) — `trackHeadLayer`. Else null. */
  heads: (Map<number, [number, number, number]> | null)[]
}

const EMPTY_MULTI: MultiTrackResult = { segments: EMPTY_SEG, sources: [], speedRange: null, heads: [] }

/**
 * Merge multiple overlays payloads into ONE segment buffer for tracks, colouring by MODE:
 *
 * - `'track'`: cycle the palette by (payload, track id) — telling adjacent tracks apart is the
 *   job, which is what viewer does.
 * - `'speed'`: heat-ramp by segment speed (µm per frame; Δt = 1 for consecutive hops). Fast tracks
 *   are hot, slow tracks are cool. Same ramp as the point colour-by numeric scale, so the reading
 *   is consistent across overlay kinds.
 * - `'solid'`: one palette colour per SOURCE vn — so a viewer showing `default` + `coastalFg` at
 *   once shows two clearly distinguishable "colour swarms" rather than a rainbow that hides which
 *   vn a ribbon came from. This is what the user asked for when multiple track sources are shown.
 * - `'pop'`: the parent gated population's own colour (the swatch shown next to the pop in the
 *   Tracks section), so ribbons match the population's visual identity across the app. Ignores
 *   the Solid legend's ColourPicker override — that override is a per-source recolour and doesn't
 *   belong here. Sources without a pop colour (per-vn track eyes) fall back to the palette cycle.
 * - `'cell'`: each hop takes its ARRIVING cell's colour-by colour (the points' Colour by — an HMM
 *   state, a cluster, a measure), so a ribbon changes colour where the cell's state changes. Same scale as the points (`scale`, the
 *   pooled one), so a ribbon and its dot agree. A source with no colour-by values (per-vn tracks,
 *   track clusters, or no Colour by picked) falls back to its `'pop'` colour.
 * - `'subpop'` / `'class'`: the source's `stepRgb(row, track id)` — its population's sub-population per
 *   step, or the track's class (`utils/viewer/trackClass.ts` → `stepRgbFor`); a source without one
 *   falls back to its `'pop'` colour.
 *
 * IDs are namespaced per payload (`payload_index * 1e7 + track_id`) so a cell in payload A's track
 * 1 never links to a cell in payload B's track 1 — a naive concat would draw a phantom segment.
 *
 * "the tracks ribbons should be configurable to show speed. or track id. or
 * have solid color for all tracks. to distinguish them when multiple track sources are shown".
 */
export function buildMultiTrackBuffer(
  payloads: readonly {
    vn: string; payload: OverlayPayload; colour?: string; popColour?: string
    stepRgb?: ((row: number, track: number) => [number, number, number]) | null
    /** steps drawn in `TRACK_JUMP`, whatever the mode, and over a gap */
    jumps?: readonly TrackJump[]
    /** collect this source's head dot colours (`MultiTrackResult.heads`) */
    heads?: boolean
  }[],
  meta: ViewerMeta | null, palette: readonly string[], mode: TrackColorMode = 'track',
  /** `'cell'` only: the points' colour-by scale and categorical palette, so ribbons match the dots */
  cell: { scale: ColourScale | null; palette: readonly string[] } | null = null,
): MultiTrackResult {
  if (!payloads.length || !meta) return EMPTY_MULTI
  const vz = meta.voxelUm[2] || 1
  const nT = Math.max(1, meta.nT)
  const OFFSET = 10_000_000

  // Per-payload row grouping: (namespaced track id) → row indices. Group first so the O(N log N)
  // per-track sort stays inside a track. Rows are stored as flat records so the segment build below
  // is one linear pass over all payloads, not one per vn.
  interface Row { t: number; x: number; y: number; z: number; id: number; raw: number; source: number; row: number }
  const rows: Row[] = []
  const perSource = payloads.map(() => 0)
  for (let i = 0; i < payloads.length; i++) {
    const c = payloads[i]?.payload?.cells; if (!c) continue
    const ct = c.t ?? [], cx = c.x ?? [], cy = c.y ?? [], cz = c.z ?? [], ctr = c.track ?? []
    const n = Math.min(ct.length, cx.length, cy.length, ctr.length)
    for (let j = 0; j < n; j++) {
      const raw = ctr[j]; if (raw <= 0) continue
      rows.push({ t: ct[j], x: cx[j], y: cy[j], z: cz.length ? cz[j] : 0,
                  id: raw + (i + 1) * OFFSET, raw, source: i, row: j })
    }
  }
  if (!rows.length) return EMPTY_MULTI

  const byTrack = new Map<number, number[]>()
  for (let i = 0; i < rows.length; i++) {
    const id = rows[i].id
    const g = byTrack.get(id)
    g ? g.push(i) : byTrack.set(id, [i])
  }

  // Interim segment records — carry `source` and `speedSq` so the colour pass below (which needs
  // the whole-set min/max for the speed mode) can run after the segments are enumerated.
  interface Seg { ai: number; bi: number; end: number; source: number; speedSq: number; jump: boolean }
  const segs: Seg[] = []
  const jumps = payloads.map(p => p.jumps?.length ? jumpTest(p.jumps) : null)
  for (const idxs of byTrack.values()) {
    if (idxs.length < 2) continue
    idxs.sort((p, q) => rows[p].t - rows[q].t)
    for (let k = 1; k < idxs.length; k++) {
      const a = idxs[k - 1], b = idxs[k]
      const ta = Math.round(rows[a].t), tb = Math.round(rows[b].t)
      const dx = rows[b].x - rows[a].x, dy = rows[b].y - rows[a].y
      const dz = rows[b].z - rows[a].z
      const gap = tb - ta !== 1, jump = jumps[rows[b].source]?.(rows[b].raw, tb, Math.hypot(dx, dy, dz)) ?? false
      if (gap && !jump) continue     // a gap the tracker bridged; don't draw across it, unless the jump is there
      // a hop over a gap is no speed per frame: NaN stays out of the range
      segs.push({ ai: a, bi: b, end: tb, source: rows[b].source, jump, speedSq: gap ? NaN : dx * dx + dy * dy + dz * dz })
    }
  }
  if (!segs.length) return EMPTY_MULTI

  segs.sort((p, q) => p.end - q.end)

  // Speed range (µm per hop, Δt = 1 → distance == speed). Read once here so the colour pass gets a
  // stable normalisation — sorting by end doesn't disturb the (ai, bi) references.
  let sMin = Infinity, sMax = -Infinity
  for (const s of segs) {
    if (s.speedSq < sMin) sMin = s.speedSq
    if (s.speedSq > sMax) sMax = s.speedSq
  }
  const speedRange: [number, number] | null = (mode === 'speed' && segs.length && sMax > 0)
    ? [Math.sqrt(sMin), Math.sqrt(sMax)] : null
  const speedSpan = speedRange ? (speedRange[1] - speedRange[0]) : 0

  // Per-source solid colour: the caller's override wins (user picked one in the Tracks legend);
  // otherwise cycle the palette by source index. Cached in an array so `solidRgb` is O(1) per hit.
  const solidCache: [number, number, number][] = payloads.map((p, i) =>
    hexToUnit(p.colour ?? (palette.length ? palette[i % palette.length] : WHITE)))
  const solidRgb = (src: number): [number, number, number] => solidCache[src] ?? [0.9, 0.9, 0.9]
  // Per-source POPULATION colour: the gated pop's own swatch (`pop.colour`) — set only for gated
  // track pops, not for the per-vn track eye. When absent, cycle the palette (so a non-pop source
  // still draws something rather than going invisible). Independent of `solidCache` so the Solid
  // mode's ColourPicker override doesn't leak into Population mode.
  const popCache: [number, number, number][] = payloads.map((p, i) =>
    hexToUnit(p.popColour ?? (palette.length ? palette[i % palette.length] : WHITE)))
  const popRgb = (src: number): [number, number, number] => popCache[src] ?? [0.9, 0.9, 0.9]
  // By the track's OWN id — not the source-namespaced grouping key — so a track keeps its colour
  // whatever order the sources come in, and the movie (`_build_overlay_state`) can use the same rule.
  const trackRgb = (id: number): [number, number, number] => hexToUnit(trackIdHex(id, palette))
  // Per-source colour-by lookup (`'cell'` only) — null where the source carries no values.
  const byValue = mode === 'cell'
    ? payloads.map(p => colourByValue(p.payload, cell?.palette ?? palette, cell?.scale ?? null))
    : []
  const cellRgb = (b: Row): [number, number, number] => {
    const f = byValue[b.source]
    return f ? f(b.row) : popRgb(b.source)
  }
  const stepRgb = (b: Row): [number, number, number] => {
    const f = payloads[b.source]?.stepRgb
    return f ? f(b.row, b.raw) : popRgb(b.source)
  }
  const speedRgb = (speedSq: number): [number, number, number] => {
    if (!speedRange || speedSpan <= 0) return [0.9, 0.9, 0.9]
    const s = Math.sqrt(speedSq)
    const u = Math.min(1, Math.max(0, (s - speedRange[0]) / speedSpan))
    return heatUnit(u)
  }

  const jumpRgb = hexToUnit(TRACK_JUMP)
  const data = new Float32Array(segs.length * SEG_STRIDE)
  const sourceCounts: number[] = payloads.map(() => 0)
  const heads: (Map<number, [number, number, number]> | null)[] = payloads.map(p => (p.heads ? new Map() : null))
  const arrived: Set<number>[] = payloads.map(() => new Set())
  for (let n = 0; n < segs.length; n++) {
    const s = segs[n], a = rows[s.ai], b = rows[s.bi]
    const rgb = s.jump ? jumpRgb
              : mode === 'speed' ? speedRgb(s.speedSq)
              : mode === 'solid' ? solidRgb(s.source)
              : mode === 'pop' ? popRgb(s.source)
              : mode === 'cell' ? cellRgb(b)
              : mode === 'subpop' || mode === 'class' ? stepRgb(b)
              : trackRgb(a.raw)
    const o = n * SEG_STRIDE
    data[o] = a.x; data[o + 1] = a.y; data[o + 2] = a.z
    data[o + 3] = b.x; data[o + 4] = b.y; data[o + 5] = b.z
    data[o + 6] = rgb[0]; data[o + 7] = rgb[1]; data[o + 8] = rgb[2]
    data[o + 9] = zPlaneOf(b.z, vz)   // plane of segment END — the tail arrives on the plane you see
    data[o + 10] = s.end                 // end timepoint, for the tail fade
    const h = heads[s.source]
    if (h) {
      // an arrival sets the cell's dot; a departure only a cell nothing arrives at (a track's first)
      h.set(b.row, rgb); arrived[s.source].add(b.row)
      if (!arrived[s.source].has(a.row)) h.set(a.row, rgb)
    }
    sourceCounts[s.source]++
    perSource[s.source]++
  }

  // Prefix indexes over timepoints (see buildTrackBuffer for the shape) — built once, two reads per
  // frame afterwards through `tailRange`.
  const firstAt = new Int32Array(nT + 2)
  const endAt = new Int32Array(nT + 2)
  let si = 0, ei = 0
  for (let k = 0; k <= nT + 1; k++) {
    while (si < segs.length && segs[si].end < k) si++
    firstAt[k] = si
    while (ei < segs.length && segs[ei].end <= k) ei++
    endAt[k] = ei
  }

  const sources = payloads.map((p, i) => ({
    vn: p.vn,
    // Legend hex mirrors what solid mode draws — the override if the caller supplied one, otherwise
    // the same palette cycle solidRgb uses. Track/speed modes don't paint by source, so the legend
    // is only consulted when the mode UI actually shows it.
    hex: p.colour ?? (palette.length ? palette[i % palette.length] : WHITE),
    count: perSource[i],
    // The ONE colour this source's tails ARE drawn in — what a captured legend may name. Null when
    // coloured by track or speed: no single swatch is true then.
    // ('cell' is one colour only for a source with no colour-by values — it draws its pop colour)
    drawn: mode === 'solid' ? (p.colour ?? (palette.length ? palette[i % palette.length] : WHITE))
         : mode === 'pop' || (mode === 'cell' && !byValue[i])
           || ((mode === 'subpop' || mode === 'class') && !p.stepRgb)
           ? (p.popColour ?? (palette.length ? palette[i % palette.length] : WHITE))
         : null,
  })).filter(s => s.count > 0)

  return {
    segments: { data, firstAt, endAt, count: segs.length },
    sources,
    speedRange,
    heads,
  }
}

/**
 * Every head-dot layer of a `buildMultiTrackBuffer` result (`trackHeadLayer`), each source's cells less
 * those a shown pop of ITS segmentation (`layers`, by `vn`, `hidden` pops left out) draws a dot for.
 */
export function trackHeadLayers(
  heads: MultiTrackResult['heads'], sources: readonly { vn: string; payload: OverlayPayload }[],
  layers: readonly { vn: string; payload: OverlayPayload; hidden: ReadonlySet<string> }[],
): PointLayer[] {
  const out: PointLayer[] = []
  heads.forEach((h, i) => {
    if (!h) return
    const dotted = new Set<number>()
    for (const l of layers) {
      if (l.vn !== sources[i].vn) continue
      for (const pop of l.payload.pops) if (!l.hidden.has(pop.path)) for (const x of pop.labels) dotted.add(x)
    }
    const layer = trackHeadLayer(sources[i].payload, h, dotted)
    if (layer) out.push(layer)
  })
  return out
}

/** The population dots among `count` points built from `layers` — less the track head dots, which are no
 *  population's: what the Populations panel's "drawn" readout counts. */
export function popDotCount(count: number, layers: readonly PointLayer[]): number {
  let heads = 0
  for (const l of layers) for (const p of l.payload.pops) if (p.path === TRACK_HEAD_PATH) heads += p.labels.length
  return count - heads
}

/** The path of the head-dot layer's one pop (`trackHeadLayer`) — not a stored population. */
export const TRACK_HEAD_PATH = '/_heads'

/**
 * A segmentation's track head dots as a point layer: a dot on every tracked cell in its ribbon's colour
 * (`heads`, from `buildMultiTrackBuffer`), so tracks drawn with no population still show where each cell
 * is — except a cell a population already draws a dot for (`dotted` labels). Null when none is left.
 * The movie's `_track_heads` (`api/src/overlay_author.jl`).
 */
export function trackHeadLayer(
  payload: OverlayPayload, heads: ReadonlyMap<number, [number, number, number]> | null | undefined,
  dotted: ReadonlySet<number>,
): PointLayer | null {
  const label = payload.cells.label
  if (!heads?.size || !label) return null
  const rgb = new Map<number, [number, number, number]>()
  for (const [r, c] of heads) if (!dotted.has(label[r])) rgb.set(r, c)
  if (!rgb.size) return null
  const pop: OverlayPop = { path: TRACK_HEAD_PATH, name: 'Tracks', colour: WHITE, show: true, isTrack: false,
                            labels: [...rgb.keys()].map(r => label[r]) }
  // no colour-by of its own: the dots are the ribbons' colours, and must not join the dots' pooled scale
  return { payload: { ...payload, pops: [pop], colourBy: null, values: null }, rowRgb: r => rgb.get(r) ?? null }
}

/**
 * The newest END timepoint a tail at frame `t` shows — `t + 1`, see `tailRange`. Also the fade's
 * age-0 point (`trail.head`, `tailAlpha` in `shaders/overlay_quads.wgsl`), so the hop drawn solid is the hop the
 * window ends on.
 */
export function tailHead(t: number): number {
  return Math.max(0, Math.round(t)) + 1
}

/**
 * `[first, count]` for a tail of `tailFrames` ending at `t`, or `null` when it is empty.
 *
 * `tailFrames` is a count of FRAMES, as the viewer's `tail_length` is, so L gives L segments per track —
 * the ends fall in `[t - L + 1, t]`, not `[t - L, t]`. The off-by-one matters at the small end, which
 * is where it is visible: at L = 1 the second form draws two hops and looks like the control is
 * ignoring you. `0` means no tail at all, which is what the slider's low end offers.
 */
export function tailRange(
  buf: SegmentBuffer, t: number, tailFrames: number,
): [number, number] | null {
  const L = Math.max(0, Math.round(tailFrames))
  if (buf.count === 0 || L === 0) return null
  // `hi = t + 1` rather than `hi = t` — a segment's END is the timepoint it ARRIVES at, so the
  // segment [t, t+1] is the "current" hop and is included in the visible tail. Viewer's tail_length
  // model does the same on scrub; the old `hi = t` read as broken at t = 0 (window collapsed to
  // [0, 0] and every segment ends at t ≥ 1 → nothing to draw, even though tracks were built).
  // "still no ribbons ... there are tracks in 'default' segmentation".
  const hi = tailHead(t)
  // L frames means L hops visible. `hi - L + 1` keeps the tail's LENGTH at L when hi is shifted:
  // L=1 → [t+1, t+1] = the current hop only; L=2 → [t, t+1] = current + one back.
  const lo = Math.max(0, hi - L + 1)
  const clamp = (k: number) => Math.min(Math.max(k, 0), buf.firstAt.length - 1)
  const first = buf.firstAt[clamp(lo)]
  const end = buf.endAt[clamp(hi)]
  return end > first ? [first, end - first] : null
}

/**
 * `tracks` with `skeletons` (and neighbour graphs, the same `LinePayload`, each with its own `width`)
 * appended as static lines — what one segment buffer and one pipeline draw,
 * so a skeleton costs no texture and no cache budget (docs/todo/DRAW_SPEC_PLAN.md Phase 3). Each line
 * is a segment instance with end timepoint -1 (`tailAlpha` draws it unfaded) on the server's plane
 * (`skeleton_segments`: -1 for a Z-flattened skeleton, which `offPlanes` draws on every plane). Lines on every frame come first, then each
 * frame's in frame order, so a frame's lines are two contiguous ranges (`skeletonLineRanges`).
 */
export function appendSkeletonLines(
  tracks: SegmentBuffer, skeletons: readonly { payload: LinePayload; colour: string; width?: number }[],
  meta: ViewerMeta | null,
): SegmentBuffer {
  const items: { s: LinePayload; i: number; rgb: [number, number, number]; tEnd: number }[] = []
  const byType = BRANCH_TYPE_COLOURS.map(hexToUnit)
  const white = hexToUnit(WHITE)
  for (const { payload, colour, width } of skeletons) {
    const one = colour === SKELETON_BY_TYPE ? null : hexToUnit(colour)
    const tEnd = staticLineTEnd(width)
    for (let i = 0; i < payload.nSegments; i++)
      items.push({ s: payload, i, rgb: one ?? byType[payload.type?.[i] ?? -1] ?? white, tEnd })
  }
  if (!items.length || !meta) return tracks
  const nT = Math.max(1, meta.nT)
  items.sort((a, b) => a.s.t[a.i] - b.s.t[b.i])   // -1 (every frame) first, then by frame
  const start = tracks.count
  const data = new Float32Array((start + items.length) * SEG_STRIDE)
  data.set(tracks.data.subarray(0, start * SEG_STRIDE))
  let allCount = 0
  items.forEach(({ s, i, rgb, tEnd }, k) => {
    const o = (start + k) * SEG_STRIDE
    data[o] = s.x0[i]; data[o + 1] = s.y0[i]; data[o + 2] = s.z0[i]
    data[o + 3] = s.x1[i]; data[o + 4] = s.y1[i]; data[o + 5] = s.z1[i]
    data[o + 6] = rgb[0]; data[o + 7] = rgb[1]; data[o + 8] = rgb[2]
    data[o + 9] = s.plane[i]
    data[o + 10] = tEnd
    if (s.t[i] < 0) allCount++
  })
  const firstAt = new Int32Array(nT + 1), endAt = new Int32Array(nT + 1)
  let si = allCount, ei = allCount
  for (let k = 0; k <= nT; k++) {
    while (si < items.length && items[si].s.t[items[si].i] < k) si++
    firstAt[k] = start + si
    while (ei < items.length && items[ei].s.t[items[ei].i] <= k) ei++
    endAt[k] = start + ei
  }
  return { ...tracks, data, lines: { start, allCount, firstAt, endAt } }
}

/** The skeleton line ranges `[first, count]` drawn at frame `t` (`appendSkeletonLines`). */
export function skeletonLineRanges(buf: SegmentBuffer, t: number): [number, number][] {
  const l = buf.lines
  if (!l || t < 0) return []
  const out: [number, number][] = []
  if (l.allCount > 0) out.push([l.start, l.allCount])
  const k = Math.min(Math.round(t), l.firstAt.length - 1)
  const n = l.endAt[k] - l.firstAt[k]
  if (n > 0) out.push([l.firstAt[k], n])
  return out
}

/**
 * Hand the built point + segment buffers to a renderer. Every freshly CONSTRUCTED renderer needs this:
 * its GPU buffers start empty, and the viewer only rebuilds the buffers when the population data or
 * visibility changes — so a renderer swapped in by a 2D↔3D, flat↔brick or ±planes switch (each can
 * change the renderer kind) drew no points until a population toggle forced a rebuild.
 */
export function seedRendererOverlays(
  r: { setOverlayPoints(data: Float32Array): void; setOverlaySegments(data: Float32Array): void },
  points: Pick<PointBuffer, 'data'>, segments: Pick<SegmentBuffer, 'data'>,
): void {
  r.setOverlayPoints(points.data)
  r.setOverlaySegments(segments.data)
}

/** How the overlays draw — the viewer's point + track settings, in the units the renderers take. */
export interface OverlayStyle {
  /** Marker radius and tail width, in IMAGE pixels when `umPerSize` > 0 (they then scale with zoom,
   *  staying the same size relative to the cells) and in screen px when it is 0. */
  pointPx: number
  /** The marker outline, always screen px (capped at half the marker when sizes are image pixels). */
  borderPx: number
  /** µm per size unit — the image's xy pixel size. 0 = sizes are screen px. */
  umPerSize: number
  /** Planes either side of the window a point still draws on (a cell spans several planes). */
  pointZTol: number
  /** Tail length in FRAMES — see `tailRange`. 0 = no tail. */
  tailFrames: number
  tailPx: number
  /** The ribbons' own z reach — usually wider than the points': a track reads best with slack. */
  trackZTol: number
}

/**
 * Point a renderer's overlay draws at the frame on screen: timepoint `t`'s slice of the point buffer
 * and a tail ending at `t`, each with its own plane window — `planes` widened by the point or track
 * tolerance. `t < 0` means nothing is on screen yet, so both draws are empty. The ONE resolver for
 * every renderer, so the volume and tile views cannot disagree on what a frame shows.
 *
 * The tolerance is a single-plane rule (2D, `lo === hi`): one plane alone shows only the few cells
 * centred on it, which reads as random against a mask full of cells. A range — the ±n window, 2D or
 * 3D, or the 3D Depth crop — is itself the selection, so it is drawn exactly: widened, it would mark
 * cells with no signal in the MIP, or in 3D put markers outside the box.
 */
/**
 * The planes a 2D marker draws on: `planes` widened by `zTol` on a single plane (see
 * `setOverlayWindow`), never below plane 0 — a negative low end is the shader's "no filter"
 * (`offPlanes`, overlay_quads.wgsl), so plane 0 with a tolerance would draw every plane's cells.
 * A negative `planes[0]` (no filter) passes through.
 */
export function overlayPlaneWindow(
  planes: readonly [number, number], zTol: number, mode: 'plane' | 'volume',
): [number, number] {
  const [lo, hi] = planes
  if (lo < 0) return [lo, hi]
  const tol = mode === 'plane' && lo === hi ? Math.max(0, zTol) : 0
  return [Math.max(0, lo - tol), hi + tol]
}

export function setOverlayWindow(
  r: {
    setOverlayDraw(first: number, count: number, sizePx: number, planeLo: number, planeHi?: number,
                   borderPx?: number): void
    setOverlaySegmentDraw(first: number, count: number, widthPx: number, planeLo: number,
                          planeHi?: number): void
    setOverlayLineDraw(ranges: readonly (readonly [number, number])[]): void
    setTailFade(head: number, length: number): void
    setOverlaySizeUnit(umPerSize: number): void
  },
  points: PointBuffer, segments: SegmentBuffer, t: number, planes: readonly [number, number],
  style: OverlayStyle, mode: 'plane' | 'volume',
): void {
  r.setOverlaySizeUnit(style.umPerSize)
  const range = t >= 0 ? timepointRange(points, t) : null
  const [pLo, pHi] = overlayPlaneWindow(planes, style.pointZTol, mode)
  r.setOverlayDraw(range ? range[0] : 0, range ? range[1] : 0, style.pointPx, pLo, pHi, style.borderPx)
  const tail = t >= 0 && style.tailFrames > 0 ? tailRange(segments, t, style.tailFrames) : null
  const [sLo, sHi] = overlayPlaneWindow(planes, style.trackZTol, mode)
  r.setOverlaySegmentDraw(tail ? tail[0] : 0, tail ? tail[1] : 0, style.tailPx, sLo, sHi)
  // skeleton lines: the tail's width and plane window, this frame's only
  r.setOverlayLineDraw(skeletonLineRanges(segments, t))
  // Fade by age so a tail reads as a trail in time: the hop arriving now solid, older hops fainter.
  r.setTailFade(tailHead(Math.max(0, t)), style.tailFrames)
}

// ── Colour-by ────────────────────────────────────────────────────────────────────

/** A cell the column has no value for: a dark grey, no lighter than the ramp's floor (navy). Not the
 *  ramp's low end — "not measured" must not read as "measured, and lowest" — and not a mid grey either,
 *  which outshone the low scores when most cells had none (a lens score: only tracked cells). Not
 *  invisible: still a cell, just no data. `palettes.json` → `noValue`, the colour the movie draws too
 *  (`NO_VALUE_COLOUR`, `_cb_prepare` / `mask_id_colours`). */
export const NO_VALUE_HEX: string = palettesJson.noValue
export const NO_VALUE_RGB: [number, number, number] = hexToUnit(NO_VALUE_HEX)

/**
 * A row → colour function for the payload's `colourBy` column, or `null` when there is nothing to
 * colour by.
 *
 * THE RAMP IS THE HOUSE ONE — `BLUE_HEAT_RGB`, the same lookup the gating plots colour their dots by
 * (`plots/flowColors.ts`). Not the viewer's viridis, and that is a deliberate reversal: this started with a
 * generated viridis/turbo table, on the reasoning that no ramp existed to reuse. One landed on `main`
 * while this was being built (the gating colour-by, PR #646), so it does now — and one ramp for "colour
 * by a measure" means the same cell is the same colour on a plot and in the image, which is worth more
 * than matching the viewer's palette. Colour CHOICE was never part of the parity bar.
 *
 * WHICH KIND OF SCALE is the server's answer, not this function's: `valueKind` comes from the same
 * `_is_categorical_col` rule the plots use, so a column that plots as a code set shades as one here.
 * Re-deriving it in TypeScript would be a second answer about the same data — the exact duplication
 * this codebase keeps paying for — and the rule has carve-outs (`clusters.*` is always categorical
 * however many levels; `min_distance#` is a quantity even stored as 0/1) that no local heuristic
 * would reproduce.
 *
 * A numeric column with a zero-width range shades at the ramp's MIDDLE rather than at either end: with
 * lo == hi every cell has the same value, and painting them all "lowest" or all "highest" both assert
 * something the data does not say. (`plots/valueColour.ts` → `normValues` makes the same three calls
 * for the same reasons; that convergence is why sharing the ramp is right.)
 */
/** The house palette a track's own colour comes from — `palettes.json`, the movie's `CECELIA_TRACK_PALETTE`. */
export const TRACK_PALETTE: readonly string[] = palettesJson.palettes.cecelia

/**
 * A track's own colour: `palette[|id| % n]` — the "track" ribbon mode (`buildMultiTrackBuffer`) and a
 * colour-by of `track_id` (`valueKind` `'track'`), so a cell's mask, its dot and its ribbon agree. The
 * movie's `track_id_colour` (`api/src/overlay_author.jl`).
 */
export const trackIdHex = (id: number, palette: readonly string[] = TRACK_PALETTE): string =>
  palette.length ? palette[Math.abs(Math.round(id)) % palette.length] : WHITE

export function colourByValue(
  payload: OverlayPayload, palette: readonly string[] = [], scale: ColourScale | null = null,
): ((row: number) => [number, number, number]) | null {
  const vals = payload.values
  if (!payload.colourBy || !vals || vals.length === 0) return null
  const s = scale ?? pooledColourScale([payload])

  if (s?.kind === 'track') {
    // a track id: the track's ribbon colour, not a slot among the ids (`trackIdHex`)
    return (r: number) => {
      const v = vals[r]
      return typeof v === 'number' && Number.isFinite(v) && v > 0 ? hexToUnit(trackIdHex(v)) : NO_VALUE_RGB
    }
  }
  if (s?.kind === 'categorical') {
    // THE category rule (plots/categoryColours.ts): every level its palette slot by sorted position —
    // what the movie draws (`category_colours`); a cluster column with cluster populations draws the
    // populations' colours instead (`valueColours`, the movie's `_cb_groups`)
    const groups = payload.valueColours
    const colours = groups ? new Map(Object.entries(groups)) : categoryColours(s.levels, palette.length ? palette : [WHITE])
    const rgb = new Map([...colours].map(([k, hex]) => [k, hexToUnit(hex)]))
    return (r: number) => {
      const v = vals[r]
      if (v === null || v === undefined) return NO_VALUE_RGB
      return rgb.get(categoryKey(v)) ?? NO_VALUE_RGB
    }
  }

  const [lo, hi] = s?.range ?? [0, 1]
  const span = hi - lo
  return (r: number) => {
    const v = vals[r]
    if (v === null || v === undefined || typeof v !== 'number') return NO_VALUE_RGB
    return heatUnit(span > 0 ? (v - lo) / span : 0.5)
  }
}

/** How colour-by maps a value: the levels a palette indexes, or the range the ramp spans. */
export interface ColourScale {
  /** `track`: a track id — each value its track's colour (`trackIdHex`), no levels, no range */
  kind: 'categorical' | 'numeric' | 'track'
  levels: (number | string)[]
  range: [number, number] | null
}

/**
 * One colour-by scale over several payloads — the populations of several segmentations draw at once,
 * and each payload's levels / range are its own table's. Coloured per payload, cluster 2 or a speed
 * of 5 µm/min would be one colour on one segmentation and another beside it. Levels are the union,
 * in the shared category order (`compareCategories` = Julia `category_sort_key`); the range spans
 * every payload's. The kind is the
 * first coloured payload's — the server decides it per table, and one column name is one kind.
 */
export function pooledColourScale(payloads: readonly (OverlayPayload | null | undefined)[]): ColourScale | null {
  const coloured = payloads.filter((p): p is OverlayPayload => !!p?.colourBy && !!p.values?.length)
  if (!coloured.length) return null
  const kindOf = (p: OverlayPayload) => (p.valueKind === 'categorical' || p.valueKind === 'track' ? p.valueKind : 'numeric')
  const kind = kindOf(coloured[0])
  if (kind === 'track') return { kind, levels: [], range: null }
  const same = coloured.filter(p => kindOf(p) === kind)
  if (kind === 'categorical') {
    const seen = new Map<string, number | string>()
    for (const p of same) for (const v of p.valueLevels ?? []) if (!seen.has(categoryKey(v))) seen.set(categoryKey(v), v)
    return { kind, levels: [...seen.values()].sort(compareCategories), range: null }
  }
  const rs = same.map(p => p.valueRange).filter((r): r is [number, number] => !!r)
  return { kind, levels: [], range: rs.length ? [Math.min(...rs.map(r => r[0])), Math.max(...rs.map(r => r[1]))] : null }
}

/**
 * `pooledColourScale` over the layers that draw at least one pop — a layer whose pops are all hidden
 * draws no point, so its levels must not shift the others' colours. This is the set a capture records
 * (`captureOverlayLayers` names only drawn pops) and the strip legend pools over
 * (`legend_drawn_segmentations`), so the legend's swatch is the colour the image drew. The ONE scale
 * the points, the mask and the viewer's legend share.
 */
export function drawnColourScale(
  layers: readonly { payload: OverlayPayload; hidden?: ReadonlySet<string> }[],
): ColourScale | null {
  return pooledColourScale(layers.filter(layerDrawsAny).map(l => l.payload))
}

/**
 * The colour-by legend's rows (the *Colour* column's cluster populations, `valueGroups`) — from the
 * first layer that has them AND draws a pop, the same set `drawnColourScale` pools its levels over. A
 * segmentation whose pops are all hidden must not name the rows beside another one's levels.
 */
export function drawnValueGroups(
  layers: readonly { payload: OverlayPayload; hidden?: ReadonlySet<string> }[],
): { name: string; colour: string }[] | null {
  return layers.find(l => l.payload.valueGroups?.length && layerDrawsAny(l))?.payload.valueGroups ?? null
}

/** Whether a layer draws any pop of its own — one not in `hidden` (the viewer's eyes, not `show`). */
export function layerDrawsAny(layer: { payload: { pops: readonly { path: string }[] }; hidden?: ReadonlySet<string> }): boolean {
  return layer.payload.pops.some(p => !layer.hidden?.has(p.path))
}

/** The house ramp at `t` in 0..1, as three floats — the GPU wants 0..1, `heatCss` returns a CSS string
 *  for canvas. Same 256-entry lookup, so a dot on a plot and a marker on the image cannot disagree. */
export function heatUnit(t: number): [number, number, number] {
  const i = Math.min(255, Math.max(0, Math.round((Number.isFinite(t) ? t : 0) * 255))) * 3
  return [BLUE_HEAT_RGB[i] / 255, BLUE_HEAT_RGB[i + 1] / 255, BLUE_HEAT_RGB[i + 2] / 255]
}
