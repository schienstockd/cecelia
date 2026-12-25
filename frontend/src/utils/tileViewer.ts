// The 2D pan/zoom viewer's tile geometry, prefetch order and cache eviction —
// `docs/todo/VIEWER_TILES_PLAN.md` Phase C. Split from the GPU code that carries it out (in
// `lib/webgpu/tileRenderer.ts`) so the decisions can be tested without a device, same shape as
// `utils/volumeCache.ts` is to `lib/webgpu/volumeRenderer.ts`.
//
// TILE = one 2D rect at ONE pyramid level, ONE channel, ONE (t, z). Size is the store's native chunk
// (`levels[L].chunkX × chunkY`) — no bespoke retile server-side, the slab route already crops arbitrary
// rects at a level and its cost is dominated by IO not by cropping (audit's Phase 2).
//
// A TILE HOLDS ALL CHANNELS TOGETHER, in one atlas slot. Same shape as `volumeRenderer`'s stacked-
// channel texture: one binding for the shader, one atomic upload for the caller — same guarantee the
// volume renderer relies on ("a mask cached on its own can be a frame behind the pixels it outlines"),
// and one slot per (level, tx, ty) rather than per (level, tx, ty, c). Toggling a channel off is a
// display toggle in the shader — the bytes are already on the wire, so the fetch cost is a small
// premium against a large saving in slot count and bind-group traffic.
//
// PREFETCH HALO mirrors the timecourse's `prefetchWindow`: a ring of tiles around the visible viewport
// so a small pan is instant. Same load discipline — visible first, then the halo, one request at a time
// through a `debouncedLatest` pump.

import type { MaskStore } from './viewerLabels'
import type { TileDraw, TileEntry } from '../lib/webgpu/tileRenderer'
import { MAX_CHANNELS, type ViewerLevel, type ViewerMeta } from './volumeViewer'
import { WEBGPU_DEFAULT_DIM3D } from './webgpuProbe'

/** A tile at timepoint `t`, plane `z`, level `level`, tile-grid coordinates `(tx, ty)`. Channels are
 *  stacked inside the slot, so there is no per-channel key. `t` used to be viewer state ("flush on
 *  change"); timecourse × tiles caches across timepoints so the ranker can prefer near-t entries on
 *  a scrub (see `docs/todo/VIEWER_TILES_PLAN.md` Phase F). `z` moved into the key for the same
 *  reason: `SispLk`/`35uedD` (uint8 Manual IBEX, nZ=4, nC=25–38) are the first stores exercising a
 *  z axis on the tile pipeline, and without `z` in the key a plane change reuses the OLD-z tiles
 *  silently. */
export interface TileKey {
  t: number
  z: number
  level: number
  tx: number
  ty: number
}

/** Canonical string form for `Map` keys — `T{t}/Z{z}/L{level}/x{tx}/y{ty}`. Every axis has an
 *  unambiguous letter so a grep never conflates the store's `t` axis with the tile's `tx`. */
export function tileKeyStr(k: TileKey): string {
  return `T${k.t}/Z${k.z}/L${k.level}/x${k.tx}/y${k.ty}`
}

/**
 * The id the tile renderer tags each slot's MASK layer with (`setLabelSource`) — `''` when no mask is
 * shown. It names the store and its rewrite stamp, not just the value name: a task-preview re-run, a
 * live store re-stamp or a durable-store rewrite (`rev`) must read as a new source, or the renderer
 * would keep drawing the previous bytes under an unchanged name. A hidden mask is no source at all,
 * so nothing is fetched while it is off.
 */
export function tileMaskSourceId(o: {
  vn: string; hidden: boolean
  store?: MaskStore; storeId?: number
  /** A live store's run start: `storeId` restarts with the main window, so two runs could share one. */
  liveSince?: string
  rev?: string | number
  /** The derived files packed into it (`SlabQuery.labelFiles`) — another file set is another mask. */
  files?: readonly string[]
}): string {
  if (!o.vn || o.hidden) return ''
  const run = o.store && o.liveSince ? `@${o.liveSince}` : ''
  const store = o.store ? `${o.store}:${o.storeId ?? 0}${run}` : 'labels'
  const files = !o.store && o.files?.length ? `+${o.files.join('+')}` : ''
  return `${o.vn}${files}|${store}|${o.rev || 0}`
}

/**
 * Whether the renderer drawing now reads a channel from another store in place of the source — the
 * AF / smoothing preview (`preview_af`) or an agent's scratch image layer. The tile and volume paths do;
 * the brick renderer (bricks on, tiles off) does not (`brickSlabQuery` has no such field), so a badge
 * claiming those pixels must not show while it draws.
 */
export function channelSwapDrawn(bricksEnabled: boolean, useTiles: boolean): boolean {
  return !bricksEnabled || useTiles
}

/** The badge text for channel `c`'s preview, or '' when there is none or it is not drawn. */
export function previewBadgeText(hasPreview: boolean, badge: string, swapDrawn: boolean): string {
  return hasPreview && swapDrawn ? badge : ''
}

/**
 * The store the tile atlas's IMAGE tiles are decoded from (`tileRenderer.setImage`'s `sourceId`).
 * Everything that swaps a channel's bytes without changing the atlas shape belongs here — the
 * version, a re-read, a scratch image layer, the AF / smoothing preview run and which of its
 * channels are flipped back to source (A/B) — because the atlas drops resident tiles only when
 * this id moves; `reallocate()` alone keeps them.
 */
export function tileImageSourceId(o: {
  imageUid: string; valueName: string; rev: string | number
  scratchKey?: string; previewKey?: string; afSuspended?: Iterable<number>
}): string {
  const sus = [...(o.afSuspended ?? [])].sort((a, b) => a - b).join(',')
  return `${o.imageUid}/${o.valueName}/${o.rev}/${o.scratchKey ?? ''}/${o.previewKey ?? ''}/${sus}`
}

/**
 * Whether a slot's mask, uploaded under `slotSource`, may still be drawn while `current` is fetched —
 * true when both name the same segmentation and file set and differ only in store or rewrite stamp
 * (a durable-store rewrite, a live run promoted to its final store). Drawing the previous bytes until
 * the new ones land is what keeps a refresh from blanking the mask; another segmentation's bytes must
 * never draw under the new name. A task preview is never "the same": its re-run is another parameter
 * set, the very thing being compared — but the SAME preview run is itself, or its bytes never draw.
 */
export function sameMaskLayer(slotSource: string, current: string): boolean {
  if (!slotSource || !current) return false
  if (slotSource === current) return true
  const [a, aStore = ''] = slotSource.split('|'), [b, bStore = ''] = current.split('|')
  if (aStore.startsWith('preview') || bStore.startsWith('preview')) return false
  return a === b
}

/**
 * Run a mask fetch started for the mask source `started`, and call `again` once it settles if the mask
 * on screen has moved on meanwhile (`current()`, a `tileMaskSourceId`). Such a fetch is dropped (its
 * bytes are another mask's), and nothing else asks for the current mask's bytes for that frame or
 * tile until the view moves — so a first preview landing during a fetch drew no mask until a scrub.
 */
export function retryWhenMaskMoved<T>(
  job: Promise<T>, started: string, current: () => string, again: () => void,
): Promise<T> {
  return job.finally(() => { if (current() !== started) again() })
}

/** Viewport in level-0 (native) pixel coordinates — the client thinks in L0, the slab route thinks in
 *  level-local. The conversion lives in `tileFetchRect`. */
export interface ViewportL0 {
  /** Inclusive lower bound, L0 pixels. */
  x0: number
  y0: number
  /** Inclusive upper bound, L0 pixels. */
  x1: number
  y1: number
}

/** How many pixels one tile at level `L` covers in level-0 space. Levels double each step, per the
 *  clean-2× assumption `pickTileLevel` already relies on. */
export function tileL0Span(level: number, chunk: number): number {
  return chunk * (1 << Math.max(0, level))
}

/** Level-local pixel bounds of tile `(tx, ty)`, clamped to the level's own extent so an edge tile does
 *  not ask the server for pixels past the store. `xTo`/`yTo` are inclusive, matching `SlabQuery`. */
export function tileFetchRect(
  tx: number, ty: number, lvl: ViewerLevel,
): { x: number; xTo: number; y: number; yTo: number } {
  const x = tx * lvl.chunkX
  const y = ty * lvl.chunkY
  const xTo = Math.min(x + lvl.chunkX - 1, lvl.nX - 1)
  const yTo = Math.min(y + lvl.chunkY - 1, lvl.nY - 1)
  return { x, xTo, y, yTo }
}

/**
 * The tile (tx, ty) bounds — inclusive — the viewport covers at level `L`.
 *
 * `viewport` is in L0 pixels; convert to level-local by shifting, then floor-divide by the chunk. An
 * empty viewport (client hasn't sized yet) returns an empty range rather than a full frame — asking
 * the server for L0 of a 20k×17k image before the layout has settled is exactly the 687 MB request the
 * plan exists to avoid.
 */
export function viewportTiles(
  vp: ViewportL0, level: number, lvl: ViewerLevel,
): { tx0: number; ty0: number; tx1: number; ty1: number } | null {
  if (vp.x1 < vp.x0 || vp.y1 < vp.y0) return null
  const shift = Math.max(0, level)
  const lx0 = Math.max(0, vp.x0 >> shift)
  const ly0 = Math.max(0, vp.y0 >> shift)
  const lx1 = Math.min(lvl.nX - 1, vp.x1 >> shift)
  const ly1 = Math.min(lvl.nY - 1, vp.y1 >> shift)
  if (lx1 < lx0 || ly1 < ly0) return null
  return {
    tx0: Math.floor(lx0 / lvl.chunkX),
    ty0: Math.floor(ly0 / lvl.chunkY),
    tx1: Math.floor(lx1 / lvl.chunkX),
    ty1: Math.floor(ly1 / lvl.chunkY),
  }
}

/**
 * Tiles the viewport covers, in fetch order (top-left row-major). Excludes channels — one call per
 * channel-set at the call site, so a channel toggle needs no code change here.
 */
export function visibleTileCoords(
  vp: ViewportL0, level: number, lvl: ViewerLevel,
): Array<[number, number]> {
  const r = viewportTiles(vp, level, lvl)
  if (!r) return []
  const out: Array<[number, number]> = []
  for (let ty = r.ty0; ty <= r.ty1; ty++) {
    for (let tx = r.tx0; tx <= r.tx1; tx++) out.push([tx, ty])
  }
  return out
}

/**
 * Visible tiles PLUS `halo` rings beyond the viewport, ordered visible-first then by outward ring.
 *
 * A halo of 1 is one tile past every edge, so a small pan into freshly-visible tiles is instant. The
 * order matters: the fetch pump takes one at a time, so a visible tile arrives before a halo tile, and
 * the near halo before the far halo.
 *
 * Clamped to the level's tile grid — a halo cannot ask for a tile the store does not have.
 */
export function tilesInHalo(
  vp: ViewportL0, level: number, lvl: ViewerLevel, halo: number,
): Array<[number, number]> {
  const r = viewportTiles(vp, level, lvl)
  if (!r) return []
  const nTx = Math.max(0, Math.ceil(lvl.nX / lvl.chunkX))
  const nTy = Math.max(0, Math.ceil(lvl.nY / lvl.chunkY))
  const seen = new Set<string>()
  const out: Array<[number, number]> = []
  const push = (tx: number, ty: number) => {
    if (tx < 0 || ty < 0 || tx >= nTx || ty >= nTy) return
    const k = `${tx},${ty}`
    if (seen.has(k)) return
    seen.add(k); out.push([tx, ty])
  }
  for (let ty = r.ty0; ty <= r.ty1; ty++) {
    for (let tx = r.tx0; tx <= r.tx1; tx++) push(tx, ty)
  }
  for (let ring = 1; ring <= Math.max(0, halo); ring++) {
    const x0 = r.tx0 - ring, x1 = r.tx1 + ring
    const y0 = r.ty0 - ring, y1 = r.ty1 + ring
    for (let tx = x0; tx <= x1; tx++) { push(tx, y0); push(tx, y1) }
    for (let ty = y0 + 1; ty <= y1 - 1; ty++) { push(x0, ty); push(x1, ty) }
  }
  return out
}

/**
 * How many tiles fit under a VRAM budget, at least the visible count + one so an eviction round cannot
 * take the tile currently being drawn. `tileBytes` is `chunkX × chunkY × bpv × 1 channel` — cache
 * capacity is per-channel, and the visible count scales with `nC` in the caller.
 */
export function tileCacheCapacity(
  budgetBytes: number, tileBytes: number, visibleCount: number,
): number {
  if (!(tileBytes > 0)) return Math.max(1, visibleCount) + 1
  const fromBudget = Math.floor(budgetBytes / tileBytes)
  return Math.max(Math.max(1, visibleCount) + 1, fromBudget)
}

/**
 * Which resident tiles to drop, ordered by 2D distance from the current viewport CENTRE first and LRU
 * second. A tile just outside the viewport survives an eviction round; a stale three-viewports-away
 * tile does not, however recently touched.
 *
 * `keep` is a SET (multi-value) because the frame on screen and the tiles being drawn NEXT are
 * different sets while a level swap is in flight — same lesson as `lruEvictions` (protecting one
 * timepoint protected the wrong one half the time).
 *
 * `centre` is the viewport centre in TILE coordinates at the tile's own level. Cross-level distance is
 * kept in one dimension — a tile at a level far from the current level ranks higher — so a stale
 * deepest-level tile is not treated as adjacent to a fine-level one just because their `(tx, ty)`
 * happen to overlap.
 */
export function tileEvictions(
  entries: Array<{ key: string; t: number; z: number; level: number; tx: number; ty: number; lastUsed: number }>,
  capacity: number,
  keep: ReadonlySet<string>,
  centre: { t: number; z: number; level: number; tx: number; ty: number },
): string[] {
  if (entries.length <= capacity) return []
  const rank = (e: { t: number; z: number; level: number; tx: number; ty: number; lastUsed: number }) => {
    // Level-normalised (tx, ty) so a coarser tile compares in the same coordinate space as the current
    // level — otherwise a level-4 tile at (10, 10) is compared to a level-0 tile at the same numbers,
    // which cover regions 16× apart.
    const scale = (l: number) => 1 << Math.max(0, l)
    const cx = centre.tx * scale(centre.level)
    const cy = centre.ty * scale(centre.level)
    const ex = e.tx * scale(e.level)
    const ey = e.ty * scale(e.level)
    const dist = Math.max(Math.abs(ex - cx), Math.abs(ey - cy)) // Chebyshev — tile-shaped viewports
    const levelPenalty = Math.abs(e.level - centre.level) * 1_000_000
    // Wrong timepoint / wrong z is worse than wrong level — a scrub shouldn't sacrifice the current
    // spatial cache to keep neighbours. Coefficient 10× the level penalty keeps cross-t / cross-z
    // caching a tiebreaker, not a driver: same-position wrong-t always ranks farther than a
    // same-(t,z) neighbour, but a near-t/near-z co-located tile still beats a same-(t,z) viewport-
    // away tile on the next scrub back. See `docs/todo/VIEWER_TILES_PLAN.md` Phase F, decision 3.
    const timePenalty = Math.abs(e.t - centre.t) * 10_000_000
    const zPenalty = Math.abs(e.z - centre.z) * 10_000_000
    return { d: dist + levelPenalty + timePenalty + zPenalty, t: e.lastUsed }
  }
  // Farthest FIRST — the one to drop. Recency breaks ties (older loses).
  const ordered = entries
    .filter(e => !keep.has(e.key))
    .map(e => ({ e, r: rank(e) }))
    .sort((a, b) => (b.r.d - a.r.d) || (a.r.t - b.r.t))
  const drop = entries.length - capacity
  return ordered.slice(0, drop).map(x => x.e.key)
}

/** Viewport centre in tile coordinates at `level`. Half-open bounds, so a viewport at the origin has
 *  centre (0, 0). Used by `tileEvictions` and by the prefetch order (near before far). */
export function viewportCentreTile(
  vp: ViewportL0, level: number, lvl: ViewerLevel,
): { tx: number; ty: number } {
  const shift = Math.max(0, level)
  const cxL = ((vp.x0 + vp.x1) >> 1) >> shift
  const cyL = ((vp.y0 + vp.y1) >> 1) >> shift
  return { tx: Math.floor(cxL / lvl.chunkX), ty: Math.floor(cyL / lvl.chunkY) }
}

/** Level metadata for a given level, or `null` when the meta has no pyramid entry for it. `undefined`
 *  is silently coerced to 0 so a caller in the middle of first-mount does not have to guard. */
export function levelMeta(meta: ViewerMeta, level: number | undefined): ViewerLevel | null {
  const L = Math.max(0, Math.floor(level ?? 0))
  return meta.levels?.find(v => v.level === L) ?? null
}

/** Slot shape for the tile atlas: the LARGEST chunk over every pyramid level (and the level being
 *  set, for a meta without a pyramid). A pyramid's coarsest levels are smaller than one chunk — so
 * *  their chunk is clipped (e.g. 1024² down to L4, 635×528 at L5) — and sizing the atlas to the
 *  current level's chunk reallocated it on every zoom across that threshold: every resident tile
 *  dropped (black flash), and old + new atlas briefly resident together. A smaller tile in a bigger
 *  slot is the edge-tile case the shader already handles (`sampledPx`). */
export function tileSlotShape(meta: ViewerMeta, chunkX: number, chunkY: number): [number, number] {
  let x = chunkX
  let y = chunkY
  for (const l of meta.levels ?? []) {
    if (l.chunkX > x) x = l.chunkX
    if (l.chunkY > y) y = l.chunkY
  }
  return [x, y]
}

/** How many tiles a level's plane splits into. Same math the pump uses to bound the halo; extracted so
 *  the mini tile-map widget agrees with the pump's grid. */
export function tileGridDims(lvl: ViewerLevel): { nTx: number; nTy: number } {
  return {
    nTx: Math.max(0, Math.ceil(lvl.nX / lvl.chunkX)),
    nTy: Math.max(0, Math.ceil(lvl.nY / lvl.chunkY)),
  }
}

/** State per tile at ONE level and ONE timepoint — the input the tile-residency mini map paints. Same
 *  three states the timecourse strip uses (`stripCells`), minus "current" (a viewport rect drawn on
 *  top does that job spatially — a highlight per cell would compete with the tile grid itself). */
export type TileCellState = 'absent' | 'loading' | 'resident'

/**
 * Per-tile residency at `currentLevel + currentT`, in row-major order — the widget iterates and
 * paints one dot per cell. `resident` and `loading` are pre-filtered by the caller to the current
 * `(t, level)` slice; they can be the FULL sets (this filters again by `tileKeyStr`) or already-sliced
 * sets, either works. Loading beats resident when a tile is both — the same "most interesting state
 * wins" rule the timecourse strip uses.
 */
export function tileMapCells(
  lvl: ViewerLevel,
  currentT: number,
  currentZ: number,
  currentLevel: number,
  resident: ReadonlySet<string>,
  loading: ReadonlySet<string>,
): { tx: number; ty: number; state: TileCellState }[] {
  const { nTx, nTy } = tileGridDims(lvl)
  const out: { tx: number; ty: number; state: TileCellState }[] = []
  for (let ty = 0; ty < nTy; ty++) {
    for (let tx = 0; tx < nTx; tx++) {
      const k = tileKeyStr({ t: currentT, z: currentZ, level: currentLevel, tx, ty })
      const state: TileCellState = loading.has(k) ? 'loading'
        : resident.has(k) ? 'resident' : 'absent'
      out.push({ tx, ty, state })
    }
  }
  return out
}

/**
 * The channels a tile fetch asks for, as `[first, last]` runs (inclusive) — one `/api/viewer/slab`
 * request per run via `cTo`, instead of one per channel. On a 60-channel u8 slide one 512² tile cost
 * 105–120 ms as 60 per-channel requests (6 in flight, as a browser allows) against 35–60 ms as one
 * `cTo` request. `want` is any order, duplicates allowed. A channel `alone(c)` says must travel by
 * itself — an AF-preview channel, whose bytes come from another store — is a run of one.
 */
export function channelRuns(want: readonly number[], alone: (c: number) => boolean): [number, number][] {
  const cs = [...new Set(want)].sort((a, b) => a - b)
  const runs: [number, number][] = []
  for (const c of cs) {
    const last = runs[runs.length - 1]
    if (last && last[1] === c - 1 && !alone(c) && !alone(last[1])) last[1] = c
    else runs.push([c, c])
  }
  return runs
}

/** Cut a `cTo` slab of `n` channels — channel slowest (`X-Slab-Shape: nc,nz,ny,nx`) — into one
 *  buffer per channel. Throws when the body is not `n` equal parts: a short read would otherwise
 *  shift every later channel's pixels into the wrong channel. */
export function splitChannelSlab(buf: ArrayBuffer, n: number): ArrayBuffer[] {
  if (n < 1 || buf.byteLength % n !== 0) {
    throw new Error(`Channel slab of ${buf.byteLength} bytes does not split into ${n} channels`)
  }
  const per = buf.byteLength / n
  return Array.from({ length: n }, (_, i) => buf.slice(i * per, (i + 1) * per))
}

/** Plane bytes above which the whole-plane fetch goes tiled: 200 MB, chosen against Chromium/Dawn's
 *  256 MB `maxBufferSize` — a plane above this genuinely CANNOT be uploaded in one texture write. Not
 *  tuned. (VIEWER_TILES_PLAN.md → Phase C; the `f8gzA2`-shape whole slide.) */
export const PLANE_TILE_THRESHOLD_BYTES = 200e6

/**
 * Whether the 2D plane view needs the tile pipeline rather than the flat renderer's whole-plane path.
 * Below both triggers the whole-plane path works and the atlas adds plumbing for no visible win.
 *
 *  1. BYTES — the L0 plane (all shown channels) over `PLANE_TILE_THRESHOLD_BYTES`.
 *  2. WIDTH — L0 wider than `dim3D` (the adapter's `maxTextureDimension3D`) on either axis. The flat
 *     renderer holds the plane as ONE 3D texture, so on a 2048-limit (integrated) GPU a 2576² frame is
 *     refused at `createTexture` however few bytes it is, and every frame after draws nothing. Tiles
 *     are chunk-sized, so they fit.
 *
 * Timepoints are part of the tile key (Phase F), so a timecourse is fine on the tile path.
 */
export function planeNeedsTiling(meta: ViewerMeta, dim3D: number = WEBGPU_DEFAULT_DIM3D): boolean {
  const nch = Math.min(meta.nC, MAX_CHANNELS)
  return meta.nX * meta.nY * meta.bytesPerVoxel * nch > PLANE_TILE_THRESHOLD_BYTES
    || meta.nX > dim3D || meta.nY > dim3D
}

/**
 * How many timepoints AHEAD of the playhead tile-mode playback reads, in whole frames of the viewport.
 * The atlas has to hold the current frame (visible + halo, `nowCount`), every read-ahead frame's visible
 * tiles (`perT` each), and the one free slot `fetchTile` keeps for an incoming tile — read further and
 * each arrival evicts a tile the same window still wants. Capped at `requested`, the brick path's
 * playback depth; 0 when not even one frame fits (playback then fetches each frame as it comes).
 */
export function tilePrefetchDepth(
  slotCapacity: number, nowCount: number, perT: number, requested: number,
): number {
  if (!(perT > 0)) return 0
  return Math.max(0, Math.min(requested, Math.floor((slotCapacity - 1 - nowCount) / perT)))
}

/**
 * The timepoints playback reaches next, in order: `t+1 … t+depth`, wrapping to 0 when the movie loops
 * so the end of a loop reads frame 0 ahead instead of waiting for it. Never `t` itself.
 */
export function tilePlaybackTimepoints(t: number, nT: number, depth: number, loop: boolean): number[] {
  const out: number[] = []
  for (let k = 1; k <= depth; k++) {
    let u = t + k
    if (u >= nT) {
      if (!loop) break
      u %= nT
    }
    if (u === t || out.includes(u)) break
    out.push(u)
  }
  return out
}

/** The tiles to draw for the (t, z) on screen, coarsest first — what `drawTiles` paints and what
 *  `readViewerFrame` renders offscreen, from one list so a saved frame matches the screen. */
export function tileDrawList(resident: readonly TileEntry[], m: ViewerMeta, t: number, z: number): TileDraw[] {
  // Coarsest-first so finer tiles overpaint the coarse ones as they arrive — the whole point of
  // keeping cross-level tiles resident across a zoom threshold. The tile shader is opaque, so
  // "under" here is literal draw order: the coarse layer only shows where finer tiles have not yet
  // landed, and vanishes seamlessly the moment they do.
  //
  // Filter to CURRENT-(t, z) entries: the atlas caches across timepoints (Phase F) AND across
  // planes so the ranker can prefer near-(t,z) tiles on a scrub back,
  // but painting a stale-t or stale-z tile would show wrong content. Without the z filter, changing
  // z past a tile that had already been swapped once left two co-located instances at the same
  // level in the draw list, and the second z-swap became visually a no-op because the underlying
  // instanced draw order was undefined between them.
  const entries = resident.filter(e => e.t === t && e.z === z)
    .sort((a, b) => b.level - a.level)
  const draws: TileDraw[] = []
  const vx = m.voxelUm[0] || 1
  const vy = m.voxelUm[1] || 1
  const ex = m.nX * vx
  const ey = m.nY * vy
  for (const e of entries) {
    const lvl = levelMeta(m, e.level)
    if (!lvl) continue
    const rect = tileFetchRect(e.tx, e.ty, lvl)
    const w = rect.xTo - rect.x + 1
    const h = rect.yTo - rect.y + 1
    // Level → L0 pixel scale is 2^level (clean-2× pyramid, same assumption `pickTileLevel` makes).
    const scale = 1 << Math.max(0, e.level)
    const l0X = rect.x * scale
    const l0Y = rect.y * scale
    const l0W = w * scale
    const l0H = h * scale
    draws.push({
      slot: e.slot,
      worldX: l0X * vx - ex / 2,
      worldY: l0Y * vy - ey / 2,
      worldW: l0W * vx,
      worldH: l0H * vy,
      sampledX: w,
      sampledY: h,
    })
  }
  return draws
}
