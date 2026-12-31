// Pure logic behind the in-browser volume viewer (docs/todo/WEB_VIEWER_PLAN.md → P1). Everything here
// is data-in/data-out so it can be tested without a GPU: the SFC and `lib/webgpu/*` hold the parts
// that need a device, this holds the parts that can be wrong.
//
// The two things worth testing are the two silent failures. A slab whose shape does not match the
// metadata still uploads and still renders — it just renders the wrong thing (`slabShapeError`). And a
// channel colour derived from a name rather than from the server's LUT is how the viewer's SHG channel
// once came out WHITE (`lutTextureBytes` takes the server's stops and nothing else).

import { parseHex } from './colour'
import SHADER_CONSTANTS from '../lib/webgpu/shaders/constants.json'
import type { DeviceLimits } from './brickAtlas'

/** Per-channel display state as the server resolved it — see `api_viewer_meta`. */
export interface ViewerChannel {
  name: string
  lo: number
  hi: number
  visible: boolean
  /** Drawn inside the channel lens (`ViewerLens`) — a set of its own, independent of `visible`. */
  lens?: boolean
  /** Black→colour (or white→colour) ramp stops, 0-1 RGB. viewer owns its palette; we interpolate. */
  lut: number[][]
}

/** The channel lens: a circle that draws the channels marked `lens` instead of the visible ones
 *  (`shaders/lens.wgsl`). Framebuffer px, top-left origin — where the pointer is, not a place on
 *  the image. `r` 0 = no lens. */
export interface ViewerLens { x: number; y: number; r: number; rimPx: number }

/** A lens into a uniform block's `lens` lanes (`uniformLayout(…).at.lens`) — zeros, i.e. off, for
 *  `null`. ONE writer for the three renderers, so they cannot place it differently. */
export function writeLens(u: Float32Array, at: Readonly<Record<string, number>>, lens: ViewerLens | null): void {
  const on = !!lens && lens.r > 0
  u[at.x] = on ? lens.x : 0
  u[at.y] = on ? lens.y : 0
  u[at.r] = on ? lens.r : 0
  u[at.rimPx] = on ? lens.rimPx : 0
}

export interface ViewerLevel {
  /** 0-based pyramid level. 0 is the highest resolution — same as `open_level0`'s L0. */
  level: number
  nX: number
  nY: number
  chunkX: number
  chunkY: number
}

export interface ViewerMeta {
  nT: number
  nC: number
  nZ: number
  nX: number
  nY: number
  /** Image display name — server-owned, used for the pop-out window title. Used to travel in the
   *  URL as `name=…`; moved server-side so the URL only carries identity (project + image + vn). */
  name?: string
  /** UID of a set that contains this image — the context for per-set viewer prefs (contrast,
   *  colour-by, point size). Empty when no set contains the image (rare — export path only).
   *  Used to travel in the URL as `set=…`; moved server-side for the same reason as `name`. */
  setUid?: string
  bytesPerVoxel: number
  slabBytes: number
  /**
   * Per-level shape + chunk shape, from the store's `multiscales` metadata. The 2D pan/zoom viewer
   * picks a level from these against its viewport zoom (`pickTileLevel`); the 3D volume renderer picks
   * one whose whole-slab BYTES fit under a VRAM cap (`pickVolumeLevel`) — the audit's answer to the
   * `maxBufferSize` error a full-res volume request hit. An empty list means the store is single-level
   * or its multiscales metadata is unreadable — the client falls back to L0 only, same shape as a
   * caller before the tile route.
   */
  levels?: ViewerLevel[]
  contrastSource: 'viewer' | 'sampled'
  /** µm per voxel, [x, y, z]. 1.0 for an axis the image was never calibrated on. */
  voxelUm: number[]
  /** Whether each axis carries a REAL measurement. `voxelUm`/`frameIntervalMin` default a missing
   *  axis to 1.0, which is indistinguishable from a genuine 1 — so an overlay that shows a scale must
   *  consult this rather than the number. */
  calibrated: { xy: boolean; z: boolean; t: boolean }
  /** Unit `voxelUm` is really in, from the image's OME metadata. Null → µm, the accessor's contract. */
  spaceUnit: string | null
  /** Y's unit when it differs: an X and a Y with no common factor keep their own names (`viewer_space_unit`
   *  per axis). Absent → `spaceUnit`. The scale bar is X's; the y readout and the ruler need this. */
  spaceUnitY?: string | null
  /** Minutes per frame, or null when the image has no real timecourse. */
  frameIntervalMin: number | null
  /**
   * Segmentations with a mask ON DISK, so the viewer can offer them (P4). Not simply the registered
   * label names: `labels` and `label_props` are independent registries — an imported track set has a
   * table and no mask, and a store can be registered before it is written — so the server checks the
   * directory and this list is the answer.
   */
  labelNames?: string[]
  /** The segmentations with a cell table, mask or not — what populations, tracks and track clusters
   *  draw from (the movie's `_overlay_segmentations`, same order). Absent on an older server. */
  cellTableNames?: string[]
  /** The skeletons (`segment.branching`) with a branch table — what `/api/viewer/skeletons` draws.
   *  Absent on an older server. */
  branchNames?: string[]
  /** The neighbour graphs (`spatialGraph/{suffix}.h5ad`), by run suffix — what `/api/viewer/spatial-graphs`
   *  draws. Absent on an older server. */
  spatialGraphNames?: string[]
  /** The region boundaries (`regionEdges/{name}.json`) — what `/api/viewer/region-edges` draws.
   *  Absent on an older server. */
  regionEdgeNames?: string[]
  /**
   * Per-vn (nX, nY, nZ) of each mask store's L0. Lets the client flag a mask that was segmented on a
   * DIFFERENT image version whose spatial dims no longer match this image version's — overlaying such
   * a mask silently mis-strides the label texture (the flat renderer's `writeTexture` uses
   * `bytesPerRow = imageNX * LABEL_BPV`) or trips the frontend shape guard. Absent for a vn whose
   * pyramid metadata is unreadable — the picker leaves that one unflagged (a broken pyramid is
   * already broken in ways the picker can't fix).
   */
  labelDims?: Record<string, { nX: number; nY: number; nZ: number; nLevels?: number }>
  /** Per segmentation, its derived label files by suffix (`{cells: ['halo']}`) — what the slab
   *  route's `files=` takes. Only segmentations that have any; absent on an older server. */
  labelFiles?: Record<string, string[]>
  /**
   * Cheap per-store fingerprints (root + metadata `stat`s, server `_store_rev`). Compared across a
   * task-done meta refetch so the viewer reloads only when a store it SHOWS changed. Absent from an
   * older server — `shownStoresChanged` then answers "changed", the pre-fingerprint behaviour.
   */
  storeRevs?: { image: string; labels: Record<string, string> }
  /** Per segmentation with hand edits, its edit log's last line (`utils/viewer/labelEdit.ts`): the mask
   *  is drawn with them on, so this is part of its URL. Absent from an older server. */
  labelEditSeqs?: Record<string, number>
  /**
   * Every registered version of this image, and the one these numbers describe.
   *
   * Both come from the server because the viewer is a pop-out with no project open — it cannot look
   * up either. `valueName` is what `resolve_image_version` ACTUALLY resolved, so a picker shows what
   * it is on rather than guessing; absent `valueName` in the request resolves the ACTIVE version, the
   * one a task would run against, which is the only definition of "active" this app should have.
   */
  valueNames?: string[]
  valueName?: string
  /** The ACTIVE version, whatever was asked for — so a picker can say whether what is on screen is
   *  the version every task runs against. `valueName` echoes an explicit request and cannot. */
  activeValueName?: string
  /**
   * The store the browser viewer is looking at, and the image's meta dir on disk. Body-carried into
   * `/api/preview/run` so the task-preview API uses these as source of truth for "what's on screen"
   * rather than reaching sideways into viewer (P7).
   */
  zarrPath?: string
  taskDir?: string
  channels: ViewerChannel[]
}

/** Channels the shader can composite in one pass. Beyond this the viewer shows the first MAX_CHANNELS
 *  and says so — a silent truncation would read as "that channel is empty". Sized for cyclic IF panels
 *  (38-ch stacks exist); the fixed cost is one row in the LUT texture and one vec4 in the uniform block
 *  per slot. Everything else scales with the image's OWN channel count, not this cap: the textures
 *  allocate `min(nC, MAX_CHANNELS)` channels and the shaders loop to it. In 3D the vol texture's z-layer
 *  count is nZ * nT * nC, which can bump into `maxTextureDimension3D` (2048 on integrated) for deep
 *  many-channel stacks. */
export const MAX_CHANNELS = SHADER_CONSTANTS.MAX_CHANNELS
/** Stops per channel in the LUT texture. Matches the bridge's `_LUT_MAX_STOPS`, which is what caps the
 *  stops the props file can carry in the first place. */
export const LUT_STOPS = SHADER_CONSTANTS.LUT_STOPS

export interface SlabQuery {
  projectUid: string
  imageUid: string
  valueName?: string
  t: number
  c: number
  /**
   * Last channel of a RANGE starting at `c`, inclusive — the brick-atlas viewer fetches all
   * channels for one brick in ONE request (docs/todo/KILN_BRICK_PLAN.md → Decision 7). The
   * server measurement showed nC=38 channels serial at 273 ms/brick vs. 7.9 ms batched, so this
   * is not an optimisation — it is the difference between shippable and unshippable. Scalar `c`
   * without `cTo` is the flat-atlas path, unchanged: the response shape stays `nz,ny,nx`.
   */
  cTo?: number
  /**
   * One z plane instead of the whole stack. This is the difference between a timecourse you can watch
   * and one you wait on: on `Dml3RG` (37 z, 4 ch, 181 t) a whole timepoint is 326 MB and ~400 ms of
   * server read, one plane is 8.8 MB and ~13-22 ms — and the whole movie is 1.59 GB at one plane
   * against 59 GB at full depth, so it fits in VRAM and the second pass is all cache hits.
   */
  z?: number
  /**
   * Last plane of a RANGE starting at `z`, inclusive — a cropped 3D view. Every cost here is linear in
   * the plane count, so 8 planes of 37 is 70 MB rather than 326 MB and four times as many timepoints
   * fit the same VRAM budget. Structure usually lives in a few planes, so a full-depth MIP is mostly
   * paying for empty stack.
   */
  zTo?: number
  /** `zstd` costs ~60 ms of server CPU and saves ~97% of the wire on real data — worth it over a
   *  network, a loss on loopback. The client picks because only the client knows which it is. */
  enc?: 'identity' | 'zstd'
  /**
   * Serve the MASK for this segmentation instead of the image (P4). Same route, same reader, same
   * headers and the same `z`/`zTo` selection — a mask is another zarr of the same geometry, which is
   * what makes it one parameter rather than a second route. The dtype differs and `X-Slab-Bpv` says so.
   */
  labels?: string
  /**
   * Retarget a labels request to the SCRATCH preview store the task-preview worker just wrote (P7).
   * Rides the same reader and headers as `labels` alone; only the file on disk differs
   * (`<vn>__preview.ome.zarr` instead of `<vn>.ome.zarr`). No-op without `labels`.
   */
  preview?: boolean
  /**
   * Cache-buster for the preview slab (P7). Two runs on the same (vn, t, z, preview=1) produce a
   * byte-identical URL, so the browser's HTTP cache would serve the previous run's bytes even
   * though the scratch store on disk has been rewritten. Set to the current `previewLabels.updateId`
   * — unique across page loads (`nextUpdateStamp`) — so every re-run misses cache. No-op without `preview`.
   */
  previewId?: number
  /**
   * Read the labels from the STAGING store a running segmentation is filling (`live=1` — the viewer
   * panel's "preview this run while it writes" row). `liveId` busts the HTTP cache per refresh, since
   * the same URL returns more filled frames each time. Ignored if `preview` is set.
   */
  live?: boolean
  liveId?: number
  /** The running task's `started_at`. Once the staging store is promoted (the task still running —
   *  a composite's later step), the server serves the final store only if it was written since. */
  liveSince?: string
  /**
   * Read the labels from an agent's scratch layer: `labels` is then the LAYER's name and this the
   * scratch session it sits in (`scratch=<session>` — docs/todo/SCRATCH_VIEWS_PLAN.md → S3).
   * `scratchId` (the layer's `updateId`) busts the HTTP cache when the agent replaces it. Ignored with
   * `preview` / `live`.
   */
  scratch?: string
  scratchId?: number
  /**
   * Read this IMAGE channel from an agent's scratch image layer instead (`scratch=<session>&
   * scratchImage=<name>`, no `labels` — SCRATCH_VIEWS_PLAN → S4): one channel-less store at the image's
   * geometry, as the AF preview's, so `c` stays the source channel and is a no-op on the server.
   * `scratchId` busts the HTTP cache. Ignored with `labels` or `preview_af` (an AF preview wins).
   */
  scratchImage?: string
  /** A segmentation's derived files (`halo`, `nuc` — `ViewerMeta.labelFiles`) to pack into the mask
   *  as flag bits (docs/todo/MASK_FILE_LAYERS_PLAN.md). The durable store only: ignored with
   *  `preview` / `live`. Empty / absent = the base mask, today's URL. */
  labelFiles?: readonly string[]
  /**
   * Swap this channel's image slab onto the AF preview scratch store (P7.1). The worker writes one
   * store per corrected channel at
   * `{img_dir}/{previewValueName}__preview_af_ch{sourceChannel}.ome.zarr` (channel-less; geometry
   * matches the source image). The caller passes the source-image channel index in `sourceChannel`
   * and the AF task's `outputValueName` in `previewValueName`; `valueName` on the outer request
   * stays the SOURCE image's vn (that is what resolves the image dir the scratch sits in), and `c`
   * stays as the source channel — the store is channel-less so `c` is a no-op on the server (same
   * as a labels preview slab). No-op without `preview_af`. Same cache-bust story as `previewId`.
   */
  preview_af?: boolean
  sourceChannel?: number
  previewValueName?: string
  previewAfId?: number
  /**
   * XY tile bounds, 0-based inclusive `[lo, hi]` in the LEVEL's coordinate space (a level=1 tile at
   * x=100..199 is a different region on disk from level=0 at the same numbers). Absent means the whole
   * axis — same shape as `z`. Together with `level` this is the pan/zoom viewer's access pattern.
   */
  x?: number
  xTo?: number
  y?: number
  yTo?: number
  /**
   * 0-based pyramid level, defaults to 0. The client picks it — the server does not know the viewport
   * zoom. `pickTileLevel` for the 2D pan/zoom view, `pickVolumeLevel` for the 3D raycaster.
   */
  level?: number
  /**
   * Opaque revision that busts the browser's HTTP cache for the SAME store rewritten in place. Slab
   * responses are `Cache-Control: max-age=3600` and slab URLs are content-addressed by (t,c,z,...) —
   * no store identity in the URL — so a task rerun that overwrites `ccidDriftCorrected.ome.zarr`
   * with different DIMS leaves the browser serving stale bytes for an hour, and the client's shape
   * guard trips on the old `X-Slab-Shape` header. Threaded from `cacheClearRev.value`; server
   * ignores unknown params so this is a pure client-side concern. Same idiom as `previewId`.
   */
  rev?: string | number
}

export function slabUrl(q: SlabQuery): string {
  const p = new URLSearchParams({
    projectUid: q.projectUid, imageUid: q.imageUid,
    t: String(q.t), c: String(q.c), enc: q.enc ?? 'identity',
  })
  if (q.valueName) p.set('valueName', q.valueName)
  if (q.labels) p.set('labels', q.labels)
  if (q.labels && q.preview) p.set('preview', '1')
  // Cache-bust identical preview URLs across re-runs. Server-side is harmless (unknown query params
  // are ignored by `try_serve_slab`), so this stays a pure client-side concern.
  if (q.labels && q.preview && q.previewId !== undefined) p.set('_pv', String(q.previewId))
  if (q.labels && q.live && !q.preview) {
    p.set('live', '1')
    if (q.liveId !== undefined) p.set('_lv', String(q.liveId))
    if (q.liveSince) p.set('liveSince', q.liveSince)
  }
  if (q.labels && q.scratch && !q.preview && !q.live) {
    p.set('scratch', q.scratch)
    if (q.scratchId !== undefined) p.set('_sv', String(q.scratchId))
  }
  if (q.labels && !q.preview && !q.live && !q.scratch && q.labelFiles?.length) p.set('files', q.labelFiles.join(','))
  // AF preview (P7.1): only meaningful WITHOUT `labels` (this is an image swap, not a mask swap).
  if (!q.labels && q.preview_af && q.sourceChannel !== undefined && q.previewValueName) {
    p.set('preview_af', '1')
    p.set('sourceChannel', String(q.sourceChannel))
    p.set('previewValueName', q.previewValueName)
    if (q.previewAfId !== undefined) p.set('_pv', String(q.previewAfId))
  }
  if (!q.labels && !q.preview_af && q.scratch && q.scratchImage) {
    p.set('scratch', q.scratch)
    p.set('scratchImage', q.scratchImage)
    if (q.scratchId !== undefined) p.set('_sv', String(q.scratchId))
  }
  // Only when asked for: an absent `z` means the whole stack, and `z=0` is a legitimate plane.
  if (q.z !== undefined) p.set('z', String(q.z))
  // `zTo` promotes `z` from one plane to a RANGE of planes, which is a different rank of answer (the
  // server keeps the z dim). Never sent without `z`.
  if (q.z !== undefined && q.zTo !== undefined) p.set('zTo', String(q.zTo))
  // `cTo` promotes `c` from one channel to a RANGE — the brick-atlas viewer's all-channels-per-
  // brick request (KILN_BRICK_PLAN.md → Decision 7). Response shape grows to `nc,nz,ny,nx`.
  if (q.cTo !== undefined) p.set('cTo', String(q.cTo))
  // XY tile bounds — omit `xTo`/`yTo` when absent, same shape as `z`/`zTo`. `level` is only sent when
  // non-zero, so the timecourse callers (which always want L0) produce byte-identical URLs.
  if (q.x !== undefined) p.set('x', String(q.x))
  if (q.x !== undefined && q.xTo !== undefined) p.set('xTo', String(q.xTo))
  if (q.y !== undefined) p.set('y', String(q.y))
  if (q.y !== undefined && q.yTo !== undefined) p.set('yTo', String(q.yTo))
  if (q.level !== undefined && q.level !== 0) p.set('level', String(q.level))
  // Store-rewrite cache-buster. Absent when the caller has no rev (no-op, pre-existing URLs unchanged);
  // a non-zero rev appends `_r=<rev>` so a cache-clear signal invalidates the browser HTTP cache too.
  if (q.rev !== undefined && q.rev !== '' && q.rev !== 0) p.set('_r', String(q.rev))
  return '/api/viewer/slab?' + p.toString()
}

export function metaUrl(q: { projectUid: string; imageUid: string; valueName?: string }): string {
  const p = new URLSearchParams({ projectUid: q.projectUid, imageUid: q.imageUid })
  if (q.valueName) p.set('valueName', q.valueName)
  return '/api/viewer/meta?' + p.toString()
}

/**
 * Log2-space hysteresis for `pickTileLevel`, adapted from Kiln's SSE selector
 * (`kiln-render/src/streaming/streaming-manager.ts:747-754`, MIT-licensed —
 * https://github.com/mpanknin/kiln-render), which keeps splitting to a finer LOD while the
 * screen-space error is still above 70% of the pixel budget so a wheel gesture cannot flip the
 * LOD twice around a boundary. In our log2-of-zoom picker the same 0.7 factor becomes a
 * `log2(1/0.7) ≈ 0.515`-unit margin PAST the integer boundary before we abandon the finer level
 * for the coarser one; going finer (zoom in) is committed immediately, matching Kiln's
 * `projectedError > maxPixelError` certain-split branch.
 */
export const TILE_LOD_HYST_LOG2 = Math.log2(1 / 0.7)

/**
 * 2D pan/zoom LOD: the level whose native pixel is closest to (without going finer than) one device
 * pixel, given the viewport zoom. `zoom` is L0 pixels per DEVICE pixel — 1 means 1:1, 2 means one
 * device pixel shows two L0 pixels, 0.5 means magnified past 1:1.
 *
 * Formula: `level = clamp(floor(log2(zoom)), 0, nLevels-1)`. Level `n`'s native pixel is `2^n` L0
 * pixels wide, so this is the coarsest level whose pixel is still ≤ one device pixel — don't ship
 * pixels the screen can't show. At `zoom < 1` (magnified past 1:1) we stay on L0; nothing finer
 * exists and the renderer upscales.
 *
 * `previousLevel` is the level whose textures are currently on the GPU (`loadedLevel` in
 * `ViewerWindow.vue`), and it turns on asymmetric hysteresis biased toward finer — see
 * `TILE_LOD_HYST_LOG2` above for the citation. Zooming in past a boundary swaps to the finer level
 * immediately; zooming out only coarsens once `log2(zoom)` clears `previousLevel + 1 + HYST`, so a
 * wheel-detent wobble at exactly `zoom = 2^k` no longer refetches the whole plane on the way back
 * to the same level. Omit `previousLevel` (or pass `-1`) for the initial pick where no textures
 * are resident yet — that path keeps the classic `floor(log2(zoom))` behaviour.
 *
 * ASSUMES CLEAN 2× STEPS — true for every store `bioformats2raw` or `create_multiscales` writes today.
 * If a future writer ships a non-2× pyramid, this needs to consult `levels[n].nX` for the actual
 * per-level factor. The meta payload already carries the shapes, so the change is here rather than in
 * the server contract. (Spatial audit Phase 3, 2026-08-25.)
 */
export function pickTileLevel(zoom: number, meta: ViewerMeta, previousLevel?: number): number {
  const n = meta.levels?.length ?? 1
  if (n <= 1 || !Number.isFinite(zoom) || zoom <= 1) return 0
  const clamp = (v: number) => Math.max(0, Math.min(n - 1, v))
  const raw = Math.log2(zoom)
  const baseline = clamp(Math.floor(raw))
  // No prior anchor → the initial pick before any texture is on the GPU. Returning the raw
  // baseline here is why `loadedLevel = -1` on mount doesn't lock the viewer to a stale level.
  if (previousLevel === undefined || !Number.isFinite(previousLevel) || previousLevel < 0) {
    return baseline
  }
  const prev = clamp(Math.floor(previousLevel))
  // Same level or the raw picker wants finer (user zoomed in) → commit immediately. Kiln's
  // `projectedError > maxPixelError` branch, no hysteresis on quality-improving swaps.
  if (baseline <= prev) return baseline
  // Coarser is being requested. Only accept it once we've cleared the hysteresis band past the
  // boundary between `prev` and `prev + 1` — otherwise the current (finer) level survives the
  // wobble around the integer threshold.
  if (raw >= prev + 1 + TILE_LOD_HYST_LOG2) return baseline
  return prev
}

/** Label ids are UInt32 on disk and `r32uint` on the GPU — what a mask voxel costs beside its image.
 *  Anything narrower is widened client-side (`utils/viewerLabels.ts`) rather than given a second
 *  texture format. Shared by the flat renderer's cache sizing and `pickVolumeLevel`'s fit check. */
export const LABEL_BPV = 4

/** Headroom kept under `maxBufferSize` — other tabs and the driver want VRAM too. One factor for the
 *  viewer's Auto cache size and for `pickVolumeLevel`'s per-timepoint fit, so the level Auto picks is
 *  one the Auto cache can hold. Unmeasured; tune here. */
export const VRAM_SAFETY = 0.7

/** What the flat 3D renderer can allocate for ONE timepoint: the device limits plus the cache budget
 *  (a timepoint the cache cannot hold is a timepoint that never shows). */
export interface VolumeFitLimits extends DeviceLimits {
  budgetBytes: number
}

/**
 * 3D volume LOD: the pyramid level to load a whole (t, c) volume from.
 *
 * `override` (0-based) is the user's choice from the level dropdown; clamped to `[0, nLevels-1]`.
 *
 * Auto (`override` undefined) has two answers, by renderer:
 *  - no `fit` → the DEEPEST level. The brick renderer reads this as a FLOOR and lets SSE go finer on
 *    zoom; it is also the safe answer before the adapter's limits are known.
 *  - `fit` (flat renderer) → the FINEST level whose one-timepoint texture fits: channels stacked along
 *    z under `maxTextureDimension3D`, bytes (mask included) under `maxBufferSize × VRAM_SAFETY` and
 *    the cache budget. Flat only runs in Auto when the whole L0 movie fits the cache
 *    (`shouldUseBricks`), so a deepest-level pin would throw away resolution it can hold; the byte
 *    check keeps the `maxBufferSize` guard the pin existed for, per level. Nothing fits → deepest.
 */
export function pickVolumeLevel(meta: ViewerMeta, override?: number, fit?: VolumeFitLimits): number {
  const n = meta.levels?.length ?? 1
  if (n <= 1) return 0
  if (override !== undefined && Number.isFinite(override)) {
    return Math.max(0, Math.min(n - 1, Math.floor(override)))
  }
  if (!fit) return n - 1
  const nch = Math.min(meta.nC, MAX_CHANNELS)
  const depth = Math.max(1, meta.nZ)
  const maxBytes = Math.min(fit.maxBufferSize * VRAM_SAFETY, fit.budgetBytes)
  const dimCap = fit.maxTextureDimension3D
  for (let lv = 0; lv < n - 1; lv++) {
    const l = meta.levels![lv]
    const bytes = l.nX * l.nY * depth * (meta.bytesPerVoxel * nch + LABEL_BPV)
    if (l.nX <= dimCap && l.nY <= dimCap && depth * nch <= dimCap && bytes <= maxBytes) return lv
  }
  return n - 1
}

/**
 * Fallback whole-movie byte budget for `shouldUseBricks` when the caller doesn't know the
 * runtime budget yet (adapter not up, first classification). The RUNTIME budget is
 * `effectiveCacheBytes` in `useVwRendererConfig` — derived from `maxBufferSize × VRAM_SAFETY`, then overridden
 * by `settings.viewerCacheMB` if the user has picked a specific size. Callers that know it
 * should pass it in; this constant only guards the first-classify path.
 *
 * Measured 2026-08-29 bench6 on fXgbTl (31 t × 47 MB = 1.4 GB, cap 31/31, all cached) and
 * 2026-09-02 bench10 on 2h06xA plane (181 t × 8.86 MB = 1.6 GB, cap 181/181, no re-fetch,
 * TTFF 163 ms). Docs/todo/BRICK_INTEGRATION_PLAN.md → Decision 2.
 */
export const CACHE_BUDGET_BYTES = 1_500_000_000

/**
 * Whether the 3D path should route to the brick renderer for this image at the CURRENT view mode.
 *
 * The gate is "does the whole movie fit in flat's cache" — measured on bench6 blobs 2026-08-29.
 * Flat wins when it can hold every timepoint (fXgbTl, 1.4 GB total: cached 31/31, playback
 * 0.10 ms, no re-fetch); brick wins when flat can't hold enough for playback to be smooth
 * (Dml3RG, 8.5 GB total: cached 4/181, re-fetches on scrub — and brick's TTFF is 100× better
 * anyway).
 *
 * `mode` matters because "the whole movie" is a different size in 2D and 3D. In `plane` we only
 * ever draw one z-plane per timepoint, so flat's per-t cost drops by `nZ`. Dml3RG at 8.5 GB
 * per-volume × 181 t = 29 GB doesn't fit flat in 3D, but in 2D a plane is 4.4 MB × 181 t ≈
 * 800 MB and flat holds every timepoint (bench10, 2026-09-02: cacheCapacity 181, resident 181,
 * 1.6 GB fetched, no re-fetch, TTFF 163 ms). So auto flips 2D→flat, 3D→brick on the same store.
 *
 * Earlier draft gated on `nX * nY < HUGE_XY_THRESHOLD_PX` (huge L0 → flat), but bench5 showed the
 * intersect guard cut f8gzA2's drawP95 from 200 ms to 2.8 ms, and flat can't hold f8gzA2 in a
 * single volume anyway (17 GB per t), so the shader-scaling exclusion disappeared. `nLevels`
 * doesn't get a vote — brick wins TTFF on single-level stores too.
 *
 * Pure function on `ViewerMeta` + `mode`; evaluated by ViewerWindow reactively when either
 * changes. `?bricks=0|1` remains as a dev override in both directions (auto-select does not
 * surface as a user-facing toggle).
 */
export function shouldUseBricks(
  meta: ViewerMeta,
  mode: 'plane' | 'volume' = 'volume',
  budgetBytes: number = CACHE_BUDGET_BYTES,
  planeDepth = 1,
): boolean {
  // `planeDepth`: planes the 2D view loads — 1, or `2n+1` with a ±n window (`loadedPlanes`), which
  // costs that many planes per timepoint. The 3D count stays the whole stack, as before.
  const perT = mode === 'plane'
    ? meta.nX * meta.nY * Math.max(1, planeDepth) * meta.nC * meta.bytesPerVoxel
    : meta.nX * meta.nY * meta.nZ * meta.nC * meta.bytesPerVoxel
  if (!Number.isFinite(perT) || perT <= 0) return false
  const nT = Math.max(meta.nT, 1)
  const budget = Number.isFinite(budgetBytes) && budgetBytes > 0 ? budgetBytes : CACHE_BUDGET_BYTES
  return perT * nT >= budget
}

/** `X-Slab-Shape` (`nz,ny,nx`) → the three numbers, or null if the header is absent/unparseable. */
export function parseSlabShape(header: string | null): [number, number, number] | null {
  if (!header) return null
  const n = header.split(',').map(s => Number(s.trim()))
  if (n.length !== 3 || n.some(v => !Number.isFinite(v) || v <= 0)) return null
  return [n[0], n[1], n[2]]
}

/**
 * Why a response cannot be uploaded, or `null` when it can. This is the guard, not a formality: a slab
 * with the wrong axis order or a truncated body writes into the texture without complaint and renders
 * a plausible-looking image of something else. Reading `.zarray`'s `dimension_separator` wrong already
 * produced exactly that once — every chunk looked absent, the slab was all zeros, and the render was
 * black with no error anywhere.
 *
 * `bytesPerVoxel` is overridable for exactly one caller: a MASK has the image's geometry but not its
 * dtype (UInt32 label ids against UInt16 intensities), so the shape half of the guard asks the same
 * question and the length half does not.
 */
export function slabShapeError(
  header: string | null, byteLength: number, meta: ViewerMeta, zDepth = meta.nZ,
  bytesPerVoxel = meta.bytesPerVoxel,
  expectNX = meta.nX, expectNY = meta.nY,
): string | null {
  const shape = parseSlabShape(header)
  if (!shape) return 'Slab response carried no X-Slab-Shape header'
  const [nz, ny, nx] = shape
  if (nx !== expectNX || ny !== expectNY || nz !== zDepth) {
    return `Slab is ${nz}x${ny}x${nx} (z,y,x) but ${zDepth}x${expectNY}x${expectNX} was asked for`
  }
  const want = nx * ny * nz * bytesPerVoxel
  if (byteLength !== want) return `Slab is ${byteLength} bytes, expected ${want}`
  return null
}

/**
 * Which mask vns (if any) were segmented on a DIFFERENT image version whose spatial dims no longer
 * match this image version's. A mismatched mask fetch either mis-strides the label texture (silent
 * wrong render — the flat renderer's `writeTexture` uses `bytesPerRow = imageNX * LABEL_BPV`) or
 * trips the shape guard (loud "Slab is AxBxC but XxYxZ was asked for"); both are hostile. Comparing
 * at L0 is enough: a matching L0 with a 2x pyramid on both sides matches at every level, and a
 * mismatched L0 breaks at every level. `labelDims` is absent for a vn whose pyramid metadata is
 * unreadable — those go unflagged rather than mis-flagged (a broken pyramid is already broken in
 * ways the picker can't fix).
 */
export function labelDimsMismatch(
  meta: Pick<ViewerMeta, 'nX' | 'nY' | 'labelDims'>, vn: string,
): boolean {
  const d = meta.labelDims?.[vn]
  if (!d) return false
  return d.nX !== meta.nX || d.nY !== meta.nY
}

/**
 * A mask with FEWER pyramid levels than this image version: `{ nLevels, imageLevels }`, else null.
 * The server reads a mask at exactly the level the image is drawn at (never its own deepest level —
 * that is a full-size mask in a zoomed-out view), so at a level the mask lacks there is nothing to
 * draw. Every writer now builds the image's levels; this catches a store written with fewer. Absent
 * `nLevels` (old server, unreadable pyramid) → null, unflagged.
 */
export function labelLevelsShort(
  meta: Pick<ViewerMeta, 'levels' | 'labelDims'>, vn: string,
): { nLevels: number; imageLevels: number } | null {
  const n = meta.labelDims?.[vn]?.nLevels
  const imageLevels = Math.max(1, meta.levels?.length ?? 0)
  return n !== undefined && n < imageLevels ? { nLevels: n, imageLevels } : null
}

/**
 * After a task-done meta refetch: WHICH of the stores the viewer draws changed — the intensity store
 * (or the dims), and the shown mask's store. Kept apart because they reload apart: a mask rewrite (a
 * segmentation finishing on the open image) refetches the mask alone and must leave the channels on
 * the GPU. Unknown fingerprints (older server) count as both changed — a needless reload beats stale
 * pixels.
 */
export function changedStores(
  prev: Pick<ViewerMeta, 'nX' | 'nY' | 'nZ' | 'nT' | 'nC' | 'storeRevs'>,
  next: Pick<ViewerMeta, 'nX' | 'nY' | 'nZ' | 'nT' | 'nC' | 'storeRevs'>,
  shownLabel: string,
): { image: boolean; mask: boolean } {
  const a = prev.storeRevs, b = next.storeRevs
  if (prev.nX !== next.nX || prev.nY !== next.nY || prev.nZ !== next.nZ
      || prev.nT !== next.nT || prev.nC !== next.nC || !a || !b) return { image: true, mask: !!shownLabel }
  return { image: a.image !== b.image, mask: !!shownLabel && a.labels[shownLabel] !== b.labels[shownLabel] }
}

/** Did anything the viewer DRAWS change (`changedStores`, either half)? `false` means the frame on
 *  screen is still right and a reload would only throw away the cache. */
export function shownStoresChanged(
  prev: Pick<ViewerMeta, 'nX' | 'nY' | 'nZ' | 'nT' | 'nC' | 'storeRevs'>,
  next: Pick<ViewerMeta, 'nX' | 'nY' | 'nZ' | 'nT' | 'nC' | 'storeRevs'>,
  shownLabel: string,
): boolean {
  const c = changedStores(prev, next, shownLabel)
  return c.image || c.mask
}

/**
 * The in-place half of a task-done meta refresh (`shownStoresChanged` false): take the server's new
 * store lists onto `prev` without touching the frame. Returns whether the CELL TABLES changed, so
 * the caller re-fetches pops and tracks. A segmentation measured while the viewer is open (its mask
 * already on disk, so nothing drawn changed) gains a table here, and its pops only reach the viewer
 * if the overlays are reloaded against the new list.
 */
export function refreshMetaInPlace(
  prev: Pick<ViewerMeta, 'labelNames' | 'labelDims' | 'labelFiles' | 'cellTableNames' | 'branchNames'
    | 'spatialGraphNames' | 'regionEdgeNames' | 'storeRevs' | 'labelEditSeqs' | 'valueNames' | 'activeValueName'>,
  next: Pick<ViewerMeta, 'labelNames' | 'labelDims' | 'labelFiles' | 'cellTableNames' | 'branchNames'
    | 'spatialGraphNames' | 'regionEdgeNames' | 'storeRevs' | 'labelEditSeqs' | 'valueNames' | 'activeValueName'>,
): boolean {
  const was = prev.cellTableNames ?? []
  const now = next.cellTableNames ?? []
  prev.labelNames = next.labelNames
  prev.labelDims = next.labelDims
  prev.labelFiles = next.labelFiles
  prev.cellTableNames = next.cellTableNames
  prev.branchNames = next.branchNames
  prev.spatialGraphNames = next.spatialGraphNames
  prev.regionEdgeNames = next.regionEdgeNames
  prev.storeRevs = next.storeRevs
  prev.labelEditSeqs = newerEditSeqs(prev.labelEditSeqs, next.labelEditSeqs)
  prev.valueNames = next.valueNames
  prev.activeValueName = next.activeValueName
  return was.length !== now.length || was.some((vn, i) => vn !== now[i])
}

/**
 * Each mask's edit log position, never moved back: a reply can land after a later one, and an older
 * position names a mask picture the browser may still hold.
 */
export function newerEditSeqs(a: ViewerMeta['labelEditSeqs'], b: ViewerMeta['labelEditSeqs']): ViewerMeta['labelEditSeqs'] {
  if (!a || !b) return b ?? a
  return Object.fromEntries(Object.entries({ ...a, ...b }).map(([vn, seq]) => [vn, Math.max(seq, a[vn] ?? 0)]))
}

/**
 * Which planes to ask the slab route for, from the depth the TEXTURE actually has.
 *
 * Three answers, and the DEPTH picks between them — derived from the renderer rather than from the view
 * mode on purpose. Those were two copies of one fact, and when they disagreed the client fetched 326 MB
 * volumes into textures shaped for 8.8 MB planes (see `setImage`). The renderer is the one that knows.
 *
 *  - `{}` — the whole stack. The texture is as deep as the image, so there is nothing to select; also
 *    the answer for a genuinely 2D image, which has one plane and no plane to choose.
 *  - `{ z }` — ONE plane, which DROPS the z dim server-side (the 2D view).
 *  - `{ z, zTo }` — a range, which keeps it (a cropped 3D view).
 *
 * `lo` is the only thing here the renderer cannot supply: it knows how deep it is, not where the slab
 * starts. Getting it wrong shows the wrong planes at the right size, so the shape guard cannot catch
 * it — which is why it comes from `heldPlanes` (the planes the renderer holds, NOT `loadedPlanes`,
 * the planes it shows) and nothing else derives it.
 */
export function slabZ(
  textureDepth: number, nZ: number, zPlane: number, lo = 0,
): { z?: number; zTo?: number } {
  if (textureDepth >= nZ) return {}
  if (textureDepth === 1) return nZ > 1 ? { z: zPlane } : {}
  const start = Math.max(0, Math.min(lo, nZ - textureDepth))
  return { z: start, zTo: start + textureDepth - 1 }
}

/**
 * The planes the viewer SHOWS, `[lo, hi]` inclusive — the one place the three z controls resolve
 * (what it fetches and holds is `heldPlanes`, which contains these):
 *
 *  - 2D, no window — the single plane `zPlane`.
 *  - 3D, no window — the Depth slider's `zRange`.
 *  - either mode with a window (`half > 0`) — `zPlane ± half`, CLIPPED at the stack ends rather than
 *    slid inwards: "±2 around plane 0" is planes 0–2, not 0–4. Sliding would put a different plane at
 *    the centre than the one the Plane slider says. In 2D this is a top-down MIP of the window; in 3D
 *    the same box, rotatable.
 *
 * Always clamped to `[0, nZ-1]` with `lo <= hi`, so the depth derived from it is ≥ 1 — a restored or
 * stale value from a deeper stack cannot drive a zero or negative texture depth.
 */
export function loadedPlanes(
  mode: 'plane' | 'volume', zPlane: number, zRange: [number, number], half: number, nZ: number,
): [number, number] {
  const maxZ = Math.max(nZ - 1, 0)
  const c = (v: number) => Math.max(0, Math.min(maxZ, Math.round(v)))
  if (half > 0) return [c(zPlane - half), c(zPlane + half)]
  if (mode === 'plane') return [c(zPlane), c(zPlane)]
  const lo = c(zRange[0]), hi = c(zRange[1])
  return lo <= hi ? [lo, hi] : [hi, lo]
}

/**
 * The planes the renderer HOLDS, `[lo, hi]` inclusive — what is fetched and what the textures are sized
 * for. Equal to `loadedPlanes` except with a window: there it is always `min(2n+1, nZ)` planes, slid
 * inwards at a stack end, while `loadedPlanes` (what is SHOWN) stays clipped. The shader draws the
 * shown planes out of the held block (`setShownPlanes`), so the window keeps its meaning at the ends
 * while the texture keeps one shape everywhere — a clipped depth that changed per step reallocated per
 * step, which for bricks is a fresh multi-GB atlas each time (`canMovePlanesInPlace`).
 */
export function heldPlanes(
  mode: 'plane' | 'volume', zPlane: number, zRange: [number, number], half: number, nZ: number,
): [number, number] {
  if (half <= 0) return loadedPlanes(mode, zPlane, zRange, half, nZ)
  const n = Math.max(nZ, 1)
  const depth = Math.min(2 * half + 1, n)
  const lo = Math.max(0, Math.min(n - depth, Math.round(zPlane) - half))
  return [lo, lo + depth - 1]
}

/**
 * Whether a z move can re-point the textures already allocated (`renderer.setZPlane`) instead of a
 * full reallocate. It can whenever the number of HELD planes (`heldPlanes`) is unchanged — the single
 * 2D plane, and the ±n window everywhere, stack ends included. Only the 2D tile path (no per-plane
 * textures) or a real depth change needs the reallocate, which drops every cache and, for bricks,
 * rebuilds a multi-GB atlas.
 */
export function canMovePlanesInPlace(
  hasSetZPlane: boolean, useTiles: boolean, zDepth: number, allocatedZDepth: number | null,
): boolean {
  return hasSetZPlane && !useTiles && allocatedZDepth !== null && zDepth === allocatedZDepth
}

/**
 * The inverse of `loadedPlanes`: the z controls that load `range` — what restoring a view state's
 * `dims.zRange` sets. A range that IS `zPlane ± half` (clipped the same way) comes back as the window,
 * so the Plane slider moves it as it did when captured; any other 3D range (the whole stack included)
 * is the Depth crop; a 2D view with no window is its one plane. Clamped to the stack, so a range
 * captured on a deeper image cannot index past this one.
 */
export function zControlsForLoaded(
  mode: 'plane' | 'volume', zPlane: number, range: [number, number], nZ: number,
): { window: { on: boolean; half: number }; depth: [number, number] | null } {
  const maxZ = Math.max(nZ - 1, 0)
  const c = (v: number) => Math.max(0, Math.min(maxZ, Math.round(v)))
  const z = c(zPlane)
  const lo = Math.min(c(range[0]), c(range[1])), hi = Math.max(c(range[0]), c(range[1]))
  const half = Math.max(z - lo, hi - z)
  // The whole stack in 3D is the default Depth, not a window that happens to reach both ends.
  const whole3D = mode === 'volume' && lo === 0 && hi === maxZ
  if (!whole3D && half > 0 && lo <= z && z <= hi) {
    const [wl, wh] = loadedPlanes(mode, z, [lo, hi], half, nZ)
    if (wl === lo && wh === hi) return { window: { on: true, half }, depth: null }
  }
  return { window: { on: false, half: 0 }, depth: mode === 'volume' ? [lo, hi] : null }
}

/**
 * Physical extent of the loaded box in µm, `[x, y, z]`. Uncalibrated axes come back as voxel counts,
 * which renders isotropic — the same thing viewer shows for an uncalibrated stack.
 *
 * `zDepth` is how many planes are actually loaded (1 in the 2D view), not how many the image has. It
 * must never reach zero: a zero-thickness box makes the ray's entry and exit distances coincide, the
 * fragment takes the early-out, and the frame comes back black.
 */
export function extentUm(meta: ViewerMeta, zDepth = meta.nZ): [number, number, number] {
  const [vx, vy, vz] = meta.voxelUm
  return [meta.nX * (vx || 1), meta.nY * (vy || 1), Math.max(zDepth, 1) * (vz || 1)]
}

/**
 * The LUT texture body: `MAX_CHANNELS` rows of `LUT_STOPS` RGBA8 pixels, row `c` being channel `c`'s
 * ramp resampled to a fixed width. Rows past `channels.length` are left black, so an out-of-range
 * channel index contributes nothing rather than picking up a neighbour's colour.
 *
 * Stops come from the server (`resolved_display_specs`), which is the ONE place a viewer colormap name
 * becomes RGB. Nothing here guesses a colour from a name — that is the bug this shape exists to
 * prevent, and it is why a channel with an empty `lut` renders black instead of falling back to white
 * (white adds to all three accumulators and washes the whole composite out).
 */
export function lutTextureBytes(channels: ViewerChannel[]): Uint8Array {
  const out = new Uint8Array(LUT_STOPS * MAX_CHANNELS * 4)
  for (let c = 0; c < Math.min(channels.length, MAX_CHANNELS); c++) {
    const stops = channels[c].lut
    if (!stops || stops.length === 0) continue
    for (let i = 0; i < LUT_STOPS; i++) {
      const [r, g, b] = sampleLut(stops, i / (LUT_STOPS - 1))
      const o = (c * LUT_STOPS + i) * 4
      out[o] = clamp255(r * 255); out[o + 1] = clamp255(g * 255)
      out[o + 2] = clamp255(b * 255); out[o + 3] = 255
    }
  }
  return out
}

/** Channels composited on the CPU as the shader does (contrast → LUT → add), RGBA. `bufs[c]` holds the
 *  `n` intensities of `channels[c]`. */
export function compositeRgba(bufs: ArrayLike<number>[], channels: ViewerChannel[], n: number): Uint8ClampedArray {
  const lut = lutTextureBytes(channels)
  const out = new Uint8ClampedArray(n * 4)
  for (let i = 0; i < n; i++) out[i * 4 + 3] = 255
  for (let c = 0; c < Math.min(bufs.length, channels.length, MAX_CHANNELS); c++) {
    const { visible, lo, hi } = channels[c], buf = bufs[c]
    if (!visible) continue
    const span = Math.max(hi - lo, 1), row = c * LUT_STOPS
    for (let i = 0; i < n; i++) {
      const v = Math.max(0, Math.min(1, (buf[i] - lo) / span))
      const o = (row + Math.round(v * (LUT_STOPS - 1))) * 4
      out[i * 4] += lut[o]; out[i * 4 + 1] += lut[o + 1]; out[i * 4 + 2] += lut[o + 2]
    }
  }
  return out
}

/** Linear interpolation across LUT stops at `n` ∈ [0,1]. The Julia twin is `_lut_at`. */
export function sampleLut(stops: number[][], n: number): [number, number, number] {
  const k = stops.length
  if (k === 0) return [0, 0, 0]
  if (k === 1) return [stops[0][0], stops[0][1], stops[0][2]]
  const p = Math.max(0, Math.min(1, n)) * (k - 1)
  const i = Math.min(Math.floor(p), k - 2)
  const f = p - i
  const a = stops[i], b = stops[i + 1]
  return [a[0] + f * (b[0] - a[0]), a[1] + f * (b[1] - a[1]), a[2] + f * (b[2] - a[2])]
}

const clamp255 = (v: number) => Math.max(0, Math.min(255, Math.round(v)))

/**
 * A channel's LUT stops for a viewer colormap picked in the browser: black → that colormap's colour.
 *
 * Two stops is EXACT for the channel colormaps, not an approximation — `image_render.jl` verified that
 * every one of them is a linear ramp from black (max deviation 0.007), which is why a name and an end
 * colour are enough. It is NOT exact for the perceptual maps (viridis/turbo) or the white→colour `I *`
 * set, and `CHANNEL_COLORMAP_OPTIONS` deliberately offers neither.
 *
 * The server stays the authority on load (`resolved_display_specs` ships the real stops, however many);
 * this is a local override for looking at something a different way.
 */
export function lutFromHex(hex: string): number[][] {
  const rgb = parseHex(hex)
  return rgb ? [[0, 0, 0], rgb.map(v => v / 255)] : [[0, 0, 0]]
}

// ── Orbit camera ─────────────────────────────────────────────────────────────────
// yaw/pitch/dist rather than a matrix, because the raycast shader builds its own basis from them (it
// needs the ray origin, not a projection). Pitch is clamped just short of the poles: at exactly ±π/2
// the up vector is parallel to the view direction and `cross` returns zero, which blanks the frame.

export interface OrbitCamera {
  yaw: number
  pitch: number
  dist: number
  /**
   * Where the camera is pointed, in µm across the SCREEN's own axes — right and up, not world x and y.
   *
   * Screen axes rather than world ones because that is what a drag means: the image must follow the
   * pointer at any orientation, and at yaw 90° world x runs into the screen. The shader adds this to
   * the ray origin, so the overlays pan with the pixels for free — they invert the same basis.
   */
  panX: number
  panY: number
  /**
   * Turn of the picture IN THE SCREEN PLANE, radians, positive = the image turns clockwise. Applied
   * last, on top of yaw/pitch, so it rotates what you see (2D and 3D alike) without moving the orbit.
   * The UI only ever sets quarter turns (`rotateQuarter`), which is what keeps every screen rectangle
   * an image rectangle in the 2D helpers (`viewerPick.ts`). Optional so a camera literal that predates
   * it reads as unrotated.
   */
  roll?: number
}

/** The camera turned by `quarters` × 90° clockwise in the screen plane — the viewer's Rotate buttons.
 *  The pan is turned with it so the point at screen centre stays at screen centre. Kept in [0, 2π). */
export function rotateQuarter(cam: OrbitCamera, quarters: number): OrbitCamera {
  const q = ((Math.round(quarterTurns(cam)) + quarters) % 4 + 4) % 4
  const d = quarters * Math.PI / 2
  // pan is in screen axes; turning the screen basis by d clockwise means the old (panX, panY) vector,
  // re-expressed in the new basis, is the same world point (`cameraBasis`'s roll rotation inverted).
  const c = Math.cos(d), s = Math.sin(d)
  const panX = c * cam.panX + s * cam.panY
  const panY = -s * cam.panX + c * cam.panY
  return { ...cam, roll: q * Math.PI / 2, panX: snap(panX), panY: snap(panY) }
}

/** The camera's roll in quarter turns (0…3, float if someone set an odd angle). */
export function quarterTurns(cam: { roll?: number }): number {
  const q = ((cam.roll ?? 0) / (Math.PI / 2)) % 4
  return q < 0 ? q + 4 : q
}

/** Is the picture turned on its side (90° or 270°)? Then the image's width runs up the screen. */
export function isSideways(cam: { roll?: number }): boolean {
  return Math.round(quarterTurns(cam)) % 2 === 1
}

// cos(π/2) is 6e-17, not 0: snap the residue so a rotated pan of 0 stays exactly 0 (tests, and a
// "Reset view" that compares to zero).
function snap(v: number): number { return Math.abs(v) < 1e-9 ? 0 : v }

const PITCH_LIMIT = Math.PI / 2 - 0.01

export type Vec3 = [number, number, number]

/**
 * The orbit camera's world-space basis — the shaders' `camera()` (`mip_common.wgsl`,
 * `brick_common.wgsl`), the ONE TS copy. `fwd` points from the origin TOWARD the eye;
 * `right = normalize(cross(+y, fwd))`; `up = cross(right, fwd)` (that order is the vertical flip).
 * At pitch = ±π/2 `right` degenerates; `orbitDrag` clamps short of the poles for the same reason.
 * Anything that maps between screen and world (the axes gizmo, `carryCamera`) goes through this, or
 * it drifts from the pixels when the volume is rotated.
 */
export function cameraBasis(yaw: number, pitch: number, roll = 0): { fwd: Vec3; right: Vec3; up: Vec3 } {
  const cy = Math.cos(yaw), sy = Math.sin(yaw)
  const cp = Math.cos(pitch), sp = Math.sin(pitch)
  const fwd: Vec3 = [cp * sy, sp, cp * cy]
  const rx = fwd[2], rz = -fwd[0]
  const rl = Math.hypot(rx, rz) || 1
  const right: Vec3 = [rx / rl, 0, rz / rl]
  const up: Vec3 = [
    right[1] * fwd[2] - right[2] * fwd[1],
    right[2] * fwd[0] - right[0] * fwd[2],
    right[0] * fwd[1] - right[1] * fwd[0],
  ]
  if (!roll) return { fwd, right, up }
  // Roll: turn the screen basis about fwd — the shaders' `camera()` does the same after the cross
  // products. right' = c·right + s·up puts what WAS screen-up at screen-right: the picture turns clockwise.
  const c = Math.cos(roll), s = Math.sin(roll)
  const r2: Vec3 = [c * right[0] + s * up[0], c * right[1] + s * up[1], c * right[2] + s * up[2]]
  const u2: Vec3 = [-s * right[0] + c * up[0], -s * right[1] + c * up[1], -s * right[2] + c * up[2]]
  return { fwd, right: r2, up: u2 }
}

/**
 * World µm (box centred on the origin) → clip space `[x, y, w]` — the shaders' `project()`
 * (`mip_common.wgsl`, `brick_common.wgsl`), the one TS copy, for an HTML overlay that has to sit on
 * the rendered volume. `w` is the distance along the view axis (≤ 0 = behind the eye, perspective
 * only); clip x/y are −1…1 across the canvas, +y up.
 */
export function projectWorld(
  world: Vec3, cam: OrbitCamera, aspect: number, orthographic: boolean,
): Vec3 {
  const { fwd, right, up } = cameraBasis(cam.yaw, cam.pitch, cam.roll)
  const d: Vec3 = [
    world[0] - (fwd[0] * cam.dist + right[0] * cam.panX + up[0] * cam.panY),
    world[1] - (fwd[1] * cam.dist + right[1] * cam.panX + up[1] * cam.panY),
    world[2] - (fwd[2] * cam.dist + right[2] * cam.panX + up[2] * cam.panY),
  ]
  const sx = d[0] * right[0] + d[1] * right[1] + d[2] * right[2]
  const sy = d[0] * up[0] + d[1] * up[1] + d[2] * up[2]
  const a = Math.max(aspect, 1e-6)
  if (orthographic) {
    const hh = visibleExtentUm(cam.dist, 1)[1] / 2   // orthographic: constant half-height
    return [sx / (hh * a), sy / hh, 1]
  }
  const w = -(d[0] * fwd[0] + d[1] * fwd[1] + d[2] * fwd[2])
  const ww = Math.max(w, 1e-4)
  return [sx / (ww * VIEW_HALF_ANGLE * a), sy / (ww * VIEW_HALF_ANGLE), w]
}

/**
 * Half-height of the view at unit distance — the ONE framing constant, shared with the shader.
 *
 * It is interpolated into the WGSL rather than written twice, because the camera solves for `dist` from
 * it and the shader turns `dist` back into a half-height. Two copies drift, and the symptom is a
 * "Reset view" that does not fit.
 */
export const VIEW_HALF_ANGLE = SHADER_CONSTANTS.VIEW_HALF_ANGLE

/**
 * Hard ceiling on total cache bytes. Invisible to the user, and it is what makes the viewer
 * uncrashable rather than merely apologetic.
 *
 * WebGPU exposes no free-VRAM figure, so the safe size cannot be computed — and an
 * `out-of-memory` error scope around each allocation turned out NOT to be enough on its own: asked for
 * 181 volume timepoints (59 GB) the driver LOST THE DEVICE rather than failing the texture, which the
 * scope cannot intercept. So the cache must never approach the limit in the first place.
 *
 * A count of timepoints cannot express that, which was the actual bug: one timepoint is 8.8 MB in the
 * 2D view and 326 MB in 3D, so "keep all 181" is 1.6 GB in one and 59 GB in the other. Bytes are the
 * only unit that means the same thing in both.
 *
 * 1.5 GB is chosen to be safe on any discrete card we might meet rather than tuned for this one: it
 * holds ~170 plane timepoints (nearly a whole movie) and ~4 volume ones, which is the right shape — the
 * plane view is what plays, and 3D at ~400 ms a frame was never going to stream anyway.
 */
export const SAFE_CACHE_BYTES = 1.5e9

/**
 * Camera that FILLS the frame with the image, looking straight down z.
 *
 * Face-on, not tilted: what you want when a view opens or is reset is the image,
 * square to the screen, and rotating away from it is then a deliberate act. `yaw = pitch = 0` is safe —
 * the degenerate basis is at `pitch = ±π/2`, where the up vector is parallel to the view direction, and
 * `orbitDrag` clamps just short of it.
 *
 * `aspect` is the canvas's width/height, and it is required to fit rather than merely frame: the shader
 * derives its visible width from the height times the aspect, so a camera that ignores it cannot know
 * whether width or height is the limiting axis. Fitting off `max(extent) * 1.7` — which is what this
 * did first — left the image at ~64% of the viewport height and ~55% of its width.
 *
 * **Both views fill, 2D and 3D**. An earlier version fitted 3D to the bounding
 * SPHERE so that rotating could never swing a corner out of frame; that traded a permanently zoomed-out
 * reset for a problem the wheel already solves. Do not reinstate it — a reset that does not fill is the
 * bug being fixed, and the x/y rect is exactly right at the face-on orientation a reset returns to.
 *
 * `perspective` is which projection the shader will use, and it is NOT cosmetic: under perspective the
 * distance is measured to the box CENTRE while what the user sees is bounded by the NEAR face, half a
 * depth closer and therefore magnified. Ignoring it fits the middle of the volume and lets the front of
 * it overflow — reported as 3D filling the width and clipping top and bottom,
 * which is the signature: a deep stack overflows the tighter axis first. Under orthographic there is no
 * such term, magnification being depth-independent, so the plane view is unaffected either way.
 */
export function fitCamera(
  extent: [number, number, number], aspect = 1, perspective = false, roll = 0,
): OrbitCamera {
  // On its side the image's x runs up the screen, so it is x that must fit the height.
  const side = isSideways({ roll })
  const [ex, ey, ez] = side ? [extent[1], extent[0], extent[2]] : extent
  const halfH = Math.max(ey / 2, ex / 2 / Math.max(aspect, 1e-6))
  const toNearFace = perspective ? Math.max(ez, 0) / 2 : 0
  //                            2% of breathing room ↓
  return { yaw: 0, pitch: 0, dist: (halfH / VIEW_HALF_ANGLE) * 1.02 + toNearFace, panX: 0, panY: 0, roll }
}

/**
 * The camera for the OTHER mode that looks at the same place — the 2D↔3D toggle used to refit, so
 * the view jumped back to the whole image and the region you were on had to be found again.
 *
 * WHERE: the world point at screen centre, `ro = right·panX + up·panY` (the shaders' `camera()`, box
 * centre at the origin), keeps its x/y. A rotated 3D view lands on that point's x/y in 2D; z is
 * dropped — the plane view picks z itself. The result is face-on (`yaw = pitch = 0`, basis
 * right = +x, up = −y), the only orientation 2D has, and the one in which 3D lines up with the plane
 * you just left.
 *
 * HOW CLOSE: the fit-relative zoom `dist / fromFitDist` carries over onto `to.dist` (the target
 * mode's fit), clamped into `band` — the target mode's wheel band — so the first wheel notch after
 * the switch does not jump. Fit-relative, not absolute, because 3D perspective's fit adds a near-face
 * margin that 2D does not have.
 */
export function carryCamera(
  cam: OrbitCamera, fromFitDist: number, to: OrbitCamera, band: { min: number; max: number },
): OrbitCamera {
  const { right, up } = cameraBasis(cam.yaw, cam.pitch, cam.roll)
  const wx = right[0] * cam.panX + up[0] * cam.panY
  const wy = right[1] * cam.panX + up[1] * cam.panY
  const ratio = Math.max(band.min, Math.min(band.max, cam.dist / Math.max(fromFitDist, 1e-9)))
  // The roll is the user's chosen orientation of the picture — it survives the 2D↔3D switch. The
  // world point (wx, wy) is re-expressed in the face-on basis carrying that roll.
  const roll = cam.roll ?? 0
  const b = cameraBasis(0, 0, roll)
  return {
    yaw: 0, pitch: 0, dist: to.dist * ratio, roll,
    panX: snap(b.right[0] * wx + b.right[1] * wy), panY: snap(b.up[0] * wx + b.up[1] * wy),
  }
}

/**
 * Physical extent the camera can currently SEE, `[x, y]` in the same unit as `extentUm`.
 *
 * The inverse of `fitCamera`, and it exists for the scale bar: the bar has to shrink as you zoom in, so
 * it is drawn against what is on screen rather than against the image. Exact under the orthographic
 * projection the plane view uses — `VIEW_HALF_ANGLE` is the half-height at unit distance, so the
 * visible height is `2 · dist · VIEW_HALF_ANGLE` at every depth. Under perspective the same expression
 * is exact at the depth of the box CENTRE, which is the plane the camera distance is measured to.
 *
 * ORIENTATION DOES NOT MATTER, which is worth stating because it looks as though it should. The
 * raycast marches a box whose sides are the physical extent in µm on all three axes, so anisotropic
 * voxels are already baked into the geometry and the rendered space is metrically uniform: a screen
 * distance converts to µm identically along any direction, at any yaw or pitch. (An earlier version of
 * this hid the bar unless the camera was face-on, reasoning that a rotated horizontal axis would mix x
 * and z — true of the VOXEL grid, not of the space actually rendered.)
 *
 * `halfAngle` is for a caller that takes the constant as an input (`viewer/viewState.ts`); everyone
 * else leaves the default.
 */
export function visibleExtentUm(dist: number, aspect: number, halfAngle = VIEW_HALF_ANGLE): [number, number] {
  const h = 2 * Math.max(dist, 0) * halfAngle
  return [h * Math.max(aspect, 1e-6), h]
}

/** Drag in canvas px → a new camera. `width` normalises so the same drag turns the same amount
 *  whatever the canvas size. */
export function orbitDrag(cam: OrbitCamera, dx: number, dy: number, width: number): OrbitCamera {
  // A turned picture (`roll`): un-turn the drag, so dragging toward any screen edge tips the volume
  // that way, as it does unturned. (dx, dy) are screen px, y down.
  const r = cam.roll ?? 0
  if (r) {
    const c = Math.cos(r), s = Math.sin(r)
    ;[dx, dy] = [c * dx + s * dy, -s * dx + c * dy]
  }
  const k = (2 * Math.PI) / Math.max(width, 1)
  return {
    ...cam,
    yaw: cam.yaw + dx * k,
    pitch: Math.max(-PITCH_LIMIT, Math.min(PITCH_LIMIT, cam.pitch + dy * k)),
  }
}

/**
 * Drag in canvas px → a pan, in µm across the screen's axes.
 *
 * `height` is the canvas height, and the conversion is exact rather than a feel constant: the visible
 * height is `2 · dist · VIEW_HALF_ANGLE` µm (see `visibleExtentUm`), so one pixel of drag is that over
 * the canvas height. The image therefore tracks the pointer at every zoom — a fixed µm-per-pixel would
 * crawl when zoomed in and fly when zoomed out, which is the tell of a pan that was tuned rather than
 * derived.
 *
 * The signs are the ones that make content FOLLOW the pointer, which is the whole point of a drag: the
 * camera moves the other way. Drag right and the eye moves left, so the image comes with you.
 */
export function panDrag(cam: OrbitCamera, dx: number, dy: number, height: number): OrbitCamera {
  const umPerPx = visibleExtentUm(cam.dist, 1)[1] / Math.max(height, 1)
  return { ...cam, panX: cam.panX - dx * umPerPx, panY: cam.panY + dy * umPerPx }
}

/** Wheel → dolly. Multiplicative, so a notch feels the same at every distance; clamped to a band
 *  around the fit distance so the volume can never be lost off-screen.
 *
 *  `band` scales the fit distance. The default `{min: 0.15, max: 6}` is tuned for the 3D volume view,
 *  where a wider band lets the user rotate a rotated volume out of frame. The 2D plane view of a
 *  whole slide is a bounded rectangle — it cannot be lost — so it passes a much smaller `min` so the
 *  user can zoom to actual pixels (`camZoom ≤ 1`) and `pickTileLevel` reaches L0. At 0.15 on a
 *  20k×17k slide, max zoom-in is `camZoom ≈ 2` — L1 is the finest level `pickTileLevel` ever picks
 *
 *  `anchor` — cursor-directed zoom (ImageJ, Fiji, QuPath). When given, the pan is shifted so the
 *  world point under the cursor stays under the cursor after the dolly, so a wheel gesture zooms
 *  INTO what the pointer is over rather than into the viewport centre. Without it, someone had to
 *  zoom-in / pan / zoom-in to reach a corner (2026-08-29). `ndcX`, `ndcY` are the cursor in NDC
 *  (right/up positive), `aspect` = canvas W/H. Skipped on the clamp edge: if the dolly hit the
 *  band and dist didn't change, don't shift the pan either — the view would drift on further wheel
 *  notches at the clamp.
 *
 *  Sign convention: the SHADER (`shaders/tile_common.wgsl` `tileNdc`, and mirrored by the volume shader) is the ground
 *  truth. It computes `ndcX = (wx - panX) / halfW` and `ndcY = -(wy + panY) / halfH`, i.e. the
 *  screen center is at world `(panX, -panY)`. So the world under the cursor is
 *     wx = panX + ndcX * halfW
 *     wy = -panY - ndcY * halfH
 *  and preserving that across the dolly gives
 *     panX_new = panX_old - ndcX * (halfW_new - halfW_old)
 *     panY_new = panY_old - ndcY * (halfH_new - halfH_old)
 *  The first version of this shipped inverted (— "mouse bottom left, it zooms
 *  in top right"). The offender was following `screenToImagePx`, which at the time had the
 *  opposite pan sign from the shader; both now agree on the shader convention. */
export function orbitZoom(
  cam: OrbitCamera, deltaY: number, fitDist: number,
  band: { min: number; max: number } = { min: 0.15, max: 6 },
  anchor?: { ndcX: number; ndcY: number; aspect: number },
): OrbitCamera {
  const d = cam.dist * Math.exp(deltaY * 0.001)
  const nextDist = Math.max(fitDist * band.min, Math.min(fitDist * band.max, d))
  if (!anchor || nextDist === cam.dist) return { ...cam, dist: nextDist }
  const [wOld, hOld] = visibleExtentUm(cam.dist, anchor.aspect)
  const [wNew, hNew] = visibleExtentUm(nextDist, anchor.aspect)
  const dHalfW = (wNew - wOld) / 2
  const dHalfH = (hNew - hOld) / 2
  return {
    ...cam,
    dist: nextDist,
    panX: cam.panX - anchor.ndcX * dHalfW,
    panY: cam.panY - anchor.ndcY * dHalfH,
  }
}

// ── Contrast from the data the client already holds ───────────────────────────────

/**
 * `[p01, p99, max]` of a `Uint16Array`, from a strided subsample of ~`budget` samples. Same
 * convention as `percentile_spec` in `image_render.jl`, so an "Auto" here and the server's cold-start
 * answer agree about what a sensible window is.
 *
 * Strided, not full: a 44 M-voxel slab is a ~100 ms sort in JS, which a contrast button cannot spend.
 * `max` is from the same subsample and is what the slider's range is drawn from — the exact maximum
 * would need the full pass this is avoiding, and a slider bound does not need it.
 *
 * WHY `rowLength` IS AN ARGUMENT. A slab is periodic with period `nX`, so a stride sharing a factor
 * with it samples a lattice of COLUMNS rather than the volume — at the worst case, one column, whose
 * distribution is nothing like the image's. It is not a hypothetical: `4e6 / 20e3` gives stride 200,
 * and any row length that is a multiple of 200 collapses onto every 200th x. So the stride is nudged
 * up until it is coprime with the row length, which makes the walk cross every column.
 *
 * THE TOP PERCENTILE (2026-09-03). Default 99.99%, user-tunable via
 * `settings.viewerAutoContrastPercent`. Sparse microscopy signal (cells <0.5% of pixels) is what
 * the data looks like, so the widest option preserves it by default; the knob drops to 99
 * or 99.8 when a brighter tail (dead cells, hot pixels) should be trimmed.
 *
 * THE COLLAPSED-WINDOW GUARD. When most of the range sits above the top percentile — the tell of
 * an empty-ish channel where signal is <0.2% of pixels — the middle-99.8% band is a knife-edge and
 * every real pixel saturates. The guard widens `hi` to the sampled max in that case: a wide but
 * honest window. Its cost is that a dense channel with ONE hot pixel now includes the hot pixel
 * in `hi` too — see the `hi >= 40000 // dense-plus-outlier` case in the tests. On real microscopy
 * data, sparse-signal channels are the common case; the trade-off is deliberate.
 */
export function contrastFromSlab(
  v: Uint16Array | Uint8Array, rowLength = 1, budget = 200_000,
  topPercent = 99.99,
): { lo: number; hi: number; max: number } {
  const stride = sampleStride(v.length, rowLength, budget)
  // NONZERO samples only — an exact 0 is fill (drift correction's zero-padded border), not signal; counted
  // in, it puts `lo` at 0 and the camera offset renders mid-ramp. Same rule as `percentile_spec`.
  const s: number[] = []
  for (let i = 0; i < v.length; i += stride) if (v[i] !== 0) s.push(v[i])
  if (s.length === 0) return { lo: 0, hi: 1, max: 1 }
  s.sort((a, b) => a - b)
  const at = (f: number) => s[Math.min(s.length - 1, Math.max(0, Math.floor(f * s.length)))]
  const lo = at(0.01)
  const pTop = at(clamp01(topPercent / 100))
  const smax = s[s.length - 1]
  const range = Math.max(smax - lo, 1)
  const wide = (pTop - lo) < 0.1 * range ? smax : pTop
  // `lo + 1` never divides by zero in the shader — fully flat data (all pixels equal, and both
  // the collapse guard and the percentile land AT lo) would otherwise yield hi == lo.
  const hi = Math.max(wide, lo + 1)
  return { lo, hi, max: Math.max(smax, hi) }
}

function clamp01(x: number): number {
  return Math.min(1, Math.max(0, x))
}

/**
 * View a slab response body as its declared dtype. `bpv=1` (`|u1` on disk) needs a `Uint8Array`;
 * `bpv=2` (`>u2` / `<u2`) needs `Uint16Array`. The distinction matters at both the correctness
 * (`new Uint16Array(buf)` throws on odd byte length — hit on `35uedD` where a level's `nX` is odd)
 * and the numerics level (a Uint16 view over uint8 bytes silently reads 2 pixels per value).
 *
 * bpv comes from the server's `X-Slab-Bpv` header / `meta.bytesPerVoxel`; anything else falls back
 * to Uint16 to keep the pre-uint8 code path identical for callers that haven't opted in.
 */
export function slabView(
  buf: ArrayBuffer, bpv: number,
): Uint16Array | Uint8Array {
  return bpv === 1 ? new Uint8Array(buf) : new Uint16Array(buf)
}

/**
 * Brightest voxel in the same strided subsample — no percentiles, so no sort, which is what makes it
 * cheap enough to run on EVERY timepoint instead of only the first.
 *
 * That distinction is the fix for a real complaint: the contrast slider's ceiling
 * came from the first timepoint loaded, so on a movie whose later frames are brighter the window could
 * not be opened far enough to see them — "you might want to push it up a bit, but you can't because
 * it's clipped". The AUTO window still comes from one timepoint (a window that chases each frame's own
 * distribution makes playback flicker — decision 5); it is only the RANGE that follows the data.
 */
export function slabMax(v: Uint16Array | Uint8Array, rowLength = 1, budget = 200_000): number {
  const stride = sampleStride(v.length, rowLength, budget)
  let mx = 0
  for (let i = 0; i < v.length; i += stride) if (v[i] > mx) mx = v[i]
  return mx
}

/**
 * Strided subsample of a slab as a typed array — same lattice as `slabMax` / `contrastFromSlab`,
 * kept for downstream binning (contrast slider's histogram behind the rail). Cheap: one linear
 * pass, no sort, no `push` — the output length is known from the stride.
 */
export function stridedSamples(
  v: Uint16Array | Uint8Array, rowLength = 1, budget = 200_000,
): Uint16Array | Uint8Array {
  const stride = sampleStride(v.length, rowLength, budget)
  const n = Math.ceil(v.length / stride)
  const out = v instanceof Uint16Array ? new Uint16Array(n) : new Uint8Array(n)
  let j = 0
  for (let i = 0; i < v.length && j < n; i += stride) out[j++] = v[i]
  return j === n ? out : out.subarray(0, j)
}

/** Headroom above the brightest voxel seen, so the window can always be opened PAST saturation — which
 *  is a legitimate thing to want (it dims the whole channel) and was impossible when the ceiling was
 *  exactly the maximum. */
export const CONTRAST_HEADROOM = 1.5

/**
 * Where a channel's contrast slider ends. The brightest voxel seen so far plus headroom, capped at what
 * the dtype can hold.
 *
 * Not simply the dtype maximum: a 16-bit slider on data that peaks at 545 puts the whole useful range
 * in the first 1% of its travel. Not simply the maximum either — see `CONTRAST_HEADROOM`. And it must
 * only ever GROW, which is the caller's job: a ceiling that shrinks re-scales the slider under a value
 * the user set.
 */
export function contrastCeiling(maxSeen: number, bytesPerVoxel = 2): number {
  const dtypeMax = bytesPerVoxel >= 2 ? 65535 : 255
  return Math.max(1, Math.min(dtypeMax, Math.round(maxSeen * CONTRAST_HEADROOM)))
}

/**
 * Step for a strided walk of ~`budget` samples, nudged until it is coprime with the row length.
 *
 * Shared by both samplers so they cannot disagree about which voxels they look at — a maximum taken on
 * a different lattice from the percentiles could come out BELOW `hi`, which would put the slider's
 * ceiling under its own handle.
 */
function sampleStride(length: number, rowLength: number, budget: number): number {
  let stride = Math.max(1, Math.floor(length / budget))
  const row = Math.max(1, Math.floor(rowLength))
  while (stride > 1 && gcd(stride, row) !== 1) stride++
  return stride
}

function gcd(a: number, b: number): number {
  while (b) { const t = a % b; a = b; b = t }
  return a
}
