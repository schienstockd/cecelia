// The WebGPU device, tile atlas and draw loop behind the 2D pan/zoom viewer — Phase C of
// `docs/todo/VIEWER_TILES_PLAN.md`. Companion to `utils/tileViewer.ts`, which owns the pure decisions
// (tile geometry, halo prefetch order, 2D-aware eviction); this owns the textures and the frame.
//
// SAME SHAPE AS `volumeRenderer.ts`. Both wrap a device, a uniform buffer, a LUT texture, one big data
// texture and one pipeline; both expose upload / touch / evict / draw. Kept close deliberately — the
// two are mode-switched at run time and one lives-alongside pattern is enough to reason about.
//
// ONE 3D ATLAS TEXTURE, not a `texture_2d_array` and not N `texture_2d` bindings. Same reason the
// volume renderer stacks channels into z: a single binding never needs re-plumbing when the visible
// tile set changes. Layer index for tile in slot s, channel c is `s * nC + c`, so
// `maxTextureDimension3D` bounds `slots × nC` — 2048 on the baseline WebGPU adapter (Chrome/Dawn on
// Linux Vulkan), 16384 on modern discrete GPUs. At nC=8 the baseline holds 256 slots, which is far
// more than the ~32 the pan/zoom cache needs even with a wide halo. Tile bytes on disk: 1024² × 2 =
// 2 MB, so 32 slots × 8 channels = 512 MB — under the 1.5 GB `SAFE_CACHE_BYTES` budget.
//
// SLOT CAPACITY IS BOUNDED THREE WAYS: by the byte budget, by `maxTextureDimension3D / nC`, and by a
// hard ceiling (128) so a very small nC does not spend its budget on a slot table nobody uses. The
// tightest of the three wins.
//
// THE MASK rides a second atlas, one `r32uint` layer per slot, parallel to the image atlas: the mask
// for the tile in slot s is layer s. Its residency is tracked per slot against a mask SOURCE id
// (`setLabelSource`), so switching or re-running a mask (a task preview) refetches only the mask
// bytes, never the image's channels. Allocated on the first mask upload — an image with no
// segmentation never pays for it.
//
// OVERLAYS. Population points and track tails are drawn in the same pass, after the tiles, from the
// same timepoint-ordered instance buffers the volume renderers take (`setOverlayPoints` /
// `setOverlaySegments` — identical signatures, so the viewer feeds either renderer the same way).
// They bind only the uniform buffer, so they draw before the atlas has finished allocating. On mode
// switch to 3D the viewer disposes this renderer and creates the volume one.

import { TILE_WGSL, TILE_POINTS_WGSL, TILE_SEGMENTS_WGSL, TILE_UNIFORM_BYTES, TILE_LAYOUT, TILE_PICK_BINDING } from './tileShader'
import { PICK_BUFFER_BYTES, packPickBuffer, emptyPickBuffer } from '../../utils/viewerLabels'
import { overlayPipelineDescriptor, writeInstances, POINT_VERTEX_LAYOUT, SEG_VERTEX_LAYOUT } from './overlayPasses'
import { compileShader } from './compileShader'
import { retireDestroyed } from './retireDestroyed'

/** f32 slot of every uniform lane, by name (`shaders/uniforms.json` → "tile"). */
const U = TILE_LAYOUT.at
import {
  MAX_CHANNELS, LUT_STOPS, lutTextureBytes, writeLens,
  type ViewerMeta, type ViewerChannel, type ViewerLens,
} from '../../utils/volumeViewer'
import { acquireGpuDevice, WebGpuUnavailable, WEBGPU_DEFAULT_DIM3D, type AdapterReport } from '../../utils/webgpuProbe'
import { pickSrgbCanvasFormats } from './canvasFormat'
import type { LabelTable } from '../../utils/maskPopTable'
import { createLabelColourTexture } from './labelColourTexture'
import { renderToPixels } from './frameReadback'
export { WebGpuUnavailable, type AdapterReport }
import { tileKeyStr, tileFetchRect, tileSlotShape, sameMaskLayer, type TileKey } from '../../utils/tileViewer'

/** Bytes per voxel the atlas is currently allocated for. Set on `setImage` from the store's dtype
 *  (`meta.bytesPerVoxel`): 1 for `|u1` sources (Manual IBEX .ims), 2 for `|u2` sources. Feeds both
 *  the budget math (`computeCapacity`) and the `writeTexture` layout (`bytesPerRow = w * BPV`) —
 *  a hardcoded 2 sent uint8 tiles with `bytesPerRow = 2w` against a `w*1` buffer, producing
 *  "required size 1786401 exceeds linear data size 893691" (2× over, the exact ratio) — the error
 *  observed on `SispLk`/`35uedD` 2026-08-27.
 *  Fallback default is `2` so a caller that hasn't threaded `bytesPerVoxel` through gets the old
 *  behaviour. */
const DEFAULT_BPV = 2
/** Hard ceiling on slot count, independent of budget and adapter limits. The visible+halo tile set at
 *  1080p on the deepest useful zoom is ≤ 16 tiles per level, so 128 slots covers cross-level residency
 *  during a zoom swap without wasting an atlas the size of the working set. */
const MAX_SLOTS = 128

/** One resident tile — used by the eviction ranker (which sorts by Chebyshev distance from the
 *  viewport centre plus recency, see `tileEvictions`). */
export interface TileEntry {
  key: string
  t: number
  z: number
  level: number
  tx: number
  ty: number
  /** Monotonically increasing per touch; higher = more recently used. */
  lastUsed: number
  /** Which atlas slot this tile occupies. Stable for the lifetime of the entry. */
  slot: number
}

/** One tile to draw this frame — the caller resolves keys to slots via `getSlot` first. */
export interface TileDraw {
  slot: number
  /** Top-left corner of the tile in image µm. */
  worldX: number
  worldY: number
  /** Width/height of the tile in image µm. */
  worldW: number
  worldH: number
  /** Pixels ACTUALLY written into the slot's layer at this level. An edge tile is smaller than the
   *  chunk; the fragment shader clamps its read to this. */
  sampledX: number
  sampledY: number
}

export interface TileRenderer {
  readonly adapter: AdapterReport
  /**
   * Allocate the atlas for one image at one pyramid level. `budgetBytes` bounds the slot count
   * together with the adapter's `maxTextureDimension3D`; `chunkX`/`chunkY` are the level's own chunk
   * shape, `nC` its channel count. Called on setImage AND on every level swap; the atlas is only
   * reallocated when the slot shape (largest chunk over all levels — `tileSlotShape`), channel
   * count or dtype changes. The texture is allocated asynchronously; `uploadTile` waits for it.
   *
   * `sourceId` names the STORE the tiles will come from — `<imageUid>/<valueName>` is the current
   * convention. Two stores of identical shape (a drift-corrected version and its smoothed sibling
   * are the case) key their tiles by the same `(t, z, level, tx, ty)`, so without a source distinct
   * from geometry a version switch keeps the OLD tiles resident and every fetch key-collides into a
   * cache HIT that returns pixels from the previous store. When it changes we drop the tile map but
   * keep the atlas texture (progressive refinement across level swaps still works, and the atlas
   * allocation is the expensive half — dropping it caused visible black flashes on 2026-08-26).
   */
  setImage(meta: ViewerMeta, level: number, budgetBytes: number,
           chunkX: number, chunkY: number, nC: number, sourceId: string): void
  /**
   * Upload one tile's channels (each a raw little-endian slab of exactly `w*h*bpv` bytes where
   * `(w, h)` are the tile's sampled dims, given by `tileFetchRect` on the level), indexed by channel;
   * an absent entry is a channel not fetched (hidden). Onto a RESIDENT tile it adds those channels
   * in place. Returns the slot, or `-1` if the atlas was destroyed under the fetch.
   *
   * If the atlas is full, evicts the tile ranked farthest from the current viewport by
   * `tileEvictions` — the RANKER is external, so this only enforces "reuse an entry named in `evict`
   * before allocating a new slot". Never evicts a tile named in `keep`.
   *
   * `sourceId` is the `setImage` source the bytes were FETCHED for; a tile whose store has since been
   * swapped is refused (`-1`) rather than installed under the new store's key.
   */
  uploadTile(key: TileKey, channelBytes: readonly (ArrayBuffer | undefined)[],
             keep: ReadonlySet<string>, evict: readonly string[],
             sourceId?: string): Promise<number>
  hasTile(key: TileKey): boolean
  /** The channels of `want` this tile does not hold — all of them when it is not resident. */
  missingChannels(key: TileKey, want: readonly number[]): number[]
  getSlot(key: TileKey): number
  /** Touch — bump this tile in the LRU order without a re-upload. */
  touchTile(key: TileKey): void
  /** Drop this tile from the cache and free its slot. Nothing draws it after. */
  evictTile(key: TileKey): void
  /**
   * Which mask the frame shows: an id naming the mask STORE (`''` = none). A slot whose mask layer was
   * uploaded under another id is stale — `needsLabel` reports it and `draw` skips its mask — so a
   * change of mask needs no eviction, just a refetch of the mask bytes.
   */
  setLabelSource(sourceId: string): void
  /** Opacity 0 switches the mask off; contour 0 draws it filled. Same contract as the volume renderer. */
  setLabelStyle(opacity: number, contourPx: number): void
  /** Colour the mask from a per-id table (`utils/maskPopTable.ts`), or `null` for the per-id palette.
   *  The same object again is a no-op, so it can be called every frame. */
  setLabelTable(table: LabelTable | null): void
  /** Outline a set of label ids on the mask, `focusId` distinctly — the volume renderer's `setPickSet`,
   *  same buffer and contract. Empty labels with no focus, or `contourPx` 0, turns it off. */
  setPickSet(labels: readonly number[], focusId?: number, contourPx?: number): void
  /** True when the tile is resident but its mask layer does not hold the current mask source. */
  needsLabel(key: TileKey): boolean
  /**
   * Upload one tile's mask (`w*h` u32 ids, `(w, h)` as for `uploadTile`) into the mask layer of the
   * tile's slot, tagged `sourceId`. False when the tile is no longer resident (evicted during the
   * fetch) or the mask atlas could not be allocated.
   */
  uploadLabel(key: TileKey, ids: ArrayBuffer, sourceId: string): Promise<boolean>
  /** Every resident tile plus the entry used by `tileEvictions` — `lastUsed` is monotonic per touch,
   *  higher = fresher. */
  residentTiles(): TileEntry[]
  /** How many slots the atlas holds — the eviction ranker capacity. */
  readonly slotCapacity: () => number
  /** Level the atlas was allocated for. `-1` before `setImage`. */
  readonly loadedLevel: () => number
  /** Set the camera. Pan in µm across screen axes, dist in µm (same convention as the volume renderer's
   *  `OrbitCamera` — no orbit angles here since 2D is always face-on). */
  /** `roll` — the screen-plane turn, radians, + = clockwise (`OrbitCamera.roll`). */
  setCamera(panX: number, panY: number, dist: number, roll?: number): void
  setChannels(channels: ViewerChannel[]): void
  /** The channel lens, or `null` for none (`ViewerLens`). Takes effect on the next draw. */
  setLens(lens: ViewerLens | null): void
  /** Match the drawing buffer to the element's CSS size. Returns true when the size changed. */
  resize(): boolean
  /** Replace the population point instances (`POINT_STRIDE` floats each, ordered by timepoint). Once
   *  per (image, populations), never per frame — same contract as the volume renderers. */
  setOverlayPoints(data: Float32Array): void
  /** Which slice of the point buffer to draw, marker size + border in px, and the planes shown
   *  (negative `planeLo` = no plane filter). */
  setOverlayDraw(first: number, count: number, sizePx: number,
                 planeLo: number, planeHi?: number, borderPx?: number): void
  /** Replace the track-tail segment instances (`SEG_STRIDE` floats each). */
  setOverlaySegments(data: Float32Array): void
  /** Which slice of the segment buffer to draw, its width in px, and its own plane window. */
  setOverlaySegmentDraw(first: number, count: number, widthPx: number,
                        planeLo: number, planeHi?: number): void
  /** Static line ranges of the same segment buffer — skeletons (`appendSkeletonLines`), drawn after
   *  the tail with its width and plane window, unfaded (their end timepoint is negative). */
  setOverlayLineDraw(ranges: readonly (readonly [number, number])[]): void
  /** The tail fade (`tailAlpha`, `shaders/overlay_quads.wgsl`): `head` = the newest end timepoint
   *  drawn (`tailHead`), `length` = the tail in frames. The hop ending at `head` draws solid. */
  setTailFade(head: number, length: number): void
  /** µm per overlay size unit — the image's pixel size, so `setOverlayDraw`'s size and
   *  `setOverlaySegmentDraw`'s width are IMAGE pixels and scale with zoom (`overlayPx`,
   *  `shaders/overlay_quads.wgsl`). 0 (the default) = they are screen px, as a movie draws them. */
  setOverlaySizeUnit(umPerSize: number): void
  /** Draw the given tiles as one instanced call over the finished atlas, then the overlays. Tiles
   *  that name a slot the atlas does not currently hold are silently skipped. */
  draw(tiles: TileDraw[]): void
  /** The same frame as `draw(tiles)`, read off the GPU at the canvas's size — see
   *  `VolumeRenderer.readFrame`. Does not touch the canvas. */
  readFrame(tiles: TileDraw[]): Promise<ImageData | null>
  /** Rejects with the reason if the device is lost. */
  readonly lost: Promise<GPUDeviceLostInfo>
  destroy(): void
}

export async function createTileRenderer(
  canvas: HTMLCanvasElement,
  onError?: (message: string) => void,
): Promise<TileRenderer> {
  const { device, report } = await acquireGpuDevice()
  // Same setup discipline as the volume renderer: validate the whole build in one scope so a broken
  // layout comes back as a caught error rather than a black canvas three steps later.
  device.pushErrorScope('validation')
  const ctx = canvas.getContext('webgpu')
  if (!ctx) throw new WebGpuUnavailable('Canvas gave no WebGPU context')
  // sRGB canvas policy — see `./canvasFormat.ts`. Pipeline targets + the color-attachment view
  // use the sRGB variant so gamma-encoding happens at write time, matching the offline movie
  // renderer's `_linear_to_srgb`.
  const { base: canvasFormat, viewFormat: format } = pickSrgbCanvasFormats()
  ctx.configure({ device, format: canvasFormat, viewFormats: [format], alphaMode: 'opaque' })

  const module = await compileShader(device, TILE_WGSL, 'Tile shader')

  const bindGroupLayout = device.createBindGroupLayout({
    entries: [
      { binding: 0, visibility: GPUShaderStage.VERTEX | GPUShaderStage.FRAGMENT,
        buffer: { type: 'uniform', minBindingSize: TILE_UNIFORM_BYTES } },
      { binding: 1, visibility: GPUShaderStage.FRAGMENT,
        texture: { sampleType: 'uint', viewDimension: '3d' } },
      { binding: 2, visibility: GPUShaderStage.FRAGMENT,
        texture: { sampleType: 'float', viewDimension: '2d' } },
      { binding: 3, visibility: GPUShaderStage.FRAGMENT,
        texture: { sampleType: 'uint', viewDimension: '3d' } },
      { binding: 4, visibility: GPUShaderStage.FRAGMENT,
        texture: { sampleType: 'float', viewDimension: '2d' } },
      // binding 5 = TILE_PICK_BINDING; literal so the webgpuBindings static check can scan it.
      { binding: 5, visibility: GPUShaderStage.FRAGMENT,
        buffer: { type: 'read-only-storage', minBindingSize: PICK_BUFFER_BYTES } },
    ],
  })

  // Instance stride: worldXY (2), worldWH (2), sampledPx (2), slotIdx (1), labOn (1) → 8 floats,
  // packed. Kept as one buffer with several attribute offsets rather than several buffers, because a
  // single upload per frame is one thing to reason about — the buffer is written per draw, not per tile.
  const INSTANCE_FLOATS = 8
  const INSTANCE_STRIDE = INSTANCE_FLOATS * 4

  const pipeline = device.createRenderPipeline({
    layout: device.createPipelineLayout({ bindGroupLayouts: [bindGroupLayout] }),
    vertex: {
      module, entryPoint: 'vs',
      buffers: [{
        arrayStride: INSTANCE_STRIDE,
        stepMode: 'instance',
        attributes: [
          { shaderLocation: 0, offset: 0,  format: 'float32x2' },   // worldXY
          { shaderLocation: 1, offset: 8,  format: 'float32x2' },   // worldWH
          { shaderLocation: 2, offset: 16, format: 'float32x2' },   // sampledPx
          { shaderLocation: 3, offset: 24, format: 'float32' },     // slotIdx
          { shaderLocation: 4, offset: 28, format: 'float32' },     // labOn
        ],
      }],
    },
    fragment: { module, entryPoint: 'fs', targets: [{ format }] },
    primitive: { topology: 'triangle-list' },
  })

  // Overlay passes bind ONLY the uniform buffer — their own layout rather than the tile one, whose
  // atlas binding does not exist until the async allocation lands. Same uniform buffer, so the same
  // camera: a marker cannot drift off the cell the tile pass drew.
  const overlayLayout = device.createBindGroupLayout({
    entries: [
      { binding: 0, visibility: GPUShaderStage.VERTEX | GPUShaderStage.FRAGMENT,
        buffer: { type: 'uniform', minBindingSize: TILE_UNIFORM_BYTES } },
    ],
  })
  const overlayPipelineLayout = device.createPipelineLayout({ bindGroupLayouts: [overlayLayout] })
  const pointsPipeline = device.createRenderPipeline(overlayPipelineDescriptor(
    await compileShader(device, TILE_POINTS_WGSL, 'Tile points shader'), overlayPipelineLayout, format,
    POINT_VERTEX_LAYOUT))
  const segPipeline = device.createRenderPipeline(overlayPipelineDescriptor(
    await compileShader(device, TILE_SEGMENTS_WGSL, 'Tile segments shader'), overlayPipelineLayout, format,
    SEG_VERTEX_LAYOUT))

  const uniforms = device.createBuffer({
    size: TILE_UNIFORM_BYTES, usage: GPUBufferUsage.UNIFORM | GPUBufferUsage.COPY_DST,
  })
  const overlayBindGroup = device.createBindGroup({
    layout: overlayLayout, entries: [{ binding: 0, resource: { buffer: uniforms } }],
  })
  const lutTex = device.createTexture({
    size: [LUT_STOPS, MAX_CHANNELS], format: 'rgba8unorm',
    usage: GPUTextureUsage.TEXTURE_BINDING | GPUTextureUsage.COPY_DST,
  })
  // The label colours — the per-id palette, or a population table (`setLabelTable`).
  let pal = createLabelColourTexture(device, null)
  let palTable: LabelTable | null = null
  // Pick highlight — always bound, all-zero until `setPickSet` (the shader's `labPickContourPx()` is then
  // 0 and the outline branch short-circuits). Same discipline as the volume renderer.
  const pickBuffer = device.createBuffer({
    size: PICK_BUFFER_BYTES, usage: GPUBufferUsage.STORAGE | GPUBufferUsage.COPY_DST,
  })
  device.queue.writeBuffer(pickBuffer, 0, emptyPickBuffer())
  // Bound until the first mask upload allocates the mask atlas — a bind group must be complete.
  const noLabels = device.createTexture({
    size: [1, 1, 1], dimension: '3d', format: 'r32uint',
    usage: GPUTextureUsage.TEXTURE_BINDING,
  })

  const setupError = await device.popErrorScope()
  if (setupError) throw new Error('Tile GPU setup: ' + setupError.message)
  let reported = false
  let destroyed = false
  device.onuncapturederror = e => {
    if (reported || destroyed) return
    reported = true
    onError?.(e.error.message)
  }
  let dead = false
  void device.lost.then(() => { dead = true })
  const usable = () => !destroyed && !dead

  const u = new Float32Array(TILE_UNIFORM_BYTES / 4)

  /** Atlas state. The atlas is a 3D texture whose ONE dimension that ever changes is `capacity * nC`
   *  along z — chunks are the same size at every level (the store's import chunk), so a `setImage` for a
   *  new level does NOT need to reallocate the atlas. That is the whole shape of progressive
   *  refinement: the old level's tiles stay resident under the new level's, the eviction ranker
   *  drops coarse tiles when zoomed in, and the frame is never blank across a zoom threshold. */
  let atlas: GPUTexture | null = null
  let bindGroup: GPUBindGroup | null = null
  let atlasChunkX = 0
  let atlasChunkY = 0
  let atlasNC = 0
  let atlasBPV = DEFAULT_BPV      // set from `m.bytesPerVoxel` on setImage
  let atlasSourceId = ''          // which STORE the resident tiles decoded from (see setImage docs)
  let capacity = 0
  let currentLevel = -1
  let metaRef: ViewerMeta | null = null
  /** In-flight `allocateAtlas` (setImage is sync, the allocation is not). `uploadTile` awaits it,
   *  so a tile fetched during the allocation still lands. `allocGen` lets a newer `setImage`
   *  discard an older allocation instead of installing it. */
  let pendingAlloc: Promise<void> | null = null
  let allocGen = 0
  /** The mask atlas (`capacity` layers of the image atlas's slot shape) and, per slot, the mask
   *  source its layer was uploaded under — `''` when the layer holds nothing current. */
  let labAtlas: GPUTexture | null = null
  let labAllocFailed = false
  let labelSrcBySlot: string[] = []
  let labelSource = ''
  /** Per slot, the channels whose layer holds the CURRENT tenant's bytes. A tile is uploaded with
   *  only the channels the viewer shows (60 hidden channels of a PhenoCycler slide are 98% of the
   *  bytes), so a channel switched on later is fetched for the resident tiles alone. */
  let chansBySlot: Set<number>[] = []
  /** Per slot, the channel layers holding ANY bytes — current tenant's or a previous one's. A new
   *  texture is all zeros; a recycled slot's unfetched layers are re-zeroed (`zeroLayers`) so a
   *  channel switched on draws black until its bytes land, never the previous tile's pixels. */
  let dirtyBySlot: Set<number>[] = []
  /** One zeroed slot layer, sized to the atlas — the source for `zeroLayers`. */
  let zeroLayer: ArrayBuffer | null = null
  /** Bumped whenever the tile map is emptied — the atlas dropped, or the store swapped under a kept
   *  atlas. An `uploadTile` that wakes to a newer value must not register its tile: its bytes went to
   *  a destroyed texture or describe the old store, and once registered `hasTile` says "cached" and
   *  the pump never refetches it. Separate from `allocGen`, which a store swap must NOT bump — that
   *  would discard a pending allocation the new store still needs. */
  let tileGen = 0

  /** keyStr → { entry (slot, lru...) }. Ordering is on `lastUsed` so `residentTiles()` can hand a
   *  ranker-ready list. */
  const tiles = new Map<string, TileEntry>()
  /** Free slots not currently held by a tile. Filled by `setImage` and by evictions. */
  const freeSlots: number[] = []
  let touchCounter = 0

  /** Instance buffer — grown, never shrunk. One buffer for the whole frame. */
  let instBuf: GPUBuffer | null = null
  let instCap = 0

  /** Overlay instances — grown, never shrunk; written once per (image, populations). */
  let pointBuf: GPUBuffer | null = null
  let pointCap = 0
  let pointFirst = 0
  let pointCount = 0
  let segBuf: GPUBuffer | null = null
  let segCap = 0
  let segFirst = 0
  let segCount = 0
  let lineRanges: readonly (readonly [number, number])[] = []


  function rebuildBindGroup() {
    if (!atlas) { bindGroup = null; return }
    bindGroup = device.createBindGroup({
      layout: bindGroupLayout,
      entries: [
        { binding: 0, resource: { buffer: uniforms } },
        { binding: 1, resource: atlas.createView() },
        { binding: 2, resource: lutTex.createView() },
        { binding: 3, resource: (labAtlas ?? noLabels).createView() },
        { binding: 4, resource: pal.texture.createView() },
        { binding: TILE_PICK_BINDING, resource: { buffer: pickBuffer } },
      ],
    })
  }

  /** The mask atlas, allocated on first use at the image atlas's geometry. One attempt: a mask that
   *  does not fit leaves the image drawing without it rather than shrinking the image atlas. */
  async function ensureLabAtlas(): Promise<boolean> {
    if (labAtlas) return true
    if (labAllocFailed || !atlas || !usable()) return false
    device.pushErrorScope('out-of-memory')
    const tex = device.createTexture({
      size: [atlasChunkX, atlasChunkY, capacity], dimension: '3d', format: 'r32uint',
      usage: GPUTextureUsage.TEXTURE_BINDING | GPUTextureUsage.COPY_DST,
    })
    const err = await device.popErrorScope()
    if (err !== null || !usable() || !atlas || labAtlas) {
      tex.destroy()
      if (err !== null) { labAllocFailed = true; onError?.('Tile mask atlas: ' + err.message) }
      return !!labAtlas
    }
    labAtlas = tex
    rebuildBindGroup()
    return true
  }

  function pushUniforms() { if (usable()) device.queue.writeBuffer(uniforms, 0, u) }

  function setChannelsImpl(channels: ViewerChannel[]) {
    if (!usable()) return
    device.queue.writeTexture(
      { texture: lutTex }, lutTextureBytes(channels),
      { bytesPerRow: LUT_STOPS * 4, rowsPerImage: MAX_CHANNELS },
      [LUT_STOPS, MAX_CHANNELS],
    )
    for (let c = 0; c < MAX_CHANNELS; c++) {
      const ch = channels[c]
      const o = c * 4
      u[U.ch.lo + o] = ch ? ch.lo : 0
      u[U.ch.hi + o] = ch ? ch.hi : 1
      u[U.ch.visible + o] = ch && ch.visible ? 1 : 0
      u[U.ch.lens + o] = ch && ch.lens ? 1 : 0
    }
  }

  function dropAtlas() {
    allocGen++                    // a pending allocation is for the geometry being dropped
    tileGen++                     // and an upload in flight is for the atlas being dropped
    if (!dead) atlas?.destroy()
    atlas = null
    if (!dead) labAtlas?.destroy()
    labAtlas = null
    labAllocFailed = false
    labelSrcBySlot = []
    chansBySlot = []
    dirtyBySlot = []        // the next texture is a fresh, zeroed one
    zeroLayer = null
    bindGroup = null
    tiles.clear()
    freeSlots.length = 0
    atlasChunkX = 0
    atlasChunkY = 0
    atlasNC = 0
    atlasBPV = DEFAULT_BPV
    atlasSourceId = ''
    capacity = 0
    currentLevel = -1
  }

  /**
   * Allocate and install the atlas for the geometry `setImage` just recorded. Same discipline as
   * the brick atlas (`brickVolumeRenderer.ts` → `allocateAtlas`):
   *  - Dawn frees a destroyed texture's memory only once the queue has moved past it, so after a
   *    drop, release it (`retireDestroyed`) before allocating — otherwise old + new (up to
   *    `maxBufferSize` each) must fit at once.
   *  - The OOM scope is AWAITED and the texture installed only if it allocated; an OOM halves the
   *    slot count and retries (VRAM other tenants hold is invisible to WebGPU). Only a 1-slot
   *    failure reaches `onError`.
   */
  async function allocateAtlas(gen: number, waitForFree: boolean, fmt: GPUTextureFormat, cap: number) {
    if (waitForFree) await retireDestroyed(device)
    let lastErr = ''
    for (let c = cap; c >= 1; c = Math.floor(c / 2)) {
      if (gen !== allocGen || !usable()) return
      device.pushErrorScope('out-of-memory')
      const tex = device.createTexture({
        size: [atlasChunkX, atlasChunkY, c * atlasNC], dimension: '3d', format: fmt,
        usage: GPUTextureUsage.TEXTURE_BINDING | GPUTextureUsage.COPY_DST,
      })
      const err = await device.popErrorScope()
      if (gen !== allocGen || !usable()) { if (!dead) tex.destroy(); return }
      if (err === null) {
        if (c < cap) console.warn(`Tile atlas: ${cap} slots did not fit in VRAM; using ${c}`)
        atlas = tex
        capacity = c
        // Fill the free list top-down so the first tiles land at slot 0 — makes a debug read of the
        // atlas start with the visible viewport rather than with holes.
        for (let sl = c - 1; sl >= 0; sl--) freeSlots.push(sl)
        rebuildBindGroup()
        return
      }
      lastErr = err.message
      tex.destroy()
      await retireDestroyed(device)   // let the failed attempt's memory go too
    }
    onError?.('Tile atlas: ' + lastErr)
  }

  function computeCapacity(budgetBytes: number, chunkX: number, chunkY: number, nC: number, bpv: number): number {
    if (!(chunkX > 0 && chunkY > 0 && nC > 0)) return 0
    // Every candidate cap. The tightest wins; each is measured against a real error, not tuned.
    const perSlot = chunkX * chunkY * nC * bpv
    const fromBudget = Math.max(1, Math.floor(budgetBytes / Math.max(perSlot, 1)))
    const dim3D = report.maxTextureDimension3D ?? WEBGPU_DEFAULT_DIM3D
    const fromAdapter = Math.max(1, Math.floor(dim3D / nC))
    // `maxBufferSize` bites even for TEXTURES on Dawn: a 3D texture's staging buffer must fit under it,
    // and the atlas is one big buffer's worth. The first f8gzA2 mount tripped this exact validation
    // ("Buffer size (1468006400) exceeds the max buffer size limit (268435456)"). Fixed by raising the
    // device's limit to the adapter's max in `acquireGpuDevice`; the cap here is the belt to its braces
    // so a card that genuinely cannot go higher lands at a smaller slot count instead of a broken atlas.
    const fromBuffer = Math.max(1, Math.floor(report.maxBufferSize / Math.max(perSlot, 1)))
    return Math.min(MAX_SLOTS, fromBudget, fromAdapter, fromBuffer)
  }

  // One frame's uniforms + instance rows, then its pass body — shared by `draw` (the canvas) and
  // `readFrame` (an offscreen copy), so a saved frame cannot drift from the one on screen. Returns
  // the tile count to draw.
  const prepareFrame = (tilesToDraw: TileDraw[]): number => {
    const w = canvas.width, h = canvas.height
    u[U.cam.aspect] = w > 0 ? w / Math.max(h, 1) : 1
    u[U.vp.canvasW] = w; u[U.vp.canvasH] = h
    pushUniforms()
    // Instance data — one row per tile draw. Zero tiles is a legitimate frame (mount before the
    // first fetch lands) and clears to the pass's colour rather than reading undefined bytes.
    // No atlas yet (allocation in flight) → no tiles, but the overlays still draw.
    const n = bindGroup && atlas ? tilesToDraw.length : 0
    if (n > 0) {
      const need = n * INSTANCE_STRIDE
      if (!instBuf || need > instCap) {
        instBuf?.destroy()
        instCap = need
        instBuf = device.createBuffer({
          size: instCap, usage: GPUBufferUsage.VERTEX | GPUBufferUsage.COPY_DST,
        })
      }
      const data = new Float32Array(n * INSTANCE_FLOATS)
      for (let i = 0; i < n; i++) {
        const t = tilesToDraw[i]
        const o = i * INSTANCE_FLOATS
        data[o]     = t.worldX
        data[o + 1] = t.worldY
        data[o + 2] = t.worldW
        data[o + 3] = t.worldH
        data[o + 4] = t.sampledX
        data[o + 5] = t.sampledY
        data[o + 6] = t.slot
        // a refresh of the same mask keeps drawing the slot's previous bytes until the new ones land
        data[o + 7] = sameMaskLayer(labelSrcBySlot[t.slot] ?? '', labelSource) ? 1 : 0
      }
      device.queue.writeBuffer(instBuf, 0, data)
    }
    return n
  }
  const encodeFrame = (pass: GPURenderPassEncoder, n: number) => {
    if (n > 0 && instBuf && bindGroup) {
      pass.setPipeline(pipeline)
      pass.setBindGroup(0, bindGroup)
      pass.setVertexBuffer(0, instBuf)
      pass.draw(6, n)
    }
    // Overlays blend over the finished tiles. Tails first, then points: a marker sits ON TOP of the
    // path that leads to it.
    if (segBuf && (segCount > 0 || lineRanges.length)) {
      pass.setPipeline(segPipeline)
      pass.setBindGroup(0, overlayBindGroup)
      pass.setVertexBuffer(0, segBuf)
      if (segCount > 0) pass.draw(6, segCount, 0, segFirst)
      for (const [f, c] of lineRanges) if (c > 0) pass.draw(6, c, 0, f)
    }
    if (pointBuf && pointCount > 0) {
      pass.setPipeline(pointsPipeline)
      pass.setBindGroup(0, overlayBindGroup)
      pass.setVertexBuffer(0, pointBuf)
      pass.draw(6, pointCount, 0, pointFirst)
    }
  }

  /** Write the given channels of a tile into `slot` — `channelBytes[c]` absent = not fetched.
   *  `fresh`: the slot just changed tenant, so every layer it does not get now is zeroed if dirty. */
  function writeChannels(slot: number, channelBytes: readonly (ArrayBuffer | undefined)[],
                         w: number, h: number, fresh: boolean): boolean {
    const have = fresh ? new Set<number>() : (chansBySlot[slot] ?? new Set<number>())
    const dirty = dirtyBySlot[slot] ?? new Set<number>()
    // Each channel goes to `slot * nC + c` in the atlas. `writeTexture` returns once the bytes are
    // STAGED — the caller can then read `hasTile` synchronously.
    for (let c = 0; c < atlasNC; c++) {
      if (!usable() || !atlas) return false
      const b = channelBytes[c]
      if (b) {
        device.queue.writeTexture(
          { texture: atlas, origin: [0, 0, slot * atlasNC + c] }, b,
          { bytesPerRow: w * atlasBPV, rowsPerImage: h }, [w, h, 1],
        )
        have.add(c); dirty.add(c)
      } else if (fresh && dirty.has(c)) {
        zeroLayer ??= new ArrayBuffer(atlasChunkX * atlasChunkY * atlasBPV)
        device.queue.writeTexture(
          { texture: atlas, origin: [0, 0, slot * atlasNC + c] }, zeroLayer,
          { bytesPerRow: atlasChunkX * atlasBPV, rowsPerImage: atlasChunkY }, [atlasChunkX, atlasChunkY, 1],
        )
        dirty.delete(c)
      }
    }
    chansBySlot[slot] = have
    dirtyBySlot[slot] = dirty
    return true
  }

  return {
    adapter: report,
    lost: device.lost,

    setImage(m, level, budgetBytes, chunkX, chunkY, nC, sourceId) {
      metaRef = m
      const nch = Math.min(nC, MAX_CHANNELS)
      // Progressive refinement: the atlas is valid for ANY level — slots are sized for the largest
      // chunk at any level (`tileSlotShape`), so a pyramid's clipped coarse levels fit too — and a
      // level swap reuses it. Old-level tiles stay resident, get drawn UNDER the new-level ones as
      // they stream in (drawTiles sorts coarsest-first), and the eviction ranker drops the coarse
      // tiles under memory pressure. Reallocating on a level swap is what caused the "black tiles
      // between levels" (2026-08-26). A pending allocation of the same shape counts as reusable —
      // a wheel burst must not restart it every notch.
      const [slotX, slotY] = tileSlotShape(m, chunkX, chunkY)
      const reuse = (atlas !== null || pendingAlloc !== null)
        && atlasChunkX === slotX
        && atlasChunkY === slotY
        && atlasNC === nch
      // Store identity change (a version swap on the same image, most often): the atlas geometry
      // still fits, but every resident tile decoded from the OLD store and its `(t, z, level, tx, ty)`
      // key collides with every fetch from the new one. Drop the map and refill freeSlots so a
      // fresh fetch of the same coord uploads new pixels; keep the atlas texture so no black flash.
      const sourceChanged = reuse && atlasSourceId !== sourceId
      if (sourceChanged) {
        tileGen++
        tiles.clear()
        labelSrcBySlot = []
        chansBySlot = []      // `dirtyBySlot` stays: the kept texture still holds the old bytes
        freeSlots.length = 0
        for (let i = 0; i < capacity; i++) freeSlots.push(i)
      }
      atlasSourceId = sourceId
      currentLevel = level
      // Publish the geometry the shader reads — always, whether we reuse or reallocate.
      const [ex, ey] = [m.nX * (m.voxelUm[0] || 1), m.nY * (m.voxelUm[1] || 1)]
      u[U.ext.x] = ex; u[U.ext.y] = ey; u[U.ext.unused1] = 0
      u[U.slot.channelsPerSlot] = nch; u[U.slot.unused0] = 0; u[U.slot.unused1] = 0; u[U.slot.unused2] = 0
      u[U.vp.nch] = nch
      const bpv = m.bytesPerVoxel === 1 ? 1 : 2
      if (reuse && atlasBPV === bpv) return
      // Different shape or dtype → fresh atlas.
      const hadAtlas = atlas !== null
      dropAtlas()
      atlasBPV = bpv
      const cap = computeCapacity(budgetBytes, slotX, slotY, nch, bpv)
      if (cap <= 0) return
      if (!usable()) return
      // The geometry is decided now (the reuse check above reads it); the texture lands async.
      atlasChunkX = slotX
      atlasChunkY = slotY
      atlasNC = nch
      // `dropAtlas` cleared it — without this the NEXT level swap read as a store change and wiped
      // every tile.
      atlasSourceId = sourceId
      currentLevel = level
      setChannelsImpl(m.channels)
      // Texture format keys on the store's dtype: 8-bit Imaris exports (Manual IBEX) come out `|u1`
      // in zarr, 16-bit `|u2`. The shader binds `texture_3d<u32>` either way and reads `.r` as a
      // u32, so no shader change — only the storage width differs. Contrast/LUT already keys the
      // dtype-max on `bytesPerVoxel` (`contrastCeiling` in `utils/volumeViewer.ts`).
      const fmt: GPUTextureFormat = m.bytesPerVoxel === 1 ? 'r8uint' : 'r16uint'
      const gen = ++allocGen
      const p = allocateAtlas(gen, hadAtlas, fmt, cap)
      pendingAlloc = p
      void p.finally(() => { if (pendingAlloc === p) pendingAlloc = null })
    },

    async uploadTile(key, channelBytes, keep, evict, sourceId) {
      const gen = tileGen
      const stale = () => gen !== tileGen || (sourceId !== undefined && sourceId !== atlasSourceId)
      if (stale()) return -1                      // fetched for a store that has since been swapped
      if (pendingAlloc) await pendingAlloc
      // A `setImage` during the wait may have dropped the atlas this upload was waiting for.
      if (!usable() || !atlas || stale()) return -1
      const kStr = tileKeyStr(key)
      // A resident tile keeps its slot: the upload adds the channels it brings (one switched on since
      // the tile landed) and refreshes the LRU position. A tile the pump re-fetched (level moved back
      // after a swap, for example) does not need a second slot.
      const existing = tiles.get(kStr)
      if (existing) {
        existing.lastUsed = ++touchCounter
        if (channelBytes.some(b => b)) {
          const lvlE = metaRef?.levels?.find(v => v.level === key.level)
          if (!lvlE) return -1
          const r = tileFetchRect(key.tx, key.ty, lvlE)
          const we = r.xTo - r.x + 1, he = r.yTo - r.y + 1
          if (we <= 0 || he <= 0 || we > atlasChunkX || he > atlasChunkY) return -1
          if (!writeChannels(existing.slot, channelBytes, we, he, false)) return -1
        }
        return existing.slot
      }
      // Slot: prefer a free one, else recycle from the eviction list (ranker-supplied, ordered
      // farthest-first), else give up.
      let slot = freeSlots.pop() ?? -1
      if (slot < 0) {
        for (const dropKey of evict) {
          if (keep.has(dropKey)) continue
          const t = tiles.get(dropKey)
          if (!t) continue
          slot = t.slot
          tiles.delete(dropKey)
          break
        }
      }
      if (slot < 0) return -1                     // atlas full and nothing droppable — caller retries
      labelSrcBySlot[slot] = ''                   // the slot's mask layer belonged to its last tenant

      // Use `key.level` — NOT `currentLevel`. The tile's bytes were fetched at its own level, and the
      // rect that describes them must match. `currentLevel` may have moved on since this fetch started
      // (a wheel notch during a slow fetch); a tile whose (tx, ty) is valid at key.level can be past
      // the smaller level's extent, and `tileFetchRect` then returns `xTo < x`, giving a negative
      // `rowsPerImage` — the "Value is outside the 'unsigned long' value range" writeTexture failure
      // observed (2026-08-26). The atlas is level-agnostic (same chunk shape at every level), so
      // uploading a coarser-level tile into it is correct.
      const lvl = metaRef?.levels?.find(v => v.level === key.level)
      if (!lvl) return -1
      const rect = tileFetchRect(key.tx, key.ty, lvl)
      const w = rect.xTo - rect.x + 1
      const h = rect.yTo - rect.y + 1
      if (w <= 0 || h <= 0) return -1
      // Slots cover every level's chunk, but a tile in flight from before an IMAGE switch (to one
      // with a smaller slot shape) can arrive with dims LARGER than the atlas can hold, and
      // `writeTexture` then throws "Texture copy range touches outside …". Reject cleanly; the
      // tile pump will re-request at the current level
      if (w > atlasChunkX || h > atlasChunkY) return -1
      if (!writeChannels(slot, channelBytes, w, h, true)) return -1
      await device.queue.onSubmittedWorkDone()
      if (!usable() || stale()) return -1
      tiles.set(kStr, {
        key: kStr, t: key.t, z: key.z, level: key.level, tx: key.tx, ty: key.ty,
        lastUsed: ++touchCounter, slot,
      })
      return slot
    },

    hasTile(key) { return tiles.has(tileKeyStr(key)) },
    missingChannels(key, want) {
      const t = tiles.get(tileKeyStr(key))
      const have = t ? chansBySlot[t.slot] : undefined
      return have ? want.filter(c => !have.has(c)) : [...want]
    },
    getSlot(key) { return tiles.get(tileKeyStr(key))?.slot ?? -1 },
    touchTile(key) {
      const t = tiles.get(tileKeyStr(key))
      if (t) t.lastUsed = ++touchCounter
    },
    evictTile(key) {
      const kStr = tileKeyStr(key)
      const t = tiles.get(kStr)
      if (!t) return
      tiles.delete(kStr)
      labelSrcBySlot[t.slot] = ''
      freeSlots.push(t.slot)
    },

    setLabelSource(sourceId) { labelSource = sourceId },
    setLabelStyle(opacity, contourPx) {
      u[U.lab.opacity] = Math.max(0, Math.min(1, opacity))
      u[U.lab.contourPx] = Math.max(0, Math.round(contourPx))
      u[U.lab.paletteRows] = pal.rows
    },
    setLabelTable(table) {
      if (table === palTable || destroyed) return
      const next = createLabelColourTexture(device, table)
      pal.texture.destroy()
      pal = next
      palTable = table
      u[U.lab.paletteRows] = pal.rows
      rebuildBindGroup()
    },
    setPickSet(labels, focusId, contourPx) {
      if (destroyed || dead) return
      device.queue.writeBuffer(pickBuffer, 0, packPickBuffer(labels, {
        focusId: focusId ?? 0,
        contourPx: contourPx ?? (labels.length || focusId ? 2 : 0),
      }))
    },
    needsLabel(key) {
      if (!labelSource) return false
      const t = tiles.get(tileKeyStr(key))
      return !!t && labelSrcBySlot[t.slot] !== labelSource
    },

    async uploadLabel(key, ids, sourceId) {
      if (pendingAlloc) await pendingAlloc
      if (!(await ensureLabAtlas()) || !labAtlas) return false
      // Resolved AFTER the awaits: the tile may have been evicted, and its slot re-let, meanwhile.
      const t = tiles.get(tileKeyStr(key))
      const lvl = metaRef?.levels?.find(v => v.level === key.level)
      if (!t || !lvl) return false
      const rect = tileFetchRect(key.tx, key.ty, lvl)
      const w = rect.xTo - rect.x + 1
      const h = rect.yTo - rect.y + 1
      if (w <= 0 || h <= 0 || w > atlasChunkX || h > atlasChunkY || ids.byteLength !== w * h * 4) return false
      device.queue.writeTexture(
        { texture: labAtlas, origin: [0, 0, t.slot] }, ids,
        { bytesPerRow: w * 4, rowsPerImage: h }, [w, h, 1])
      labelSrcBySlot[t.slot] = sourceId
      return true
    },
    residentTiles() { return [...tiles.values()] },
    slotCapacity: () => capacity,
    loadedLevel: () => currentLevel,

    setCamera(panX, panY, dist, roll = 0) {
      u[U.cam.panX] = panX; u[U.cam.panY] = panY; u[U.cam.dist] = dist; u[U.vp.roll] = roll
    },
    setChannels: setChannelsImpl,
    setLens(lens) { writeLens(u, U.lens, lens) },

    setOverlayPoints(data) {
      if (!usable()) return
      if (data.length === 0) { pointCount = 0; return }
      ;({ buf: pointBuf, cap: pointCap } = writeInstances(device, pointBuf, pointCap, data))
    },
    setOverlayDraw(first, count, sizePx, planeLo, planeHi = planeLo, borderPx = 0) {
      pointFirst = Math.max(0, Math.floor(first))
      pointCount = Math.max(0, Math.floor(count))
      u[U.ov.pointPx] = Math.max(1, sizePx)
      u[U.ov.planeLo] = planeLo
      u[U.ov.planeHi] = Math.max(planeLo, planeHi)
      u[U.lab.pointBorderPx] = Math.max(0, borderPx)
    },
    setOverlaySegments(data) {
      if (!usable()) return
      if (data.length === 0) { segCount = 0; return }
      ;({ buf: segBuf, cap: segCap } = writeInstances(device, segBuf, segCap, data))
    },
    setOverlaySegmentDraw(first, count, widthPx, planeLo, planeHi = planeLo) {
      segFirst = Math.max(0, Math.floor(first))
      segCount = Math.max(0, Math.floor(count))
      u[U.ov.tailPx] = Math.max(1, widthPx)
      u[U.ovx.ribbonLo] = planeLo
      u[U.ovx.ribbonHi] = Math.max(planeLo, planeHi)
    },
    setOverlayLineDraw(ranges) {
      lineRanges = ranges
    },
    setTailFade(head, length) {
      u[U.ovx.trailHead] = head
      u[U.ovx.trailLength] = Math.max(0, length)
    },
    setOverlaySizeUnit(umPerSize) {
      u[U.ext.umPerSize] = Math.max(0, umPerSize)
    },

    resize(): boolean {
      const dpr = window.devicePixelRatio || 1
      const w = Math.max(1, Math.round(canvas.clientWidth * dpr))
      const h = Math.max(1, Math.round(canvas.clientHeight * dpr))
      if (canvas.width === w && canvas.height === h) return false
      canvas.width = w; canvas.height = h
      return true
    },

    draw(tilesToDraw) {
      if (!usable()) return
      const n = prepareFrame(tilesToDraw)
      const enc = device.createCommandEncoder()
      const pass = enc.beginRenderPass({
        colorAttachments: [{
          // Explicit sRGB view — see `./canvasFormat.ts`.
          view: ctx.getCurrentTexture().createView({ format }),
          clearValue: { r: 0, g: 0, b: 0, a: 1 }, loadOp: 'clear', storeOp: 'store',
        }],
      })
      encodeFrame(pass, n)
      pass.end()
      device.queue.submit([enc.finish()])
    },

    async readFrame(tilesToDraw) {
      if (!usable()) return null
      const n = prepareFrame(tilesToDraw)
      const w = canvas.width, h = canvas.height
      const px = await renderToPixels(device, format, w, h, pass => encodeFrame(pass, n))
      return px && new ImageData(px, w, h)
    },

    destroy() {
      destroyed = true
      dropAtlas()
      instBuf?.destroy(); instBuf = null
      pointBuf?.destroy(); pointBuf = null
      segBuf?.destroy(); segBuf = null
      if (dead) return
      lutTex.destroy(); pal.texture.destroy(); noLabels.destroy(); uniforms.destroy(); pickBuffer.destroy()
      device.destroy()
    },
  }
}
