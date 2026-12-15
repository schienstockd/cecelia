// ── Brick volume renderer (P5b: WGSL raycast through the page table) ───────────────
//
// P5a proved the plumbing (device + canvas + magenta clear). P5b makes it draw: WGSL raycast
// with page-table indirection into the brick atlas. The FETCH loop (scheduleBricks → HTTP
// slab → writeBrick) is P5c; without it, nothing populates the atlas and the box renders
// black. `setTestPattern(true)` fills brick (0,0,0) with a synthetic ramp so a first-render
// screenshot proves the shader math without needing the fetch pipeline — the same idea as the
// magenta clear, one step deeper.
//
// The uniform block matches `shaders/mip_common.wgsl`'s camera math field-for-field (yaw/pitch/dist/pan,
// VIEW_HALF_ANGLE, ortho toggle) so P5d/P6 can graft the LUT + label + overlay bindings on with
// no camera drift. What's NOT in P5b: LUT texture, label texture, contrast windows, overlay
// pipelines, sampleFrame probe copy. Each landed as a no-op in P5a and stays that way.
//
// See docs/todo/KILN_BRICK_PLAN.md → Phase P5.

import { acquireGpuDevice, WebGpuUnavailable } from '../../utils/webgpuProbe'
import { pickSrgbCanvasFormats } from './canvasFormat'
import type { VolumeRenderer, FrameSample, UniformState } from './volumeRenderer'
import { PROBE_PX } from './volumeRenderer'
import type { ViewerMeta, ViewerChannel, OrbitCamera, ViewerLens } from '../../utils/volumeViewer'
import {
  extentUm, slabMax, slabView, lutTextureBytes, writeLens,
  MAX_CHANNELS, LUT_STOPS, LABEL_BPV,
} from '../../utils/volumeViewer'
import {
  pickAtlasLayout, atlasSlotCapacity, atlasVramBytes,
  type AtlasLayout, type DeviceLimits,
} from '../../utils/brickAtlas'
import { createBrickAtlasTextures, brickPayloadBytes, type BrickAtlasTexture } from './brickAtlasTexture'
import { createBrickPayloadRing, type BrickPayloadRing } from '../../utils/brickPayloadRing'
import {
  PageTable, brickKey, parseBrickKey, shouldAdmitKick,
  maxSafePrefetchDepth as computeMaxSafePrefetchDepth, nextUseDistance, viewportPosKey,
  type VirtualBrick, type PageTableEntry, type PlaybackHint,
} from '../../utils/pageTable'
import {
  scheduleBricks, brickWorldFromMeta, brickViewportFromCamera,
  bricksIntersectingViewport, DEFAULT_KNOBS, type SchedulerKnobs,
} from '../../utils/brickScheduler'
import {
  fetchBrick, brickSlabUrl, padBrickPayload,
  fetchLabelBrick, brickLabelSlabUrl,
} from '../../utils/brickLoader'
import type { LabelTable } from '../../utils/maskPopTable'
import { createLabelColourTexture } from './labelColourTexture'
import { renderToPixels } from './frameReadback'
import { measureRgba } from '../../utils/canvasSample'
import {
  PICK_BUFFER_BYTES, packPickBuffer, emptyPickBuffer,
  type MaskStore,
} from '../../utils/viewerLabels'
import { POINT_STRIDE, SEG_STRIDE } from '../../utils/viewerOverlays'
import { sameBrickImage, brickLabelSourceId, labelBackfill } from '../../utils/brickLabels'
import { overlayPipelineDescriptor, writeInstances, POINT_VERTEX_LAYOUT, SEG_VERTEX_LAYOUT } from './overlayPasses'
import { compileShader } from './compileShader'
import { retireDestroyed } from './retireDestroyed'
import {
  BRICK_POINTS_WGSL, BRICK_SEGMENTS_WGSL,
  BRICK_UNIFORM_BYTES, BU, BRICK_LENS, EMPTY_SLOT,
  BRICK_MAX_ATLASES, makeBrickShader,
  type BrickShaderBindings,
} from './brickShader'
import type { GpuFrameSample } from '../../utils/benchRecorder'
import { sameMaskLayer } from '../../utils/tileViewer'

/** Where to fetch bricks from — the renderer builds `/api/viewer/slab?cTo=nC-1` URLs itself in
 *  P5c because the SCHEDULER decides which bricks are wanted every frame; a call through
 *  ViewerWindow per fetch would round-trip Vue land each miss. Absent on the flat renderer. */
export interface BrickSource {
  projectUid: string
  imageUid: string
  valueName?: string
  /** Segmentation value_name for the mask overlay. When set, every image brick fetch fires a
   *  parallel `labels=<name>` brick fetch and writes the u32 ids into the label atlas at the
   *  same slot. Undefined = no labels shown; the placeholder texture stays bound and the
   *  shader's label path is skipped via `p.lab.x == 0`. */
  labelName?: string
  /** Read the mask from the task preview's scratch store or a running task's staging store instead of
   *  the registered one, with that store's stamp as the cache-buster. Part of the source identity: a
   *  new stamp means new bytes under the same URL shape, so the atlas is dropped. */
  labelStore?: MaskStore
  labelStoreId?: number
  /** The live run's `started_at` — `SlabQuery.liveSince`. */
  liveSince?: string
  /** The agent's scratch session for a `scratch` mask — `SlabQuery.scratch`. */
  scratchSession?: string
  /** The segmentation's derived files packed into the mask (`SlabQuery.labelFiles`). Part of the mask
   *  identity (`brickLabelSourceId`), so a toggle swaps the label atlas only. */
  labelFiles?: readonly string[]
  /** Opaque revision that changes when the SAME store is rewritten in place (a task re-run
   *  overwriting `ccidSmoothed.ome.zarr`). Handled the same way as a projectUid/imageUid/valueName
   *  change: any diff drops the atlas. Undefined defaults to no rev, so callers that don't opt in
   *  keep the pre-#779 behaviour. */
  rev?: string
  /** The mask's own rewrite stamp (`brickLabelSourceId`): a change swaps the label atlas only. Absent =
   *  `rev`. */
  labelRev?: string
}

/** Brick edge in voxels — Decision 2 in KILN_BRICK_PLAN.md. Kept a module constant so both the
 *  layout picker and the shader-side `brick` uniform agree without a second decision site. */
const BRICK_XY = 128
const BRICK_Z_MAX = 128

/** Default VRAM ceiling the atlas targets when `setImage`'s `budgetBytes` is zero. Same order of
 *  magnitude as the flat renderer's typical timepoint budget on the RTX 2000 Ada. */
const DEFAULT_ATLAS_BUDGET = 512 * 1024 * 1024

/** Concurrent brick fetches in flight at any moment. HTTP/1.1 caps browser-side at 6 per host,
 *  so the rest queue in Chromium; 16 still measured fastest (1.6 s vs 1.9 s at 4 for a 256-brick
 *  scrub, WEBGPU_UPLOAD_PATH_PLAN U4) and leaves slack for prefetch t's behind boundT's bricks. 8 (the initial pick) was too tight — the scheduler kicks the current
 *  t's bricks first, and at 16 bricks per timepoint (fXgbTl at brickSize [128,128,32]) that
 *  used every slot, so prefetch never ran. Measured 2026-08-29: "doesn't prefetch or
 *  buffer anything" under playback. Missed bricks still come back on the next scheduler tick. */
const MAX_INFLIGHT = 16

/** Non-boundT (prefetch / trailing playback t) inflight cap. Reserves `MAX_INFLIGHT - MAX_INFLIGHT_BG`
 *  = 8 sockets for boundT bricks so a stop→scrub-elsewhere doesn't wait ~one browser-fetch time
 *  (300 ms–1 s) for the FIFO to drain before the new boundT gets on the wire. See
 *  `shouldAdmitKick` in `utils/pageTable.ts`. Bug shape: "when i just press
 *  the play button it presumably pushes the bricks into a fifo queue. so when i stop the
 *  playback. i have to wait a bit until the queue catches up. there is no skip the queue for the
 *  brick that i would actually need right now".
 *
 *  Bench11/12 (2026-09-10, 2h06xA single-level) showed `?playInflight=32` did NOT raise fetch
 *  throughput above the shipped 16/8's 25 MB/s — the bottleneck is server-side, not socket
 *  concurrency. Left as constants; the diagnostic-only override was dropped. */
const MAX_INFLIGHT_BG = 8

/** Mask-only brick fetches in flight — the backfill after a mask is ticked on or switched, when the
 *  intensity bricks are already resident. Separate from `MAX_INFLIGHT` so a backfill never holds a
 *  socket an image brick wants; small because each is one r32uint brick (4 B a voxel). */
const MAX_LABEL_INFLIGHT = 6

/** `AtlasState.labelSrc` for label atlases holding another image's mask — matches no mask id. */
const FOREIGN_LABELS = '\u0000foreign'

/** LRU stamp bias for bricks the shader is CURRENTLY sampling as a fallback (prev-level bricks
 *  during a level swap, prev-t bricks during Frankenstein hole-fill). Placed well past
 *  `frameNow` so no arbitrary tie-break can evict them under load — screenshot #35 was an
 *  arbitrary tie-break wiping an active prev-level slot. */
const PREV_TOUCH_BIAS = 1_000_000_000

/** LRU stamp bias for bricks at the CURRENT `boundT` and level — the ones the shader is
 *  drawing THIS frame. Same arbitrary-tie-break bug as PREV_TOUCH_BIAS: when the atlas is
 *  full and every resident brick has `lastUsed = frameNow` (touched this tick), `evictLru`
 *  picks the first-inserted entry — which is typically an early-loaded boundT brick still in
 *  the visible render. Under overload (`prefetch × scheduled > atlas.capacity` on Dml3RG at
 *  cacheMB=2048: 5 × 81 = 405 wanted vs 256 slots), that produces the "black rectangular
 *  holes" symptom observed 2026-09-02. Kept strictly SMALLER than `PREV_TOUCH_BIAS` so
 *  prev-level fallback still wins ties against current boundT — during a level swap the
 *  fallback matters more than the target. */
const BOUND_T_TOUCH_BIAS = 500_000_000

/** Debug override for the multi-atlas layout picker. `?maxAtlases=N` pins the picker to N
 *  regardless of `viewerCacheMB` — useful for regression testing a specific variant. Returns
 *  `undefined` (let the picker pick, capped only by BRICK_MAX_ATLASES) when the query string
 *  is absent or invalid. No SSR guard: this module only ever runs in the browser (WebGPU
 *  device already acquired). */
function readMaxAtlasesFromUrl(): number | undefined {
  try {
    const raw = new URLSearchParams(window.location.search).get('maxAtlases')
    if (raw === null || raw === '') return undefined
    const n = Number.parseInt(raw, 10)
    if (!Number.isInteger(n) || n < 1 || n > BRICK_MAX_ATLASES) return undefined
    return n
  } catch {
    return undefined
  }
}

interface AtlasState {
  /** Per-atlas layout, identical for every entry (Decision 3 of the multi-atlas plan).
   *  `layout` aliases `layouts[0]` — code that needs the sizing (page-table dims, atlas
   *  texture dims, brick shape) reads either interchangeably. See
   *  `docs/todo/WEBGPU_MULTI_ATLAS_PLAN.md` Phase 2. */
  layout: AtlasLayout
  layouts: readonly AtlasLayout[]
  /** `texture` aliases `textures[0]` — the shader binds only the first atlas in Phase 2
   *  (WEBGPU_MULTI_ATLAS_PLAN.md P2 guard: slots ≥ `perAtlasCapacity` land in `textures[1..]`
   *  and are invisible to the render). Phase 3 replaces the binding with a `binding_array`
   *  and every `textures[i]` becomes reachable. */
  texture: BrickAtlasTexture
  textures: readonly BrickAtlasTexture[]
  /** Slots per single atlas = `atlasSlotCapacity(layout)`. Total capacity (and the PageTable's
   *  capacity) = `perAtlasCapacity * textures.length`. Decision 2: slot ID is global; atlas
   *  index is derived as `Math.floor(slot / perAtlasCapacity)`. */
  perAtlasCapacity: number
  /** Pool of reusable ArrayBuffers, one per inflight fetch slot, sized to
   *  `brickPayloadBytes(layout)`. `fetchBrick` leases a slot per request instead of allocating
   *  a fresh ArrayBuffer via `res.arrayBuffer()` — measured 6.7 ms/brick JS-side (§C of
   *  `docs/todo/WEBGPU_UPLOAD_PATH_PLAN.md` → U3). Owned per-atlas: dropped alongside the
   *  atlas textures when the layout changes. */
  payloadRing: BrickPayloadRing
  pageTable: PageTable
  /** Grid at the CURRENT level — `nBx × nBy × nBz` bricks. Recomputed on level switch. Shader
   *  reads these from the uniform to translate `vi.xyz` (a level-scaled voxel coord) into
   *  `(bx, by, bz)` for the page-table lookup. */
  gridNx: number
  gridNy: number
  gridNz: number
  /** L0 grid dimensions — the largest we ever need. Page-table buffers are sized for this so no
   *  GPU allocation happens on level switch. `gridNx/Ny/Nz` above may be a smaller subrange of
   *  this at coarser levels. */
  gridNxL0: number
  gridNyL0: number
  gridNzL0: number
  /** u32 buffer holding one slot index per brick at the CURRENT LEVEL (or EMPTY_SLOT).
   *  Uploaded when dirty — with SispLk's 4×4×1 grid at L0 this is 64 bytes. Sized for the L0
   *  grid so it never needs re-allocating. */
  pageTableBuffer: GPUBuffer
  pageTableCpu: Uint32Array
  pageTableDirty: boolean
  /** Previous-level page table — the shader's fallback when the current level's lookup misses.
   *  Populated on level switch by copying the current CPU buffer here, then clearing the current
   *  one. Sized like the main pageTable buffer (L0 grid) so nothing reallocates on level swap. */
  prevPageTableBuffer: GPUBuffer
  prevPageTableCpu: Uint32Array
  prevPageTableDirty: boolean
  /** Grid dims for the previous level. `undefined` before the first level switch, in which case
   *  the shader treats `prevValid=0` and skips the fallback. */
  prevGridNx: number
  prevGridNy: number
  prevGridNz: number
  /** Level index of the previous-level fallback. `undefined` when no fallback is active. */
  prevLevel: number | undefined
  bindGroup: GPUBindGroup
  /** Currently-sourced LOD level. `undefined` before the first schedule tick. */
  currentLevel: number | undefined
  /** Per-image label atlases (r32uint), one per intensity atlas (S2). Same slot geometry as
   *  `textures[i]` except brickZ isn't multiplied by channelsPerBrick — labels are
   *  single-channel. When `labelsEnabled` is false, every entry aliases the shared placeholder
   *  (`noLabelAtlas`) and the shader skips the label path via `p.lab.x == 0`. Bound at the
   *  variant's `labAtlas[i]` slots. */
  labelTextures: readonly GPUTexture[]
  /** Whether `labelTextures` holds real per-image r32uint atlases (true) or the placeholder
   *  N times over (false). Fetches use this to decide whether to fire label brick requests. */
  labelsEnabled: boolean
  /** Whether the budget was split to leave room for label atlases (`pickAtlasLayout`'s
   *  `maskBytesPerVoxel`). A mask turned on over an atlas sized without that room reallocates both
   *  together, or the mask atlases would land on top of a budget the image atlases already fill. */
  maskRoom: boolean
  /** The mask (`brickLabelSourceId`) the label atlases were allocated for — `''` while they are fresh
   *  and unclaimed, or off. A different mask gets fresh (zeroed) atlases rather than these, so a brick
   *  whose new mask has not landed draws no outline instead of the old mask's. */
  labelSrc: string
  /** Per global slot: the brick key whose mask the label atlas holds at that slot, under `labelSrc`.
   *  A slot whose entry is not its resident brick's key needs its mask fetched (`labelBackfill`). */
  labelOf: (string | undefined)[]
  /** Which shader / pipeline variant this atlas rides on. Equals `textures.length` — S1 compiles
   *  a variant for every N ∈ 1..BRICK_MAX_ATLASES at construction; the setImage path picks the
   *  matching variant from `variants[variantN - 1]` when the atlas is (re)allocated. Level swaps
   *  that change N drop the atlas (Decision 5 of the parent plan), so this is stable within an
   *  AtlasState's lifetime. */
  variantN: number
}

/** One compiled shader + pipeline set per atlas count, built once at renderer construction.
 *  See `docs/todo/WEBGPU_MULTI_ATLAS_SHADER_VARIANTS_PLAN.md` S1. `variants[N-1]` holds the
 *  N-atlas variant; the raycast, points, and segments pipelines share the same bind-group
 *  layout so `setImage`'s single bind group serves all three draws in the pass. */
interface BrickPipelineVariant {
  nAtlases: number
  bindings: BrickShaderBindings
  bindGroupLayout: GPUBindGroupLayout
  pipelineLayout: GPUPipelineLayout
  pipeline: GPURenderPipeline
  pointsPipeline: GPURenderPipeline
  segPipeline: GPURenderPipeline
}

export async function createBrickVolumeRenderer(
  canvas: HTMLCanvasElement,
  onError?: (message: string) => void,
): Promise<VolumeRenderer> {
  const { device, report } = await acquireGpuDevice()
  device.pushErrorScope('validation')

  const ctx = canvas.getContext('webgpu')
  if (!ctx) throw new WebGpuUnavailable('Canvas gave no WebGPU context')
  // sRGB canvas policy — pipeline targets and the color-attachment view use the sRGB variant;
  // the canvas itself is configured at the linear base with the sRGB view declared compatible.
  // Matches the offline movie renderer's `_linear_to_srgb`. See `./canvasFormat.ts`.
  const { base: canvasFormat, viewFormat: format } = pickSrgbCanvasFormats()
  ctx.configure({ device, format: canvasFormat, viewFormats: [format], alphaMode: 'opaque' })

  // Per-atlas-count pipeline variants (S1 of WEBGPU_MULTI_ATLAS_SHADER_VARIANTS_PLAN.md).
  // ONE bind-group layout per N, ONE pipelineLayout per N, ONE main + points + segments
  // pipeline per N. The raycast, points and segments pipelines of a given variant share ONE
  // layout so the overlays reuse the raycast's bind group verbatim — a marker sits on the cell
  // the raycast drew rather than beside it. Binding 0's visibility MUST include VERTEX because
  // the overlay passes project a point in their vertex stage; missing that flag is a
  // pipeline-creation validation error that hands back an INVALID pipeline (same trap the flat
  // renderer already documents — see `volumeRenderer.ts:296`).
  //
  // Compile cost: measured in ms on Dawn for one shader; 4× at construction is invisible per
  // the plan. If a future measurement shows otherwise, drop to lazy compile-on-first-N-atlas.
  const pointsModule = await compileShader(device, BRICK_POINTS_WGSL, 'Brick points shader', WebGpuUnavailable)
  const segModule = await compileShader(device, BRICK_SEGMENTS_WGSL, 'Brick segments shader', WebGpuUnavailable)

  const buildVariant = async (nAtlases: number): Promise<BrickPipelineVariant> => {
    const shader = makeBrickShader({ nAtlases })
    const b = shader.bindings
    // BGL entries: uniform + pt storage + N atlas textures + prevPt storage + lut + labAtlas
    // + pal + pick storage. Numbers come from the variant's bindings map so the shift lands
    // in the right slots at N>=2.
    const atlasEntries = b.atlas.map(binding => ({
      binding, visibility: GPUShaderStage.FRAGMENT,
      texture: { sampleType: 'uint' as const, viewDimension: '3d' as const },
    }))
    // S2: N label textures alongside N intensity atlases. Same shape as `atlasEntries` — the
    // shader treats them symmetrically (one switch per sampler over compile-time bindings).
    const labAtlasEntries = b.labAtlas.map(binding => ({
      binding, visibility: GPUShaderStage.FRAGMENT,
      texture: { sampleType: 'uint' as const, viewDimension: '3d' as const },
    }))
    const bindGroupLayout = device.createBindGroupLayout({
      entries: [
        { binding: b.uniform, visibility: GPUShaderStage.VERTEX | GPUShaderStage.FRAGMENT,
          buffer: { type: 'uniform', minBindingSize: BRICK_UNIFORM_BYTES } },
        { binding: b.pt, visibility: GPUShaderStage.FRAGMENT,
          buffer: { type: 'read-only-storage' } },
        ...atlasEntries,
        { binding: b.prevPt, visibility: GPUShaderStage.FRAGMENT,
          buffer: { type: 'read-only-storage' } },
        { binding: b.lut, visibility: GPUShaderStage.FRAGMENT,
          texture: { sampleType: 'float', viewDimension: '2d' } },
        // Label atlases: ALWAYS bound (WebGPU has no optional binding); when no segmentation
        // is picked, every entry aliases a 1x1x1 r32uint placeholder and the shader skips the
        // label path via `p.lab.x == 0`.
        ...labAtlasEntries,
        { binding: b.pal, visibility: GPUShaderStage.FRAGMENT,
          texture: { sampleType: 'float', viewDimension: '2d' } },
        // Pick storage buffer — always bound; writes an all-zero buffer at init and
        // `setPickSet` uploads the real state.
        { binding: b.pick, visibility: GPUShaderStage.FRAGMENT,
          buffer: { type: 'read-only-storage', minBindingSize: PICK_BUFFER_BYTES } },
      ],
    })
    const pipelineLayout = device.createPipelineLayout({ bindGroupLayouts: [bindGroupLayout] })

    const module = await compileShader(device, shader.code, `Brick shader (N=${nAtlases})`, WebGpuUnavailable)
    const pipeline = device.createRenderPipeline({
      layout: pipelineLayout,
      vertex: { module, entryPoint: 'vs' },
      fragment: { module, entryPoint: 'fs', targets: [{ format }] },
      primitive: { topology: 'triangle-list' },
    })
    const pointsPipeline = device.createRenderPipeline(
      overlayPipelineDescriptor(pointsModule, pipelineLayout, format, POINT_VERTEX_LAYOUT))
    const segPipeline = device.createRenderPipeline(
      overlayPipelineDescriptor(segModule, pipelineLayout, format, SEG_VERTEX_LAYOUT))
    return { nAtlases, bindings: b, bindGroupLayout, pipelineLayout, pipeline, pointsPipeline, segPipeline }
  }

  const variants: BrickPipelineVariant[] = []
  for (let n = 1; n <= BRICK_MAX_ATLASES; n++) variants.push(await buildVariant(n))
  const pickVariant = (n: number): BrickPipelineVariant => {
    const v = variants[n - 1]
    if (!v) throw new Error(`No brick pipeline variant for N=${n} (built 1..${BRICK_MAX_ATLASES})`)
    return v
  }

  const uniformBuf = device.createBuffer({
    size: BRICK_UNIFORM_BYTES,
    usage: GPUBufferUsage.UNIFORM | GPUBufferUsage.COPY_DST,
  })
  const uniformCpu = new Float32Array(BRICK_UNIFORM_BYTES / 4)
  // LUT: same shape the flat renderer uses (MAX_CHANNELS rows × LUT_STOPS pixels wide, rgba8).
  // Written whenever `setChannels` runs; lives for the renderer's lifetime.
  const lutTex = device.createTexture({
    size: [LUT_STOPS, MAX_CHANNELS], format: 'rgba8unorm',
    usage: GPUTextureUsage.TEXTURE_BINDING | GPUTextureUsage.COPY_DST,
  })
  // Label colours: the per-id palette (a golden-angle hue ramp keyed on `id % rows`, independent of
  // the image), or a population table (`setLabelTable`).
  let pal = createLabelColourTexture(device, null)
  let palTable: LabelTable | null = null
  // Placeholder label atlas — bound whenever a timepoint has no mask, because the bind group has
  // to be complete. r32uint one-voxel texture whose only value is 0; the shader's `p.lab.x == 0`
  // check short-circuits every sample of it, so it's a no-op even if the shader accidentally reads.
  const noLabelAtlas = device.createTexture({
    size: [1, 1, 1], dimension: '3d', format: 'r32uint',
    usage: GPUTextureUsage.TEXTURE_BINDING,
  })
  // Pick storage buffer — twin of the flat renderer's. All-zero at init so `labPickContourPx()`
  // returns 0 and the pick composite short-circuits; `setPickSet` overwrites it whole.
  const pickBuffer = device.createBuffer({
    size: PICK_BUFFER_BYTES, usage: GPUBufferUsage.STORAGE | GPUBufferUsage.COPY_DST,
  })
  device.queue.writeBuffer(pickBuffer, 0, emptyPickBuffer())

  const setupErr = await device.popErrorScope()
  if (setupErr) {
    onError?.(`Brick renderer setup: ${setupErr.message}`)
    throw new WebGpuUnavailable(setupErr.message)
  }

  let atlas: AtlasState | null = null
  let destroyed = false
  let testPattern = false
  let currentMeta: ViewerMeta | null = null
  let currentZDepth = 1
  /** First store z-plane the viewer is looking at — 0 in an uncropped volume, `zPlane` in plane
   *  mode, `zRange[0]` in a cropped volume. The brick fetch URL adds this to each brick's `bz *
   *  brickZ` so plane mode sees the user's plane rather than plane 0 of the store. */
  let currentZLo = 0
  /** The planes DRAWN of the held ones, absolute — `setShownPlanes`. `null` draws them all. */
  let shownPlanes: [number, number] | null = null
  /** Where the shown planes sit in the held ones: `off` planes in, `n` deep (`n === currentZDepth`
   *  when everything held is shown, or the shown range falls outside it). */
  const shownBox = (): { off: number; n: number } => {
    if (shownPlanes !== null) {
      const a = Math.max(currentZLo, shownPlanes[0])
      const b = Math.min(currentZLo + currentZDepth - 1, shownPlanes[1])
      if (a <= b) return { off: a - currentZLo, n: b - a + 1 }
    }
    return { off: 0, n: currentZDepth }
  }
  let boundT = 0
  /** Timepoint the SHADER is currently drawing via `pageTableCpu`. Splits from `boundT` the
   *  moment `show(t)` runs but core bricks at `t` haven't landed yet: `boundT` moves so the
   *  scheduler fetches for the new target, but `displayT` stays at the last fully-resident
   *  timepoint so the shader continues drawing that instead of a half-black next frame.
   *  `displayT` catches up automatically inside `tickScheduler` once residency reaches the
   *  threshold. `-1` before any t has been shown. */
  let displayT = -1
  let source: BrickSource | null = null
  /** In-flight fetches keyed by brick key — the scheduler can name the same brick on consecutive
   *  ticks before its bytes have landed, and we don't want to fire the request twice. AbortController
   *  is on the value so an eviction or a device teardown can cancel the pending network work. */
  const inflight = new Map<string, AbortController>()
  /** Monotonic frame counter — the PageTable's `now` argument. Kept in the renderer so the LRU
   *  order isn't a function of wall-clock (which would drift under devtools throttling). */
  let frameNow = 0
  /** Caller-supplied redraw trigger — called when a brick lands so the frame pump paints the
   *  new atlas state. Without it, the fetch resolves but the shader keeps rendering the pre-
   *  arrival page-table → the box stays black (2026-08-28, first attempt was silent because of
   *  this exact missing signal). Null when the caller hasn't wired one yet. */
  let needsRedraw: (() => void) | null = null
  /** Caller-supplied hook that receives per-channel MAX brightness after each landed brick, so
   *  ViewerWindow can grow `seenMax` from real data — same discipline as the flat renderer's
   *  per-timepoint slab walk (`ViewerWindow.vue:1159`). Without it the contrast slider's ceiling
   *  never adapts and dragging `hi` down locks the range at 0..initial. Null when unwired. */
  let onBrickLoaded: ((perChannelMax: number[]) => void) | null = null
  /** Fired when displayT advances (either from `show(t)` on ready, or from tickScheduler
   *  auto-catching-up on residency). Lets ViewerWindow sync `shownT` so overlays draw for the
   *  same timepoint the volume is showing — otherwise a scrub-past-cold would render volume at
   *  t=5 with overlays at t=0. Null when unwired. */
  let onDisplayAdvanced: ((t: number) => void) | null = null
  /** Per-writeBrick timing hook — bench harness only. Fires with the CPU-side duration of one
   *  writeBrick call and the byte count uploaded. Null when unwired. */
  let onBrickWritten: ((durationMs: number, bytes: number) => void) | null = null
  /** Per-frame GPU + fine-grained CPU timing hook — bench harness only. Fires asynchronously
   *  (frame N+K) via the timestamp readback. Populates GPU-side fields only on adapters with
   *  `timestamp-query`; CPU-side fields always populate. Null when unwired. See
   *  `docs/todo/BRICK_OCTREE_TRANSPLANTS_PLAN.md` P1 — added to unblock diagnosing what's in
   *  the residual post-B0 drawP95 on f8gzA2. */
  let onFrameTimings: ((s: GpuFrameSample) => void) | null = null
  /** Ring of query-set resolve + readback buffers used by the timestamp-query bench path.
   *  Allocated once at device init, only when the adapter supports `timestamp-query`. Ring
   *  size 4 covers typical GPU pipeline depth; frames that find no free slot fall back to
   *  emitting CPU-only timings (with `gpuFrameMs: null`) so the bench never blocks the frame
   *  loop. Null on adapters that lack the feature. */
  interface BenchTsRing {
    readonly querySet: GPUQuerySet
    readonly resolveBufs: readonly GPUBuffer[]
    readonly readbackBufs: readonly GPUBuffer[]
    readonly inflight: boolean[]
    readonly RING: number
    nextSlot: number
  }
  const benchTs: BenchTsRing | null = report.hasTimestamps
    ? (() => {
        const RING = 4
        return {
          querySet: device.createQuerySet({ type: 'timestamp', count: 2 }),
          resolveBufs: Array.from({ length: RING }, () => device.createBuffer({
            size: 16, usage: GPUBufferUsage.QUERY_RESOLVE | GPUBufferUsage.COPY_SRC,
          })),
          readbackBufs: Array.from({ length: RING }, () => device.createBuffer({
            size: 16, usage: GPUBufferUsage.MAP_READ | GPUBufferUsage.COPY_DST,
          })),
          inflight: Array.from({ length: RING }, () => false),
          RING,
          nextSlot: 0,
        }
      })()
    : null
  /** Timepoints the caller wants prefetched in the background (typically `t±1..t±N` around
   *  `boundT` in the playback direction). Fetched but NOT wired into `pageTableCpu` until
   *  `show(t)` bumps `boundT` to one of them — LRU keeps them warm in the atlas until then, so
   *  playback advances without cold-fetching each new t. Empty = current-t only. */
  let prefetchTs: number[] = []
  /** Set while playing (`setPrefetchTimepoints`' second argument): eviction then ranks by next
   *  use instead of LRU — see `playbackVictimRank`. */
  let playback: PlaybackHint | null = null
  /** Grid positions (`viewportPosKey`) the current view intersects at the current level, as of
   *  the last `tickScheduler`. A resident brick elsewhere is off screen at every t. */
  let viewportPositions = new Set<string>()
  /** User-chosen level FLOOR — coarsest LOD the SSE picker is allowed to pick. Undefined = no
   *  floor (SSE freely picks any). Threaded through by ViewerWindow from its `slabLevel`
   *  computed, which itself calls `pickVolumeLevel` (default = coarsest). Replaces the 8b780fd
   *  pin: pinning blocked zoom-in adaptive LOD outright (SispLk stuck on L5 at deep zoom).
   *  Over-fetch protection now sits inside `scheduleBricks` via `MAX_INTERSECT_BRICKS`. */
  let levelFloor: number | undefined = undefined
  /** Tunable LOD knobs — `?brickThr=` and `?brickBias=` URL params override at mount. Defaults
   *  reproduce the shipped behaviour. */
  let schedulerKnobs: SchedulerKnobs = { ...DEFAULT_KNOBS }
  /** Whether to hold going-finer swaps until the current level's core is fully resident. Default
   *  true (protects prev-level fallback from arriving mid-load; the fix for the black-rectangle
   *  pattern). URL param `?brickHold=0` disables. */
  let holdFinerEnabled = true
  /** Timepoint the shader drew from BEFORE `displayT` last moved. Used for Frankenstein hole-
   *  fill — brick positions still empty at `displayT` fall back to the same position at
   *  `prevDisplayT` if the atlas still holds it. `-1` when there is no previous frame. */
  let prevDisplayT = -1

  /** Point instance buffer, grown on demand. ONE buffer for the whole movie — the data is
   *  ordered by timepoint so a frame is a range within it (see `setOverlayDraw`). Same
   *  discipline as the flat renderer (`volumeRenderer.ts:446`). */
  let pointBuf: GPUBuffer | null = null
  let pointCap = 0
  let pointFirst = 0
  let pointCount = 0
  let pointSizePx = 6
  let pointBorderPx = 0
  let pointPlaneLo = -1
  let pointPlaneHi = -1
  let segBuf: GPUBuffer | null = null
  let segCap = 0
  let segFirst = 0
  let segCount = 0
  let lineRanges: readonly (readonly [number, number])[] = []
  let segWidthPx = 3
  let segPlaneLo = -1
  let segPlaneHi = -1
  let tailFadeHead = 0
  let tailFadeLength = 0
  let overlayUmPerSize = 0    // µm per overlay size unit; 0 = sizes are screen px

  /** Label style. `setLabelStyle(0, _)` disables the label pass in the shader (via `p.lab.x`);
   *  a non-zero opacity + zero contour = filled cells; non-zero contour = the viewer's outline. */
  let labelOpacity = 0
  let labelContourPx = 0

  // Uniform state shared with the Debug panel via `uniformState()`; ViewerWindow reads it, so it
  // has to stay non-NaN even when nothing's uploaded yet.
  const uniform: UniformState = {
    dist: 1, ext: [1, 1, 1], pan: [0, 0], steps: 128, ortho: false, nch: 0,
    canvas: [canvas.width, canvas.height],
  }

  const camState: OrbitCamera = { yaw: 0, pitch: 0, dist: 1, panX: 0, panY: 0 }
  const channels: ViewerChannel[] = []

  /** Bumped by every `setImage`; an async atlas allocation that wakes to a newer generation
   *  (another `setImage`, or `destroy`) throws its work away instead of installing it. */
  let allocGen = 0
  /** The last `setImage` call's geometry — what a label-atlas OOM re-runs `setImage` with, so the
   *  mask gets the atlas step-down retry the joint allocation has. */
  let lastImage: { meta: ViewerMeta; budgetBytes: number; zDepth?: number; zLo?: number } | null = null

  /** Label atlases (r32uint), one per intensity atlas, same slot grid — but Z is `slotsZ * brickZ`,
   *  labels have no channel stacking. Only the mask's own lifecycle allocates these; the intensity
   *  atlases never move for a mask change (docs/todo/MASK_DECOUPLE_PLAN.md, Decision 3). */
  const createLabelTextures = (layouts: readonly AtlasLayout[]): GPUTexture[] => layouts.map(l => {
    const [bx, by, bz] = l.brickSizeVox
    const [sx, sy, sz] = l.atlasSlotCounts
    return device.createTexture({
      size: [bx * sx, by * sy, bz * sz], dimension: '3d', format: 'r32uint',
      usage: GPUTextureUsage.TEXTURE_BINDING | GPUTextureUsage.COPY_DST,
    })
  })

  /** The per-N variant's bind group. Every intensity atlas goes in at its `atlas[i]` slot and every
   *  label atlas at `labAtlas[i]` — the placeholder N times over when there is no mask (WebGPU allows
   *  one view at several bindings; the shader skips the label path at `p.lab.x == 0`). */
  const makeBindGroup = (
    variantN: number, textures: readonly BrickAtlasTexture[], pageTableBuffer: GPUBuffer,
    prevPageTableBuffer: GPUBuffer, labelTextures: readonly GPUTexture[],
  ): GPUBindGroup => {
    const variant = pickVariant(variantN)
    const vb = variant.bindings
    return device.createBindGroup({
      layout: variant.bindGroupLayout,
      entries: [
        { binding: vb.uniform, resource: { buffer: uniformBuf } },
        { binding: vb.pt, resource: { buffer: pageTableBuffer } },
        ...textures.map((tex, i) => ({ binding: vb.atlas[i]!, resource: tex.texture.createView() })),
        { binding: vb.prevPt, resource: { buffer: prevPageTableBuffer } },
        { binding: vb.lut, resource: lutTex.createView() },
        ...labelTextures.map((tex, i) => ({ binding: vb.labAtlas[i]!, resource: tex.createView() })),
        { binding: vb.pal, resource: pal.texture.createView() },
        { binding: vb.pick, resource: { buffer: pickBuffer } },
      ],
    })
  }

  /** Mask-brick fetches in flight, keyed like `inflight` but separate from it: a mask is fetched on
   *  its own after a mask change, while its intensity twin stays resident. */
  const labelInflight = new Map<string, AbortController>()
  /** Brick keys whose mask failed under the current mask — not retried, or an unservable mask (fewer
   *  levels, a 409) would refetch on every tick. Cleared with the mask. */
  const labelFailed = new Set<string>()
  /** Bumped on every label-atlas swap; a fetch or allocation that wakes to a newer one drops itself. */
  let labelGen = 0

  const abortLabelFetches = () => {
    labelInflight.forEach(ac => ac.abort())
    labelInflight.clear()
    labelFailed.clear()
  }

  const setLabelTextures = (a: AtlasState, tex: readonly GPUTexture[], enabled: boolean) => {
    a.labelTextures = tex
    a.labelsEnabled = enabled
    a.bindGroup = makeBindGroup(a.variantN, a.textures, a.pageTableBuffer, a.prevPageTableBuffer, tex)
  }

  /** Fresh (zeroed) label atlases now hold `want` — every slot's mask is still to fetch. */
  const claimLabels = (a: AtlasState, want: string) => {
    a.labelSrc = want
    a.labelOf.fill(undefined)
    labelFailed.clear()
    needsRedraw?.()
  }

  /**
   * Make the label atlases match the mask the source names, leaving the intensity atlases alone. Off:
   * free them and bind the placeholder. On, or another mask: fresh zeroed atlases — the old mask's
   * bytes must not draw under the new one's name — and the tick loop's `labelBackfill` refetches the
   * mask for every resident brick. Fresh atlases from `setImage(..., withLabels)` are claimed as-is.
   */
  const syncLabelAtlas = (): void => {
    const a = atlas
    if (a === null || destroyed) return
    const want = brickLabelSourceId(source)
    if (want !== '' && a.labelsEnabled && (a.labelSrc === want || a.labelSrc === '')) {
      if (a.labelSrc === '') claimLabels(a, want)
      return
    }
    if (want === '' && !a.labelsEnabled) return
    labelGen++
    abortLabelFetches()
    // A refresh of the same segmentation (a rewrite, a live run promoted to its final store): keep the
    // atlases and their bytes on screen, and let the backfill overwrite every resident brick's mask.
    if (want !== '' && a.labelsEnabled && sameMaskLayer(a.labelSrc, want)) { claimLabels(a, want); return }
    if (a.labelsEnabled) {
      for (const t of a.labelTextures) t.destroy()
      setLabelTextures(a, Array.from({ length: a.variantN }, () => noLabelAtlas), false)
    }
    a.labelSrc = ''
    a.labelOf.fill(undefined)
    needsRedraw?.()
    if (want === '') return
    // A mask on an image the budget made no room for (a preview of a first segmentation): size the
    // pair together, as the label-atlas OOM path does.
    if (!a.maskRoom && lastImage !== null) {
      setImage(lastImage.meta, lastImage.budgetBytes, lastImage.zDepth, lastImage.zLo, true)
      return
    }
    void allocateLabels(a, want, labelGen)
  }

  const allocateLabels = async (a: AtlasState, want: string, gen: number): Promise<void> => {
    const stale = () => gen !== labelGen || atlas !== a || destroyed
    // Same reason as `allocateAtlas`: a just-destroyed label atlas holds its memory until released.
    await retireDestroyed(device)
    if (stale()) return
    device.pushErrorScope('out-of-memory')
    const tex = createLabelTextures(a.layouts)
    const oom = await device.popErrorScope()
    if (stale()) { for (const t of tex) t.destroy(); return }
    if (oom !== null) {
      for (const t of tex) t.destroy()
      // No room beside the intensity atlases as they are: rebuild both together, which steps the
      // atlas count down until the pair fits. Costs the resident bricks — only on this path.
      console.warn(`Brick label atlas: ${oom.message}; reallocating with the mask`)
      if (lastImage !== null) {
        setImage(lastImage.meta, lastImage.budgetBytes, lastImage.zDepth, lastImage.zLo, true)
      }
      return
    }
    setLabelTextures(a, tex, true)
    claimLabels(a, want)
  }

  const destroyAtlasState = (a: AtlasState) => {
    // Multi-atlas P2: destroy every allocated atlas texture (in P1 there's always exactly one).
    for (const t of a.textures) t.destroy()
    a.pageTableBuffer.destroy()
    a.prevPageTableBuffer.destroy()
    // Reject any pending payload-ring leases — an inflight fetchBrick that was waiting for a
    // slot will resolve to `null` and the caller drops it, matching the same-atlas-changed
    // behaviour of the abort path a few lines up.
    a.payloadRing.destroy()
    // Only destroy the real per-image label textures — the shared placeholder is
    // renderer-lived. S2: N textures instead of one; destroy all when labels are enabled.
    if (a.labelsEnabled) for (const t of a.labelTextures) t.destroy()
  }

  const dropAtlas = () => {
    if (atlas === null) return
    labelGen++
    abortLabelFetches()
    destroyAtlasState(atlas)
    atlas = null
    // displayT tracks pageTableCpu residency at the current atlas — a fresh atlas has neither,
    // so reset here or the next show(t) would think it's still holding the previous image.
    displayT = -1
  }

  const resize = (): boolean => {
    const rect = canvas.getBoundingClientRect()
    const dpr = window.devicePixelRatio || 1
    const w = Math.max(1, Math.floor(rect.width * dpr))
    const h = Math.max(1, Math.floor(rect.height * dpr))
    if (canvas.width === w && canvas.height === h) return false
    canvas.width = w
    canvas.height = h
    uniform.canvas = [w, h]
    return true
  }

  const setImage = (
    meta: ViewerMeta, budgetBytes: number, zDepth?: number, zLo?: number,
    withLabels?: boolean, _renderNX?: number, _renderNY?: number,
  ): void => {
    currentMeta = meta
    lastImage = { meta, budgetBytes, zDepth, zLo }
    const zd = zDepth ?? meta.nZ
    currentZDepth = zd
    currentZLo = Math.max(0, Math.floor(zLo ?? 0))
    const [ex, ey, ez] = extentUm(meta, zd)
    uniform.ext = [ex, ey, ez]

    const hadAtlas = atlas !== null
    dropAtlas()
    inflight.forEach(ac => ac.abort())
    inflight.clear()
    const gen = ++allocGen
    const bpv = meta.bytesPerVoxel
    // Thin-Z stores collapse brickZ to nZ (Decision 2). Vibratome stacks keep the full 128.
    // Also clamped by `meta.nZ` so a caller passing `zd > nZ` (e.g. a restored `zRange` that
    // survived across images with different depths) doesn't over-allocate the atlas. The
    // client-side clamp is independent of the Z-edge padding in the loader — `brickShapeError`
    // now accepts `shape.nz <= ebz` so an nZ-not-multiple-of-brickZ store (SRPabw, nZ=193,
    // brickZ=128) pads the tail brick instead of rejecting it in a constant refetch loop.
    const brickZ = Math.max(1, Math.min(BRICK_Z_MAX, zd, meta.nZ))
    const brickSize: [number, number, number] = [BRICK_XY, BRICK_XY, brickZ]
    const nC = Math.min(meta.nC, 32)   // shader `array<f32, 32>` upper bound
    const limits: DeviceLimits = {
      maxTextureDimension3D: device.limits.maxTextureDimension3D,
      maxBufferSize: device.limits.maxBufferSize,
    }
    // Clamp against the device's own `maxBufferSize` — Chromium/Dawn caps every backend at
    // Multi-atlas (P2): pass the FULL requested budget through — `pickAtlasLayout` clamps its
    // per-atlas sizer at `maxBufferSize` internally, then allocates up to `MAX_ATLASES`
    // atlases so total VRAM exceeds the single-buffer cap. See
    // `docs/todo/WEBGPU_MULTI_ATLAS_PLAN.md` → Decision 4. When the budget fits in one atlas,
    // `nAtlases = 1` and the behaviour is identical to Phase 1.
    const budget = budgetBytes > 0 ? budgetBytes : DEFAULT_ATLAS_BUDGET
    // The `binding_array<T, N>` runtime clamp is retired (S3 of
    // WEBGPU_MULTI_ATLAS_SHADER_VARIANTS_PLAN.md) — S1 + S2 shipped the shader-variant path
    // that renders correctly without `binding_array` on any N ∈ 1..BRICK_MAX_ATLASES, so
    // limiting the layout picker to N=1 no longer buys anything. `report.bindingArraySupported`
    // stays wired through the probe as advisory (the Settings → WebGPU diagnostic row still
    // shows it) but no longer gates ship. `?maxAtlases=N` remains as a debug override that
    // pins the picker to a specific N regardless of budget — useful for regression testing.
    const urlMaxAtlases = readMaxAtlasesFromUrl()
    // The budget is everything this image puts on the GPU, mask included: room is reserved whenever
    // the image has a segmentation (same rule as the flat renderer's `maskRoom`), so ticking the mask
    // on or off never changes the layout, and a 12 GB pick stays 12 GB with the mask showing.
    const maskRoom = !!withLabels || (meta.labelNames?.length ?? 0) > 0
    const layouts = pickAtlasLayout(brickSize, bpv, nC, budget, limits, urlMaxAtlases,
                                    maskRoom ? LABEL_BPV : 0)
    if (layouts === null) {
      onError?.(`Brick atlas: no layout fits budget ${budget} bytes on this device`)
      return
    }
    // Build every GPU object for an `n`-atlas residency. Runs inside `allocateAtlas`'s awaited
    // 'out-of-memory' scope, so an OOM anywhere in here (intensity atlases, label atlases,
    // staging buffers) is seen by that one pop. Returns the state WITHOUT installing it.
    const buildAtlas = (n: number): AtlasState | null => {
      const layout = layouts[0]
      const textures = createBrickAtlasTextures(device, layouts.slice(0, n), limits, onError)
      if (textures === null) return null
      const texture = textures[0]

      // Global slot ID (Decision 2). PageTable's capacity spans all N atlases; the shader's
      // slot decode still uses layout[0]'s atlasSlotCounts because all layouts are homogeneous.
      const perAtlasCapacity = atlasSlotCapacity(layout)
      const capacity = perAtlasCapacity * textures.length
      const pageTable = new PageTable(capacity)

      // L0 grid is the largest we ever address — allocate the page-table CPU + GPU buffer for it, so a
      // level switch never has to reallocate. Coarser levels index a smaller subrange of the same
      // storage.
      const gridNxL0 = Math.max(1, Math.ceil(meta.nX / brickSize[0]))
      const gridNyL0 = Math.max(1, Math.ceil(meta.nY / brickSize[1]))
      const gridNzL0 = Math.max(1, Math.ceil(zd / brickSize[2]))

      const pageTableCpu = new Uint32Array(gridNxL0 * gridNyL0 * gridNzL0).fill(EMPTY_SLOT)
      const pageTableBuffer = device.createBuffer({
        size: Math.max(16, pageTableCpu.byteLength),   // WebGPU rejects 0-size buffers
        usage: GPUBufferUsage.STORAGE | GPUBufferUsage.COPY_DST,
      })
      // Prev-level fallback buffer: same size + shape as pageTableBuffer, empty until the first
      // level switch copies the current CPU buffer here. Must be bound even when unused — WebGPU
      // won't let a bind-group slot go absent, and `prevValid=0` in the uniform keeps the shader
      // from reading it.
      const prevPageTableCpu = new Uint32Array(gridNxL0 * gridNyL0 * gridNzL0).fill(EMPTY_SLOT)
      const prevPageTableBuffer = device.createBuffer({
        size: Math.max(16, prevPageTableCpu.byteLength),
        usage: GPUBufferUsage.STORAGE | GPUBufferUsage.COPY_DST,
      })

      // Per-N variant (S1). `variantN = textures.length` — the layout picker's N drives which
      // shader we bind against. Label atlases (S2) ride one per intensity atlas; see
      // `createLabelTextures` / `makeBindGroup`.
      const variantN = textures.length
      const labelsEnabled = !!withLabels
      const labelTextures = labelsEnabled ? createLabelTextures(layouts.slice(0, n))
        : Array.from({ length: variantN }, () => noLabelAtlas)
      const bindGroup = makeBindGroup(variantN, textures, pageTableBuffer, prevPageTableBuffer, labelTextures)

      // U3 payload ring — one ArrayBuffer per inflight slot, sized to the full-brick payload
      // (edge bricks fill less; the buffer is oversized rather than shrinking per-fetch). Owned
      // per-atlas so a layout change (level swap, new image) rebuilds it with the new shape;
      // capacity equals `MAX_INFLIGHT` because that's the caller's admission cap.
      const payloadRing = createBrickPayloadRing({
        capacity: MAX_INFLIGHT,
        payloadBytes: brickPayloadBytes(layout),
      })

      return {
        layout, layouts: layouts.slice(0, n), texture, textures, perAtlasCapacity, payloadRing, pageTable,
        gridNx: gridNxL0, gridNy: gridNyL0, gridNz: gridNzL0,     // start at L0
        gridNxL0, gridNyL0, gridNzL0,
        pageTableBuffer, pageTableCpu, pageTableDirty: true,
        prevPageTableBuffer, prevPageTableCpu, prevPageTableDirty: true,   // upload the empty state
        prevGridNx: 0, prevGridNy: 0, prevGridNz: 0,
        prevLevel: undefined,
        bindGroup,
        currentLevel: undefined,
        labelTextures, labelsEnabled, maskRoom, labelSrc: '', labelOf: new Array<string | undefined>(capacity),
        variantN,
      }
    }

    // Allocate, then install. Two things make the obvious synchronous `createTexture` OOM on a
    // card with room to spare:
    //  - Dawn frees a destroyed texture's VkDeviceMemory only once the GPU has retired the work
    //    that used it. Re-creating straight after `dropAtlas()` (every 2D↔3D toggle: the brick
    //    shape changes) needs old + new resident at once — 24 GB for a 12 GB cache. So when
    //    an atlas was just dropped, release its memory first (`retireDestroyed`).
    //  - Other tenants (the desktop, another tab, a CUDA job) own VRAM WebGPU can't see. So an
    //    OOM steps down one atlas and retries, rather than failing the brick renderer outright;
    //    only a single atlas failing reaches `onError` (→ the flat fallback in ViewerWindow).
    const allocateAtlas = async (): Promise<void> => {
      if (hadAtlas) await retireDestroyed(device)
      let lastErr = ''
      for (let n = layouts.length; n >= 1; n--) {
        if (gen !== allocGen || destroyed) return
        device.pushErrorScope('out-of-memory')
        const palAtBuild = pal
        const next = buildAtlas(n)
        const oom = await device.popErrorScope()
        if (gen !== allocGen || destroyed || next === null) {
          if (next !== null) destroyAtlasState(next)
          return
        }
        if (oom === null) {
          if (n < layouts.length) {
            console.warn(`Brick atlas: ${layouts.length} atlases did not fit in VRAM; using ${n}`)
          }
          atlas = next
          // a `setLabelTable` during the OOM-scope await destroyed the texture `next` was bound with
          if (palAtBuild !== pal) setLabelTextures(next, next.labelTextures, next.labelsEnabled)
          uniform.nch = nC
          // The mask may have changed while this allocated (`setBrickSource` runs right after
          // `setImage`), so the label atlases are reconciled against the source now.
          syncLabelAtlas()
          needsRedraw?.()
          return
        }
        lastErr = oom.message
        destroyAtlasState(next)
        await retireDestroyed(device)   // let the failed attempt's memory go too
      }
      onError?.(`Brick atlas: ${lastErr}`)
    }
    void allocateAtlas()
  }

  const writePageTable = () => {
    if (atlas === null) return
    if (atlas.pageTableDirty) {
      device.queue.writeBuffer(atlas.pageTableBuffer, 0, atlas.pageTableCpu)
      atlas.pageTableDirty = false
    }
    if (atlas.prevPageTableDirty) {
      device.queue.writeBuffer(atlas.prevPageTableBuffer, 0, atlas.prevPageTableCpu)
      atlas.prevPageTableDirty = false
    }
  }

  /** Flat grid index at the CURRENT level. Matches the shader's `(bz * nBy + by) * nBx + bx`. */
  const gridIndex = (a: AtlasState, bx: number, by: number, bz: number): number =>
    (bz * a.gridNy + by) * a.gridNx + bx

  /** Eviction rank while playing — higher goes first; `undefined` (not playing) = plain LRU.
   *  Order: off-screen or other-level bricks, then by frames until next drawn
   *  (`nextUseDistance`), and never the timepoints the shader draws or hole-fills from. */
  const playbackVictimRank = (): ((e: PageTableEntry) => number) | undefined => {
    if (playback === null || atlas === null) return undefined
    const hint = playback
    const level = atlas.currentLevel
    return e => {
      const b = e.brick
      if (b.t === boundT || b.t === displayT || b.t === prevDisplayT) return -Infinity
      if (b.level !== level || !viewportPositions.has(viewportPosKey(b))) return Infinity
      return nextUseDistance(b.t, boundT, hint)
    }
  }

  /** Kick a fetch for one scheduled brick unless one is already in flight for that key. On arrival
   *  the bytes are checked against the CURRENT scheduler state: if the level changed or the brick
   *  was evicted before the response landed, the payload is dropped silently — a slot the eviction
   *  freed must not be overwritten with stale bytes. */
  const kickFetch = (brick: VirtualBrick): void => {
    if (currentMeta === null || source === null || atlas === null) return
    const key = brickKey(brick)
    if (inflight.has(key)) return
    // Two-tier backpressure: total inflight ≤ MAX_INFLIGHT (16) AND non-boundT inflight ≤
    // MAX_INFLIGHT_BG (8). Reserving 8 slots for boundT means a stop→scrub gets its new-boundT
    // bricks on the wire the same tick, without cancelling a still-useful prefetch. Skipped kicks
    // retry next tick — that path is unchanged. See `shouldAdmitKick`.
    if (!shouldAdmitKick(inflight.keys(), brick.t, boundT, MAX_INFLIGHT, MAX_INFLIGHT_BG)) return
    const layout = atlas.layout
    const url = brickSlabUrl(source, brick, layout.channelsPerBrick, layout.brickSizeVox, currentZLo)
    const ac = new AbortController()
    inflight.set(key, ac)
    void fetchBrick(url, currentMeta, layout.channelsPerBrick, layout.brickSizeVox, ac.signal,
                    atlas.payloadRing)
      .then(payload => {
        // The atlas or the level could have changed while the request was in flight — drop the
        // bytes rather than writing them into a slot that no longer represents this brick.
        // Only our own entry: after a source/level switch cleared the map, a new fetch for the same
        // key may own it, and dropping that one leaves the next switch unable to abort it.
        if (inflight.get(key) === ac) inflight.delete(key)
        // Nudge the frame pump BEFORE any early-return path. `tickScheduler` runs inside `draw`,
        // and `draw` only fires on `frame.redraw`. Every early-return here (bad payload,
        // destroyed, level mismatch) skips the success-path `needsRedraw` below — so if all the
        // in-flight fetches took an early-return path, the pump never woke and the scheduler
        // never re-issued the missing bricks. "12 inflight forever, 5 missing, doesn't do
        // anything". rAF-coalesced, so calling it always is cheap.
        needsRedraw?.()
        if (payload === null) return
        // Any early return past this point MUST call `payload.release()` — the leased ring
        // buffer stays out of circulation until then, and forgetting to release leaks a slot
        // per drop until the atlas rebuilds (level swap, unmount).
        if (destroyed || atlas === null) { payload.release(); return }
        if (atlas.currentLevel !== brick.level) { payload.release(); return }
        // Insert with the tiered stamp so a boundT brick is protected the moment it lands,
        // not a tick later. Under overload the next `insertOrEvictLru` may fire from another
        // arrival before the next tick — without this, a freshly-arrived boundT brick has
        // `lastUsed = frameNow` and can be evicted by the next arrival within the same frame.
        const arrivalStamp = brick.t === boundT ? frameNow + BOUND_T_TOUCH_BIAS : frameNow
        const result = atlas.pageTable.insertOrEvictLru(brick, arrivalStamp, playbackVictimRank())
        const evictedIdx = result.evictedKey === null ? -1 :
          gridIndexOfKey(atlas, result.evictedKey)
        // Edge bricks: server clamps xTo/yTo/zTo to store bounds; pad the response back up to the
        // full slot so writeTexture takes the same-shape argument for every brick. The padded
        // voxels are never sampled — the shader skips vi.x/y/z >= p.dims.x/y/z — so their contents
        // don't matter. Z-edge kicks in when nZ isn't a brickZ multiple (SRPabw, nZ=193, brickZ=128:
        // the bz=1 brick comes back nz=65 and used to be rejected → constant refetch loop).
        const [ebx, eby, ebz] = atlas.layout.brickSizeVox
        const isEdge = payload.shape.nx !== ebx || payload.shape.ny !== eby
                    || payload.shape.nz !== ebz
        // Non-edge: pass the leased buffer's view straight to `writeBrick` (no memcpy).
        // Edge: allocate a padded output; the leased buffer's contents are copied out inside
        // `padBrickPayload`, so it can be released as soon as that returns (see below). U6 in
        // WEBGPU_UPLOAD_PATH_PLAN.md — folding this allocation into the ring needs a second
        // buffer per slot; not worth it for the edge-only path.
        const brickBytes: Uint8Array = isEdge
          ? new Uint8Array(padBrickPayload(payload.bytes, payload.shape, [ebx, eby, ebz], atlas.layout.bytesPerVoxel))
          : payload.bytes
        const writeT0 = onBrickWritten !== null ? performance.now() : 0
        // Multi-atlas slot decode (Decision 2): global slot ID → (atlasIndex, localSlot).
        // In Phase 2 the shader still binds `textures[0]`; a brick that lands in
        // `textures[1..]` gets its bytes uploaded (so the LRU still evicts it correctly and a
        // future promotion into atlas[0] costs no refetch) but the shader can't sample it, so
        // it renders as if it weren't resident. See docstring on `AtlasState` above.
        const atlasIndex = Math.floor(result.entry.slot / atlas.perAtlasCapacity)
        const localSlot = result.entry.slot % atlas.perAtlasCapacity
        const ok = atlas.textures[atlasIndex].writeBrick(localSlot, brickBytes)
        if (onBrickWritten !== null && ok) {
          onBrickWritten(performance.now() - writeT0, brickBytes.byteLength)
        }
        if (!ok) {
          atlas.pageTable.evict(key)
          payload.release()
          return
        }
        // pageTableCpu is the SHADER's map: it can only address ONE timepoint at a time (the one
        // `boundT` names). A prefetch brick — one whose t is ahead of `boundT` — goes into the
        // atlas + pageTable (so LRU keeps it warm) but does NOT rewrite pageTableCpu; when the
        // caller later `show()`s that t, `show` rebuilds pageTableCpu from resident entries and
        // the prefetched bricks light up instantly. Also gate on the current level, since a level
        // switch could have flipped between the request and the arrival.
        // Gate on DISPLAYT (what pageTableCpu currently reflects), not boundT. When boundT has
        // moved ahead of displayT (scrub past residency), a brick landing at the new boundT must
        // NOT be written into pageTableCpu — that's still showing displayT. tickScheduler's
        // auto-advance picks up the readiness threshold on the next tick and rebuilds.
        const forVisibleFrame = brick.t === displayT && brick.level === atlas.currentLevel
        // The eviction wipe MUST be gated on t/level too. `evictedIdx` is a `(bx,by,bz)` grid
        // index and ignores t — but pageTableCpu[idx] is what the shader will sample for the
        // displayT brick at that grid position, and a resident displayT brick very often shares
        // (bx,by,bz) with the evicted brick (the tick loop prefetches the SAME viewport bricks
        // across t, so a cross-t eviction here is the common case, not an edge case). Wiping
        // unconditionally would clobber a live displayT reference and paint EMPTY_SLOT — read as
        // "half the bricks aren't loaded" even though the atlas still holds every one of them.
        // Only wipe when the eviction actually removes the displayT brick at that position.
        const evictedBrick = evictedIdx >= 0 ? parseBrickKey(result.evictedKey!) : null
        const evictedWasVisible = evictedBrick !== null
          && evictedBrick.t === displayT
          && evictedBrick.level === atlas.currentLevel
        if (evictedWasVisible) atlas.pageTableCpu[evictedIdx] = EMPTY_SLOT
        // Prev-level eviction: `prevPageTableCpu` may still index this slot at a different grid
        // position (the OLD level's grid). If we don't wipe it, the shader's fallback lookup will
        // return the slot number and sample the FRESH brick's bytes with prev-level coords —
        // producing a scrambled block. Ring-halo-of-blank pattern (screenshot #32,
        // 2026-08-29). Prev-level touch loop in `tickScheduler` should keep this rare, but the
        // wipe is the safety net for when the atlas genuinely runs out.
        if (evictedBrick !== null
            && atlas.prevLevel !== undefined
            && evictedBrick.level === atlas.prevLevel
            && evictedBrick.t === displayT) {
          const pIdx = prevGridIndexOfBrick(atlas, evictedBrick)
          if (pIdx >= 0) {
            atlas.prevPageTableCpu[pIdx] = EMPTY_SLOT
            atlas.prevPageTableDirty = true
          }
        }
        if (forVisibleFrame) {
          atlas.pageTableCpu[gridIndex(atlas, brick.bx, brick.by, brick.bz)] = result.entry.slot >>> 0
          atlas.pageTableDirty = true
        } else if (evictedWasVisible) {
          atlas.pageTableDirty = true
        }
        // Grow `seenMax` from the actual bytes we just received — same discipline the flat
        // renderer runs in `uploadFrame`. Compute on the RAW (un-padded) payload: padded regions
        // are zeros and never contribute to max, so it doesn't matter, but the raw shape lets us
        // walk fewer bytes on edge bricks.
        if (onBrickLoaded !== null) {
          const bpv = atlas.layout.bytesPerVoxel
          const perChBytes = payload.shape.nz * payload.shape.ny * payload.shape.nx * bpv
          const perChannelMax: number[] = []
          for (let ci = 0; ci < payload.shape.nc; ci++) {
            // Slice on the underlying ArrayBuffer (with the view's offset) — `slabView` does
            // `new Uint16Array(buf)` on r16uint, which reinterprets bytes; `new Uint16Array`
            // over a Uint8Array numerically-copies instead, so we can't hand `.slice()` on the
            // typed-array view through. `.buffer.slice()` copies just this channel's bytes.
            const off = payload.bytes.byteOffset + ci * perChBytes
            // Cast: our ring allocates plain ArrayBuffers, so payload.bytes.buffer is one too;
            // Uint8Array's `.buffer` is typed `ArrayBuffer | SharedArrayBuffer` in the DOM lib.
            const slice = (payload.bytes.buffer as ArrayBuffer).slice(off, off + perChBytes)
            perChannelMax.push(slabMax(slabView(slice, bpv), payload.shape.nx))
          }
          onBrickLoaded(perChannelMax)
        }
        // Done reading payload — return the leased buffer to the ring so the next fetch can
        // use it. writeBrick already synchronously copied bytes into the GPU staging area
        // (writeBuffer/writeTexture semantics), and the padded copy (edge case) is a fresh
        // ArrayBuffer, not the leased one.
        payload.release()
        // Its mask, into the same slot. Fire-and-forget: a mask miss must not stall the image path.
        kickLabelFetch(brick, result.entry.slot)
        // Fetched between frames — the caller has to paint again for the new slot to show up.
        needsRedraw?.()
      })
      .catch(() => {
        if (inflight.get(key) === ac) inflight.delete(key)   // ours only — see `.then` above
        // Same reason as the `.then()` early-return needsRedraw: without it, a burst of failed
        // fetches leaves the frame pump quiescent and `tickScheduler` never re-issues them.
        needsRedraw?.()
      })
  }

  /** Fetch one brick's mask into the label atlas, at the SAME slot as its intensity twin, so the
   *  shader's one page-table lookup gates both. Fired when the intensity lands, and by the tick loop's
   *  backfill for bricks already resident when the mask was ticked on or switched. A failure is
   *  remembered for this mask (`labelFailed`) and the brick draws without an outline.
   *
   *  The bytes are dropped if, by arrival, the slot holds another brick, or the label atlas was
   *  swapped (`labelGen`) — a write into a destroyed atlas would be a validation error. */
  const kickLabelFetch = (brick: VirtualBrick, slot: number): void => {
    const a = atlas
    if (a === null || !a.labelsEnabled || a.labelSrc === '' || !source?.labelName) return
    const key = brickKey(brick)
    if (labelInflight.has(key) || labelFailed.has(key)) return
    const gen = labelGen
    const layout = a.layout
    const url = brickLabelSlabUrl(source, source.labelName, brick, layout.brickSizeVox, currentZLo)
    const ac = new AbortController()
    labelInflight.set(key, ac)
    void fetchLabelBrick(url, layout.brickSizeVox, ac.signal).then(payload => {
      if (labelInflight.get(key) === ac) labelInflight.delete(key)
      // The backfill issues its next batch from the tick loop, which runs on a redraw.
      needsRedraw?.()
      if (destroyed || atlas !== a || gen !== labelGen || !a.labelsEnabled) return
      if (payload === null) { if (!ac.signal.aborted) labelFailed.add(key); return }
      const entry = a.pageTable.get(key)
      if (entry === undefined || entry.slot !== slot) return
      const [ebx, eby, ebz] = layout.brickSizeVox
      const isEdge = payload.shape.nx !== ebx || payload.shape.ny !== eby
                  || payload.shape.nz !== ebz
      // Pad through the same helper as intensity — u32 is 4 bytes/voxel, and the helper's per-c/z/y
      // copy is bpv-agnostic. nc = 1 here.
      const brickBytes: Uint8Array = isEdge
        ? new Uint8Array(padBrickPayload(payload.bytes, payload.shape, [ebx, eby, ebz], 4))
        : payload.bytes
      // Global slot → (atlasIndex, localSlot), the same decode `writeBrick` routes intensity bytes
      // by (Decision 2 of WEBGPU_MULTI_ATLAS_PLAN.md). Labels have no channel stacking — slot
      // origin z is `sz * brickZ`.
      const atlasIndex = Math.floor(slot / a.perAtlasCapacity)
      const localSlot = slot % a.perAtlasCapacity
      const [sxCount, syCount] = layout.atlasSlotCounts
      const sx = localSlot % sxCount
      const sy = Math.floor(localSlot / sxCount) % syCount
      const sz = Math.floor(localSlot / (sxCount * syCount))
      device.queue.writeTexture(
        { texture: a.labelTextures[atlasIndex]!, origin: [sx * ebx, sy * eby, sz * ebz] },
        brickBytes,
        { bytesPerRow: ebx * 4, rowsPerImage: eby },
        [ebx, eby, ebz],
      )
      a.labelOf[slot] = key
    })
  }

  /** Reverse `brickKey` back to its grid index. Uses the resident entry first (cheap) and falls
   *  back to parsing the string form when the entry has ALREADY been evicted — which happens on
   *  the insertOrEvictLru path, since the page table drops the LRU before it hands back the key. */
  const gridIndexOfKey = (a: AtlasState, key: string): number => {
    const entry = a.pageTable.get(key)
    const brick = entry?.brick ?? parseBrickKey(key)
    if (brick === null) return -1
    if (brick.bx >= a.gridNx || brick.by >= a.gridNy || brick.bz >= a.gridNz) return -1
    return gridIndex(a, brick.bx, brick.by, brick.bz)
  }

  /** Prev-page-table index for a brick belonging to the PREV level. Same shape as `gridIndex`,
   *  but with `prevGridNx/Ny` — the OLDER level's grid dims that `prevPageTableCpu` was written
   *  for. Returns -1 if the brick doesn't belong in the prev grid (out-of-range coord or the
   *  prev grid isn't set up yet). */
  const prevGridIndexOfBrick = (a: AtlasState, brick: VirtualBrick): number => {
    if (a.prevGridNx <= 0 || a.prevGridNy <= 0 || a.prevGridNz <= 0) return -1
    if (brick.bx >= a.prevGridNx || brick.by >= a.prevGridNy || brick.bz >= a.prevGridNz) return -1
    return (brick.bz * a.prevGridNy + brick.by) * a.prevGridNx + brick.bx
  }

  /** Drive one scheduler tick: build view + world, resolve missing/evicted bricks, kick fetches.
   *  Runs before the frame's uniform + draw so the page-table upload later carries every eviction
   *  this tick decided on. */
  /** Rebuild `pageTableCpu` from the atlas residency at `displayT` at the current level. Called
   *  whenever displayT changes (`show(t)` on ready, or `tickScheduler`'s auto-advance). Pure
   *  re-index — no fetches, no atlas mutation. */
  const rebuildPageTableForDisplayT = (): void => {
    if (atlas === null || displayT < 0) return
    atlas.pageTableCpu.fill(EMPTY_SLOT)
    for (const entry of atlas.pageTable.entries()) {
      if (entry.brick.t !== displayT || entry.brick.level !== atlas.currentLevel) continue
      const bx = entry.brick.bx, by = entry.brick.by, bz = entry.brick.bz
      if (bx >= atlas.gridNx || by >= atlas.gridNy || bz >= atlas.gridNz) continue
      atlas.pageTableCpu[gridIndex(atlas, bx, by, bz)] = entry.slot >>> 0
    }
    // Frankenstein hole-fill: for every CORE viewport brick still EMPTY at displayT, sample
    // the same grid position at `prevDisplayT`. The atlas still holds those bricks (they were
    // just used a frame ago and are LRU-warm); pointing pageTableCpu at their slots makes the
    // shader render "the last frame's data at that spot" for the hole, instead of black. The
    // fresh bricks replace them slot-by-slot as they land. Touch each borrowed brick with the
    // prev-level bias so an eviction between now and the next fetch doesn't yank a slot the
    // shader is actively drawing from.
    if (prevDisplayT >= 0 && prevDisplayT !== displayT
        && currentMeta !== null && atlas.currentLevel !== undefined) {
      const lvl = atlas.currentLevel
      const aspect = Math.max(canvas.width, 1) / Math.max(canvas.height, 1)
      const world = brickWorldFromMeta(currentMeta, atlas.layout.brickSizeVox, currentZDepth)
      const view = viewportAt(currentMeta, displayT, aspect)
      const scheduled = bricksIntersectingViewport(view, world, lvl)
      for (const s of scheduled) {
        if (s.ring !== 0) continue
        const bx = s.brick.bx, by = s.brick.by, bz = s.brick.bz
        if (bx >= atlas.gridNx || by >= atlas.gridNy || bz >= atlas.gridNz) continue
        const idx = gridIndex(atlas, bx, by, bz)
        if (atlas.pageTableCpu[idx] !== EMPTY_SLOT) continue
        const prevKey = brickKey({ t: prevDisplayT, level: lvl, bx, by, bz })
        const prevEntry = atlas.pageTable.get(prevKey)
        if (prevEntry !== undefined) {
          atlas.pageTableCpu[idx] = prevEntry.slot >>> 0
          // Touch with plain `frameNow`, NOT `frameNow + PREV_TOUCH_BIAS`. The prev-LEVEL bias
          // is legit because those bricks anchor the shader's fallback until replaced (small
          // fixed set, held indefinitely). Prev-T bricks are transient — a full set per t —
          // and biasing them at 1e9 permanently privileges them over CURRENT-t landings
          // (frameNow ~1500). LRU then evicts the freshly-arrived boundT bricks to make room
          // for MORE prev-t and prefetch, atlas can't accumulate at the current t, chip stays
          // at "24 res / 57 needed" while bytes burn. Plain frameNow
          // keeps prev-t bricks LRU-fresh for this frame; next scrub they naturally age out.
          atlas.pageTable.touch(prevKey, frameNow)
        }
      }
    }
    atlas.pageTableDirty = true

    // Rebuild prev-pageTable to name prev-level residents at the NEW displayT. Without this,
    // prev-pageTable stays frozen at whatever displayT the last level swap snapshotted (line
    // 951's `set(pageTableCpu)`) — so a play-past-swap shows the swap-time frame as a still
    // image "on top", masking any newly-arriving prev-level bricks for the current displayT
    // Also updates when `rebuildPageTableForDisplayT` is called at swap (line 971), which then
    // supersedes the swap-time snapshot at 951 — that snapshot is kept for the case where
    // pageTable holds nothing at displayT yet (fallback: name the empty state).
    if (atlas.prevLevel !== undefined && atlas.prevGridNx > 0) {
      atlas.prevPageTableCpu.fill(EMPTY_SLOT)
      for (const entry of atlas.pageTable.entries()) {
        if (entry.brick.t !== displayT || entry.brick.level !== atlas.prevLevel) continue
        const pIdx = prevGridIndexOfBrick(atlas, entry.brick)
        if (pIdx < 0) continue
        atlas.prevPageTableCpu[pIdx] = entry.slot >>> 0
      }
      atlas.prevPageTableDirty = true
    }
  }

  /** True when every CORE viewport brick at `t` is resident. Called from `show(t)` and
   *  `hasTimepoint(t)` so the play loop can hold on the previous frame instead of advancing
   *  into a half-loaded one. Halo bricks are NOT required — they're prefetch, and demanding
   *  them would stall playback on a viewport that hasn't fully warmed the ring yet, which is
   *  the usual state during scrub.
   *
   *  Not free: rebuilds the intersect list every call. Called at most once per frame for
   *  `show`, once per playback tick for `hasTimepoint` — a few hundred grid entries either way.
   *  Cheap in absolute terms, but worth not calling in a per-brick hot loop. */
  /** The scheduler's viewport for timepoint `t` — over the SHOWN box, placed on the held bricks it
   *  reads (`brickViewportFromCamera`'s `zOffsetPlanes`). */
  const viewportAt = (meta: ViewerMeta, t: number, aspect: number) => {
    const sb = shownBox()
    return brickViewportFromCamera(camState, meta, t, canvas.height, aspect, sb.n, uniform.ortho, sb.off)
  }

  const coreBricksResident = (t: number): boolean => {
    if (atlas === null || currentMeta === null) return false
    const aspect = Math.max(canvas.width, 1) / Math.max(canvas.height, 1)
    const world = brickWorldFromMeta(currentMeta, atlas.layout.brickSizeVox, currentZDepth)
    const view = viewportAt(currentMeta, t, aspect)
    const scheduled = bricksIntersectingViewport(view, world, atlas.currentLevel ?? 0)
    for (const s of scheduled) {
      if (s.ring !== 0) continue
      if (!atlas.pageTable.has(brickKey(s.brick))) return false
    }
    return true
  }

  const tickScheduler = (): void => {
    if (atlas === null || currentMeta === null) return
    frameNow += 1
    // Auto-advance displayT under the same rule as show(t): promote when boundT is ready OR
    // when the OLD displayT's bricks are no longer drawable (evicted, moved out of viewport).
    // The "OR !displayDrawable" clause exists because a scrub-then-play-then-stop sequence can
    // leave displayT pointing at a t whose bricks were LRU-evicted while playback moved past
    // — without this the shader draws a fully black canvas from an all-EMPTY pageTableCpu
    //. `onDisplayAdvanced` signals ViewerWindow so `shownT` (overlays)
    // stays in sync with what the volume is drawing.
    if (boundT !== displayT) {
      // Snap-advance: displayT tracks boundT immediately. Any brick position still empty at the
      // new displayT falls back to the same position at prevDisplayT via
      // rebuildPageTableForDisplayT's hole-fill pass — the shader draws prev-t data for holes
      // rather than a stale full frame or a black frame.
      prevDisplayT = displayT
      displayT = boundT
      rebuildPageTableForDisplayT()
      onDisplayAdvanced?.(displayT)
    }
    const aspect = Math.max(canvas.width, 1) / Math.max(canvas.height, 1)
    const world = brickWorldFromMeta(currentMeta, atlas.layout.brickSizeVox, currentZDepth)
    const view = viewportAt(currentMeta, boundT, aspect)
    const residentKeys = new Set(atlas.pageTable.entries().map(e => brickKey(e.brick)))
    const decRaw = scheduleBricks(view, world, residentKeys, atlas.currentLevel, levelFloor, schedulerKnobs)

    // Bootstrap-to-floor: on the very first swap (currentLevel is undefined), force the initial
    // level to `floor` regardless of what SSE picked. Every subsequent swap will then have a
    // populated prev-page-table to fall back on — no "flash of black" during initial load while
    // finer bricks are still fetching, because the shader can sample the floor bricks for holes.
    // Floor is cheap: at the coarsest level of the pyramid, a store like SispLk needs 4 bricks
    // for full coverage. Once floor is stable, the hold-going-finer gate lets SSE take over.
    const isFirstSwap = atlas.currentLevel === undefined
    const bootstrapLevel = levelFloor !== undefined
      ? Math.max(0, Math.min(world.nLevels - 1, Math.floor(levelFloor)))
      : world.nLevels - 1
    const dec = isFirstSwap ? { ...decRaw, level: bootstrapLevel } : decRaw

    // Hold-going-finer: only advance to a finer level once the CURRENT level is fully resident
    // at the viewport. Otherwise a rapid zoom cascades L5→L3→L1→... and each swap's prev-page-
    // table snapshot is partial. Two swaps deep the shader has nowhere to fall back to — the
    // "black rectangle in the middle" symptom observed 2026-08-29. Coarser is always allowed
    // (going the other way is a viewport-widening move; the coarser bricks are cheap and the
    // prev-page-table is definitionally more complete). Initial `undefined → floor` always fires.
    const goingFiner = atlas.currentLevel !== undefined && dec.level < atlas.currentLevel
    const currentStable = atlas.currentLevel !== undefined && coreBricksResident(displayT)
    const swapAllowed = atlas.currentLevel !== dec.level
      && (!goingFiner || !holdFinerEnabled || currentStable)
    // Level switch: MOVE the current page table into the prev-level slot (both CPU + GPU-side)
    // so the shader can keep sampling old-level bricks until the new-level bricks land. The atlas
    // slots don't change — they hold whatever bricks are LRU-warm — so the prev page table just
    // re-indexes into the same texture. The PageTable object stays too: its entries still name
    // real slots, they're just now indexed by the OLDER grid dims.
    if (swapAllowed) {
      // DON'T abort inflight: the requests are already on the wire, and cancelling only stops
      // the CLIENT waiting — the server still ships the bytes. Let them land; the arrival
      // guard (`atlas.currentLevel !== brick.level`) discards stale-level bytes silently, and
      // an in-progress fetch for the LEVEL we're leaving might still be useful if the camera
      // zooms back. Measured 2026-08-29: abort-on-swap combined with SSE hysteresis was the
      // primary cause of the "blank canvas, never backfills" symptom on Dml3RG scrub.
      // Only promote current → prev when there IS a current level (skip the initial
      // undefined → 0 transition, which has nothing worth keeping around).
      if (atlas.currentLevel !== undefined) {
        atlas.prevPageTableCpu.set(atlas.pageTableCpu)
        atlas.prevPageTableDirty = true
        atlas.prevGridNx = atlas.gridNx
        atlas.prevGridNy = atlas.gridNy
        atlas.prevGridNz = atlas.gridNz
        atlas.prevLevel = atlas.currentLevel
      }
      const scale = Math.pow(2, dec.level)
      const [bx, by, bz] = atlas.layout.brickSizeVox
      atlas.gridNx = Math.max(1, Math.ceil(currentMeta.nX / (bx * scale)))
      atlas.gridNy = Math.max(1, Math.ceil(currentMeta.nY / (by * scale)))
      atlas.gridNz = Math.max(1, Math.ceil(currentZDepth / (bz * scale)))
      atlas.currentLevel = dec.level
      // Rebuild pageTableCpu from any bricks already resident at the NEW level. Without this,
      // a zoom-out-then-zoom-in leaves earlier L0 bricks in the atlas (still in `pageTable`)
      // but with pageTableCpu[gridIndex] == EMPTY_SLOT — the fetch loop's `has(key)` check
      // skips them, so they never get re-written and the shader falls back to prev-level (or
      // black) at their positions. screenshot #37/#38: "when i zoom in some bricks go
      // blank. but it thinks these were already loaded". `rebuildPageTableForDisplayT` clears
      // to EMPTY_SLOT then re-populates for the current (displayT, currentLevel) entries.
      rebuildPageTableForDisplayT()
    }
    // Keep prev-level bricks LRU-warm. The shader's fallback path samples them for holes in the
    // current level — but they're NATURALLY the oldest bricks in the atlas after a level swap,
    // so plain LRU picks them as eviction victims first. Ring-halo-of-blank pattern from #32:
    // as L0 bricks arrived, they LRU-evicted L1 (prev) bricks, and the fallback lookup returned
    // slots now holding unrelated L0 data → shader read empty. Between-tick arrivals mean the
    // brick that JUST arrived and everything currentLevel that fetch loop touched below have
    // `lastUsed = frameNow` — so does prev-level if we touch them with the same stamp. Ties are
    // broken by iteration order in `evictLru`, which is arbitrary. Bumping prev's stamp WELL
    // past `frameNow` gives them strictly-fresher ordering so no arbitrary tie-break can pick
    // them. Screenshot #35: at L0 with 176 residents and 0 inflight, the centre still went
    // black — a between-tick arrival tied with L1 (prev) and the arbitrary tie-break picked
    // the L1 core, wiping the fallback.
    if (atlas.prevLevel !== undefined) {
      // Only protect prev-level bricks the shader can ACTUALLY fall back to right now: same
      // level (already gated) AND same displayT (prev-pageTable is a snapshot of pageTableCpu
      // at swap time, which reflects the OLD displayT after swap and gets updated to reflect
      // the NEW displayT on show(t) via rebuildPageTableForDisplayT). Prev-level residents at
      // OTHER t's have no defensive value — the shader can't reach them. Blanket-protecting
      // them (the previous behavior) caused the "roulette wheel" symptom on // VJy1Nx: after a zoom-in swap from L2→L0, 441 L2 residents from a prior scrub across
      // 62 timepoints all had PREV_TOUCH_BIAS applied every tick. Any L0 boundT arrival landed
      // at BOUND_T_TOUCH_BIAS (5e8) < PREV_TOUCH_BIAS (1e9), then became LRU victim on the
      // next L0 arrival — bricks flickering in and out one at a time on an L2 background.
      for (const e of atlas.pageTable.entries()) {
        if (e.brick.level === atlas.prevLevel && e.brick.t === displayT) {
          atlas.pageTable.touch(brickKey(e.brick), frameNow + PREV_TOUCH_BIAS)
        }
      }
    }
    // No proactive eviction on same-level ticks: `dec.toEvict` names only bricks not scheduled at
    // `boundT`, but the prefetch loop below fills the atlas with bricks at other `t` values that
    // scheduleBricks doesn't know about. Actively dropping them here would evict our own prefetch
    // work every tick. LRU handles cache pressure once the atlas actually fills, and the atlas is
    // big enough (thousands of slots) that pressure is rare in practice.

    // Load list — closer to the camera first (scheduler sorted by core-then-distance). Touch the
    // ones already resident so they're LRU-fresh; kick fetches for the misses. The scheduled
    // brick set is the same shape for every `t` — only `brick.t` differs — so we re-use it for
    // the prefetch timepoints, dropping duplicates via `brickKey`.
    //
    // Touch stamp is tiered: boundT bricks (the ones the shader is DRAWING) get
    // `frameNow + BOUND_T_TOUCH_BIAS` so LRU never picks them under an arbitrary tie-break;
    // prefetch t's get plain `frameNow`. When the atlas is at capacity (prefetch × scheduled >
    // atlas.slotCapacity, e.g. Dml3RG at cacheMB=2048), the untouched-this-tick prefetch bricks
    // now die BEFORE any current-render brick, preventing the rectangular black holes symptom
    // observed 2026-09-02. Prefetch churn under overload continues (expected — want > atlas);
    // this fix only stops that churn from bleeding into the visible frame.
    const scheduled = bricksIntersectingViewport(view, world, atlas.currentLevel ?? 0)
    viewportPositions = new Set(scheduled.map(s => viewportPosKey(s.brick)))
    const ts = [boundT]
    for (const pt of prefetchTs) if (pt !== boundT) ts.push(pt)
    for (const pt of ts) {
      const touchStamp = pt === boundT ? frameNow + BOUND_T_TOUCH_BIAS : frameNow
      for (const s of scheduled) {
        const brickAtT: VirtualBrick = { ...s.brick, t: pt }
        const k = brickKey(brickAtT)
        if (atlas.pageTable.has(k)) { atlas.pageTable.touch(k, touchStamp); continue }
        if (inflight.has(k)) continue
        kickFetch(brickAtT)
      }
    }
    // Mask backfill: resident bricks whose mask is not the one on screen — after the mask was ticked
    // on or switched, every one of them. The timepoint on screen first, then outward, a few at a time,
    // so the movie already in the atlas gets its mask without refetching a single channel.
    if (atlas.labelsEnabled && atlas.labelSrc !== '' && labelInflight.size < MAX_LABEL_INFLIGHT) {
      const next = labelBackfill(
        atlas.pageTable.entries(), atlas.labelOf, displayT, atlas.currentLevel,
        k => labelInflight.has(k) || labelFailed.has(k), MAX_LABEL_INFLIGHT - labelInflight.size)
      for (const e of next) kickLabelFetch(e.brick, e.slot)
    }
  }

  /** Fill brick (0,0,0) with a synthetic ramp — every channel gets the same ramp so you can see
   *  the box + the colour wheel at once. Costs one atlas write; the LRU still owns the slot so
   *  a real fetch in P5c can evict it cleanly. */
  const uploadTestPattern = () => {
    if (atlas === null || !testPattern) return
    const { layout, texture, pageTable, pageTableCpu } = atlas
    const [bx, by, bz] = layout.brickSizeVox
    const nC = layout.channelsPerBrick
    const bpv = layout.bytesPerVoxel
    const bytes = new Uint8Array(bx * by * bz * nC * bpv)
    const stride = bx * by * bz * bpv
    // A diagonal ramp so screen orientation is visible: x builds R, y builds G, z builds B.
    // Same ramp per channel — the shader adds a per-channel colour on top, so channels aren't
    // indistinguishable.
    for (let c = 0; c < nC; c++) {
      for (let z = 0; z < bz; z++) {
        for (let y = 0; y < by; y++) {
          for (let x = 0; x < bx; x++) {
            const t = ((x / Math.max(bx - 1, 1))
                     + (y / Math.max(by - 1, 1))
                     + (z / Math.max(bz - 1, 1))) / 3.0
            const v = bpv === 2 ? Math.floor(t * 65535) : Math.floor(t * 255)
            const off = c * stride + ((z * by + y) * bx + x) * bpv
            if (bpv === 2) { bytes[off] = v & 0xFF; bytes[off + 1] = (v >> 8) & 0xFF }
            else { bytes[off] = v }
          }
        }
      }
    }
    const result = pageTable.insertOrEvictLru({ t: boundT, level: 0, bx: 0, by: 0, bz: 0 }, 1)
    const ok = texture.writeBrick(result.entry.slot, bytes)
    if (!ok) return
    // Grid index for brick (0,0,0) is 0 regardless of grid size.
    pageTableCpu[0] = result.entry.slot >>> 0
    atlas.pageTableDirty = true
  }

  /** The channel lens (`setLens`), written with every uniform push. */
  let lens: ViewerLens | null = null
  const writeUniform = (widthOverride?: number, heightOverride?: number) => {
    uniformCpu[BU.CAM + 0] = camState.yaw
    uniformCpu[BU.CAM + 1] = camState.pitch
    uniformCpu[BU.CAM + 2] = camState.dist
    uniformCpu[BU.CAM + 3] = uniform.steps
    uniformCpu[BU.VP + 0] = uniform.nch
    // Overridable so `sampleFrame` can render into a square probe with the shader treating the
    // aspect ratio correctly — a stretched aspect would frame the volume differently from what is
    // on screen, and the probe's whole job is to report on the SAME framing.
    uniformCpu[BU.VP + 1] = widthOverride ?? canvas.width
    uniformCpu[BU.VP + 2] = heightOverride ?? canvas.height
    uniformCpu[BU.VP + 3] = uniform.ortho ? 1 : 0
    uniformCpu[BU.EXT + 0] = uniform.ext[0]
    uniformCpu[BU.EXT + 1] = uniform.ext[1]
    // The box is the SHOWN planes (`setShownPlanes`): its depth, and where it starts up the stack —
    // the overlay passes place their absolute coordinates against that (`boxCentre`). `zwin` is where
    // the shown planes sit in the held bricks, in this level's voxels (`voxelAt`).
    const sb = shownBox()
    const vz = currentMeta?.voxelUm[2] || 1
    uniformCpu[BU.EXT + 2] = currentMeta !== null ? extentUm(currentMeta, sb.n)[2] : uniform.ext[2]
    uniformCpu[BU.EXT + 3] = (currentZLo + sb.off) * vz
    const zScale = Math.pow(2, atlas?.currentLevel ?? 0)
    uniformCpu[BU.ZWIN + 0] = sb.off / zScale
    uniformCpu[BU.ZWIN + 1] = sb.n === currentZDepth ? 0 : sb.n / zScale
    uniformCpu[BU.ZWIN + 2] = camState.roll ?? 0
    if (currentMeta !== null) {
      // Voxel dims AT THE CURRENT LOD LEVEL — the shader treats `p.dims` as "voxels along each
      // axis at this level" and `vi = uvw * dims.xyz`. Wrong dims here = wrong per-voxel address.
      const scale = Math.pow(2, atlas?.currentLevel ?? 0)
      uniformCpu[BU.DIMS + 0] = Math.max(1, Math.ceil(currentMeta.nX / scale))
      uniformCpu[BU.DIMS + 1] = Math.max(1, Math.ceil(currentMeta.nY / scale))
      uniformCpu[BU.DIMS + 2] = Math.max(1, Math.ceil(currentZDepth / scale))
    }
    if (atlas !== null) {
      const [bx, by, bz] = atlas.layout.brickSizeVox
      const [sx, sy, sz] = atlas.layout.atlasSlotCounts
      uniformCpu[BU.BRICK + 0] = bx
      uniformCpu[BU.BRICK + 1] = by
      uniformCpu[BU.BRICK + 2] = bz
      uniformCpu[BU.BRICK + 3] = atlas.layout.channelsPerBrick
      uniformCpu[BU.ATLAS + 0] = bx * sx
      uniformCpu[BU.ATLAS + 1] = by * sy
      uniformCpu[BU.ATLAS + 2] = bz * atlas.layout.channelsPerBrick * sz
      uniformCpu[BU.ATLAS + 3] = sx
      uniformCpu[BU.GRID + 0] = atlas.gridNx
      uniformCpu[BU.GRID + 1] = atlas.gridNy
      uniformCpu[BU.GRID + 2] = atlas.gridNz
      uniformCpu[BU.GRID + 3] = sy
    }
    uniformCpu[BU.PAN + 0] = uniform.pan[0]
    uniformCpu[BU.PAN + 1] = uniform.pan[1]
    // pan.z/w carry the SEGMENT ribbon's plane bounds — separate from the points' bounds because
    // a track spans several planes and often reads best with more z slack than the markers. -1 =
    // no filter (3D volume view over the whole stack). Same convention as `mipShader.ts`.
    uniformCpu[BU.PAN + 2] = segPlaneLo
    uniformCpu[BU.PAN + 3] = segPlaneHi
    uniformCpu[BU.TRAIL + 0] = tailFadeHead
    uniformCpu[BU.TRAIL + 1] = tailFadeLength
    uniformCpu[BU.TRAIL + 2] = overlayUmPerSize
    // Overlay layout: (pointSizePx, pointPlaneLo, tailWidthPx, pointPlaneHi). Two plane bounds
    // for the points share this vec4 with the two screen-space widths (points + tails).
    uniformCpu[BU.OV + 0] = pointSizePx
    uniformCpu[BU.OV + 1] = pointPlaneLo
    uniformCpu[BU.OV + 2] = segWidthPx
    uniformCpu[BU.OV + 3] = pointPlaneHi
    // Labels: (opacity, contourPx, paletteRows, unused). Opacity 0 disables the label path in
    // the shader without touching bindings — labels off is a uniform write, not a bind group
    // rebuild. The row count is the bound colour texture's (`pal.rows`): the palette's, or a
    // population table's negative width.
    uniformCpu[BU.LAB + 0] = atlas?.labelsEnabled ? labelOpacity : 0
    uniformCpu[BU.LAB + 1] = labelContourPx
    uniformCpu[BU.LAB + 2] = pal.rows
    // The unused labels vec4 .w slot carries the point OUTLINE width in screen px — same encoding
    // as `volumeRenderer.ts`, so both renderers' shaders read one uniform (`p.lab.w`).
    uniformCpu[BU.LAB + 3] = pointBorderPx
    // Prev-level fallback fields — only meaningful when a level switch has copied the previous
    // page table into the prev buffer. `prevValid` is a float flag the shader reads with a
    // > 0.5 comparison (WGSL uniform floats don't do bitwise cleanly).
    if (atlas !== null && atlas.prevLevel !== undefined && currentMeta !== null) {
      const prevScale = Math.pow(2, atlas.prevLevel)
      uniformCpu[BU.PREV_GRID + 0] = atlas.prevGridNx
      uniformCpu[BU.PREV_GRID + 1] = atlas.prevGridNy
      uniformCpu[BU.PREV_GRID + 2] = atlas.prevGridNz
      uniformCpu[BU.PREV_GRID + 3] = 1
      uniformCpu[BU.PREV_DIMS + 0] = Math.max(1, Math.ceil(currentMeta.nX / prevScale))
      uniformCpu[BU.PREV_DIMS + 1] = Math.max(1, Math.ceil(currentMeta.nY / prevScale))
      uniformCpu[BU.PREV_DIMS + 2] = Math.max(1, Math.ceil(currentZDepth / prevScale))
    } else {
      uniformCpu[BU.PREV_GRID + 3] = 0
    }
    // Per-channel (lo, hi, visible, in lens). Rows past `channels.length` stay zero so the shader
    // skips them via the `visible < 0.5` check. Same discipline as `CH0` in `volumeRenderer.ts`.
    for (let ci = 0; ci < MAX_CHANNELS; ci++) {
      const off = BU.CH0 + ci * 4
      const ch = channels[ci]
      if (ch === undefined) {
        uniformCpu[off + 0] = 0
        uniformCpu[off + 1] = 1
        uniformCpu[off + 2] = 0
        uniformCpu[off + 3] = 0
      } else {
        uniformCpu[off + 0] = ch.lo
        uniformCpu[off + 1] = ch.hi
        uniformCpu[off + 2] = ch.visible ? 1 : 0
        uniformCpu[off + 3] = ch.lens ? 1 : 0
      }
    }
    writeLens(uniformCpu, BRICK_LENS, lens)
    device.queue.writeBuffer(uniformBuf, 0, uniformCpu)
  }

  /**
   * Encode the volume and, optionally, the overlays into an open pass — ONE encoder for both the
   * canvas draw and the probe copy, so what `sampleFrame` measures cannot drift from what the
   * screen was told to draw. Skips the overlays when the vertex buffer is empty because a
   * zero-instance draw with a null buffer is a validation error that discards the WHOLE pass
   * (same trap the flat renderer already documents — `volumeRenderer.ts:492`).
   */
  const encodePass = (pass: GPURenderPassEncoder, withOverlays: boolean) => {
    if (atlas === null) return
    // Pick the pipeline set matching this atlas's variant (S1). Post-S3 the layout picker
    // returns whatever N fits `viewerCacheMB` — `atlas.variantN` follows and this binds the
    // matching shader.
    const v = pickVariant(atlas.variantN)
    pass.setPipeline(v.pipeline)
    pass.setBindGroup(0, atlas.bindGroup)
    pass.draw(3, 1, 0, 0)
    if (!withOverlays) return
    if (segBuf !== null && (segCount > 0 || lineRanges.length)) {
      pass.setPipeline(v.segPipeline)
      pass.setBindGroup(0, atlas.bindGroup)
      pass.setVertexBuffer(0, segBuf)
      if (segCount > 0) pass.draw(6, segCount, 0, segFirst)
      for (const [f, c] of lineRanges) if (c > 0) pass.draw(6, c, 0, f)
    }
    if (pointBuf !== null && pointCount > 0) {
      pass.setPipeline(v.pointsPipeline)
      pass.setBindGroup(0, atlas.bindGroup)
      pass.setVertexBuffer(0, pointBuf)
      pass.draw(6, pointCount, 0, pointFirst)
    }
  }

  const draw = () => {
    if (destroyed) return
    // Test-pattern upload is idempotent-ish (LRU updates lastUsed, but slot stays); OK per frame
    // while the flag is on — the loop only writes the atlas the first time.
    uploadTestPattern()
    // Bench harness: CPU-side sub-frame timings are always populated when `onFrameTimings` is
    // wired; GPU-side render pass timing is populated only when the adapter supports
    // `timestamp-query` AND a ring slot is free. See BRICK_OCTREE_TRANSPLANTS_PLAN P1.
    const bench = onFrameTimings !== null
    const drawAtMs = bench ? performance.now() : 0

    // Schedule + fetch. The tick decides the current level, updates residency + eviction, and
    // kicks fetches; arriving payloads update `pageTableCpu` and set `pageTableDirty`. Fired
    // BEFORE the uniform + page-table upload so this frame renders with the freshest decisions.
    const tickT0 = bench ? performance.now() : 0
    if (!testPattern) tickScheduler()
    const tickT1 = bench ? performance.now() : 0

    const wuT0 = bench ? performance.now() : 0
    writeUniform()
    const wuT1 = bench ? performance.now() : 0

    const wptT0 = bench ? performance.now() : 0
    writePageTable()
    const wptT1 = bench ? performance.now() : 0

    // Pick a ring slot for GPU timestamp write, if the harness is on AND the adapter supports
    // it AND a slot isn't still waiting for its readback to land. If no slot is free, this
    // frame emits CPU-only timings — the bench never blocks the frame loop.
    let tsSlot = -1
    if (bench && benchTs !== null) {
      for (let i = 0; i < benchTs.RING; i++) {
        const s = (benchTs.nextSlot + i) % benchTs.RING
        if (!benchTs.inflight[s]) { tsSlot = s; benchTs.nextSlot = (s + 1) % benchTs.RING; break }
      }
    }

    // Explicit sRGB view — see the flat renderer for the reasoning; both draw paths use the
    // same policy so a stylistic change to one is visible in the other.
    const view = ctx.getCurrentTexture().createView({ format })
    const enc = device.createCommandEncoder()
    const passDesc: GPURenderPassDescriptor = {
      colorAttachments: [{
        view,
        loadOp: 'clear',
        storeOp: 'store',
        clearValue: { r: 0, g: 0, b: 0, a: 1 },
      }],
    }
    if (tsSlot !== -1 && benchTs !== null) {
      passDesc.timestampWrites = {
        querySet: benchTs.querySet,
        beginningOfPassWriteIndex: 0,
        endOfPassWriteIndex: 1,
      }
    }
    const pass = enc.beginRenderPass(passDesc)
    encodePass(pass, true)
    pass.end()
    if (tsSlot !== -1 && benchTs !== null) {
      enc.resolveQuerySet(benchTs.querySet, 0, 2, benchTs.resolveBufs[tsSlot], 0)
      enc.copyBufferToBuffer(benchTs.resolveBufs[tsSlot], 0, benchTs.readbackBufs[tsSlot], 0, 16)
    }

    const esT0 = bench ? performance.now() : 0
    device.queue.submit([enc.finish()])
    const esT1 = bench ? performance.now() : 0

    if (!bench) return
    // Narrow the callback to non-null for the delivery paths below; TS's flow analysis can't
    // carry the earlier `onFrameTimings !== null` check across the `bench` boolean.
    const emit = onFrameTimings!

    const cpuTimings = {
      tickSchedulerCpuMs: tickT1 - tickT0,
      writePageTableCpuMs: wptT1 - wptT0,
      writeUniformCpuMs: wuT1 - wuT0,
      encoderSubmitCpuMs: esT1 - esT0,
    }
    if (tsSlot !== -1 && benchTs !== null) {
      // Timestamps come back async — reserve the slot until mapAsync lands. Timestamps are
      // written as u64 in nanoseconds per the WebGPU `timestamp-query` spec; a driver that
      // quantises further still preserves ns semantics. Convert to ms at delivery time.
      benchTs.inflight[tsSlot] = true
      const capturedSlot = tsSlot
      const capturedBench = benchTs
      const readback = capturedBench.readbackBufs[capturedSlot]
      readback.mapAsync(GPUMapMode.READ).then(() => {
        if (destroyed) return
        const arr = new BigUint64Array(readback.getMappedRange())
        const t0 = arr[0], t1 = arr[1]
        readback.unmap()
        capturedBench.inflight[capturedSlot] = false
        const gpuFrameMs = Number(t1 - t0) / 1e6
        emit({ atMs: drawAtMs, gpuFrameMs, ...cpuTimings })
      }).catch(() => {
        // Map failure (device lost, unmap race) — free the slot and skip GPU timing for
        // this frame; still emit CPU-side so the recorder keeps growing.
        capturedBench.inflight[capturedSlot] = false
        emit({ atMs: drawAtMs, gpuFrameMs: null, ...cpuTimings })
      })
    } else {
      // Adapter lacks timestamp-query, or every ring slot is still inflight. Emit CPU-side
      // only; the recorder still gets a sample this frame.
      emit({ atMs: drawAtMs, gpuFrameMs: null, ...cpuTimings })
    }
  }

  const r: VolumeRenderer = {
    adapter: report,
    lost: device.lost,

    setImage,

    async uploadFrame(_t, _channelBytes, _keep, _labelBytes) {
      // P5c owns the per-brick fetch/upload path. `uploadFrame` is the flat renderer's per-
      // timepoint bulk-upload contract — the brick renderer skips it deliberately (bricks stream
      // per-viewport, not per-timepoint) so the tick loop doesn't have to branch on which
      // renderer is on the other end.
    },

    setCapacity(_n) { /* P5c */ },
    vramCapped: () => false,
    show(t) {
      // Bump the scheduler target unconditionally — the fetch loop needs to know what to fetch
      // for next, whether or not we're ready to draw it yet.
      boundT = t
      // Snap-advance displayT to t. Missing bricks fall back to prevDisplayT via
      // rebuildPageTableForDisplayT's hole-fill pass. The return value still reports whether
      // t's core is fully resident so the caller can distinguish a "done" frame from a
      // "drawing with holes" one — but the advance itself is unconditional.
      const ready = coreBricksResident(t)
      if (displayT !== t) {
        prevDisplayT = displayT
        displayT = t
        rebuildPageTableForDisplayT()
        // Fire the display-advanced hook so ViewerWindow's `shownT` follows displayT — the
        // residency map filters by shownT, so if we advance without notifying, the map keeps
        // showing the OLD t's residency instead of what the shader is actually drawing
        onDisplayAdvanced?.(displayT)
      }
      // Nudge the frame loop so tickScheduler runs with the new boundT — the caller's own
      // showT skips its `frame.redraw()` on a false return, and without this a scrub past the
      // atlas's residency would never kick fetches for the new t (dead-atlas symptom observed
      // 2026-08-29).
      needsRedraw?.()
      return ready
    },
    hasTimepoint(t) { return coreBricksResident(t) },
    residentTimepoints() {
      // Every unique `t` currently holding at least one brick — the time strip uses this to show
      // where prefetch has buffered. Bricks-per-t need not be complete for the strip to light up.
      if (atlas === null) return []
      const seen = new Set<number>()
      for (const e of atlas.pageTable.entries()) seen.add(e.brick.t)
      return [...seen].sort((a, b) => a - b)
    },
    touch(_t) { /* no-op */ },

    cache: { capacity: 1, bytesPerTimepoint: 0, zDepth: 1 },

    setCamera(c) {
      camState.dist = c.dist; camState.yaw = c.yaw; camState.pitch = c.pitch
      camState.panX = c.panX; camState.panY = c.panY; camState.roll = c.roll ?? 0
      uniform.dist = c.dist
      uniform.pan = [c.panX, c.panY]
    },

    setChannels(list) {
      channels.length = 0
      channels.push(...list)
      uniform.nch = Math.min(list.length, atlas?.layout.channelsPerBrick ?? list.length)
      // Rewrite the LUT texture — one row per channel, resampled to LUT_STOPS pixels wide.
      // Same helper the flat renderer uses so a channel that renders one way in the flat path
      // renders identically here.
      device.queue.writeTexture(
        { texture: lutTex }, lutTextureBytes(list),
        { bytesPerRow: LUT_STOPS * 4, rowsPerImage: MAX_CHANNELS },
        [LUT_STOPS, MAX_CHANNELS],
      )
    },

    setSteps(steps) { uniform.steps = steps },
    setOrthographic(on) { uniform.ortho = on },
    setLens(l) { lens = l },

    setOverlayPoints(data) {
      // Grow-only: the movie's total instance count is bounded by the population data and the
      // buffer is written once per (image, populations), not per frame. Reallocation would only
      // happen on a population that shrank, which is not something the frame pump ever needs to
      // do — the caller passes the whole ordered array when populations change.
      if (destroyed) return
      ;({ buf: pointBuf, cap: pointCap } = writeInstances(device, pointBuf, pointCap, data, POINT_STRIDE * 4))
    },
    setOverlayDraw(first, count, sizePx, planeLo, planeHi, borderPx) {
      pointFirst = first
      pointCount = count
      pointSizePx = sizePx
      // The caller passes one index when planeHi is undefined (2D view) — repeat it so the shader
      // treats the range as a single plane rather than reading garbage from an unset slot.
      pointPlaneLo = planeLo
      pointPlaneHi = planeHi ?? planeLo
      pointBorderPx = Math.max(0, borderPx ?? 0)
    },
    setOverlaySegments(data) {
      if (destroyed) return
      ;({ buf: segBuf, cap: segCap } = writeInstances(device, segBuf, segCap, data, SEG_STRIDE * 4))
    },
    setOverlaySegmentDraw(first, count, widthPx, planeLo, planeHi) {
      segFirst = first
      segCount = count
      segWidthPx = widthPx
      segPlaneLo = planeLo
      segPlaneHi = planeHi ?? planeLo
    },
    setOverlayLineDraw(ranges) {
      lineRanges = ranges
    },
    setTailFade(head, length) {
      tailFadeHead = head
      tailFadeLength = Math.max(0, length)
    },
    setOverlaySizeUnit(umPerSize) {
      overlayUmPerSize = Math.max(0, umPerSize)
    },
    setLabelStyle(opacity, contourPx) {
      labelOpacity = Math.max(0, Math.min(1, opacity))
      labelContourPx = Math.max(0, Math.round(contourPx))
    },
    setLabelTable(table) {
      if (table === palTable || destroyed) return
      const next = createLabelColourTexture(device, table)
      pal.texture.destroy()
      pal = next
      palTable = table
      if (atlas) setLabelTextures(atlas, atlas.labelTextures, atlas.labelsEnabled)
      needsRedraw?.()
    },

    setPickSet(labels, focusId, contourPx) {
      if (destroyed) return
      const buf = packPickBuffer(labels, {
        focusId: focusId ?? 0,
        contourPx: contourPx ?? (labels.length || focusId ? 2 : 0),
      })
      device.queue.writeBuffer(pickBuffer, 0, buf)
    },

    resize,
    draw,
    // `ext` as drawn — the SHOWN box, as the flat renderer reports it — not the held depth `setImage` set.
    uniformState: () => ({
      ...uniform,
      ext: currentMeta !== null
        ? [uniform.ext[0], uniform.ext[1], extentUm(currentMeta, shownBox().n)[2]] as [number, number, number]
        : uniform.ext,
    }),

    async sampleFrame(withOverlays = false): Promise<FrameSample | null> {
      if (destroyed || atlas === null) return null
      // Its own square target rather than a copy of the canvas — see `./frameReadback.ts`. Tell the
      // shader the target is square so `aspect` matches; restored once the pass is submitted.
      const N = PROBE_PX
      writeUniform(N, N)
      writePageTable()
      const read = renderToPixels(device, format, N, N, pass => encodePass(pass, withOverlays))
      // Real canvas dims back before the next real frame — writeUniform() with no args reads
      // canvas.width/height.
      writeUniform()
      const px = await read
      return px && measureRgba(px, N)
    },

    async readFrame() {
      if (destroyed || atlas === null) return null
      const w = canvas.width, h = canvas.height
      writeUniform()
      writePageTable()
      const px = await renderToPixels(device, format, w, h, pass => encodePass(pass, true))
      return px && new ImageData(px, w, h)
    },

    overlayCounts: (): [number, number] => [pointCount, segCount],

    setTestPattern(on) {
      // ViewerWindow calls this every frame with the current toggle state, not just on change —
      // so an unconditional "on=false → drop brick (0,0,0)" evicts a real viewport brick every
      // frame, then the fetch loop re-loads it, then next frame evicts it again → infinite loop
      // (2026-08-28). Fire the synthetic-brick cleanup ONLY on the true→false transition.
      const wasOn = testPattern
      testPattern = on
      if (wasOn && !on && atlas !== null) {
        const key = brickKey({ t: boundT, level: 0, bx: 0, by: 0, bz: 0 })
        if (atlas.pageTable.has(key)) {
          atlas.pageTable.evict(key)
          atlas.pageTableCpu[0] = EMPTY_SLOT
          atlas.pageTableDirty = true
        }
      }
    },
    setAlphaMode(mode: GPUCanvasAlphaMode) {
      // Reconfigure must mirror the initial configure at line 144 — linear base + sRGB viewFormat.
      // Passing the sRGB view format as `format` throws "Unsupported canvas context format".
      ctx.configure({ device, format: canvasFormat, viewFormats: [format], alphaMode: mode })
    },

    setNeedsRedraw(cb) { needsRedraw = cb },
    setOnBrickLoaded(cb) { onBrickLoaded = cb },
    setOnDisplayAdvanced(cb) { onDisplayAdvanced = cb },
    setOnBrickWritten(cb) { onBrickWritten = cb },
    setOnFrameTimings(cb) { onFrameTimings = cb },
    maxSafePrefetchDepth(requestedCap) {
      // Atlas still allocating: current t only — an unclamped window set now would stay in
      // force after the atlas lands, until the next `gotoT`.
      if (atlas === null) return Math.max(0, Math.min(1, requestedCap))
      const capacity = atlas.perAtlasCapacity * atlas.textures.length
      const coreBricks = atlas.gridNx * atlas.gridNy * atlas.gridNz
      return computeMaxSafePrefetchDepth(capacity, coreBricks, requestedCap)
    },
    setPrefetchTimepoints(list, hint) { prefetchTs = list.slice(); playback = hint ?? null },
    setLevelFloor(level) {
      // Coarsest LOD the SSE picker is allowed to pick. Matches the user's `viewerVolumeLevel`
      // dropdown: Auto = n-1 (coarsest possible, no restriction), an explicit pick = that level.
      // `undefined` (or negative) drops the floor entirely. Same-value writes are cheap;
      // ViewerWindow calls this unconditionally from a `slabLevel` watch.
      levelFloor = level === undefined || level < 0 ? undefined : Math.floor(level)
    },
    setSchedulerKnobs(k) {
      // Merge over the current knobs; ViewerWindow reads `?brickThr=` and `?brickBias=` on
      // mount and calls this once. Same-tick tickScheduler picks up the change on next call.
      schedulerKnobs = { ...schedulerKnobs, ...k }
    },
    setHoldFinerEnabled(on) { holdFinerEnabled = !!on },
    setZPlane(zLo) {
      // Fast plane switch. `setImage` would `dropAtlas()` (destroys a ~64 MB 3D texture) then
      // reallocate — measured 1-2 s of main-thread freeze per wheel tick on Dml3RG 2D.
      // The atlas SHAPE hasn't changed (brickSize stays [128,128,1]
      // × nch), so we can keep the texture and just invalidate every brick's contents:
      // atlas.pageTable.clear() rewinds the free-slot stack so incoming fetches reuse the
      // same slots. Same discipline as level swap, but without the level/grid churn.
      if (currentMeta === null) return
      const newZLo = Math.max(0, Math.floor(zLo))
      if (newZLo === currentZLo) return
      currentZLo = newZLo
      // A label-atlas OOM rebuild replays `lastImage` — it must replay the planes on screen now.
      if (lastImage !== null) lastImage = { ...lastImage, zLo: newZLo }
      // Atlas still allocating (`setImage` is async): nothing resident to invalidate, and its
      // first fetches will read the new `currentZLo`.
      if (atlas === null) return
      // Abort every request on the wire — they carry the OLD zLo in their URL and would
      // land as stale bytes.
      inflight.forEach(ac => ac.abort())
      inflight.clear()
      // Wipe both page tables so the shader sees EMPTY_SLOT everywhere until fetches land.
      // Reset displayT/prevDisplayT since neither points at valid content anymore, and clear
      // currentLevel so the next tickScheduler re-picks with a fresh viewport intersect.
      atlas.pageTable.clear()
      atlas.pageTableCpu.fill(EMPTY_SLOT)
      atlas.prevPageTableCpu.fill(EMPTY_SLOT)
      atlas.pageTableDirty = true
      atlas.prevPageTableDirty = true
      atlas.currentLevel = undefined
      atlas.prevLevel = undefined
      displayT = -1
      prevDisplayT = -1
      needsRedraw?.()
    },

    setShownPlanes(lo, hi) {
      shownPlanes = [Math.floor(lo), Math.floor(hi)]
      needsRedraw?.()
    },

    brickResidency() {
      if (atlas === null) {
        return {
          resident: [], inflight: [], currentLevel: undefined,
          brickSizeVox: [BRICK_XY, BRICK_XY, 1] as const,
          displayT: -1, boundT: 0, displayValid: false, missing: 0, missingAtBoundT: 0,
          nAtlases: 0, perAtlasCapacity: 0,
          atlasBytes: 0, labelAtlasBytes: 0, labelsEnabled: false,
        }
      }
      // Atlas info (S4): the numbers the Debug panel needs to answer "which variant am I
      // running on and what's it costing?". Derived from the layout — cheap enough to fold
      // into the per-frame residency return instead of a separate call.
      const perAtlasBytes = atlasVramBytes(atlas.layout)
      const [lbx, lby, lbz] = atlas.layout.brickSizeVox
      const [lsx, lsy, lsz] = atlas.layout.atlasSlotCounts
      const labelBytesPerAtlas = atlas.labelsEnabled
        ? (lbx * lsx) * (lby * lsy) * (lbz * lsz) * 4   // r32uint, no channel stacking
        : 0
      const resident = atlas.pageTable.entries().map(e => ({
        t: e.brick.t, level: e.brick.level,
        bx: e.brick.bx, by: e.brick.by, bz: e.brick.bz,
      }))
      const inflightBricks: { t: number; level: number; bx: number; by: number; bz: number }[] = []
      for (const key of inflight.keys()) {
        const b = parseBrickKey(key)
        if (b !== null) inflightBricks.push({ t: b.t, level: b.level, bx: b.bx, by: b.by, bz: b.bz })
      }
      // How many core viewport bricks at (displayT, currentLevel) are NOT in `pageTable`. If this
      // is > 0 with inflight == 0, we've stalled — kickFetch didn't fire for bricks that need it.
      // A specific case observed: the chip stays on "Loading bricks…" and no new
      // requests go out. This value is the smoking gun.
      let missing = 0
      let missingAtBoundT = 0
      if (currentMeta !== null && displayT >= 0) {
        const aspect = Math.max(canvas.width, 1) / Math.max(canvas.height, 1)
        const world = brickWorldFromMeta(currentMeta, atlas.layout.brickSizeVox, currentZDepth)
        const view = viewportAt(currentMeta, displayT, aspect)
        const scheduled = bricksIntersectingViewport(view, world, atlas.currentLevel ?? 0)
        // Same viewport intersect used for both counts — geometry doesn't depend on t, only the
        // pageTable key does. One walk instead of two keeps per-frame cost flat when the chip is up.
        for (const s of scheduled) {
          if (s.ring !== 0) continue
          if (!atlas.pageTable.has(brickKey(s.brick))) missing++
          if (boundT !== displayT
              && !atlas.pageTable.has(brickKey({ ...s.brick, t: boundT }))) missingAtBoundT++
        }
        if (boundT === displayT) missingAtBoundT = missing
      }
      return {
        resident, inflight: inflightBricks,
        currentLevel: atlas.currentLevel,
        displayT,
        boundT,
        // Whether the canvas reflects the TARGET the user asked for, AND is complete. False
        // covers both flavours of "not the whole truth":
        //   - stale: `displayT !== boundT` (hold-on-cold keeps the shader on the last-good t
        //     while the scheduler chases the new one — the pixels are FROM AN OLDER FRAME,
        //     not the timepoint the user scrubbed to).
        //   - partial: `displayT === boundT` but the "unblank" rule (ad0a20ec) advanced
        //     without every core brick landing (holes = `EMPTY_SLOT`).
        // Reuses the same `coreBricksResident` predicate `show(t)`'s ready-check runs.
        displayValid: displayT >= 0 && displayT === boundT && coreBricksResident(displayT),
        brickSizeVox: atlas.layout.brickSizeVox,
        missing,
        missingAtBoundT,
        nAtlases: atlas.variantN,
        perAtlasCapacity: atlas.perAtlasCapacity,
        atlasBytes: perAtlasBytes,
        labelAtlasBytes: labelBytesPerAtlas,
        labelsEnabled: atlas.labelsEnabled,
      }
    },

    setBrickSource(next: BrickSource | null) {
      // Same image: every resident intensity brick is still valid — only the mask may have changed,
      // and that swaps the label atlases alone (`syncLabelAtlas`; a no-op when the mask is the same
      // too, so ViewerWindow can call this unconditionally). An image SWITCH invalidates every
      // resident brick's URL — abort inflight, drop residency.
      if (sameBrickImage(source, next)) {
        source = next
        syncLabelAtlas()
        return
      }
      source = next
      inflight.forEach(ac => ac.abort())
      inflight.clear()
      // Brick keys carry no image identity, so the label atlases' bytes (and `labelOf`) would read
      // as the new image's mask. Mark them foreign: `syncLabelAtlas` then starts them fresh.
      if (atlas?.labelsEnabled) atlas.labelSrc = FOREIGN_LABELS
      syncLabelAtlas()
      if (atlas !== null) {
        atlas.pageTable.clear()
        atlas.pageTableCpu.fill(EMPTY_SLOT)
        atlas.pageTableDirty = true
        atlas.currentLevel = undefined
      }
      // pageTableCpu just went empty — displayT no longer reflects anything real.
      displayT = -1
    },

    destroy() {
      if (destroyed) return
      destroyed = true
      inflight.forEach(ac => ac.abort())
      inflight.clear()
      dropAtlas()
      pointBuf?.destroy()
      segBuf?.destroy()
      uniformBuf.destroy()
      lutTex.destroy()
      pal.texture.destroy()
      noLabelAtlas.destroy()
      pickBuffer.destroy()
      // Detach the canvas swap chain BEFORE the device dies (Vulkan/Chromium leaves the swap
      // chain in a state a subsequent `ctx.configure(newDevice)` can't recover from otherwise).
      // Then release the device so its texture pool doesn't pile up across kind swaps — 3D→2D→3D
      // would OOM brick's next atlas alloc without this ("vkAllocateMemory
      // failed with VK_ERROR_OUT_OF_DEVICE_MEMORY"). Both steps, in this order.
      ctx.unconfigure()
      device.destroy()
    },
  }
  return r
}
