/**
 * The viewer window's renderer configuration: which renderer (brick or flat) and why, the GPU
 * adapter readout, the cache-size and brick-tier choices, the URL dev knobs, and the bench/perf
 * arrays the Debug section reads. Moved out of `ViewerWindow.vue` (docs/todo/VIEWER_SPLIT_PLAN.md
 * S4); the window keeps the renderer itself and applies these values to it.
 */
import { ref, computed, shallowRef, type Ref } from 'vue'
import type { LocationQuery } from 'vue-router'
import { useSettingsStore } from '../stores/settings'
import type { VolumeRenderer, AdapterReport } from '../lib/webgpu/volumeRenderer'
import { classifiedByText, groupAdapterDiags, type GpuDiagnostics } from '../utils/webgpuProbe'
import { MAX_ATLASES, atlasCountForBudget } from '../utils/brickAtlas'
import { shouldUseBricks, CACHE_BUDGET_BYTES, VRAM_SAFETY } from '../utils/volumeViewer'
import {
  summarize as summarizeBench, type BenchSample, type BenchWriteSample, type GpuFrameSample,
} from '../utils/benchRecorder'
import type { ViewerMeta } from '../utils/volumeViewer'

export interface VwRendererConfigDeps {
  /** the route's query, read once for the `?bricks=` / `?brickThr=` / `?cacheMB=` / `?bench=` dev knobs */
  query: LocationQuery
  meta: Ref<ViewerMeta | null>
  mode: () => 'plane' | 'volume'
  /** planes the 2D view needs at once: `2n+1` under the ±n window, else 1 */
  zWindow: () => number
  playing: () => boolean
  /** the Debug section is open — per-frame timings are recorded only then (or under bench) */
  debugOpen: () => boolean
}

export function useVwRendererConfig(d: VwRendererConfigDeps) {
  const settings = useSettingsStore()
  /**
   * `?bricks=1` — swap the flat-3D volume renderer for the brick-atlas one
   * (`docs/todo/KILN_BRICK_PLAN.md`). URL-scoped rather than a setting so the two paths can be
   * compared side-by-side by opening the same image in two windows. Read once on mount; the
   * renderer swap on mid-session flip needs a full destroy/recreate and isn't worth the
   * scaffolding for a dev-only flag.
   */
  /** URL override for the auto-select — ephemeral, wins over the persisted setting. `?bricks=1`
   *  forces brick, `?bricks=0` forces flat, absent defers to `settings.viewerBricksMode` and then
   *  the predicate. Dev-only tool for A/B side-by-side comparisons. */
  const bricksOverride = String(d.query.bricks ?? '')
  /**
   * The FIRST adapter this session saw, held across renderer destroy/recreate cycles. Used by
   * `bricksEnabled`'s budget gate and by `AUTO_CACHE_MB`/`cacheHardCapMB` (hardware limits don't
   * change under us), NOT by template chips (those want the LIVE renderer's adapter — see
   * `activeAdapter`).
   *
   * Why this exists rather than reusing `activeAdapter`: `bricksEnabled` reads a budget that
   * depends on whether the adapter is known. With `activeAdapter` (live) as that signal,
   * destroying the current renderer flipped the budget back to the static floor / 512 MB Auto,
   * flipping the classification, which destroyed the new renderer, which flipped it back — an
   * oscillator that never stabilised on images sitting between the static floor (1.5 GB) and the
   * Auto budget (2 GB), i.e. ldYr8J-plane at 1.75 GB ("when i select bricks
   * from the toggle it works. but when i select auto which goes to bricks it doesn't"). Manual
   * `viewerBricksMode==='brick'` sidestepped it by short-circuiting the budget check.
   *
   * Set once inside `ensureRenderer` on the first successful renderer construction; never cleared.
   * The hardware doesn't change under a running tab.
   */
  const stableAdapterReport = ref<AdapterReport | null>(null)
  /** Raw adapter readout (every `powerPreference`, plus page context) for the Debug panel's GPU block and
   *  the bench JSON — the evidence for WHY `stableAdapterReport.looksDiscrete` came out the way it did. */
  const gpuDiag = ref<GpuDiagnostics | null>(null)
  /** `gpuDiag.adapters` with identical readouts merged — one row when every preference got the same GPU. */
  const adapterRows = computed(() => groupAdapterDiags(gpuDiag.value?.adapters ?? []))
  /** Which signal decided `stableAdapterReport.looksDiscrete` — the Debug panel's "Classified" row. */
  const classifiedByLabel = computed(() => {
    const a = stableAdapterReport.value
    return a ? classifiedByText(a.name, a.maxTextureDimension3D, a.subgroupMinSize) : ''
  })
  /** Session OOM-fallback flags — bidirectional AND mode-scoped. When the FLAT (or TILE) renderer
   *  surfaces an OOM under mode `m`, `bricksForcedByOom` holds that `m`; the fallback then only
   *  applies while `d.mode() === m`. Scoping matters: 3D flat legitimately OOMs on a big volume
   *  (that is what `shouldUseBricks` exists to catch), but 2D flat on the SAME image fits in the
   *  cache and must not be short-circuited by a stale 3D failure (on 2h06xA:
   *  3D toggle was on, flat OOM'd on the 3D attempt, the auto swap to 2D then found the flag still
   *  forcing bricks and never re-consulted `shouldUseBricks`). Same treatment for `flatForcedByOom`
   *  — a brick-atlas OOM in 3D says nothing about a brick attempt in 2D. Not persisted (recovery,
   *  not preference) and cleared on Reload / Try again. `null` = no failure recorded. */
  const bricksForcedByOom = ref<'plane' | 'volume' | null>(null)
  const flatForcedByOom = ref<'plane' | 'volume' | null>(null)
  /** Reactive on `meta`, `settings.viewerBricksMode`, `mode` (2D/3D) AND `effectiveCacheBytes`
   *  (which folds in `settings.viewerCacheMB`). Auto flips the renderer when the per-view working
   *  set crosses the RUNTIME cache budget — a Dml3RG-shape store bricks in 3D and stays flat in
   *  2D at the default budget, and if you bump the Cache size setting the threshold moves with it.
   *  Consumers that snapshot the value once (e.g. `ensureRenderer`) see the current classification
   *  because `reallocate` guards on `d.meta.value` being non-null first, and a mode / setting /
   *  budget flip fires the reallocate watcher below. */
  const bricksEnabled = computed<boolean>(() => {
    if (bricksOverride === '1') return true
    if (bricksOverride === '0') return false
    const bmode = settings.viewerBricksMode
    // Explicit user setting wins over the fallback flag — if the user has manually picked Brick or
    // Flat, honour it. The fallback only steers the Auto path so a session that OOM'd once does
    // not silently ignore a manual override (locking the flag above the user
    // setting made the chip look broken).
    if (bmode === 'brick') return true
    if (bmode === 'flat') return false
    // Auto path: apply the fallback only WITHIN the mode it fired under. `shouldUseBricks` picks
    // the right renderer per mode from scratch on a mode change (3D → bricks for anything big, 2D
    // → flat for anything that fits), and a mode-scoped flag lets that decision run fresh.
    // Nullness gate is load-bearing: `mode` is declared LATER in the setup, so touching `d.mode()`
    // during the initial `watch(bricksEnabled)` dep-collect throws a TDZ ReferenceError. When both
    // flags are null (the setup-time state), we cannot possibly be forcing anything anyway.
    const brf = bricksForcedByOom.value
    const flf = flatForcedByOom.value
    if (brf !== null && brf === d.mode()) return true
    if (flf !== null && flf === d.mode()) return false
    const m = d.meta.value
    if (m === null) return false
    // Runtime budget when the adapter is up (folds in `settings.viewerCacheMB`); the static floor
    // otherwise so a pre-adapter first classification isn't skewed by the 512 MB AUTO fallback.
    // The one flip we accept: Dml3RG-2D creates bricks first (static floor says "no fit"), then
    // adapter lands, budget grows past 1.6 GB, watcher swaps in the flat renderer.
    //
    // ⚠️ Uses `stableAdapterReport` (set once on first renderer creation, never cleared), NOT the
    // live `activeAdapter`. Otherwise the watcher below oscillated: destroying the brick renderer
    // to swap in flat also nulled `activeAdapter`, which put the budget back on the static floor,
    // which flipped the classifier back to brick, which recreated the brick renderer, and so on.
    // Symptom on ldYr8J-plane (1.75 GB, sitting between floor 1.5 GB and Auto 2 GB): no renderer
    // ever stabilised, `Frames 0`, "Loading timepoint N" forever.
    const budget = stableAdapterReport.value !== null ? effectiveCacheBytes.value : CACHE_BUDGET_BYTES
    // 2D ±n window: the FULL `2n+1`, not the edge-clipped `zDepth` — so scrubbing the Plane slider
    // to the end of the stack never flips the renderer mid-drag.
    return shouldUseBricks(m, d.mode(), budget, d.zWindow())
  })
  /**
   * Brick LOD tuning knobs — URL params for interactive feel-testing. Applied ONCE at mount to
   * the renderer. Defaults reproduce the shipped behaviour; refresh with a new value to try
   * something else.
   * - `?brickThr=N`     — core intersect ceiling for the over-fetch guard (default 256).
   * - `?brickBias=N`    — added to the SSE-picked level (positive = coarser, negative = finer).
   * - `?brickHold=0|1`  — hold going-finer swaps until current level is stable (default 1).
   */
  const parseNumQuery = (v: unknown, fallback: number): number => {
    // `Number('')` returns 0 (finite), so an unset URL param would silently override the fallback
    // with 0. Guard on the raw string being empty before converting.
    const s = String(v ?? '')
    if (s === '') return fallback
    const n = Number(s)
    return Number.isFinite(n) ? n : fallback
  }
  const brickKnobThr = parseNumQuery(d.query.brickThr, 256)
  // URL param present? Only then does `?brickThr` win over the persisted quality tier — an unset
  // param must NOT collapse to 256 and freeze the tier control, which is why the raw string is
  // checked here rather than trusting `brickKnobThr`'s fallback.
  const brickKnobThrFromUrl = String(d.query.brickThr ?? '') !== ''
  const brickKnobBias = parseNumQuery(d.query.brickBias, 0)
  const brickKnobHold = String(d.query.brickHold ?? '1') !== '0'
  /**
   * `?bench=1` — turn on the debug bench harness. Records first-frame time, per-frame CPU
   * draw cost and bytes fetched via a `PerformanceObserver` on `/api/viewer/slab` responses.
   * User drives the workload (scrubbing, zooming); Save button downloads a JSON blob for
   * off-line comparison of flat vs brick on the five reference images.
   */
  /** Bench harness state — initial value from the URL query, then toggleable from the Debug panel
   *  so a session can be turned into a saveable full-history capture without editing the URL. Not
   *  persisted: bench mode is a per-session diagnostic, not a preference. Reactive so the wiring
   *  and the Save/Reset chrome update as the toggle flips. */
  const benchEnabled = ref(String(d.query.bench ?? '') === '1')
  /** Ring size for perf recording (Debug panel Perf block) when Debug is open. Under `?bench=1`
   *  the arrays grow unbounded so a full session can be saved. Otherwise held at the last ~200
   *  samples — enough for p50/p95 to stabilise, small enough to be cheap. */
  const PERF_RING = 200
  const benchT0 = ref<number>(0)
  const benchFirstFrameMs = ref<number | null>(null)
  const benchFrames = shallowRef<BenchSample[]>([])
  const benchBytes = ref(0)
  /** Per-writeBrick timing samples, brick-only. Populated via `setOnBrickWritten` on the
   *  renderer. Times the atlas-upload path — durationMs is the CPU-side cost of one writeBrick. */
  const benchWrites = shallowRef<BenchWriteSample[]>([])
  /** Per-frame GPU + fine-grained CPU sub-frame samples, brick-only, best-effort. Populated
   *  asynchronously via `setOnFrameTimings` — GPU-side `gpuFrameMs` requires the adapter's
   *  `timestamp-query` feature; CPU-side buckets always populate. Not correlated 1:1 with
   *  `benchFrames`; the blob stores them as a parallel stream. */
  const benchGpuFrames = shallowRef<GpuFrameSample[]>([])
  /** Save-time live tally so the panel shows progress without allocating on every frame. */
  const benchLive = computed(() => {
    const now = performance.now()
    const session = benchT0.value > 0 ? now - benchT0.value : 0
    return summarizeBench(benchFrames.value, session, benchGpuFrames.value)
  })
  /** Reset the bench counters. Called from setImage() so first-frame is measured from an honest
   *  boundary; also from the panel's Reset button when the user wants a clean segment. */
  /** Rendererref that `wireFrameTimings` retargets when Debug opens/closes. Held as a module-scope
   *  reference so the watcher on `openSection` (declared later, once that ref exists) can flip the
   *  wiring without needing the renderer handle passed in. */
  let lastWiredRenderer: VolumeRenderer | null = null
  /** Wire or unwire the renderer's per-frame GPU/CPU sub-frame callback based on whether the
   *  Debug section is currently open (or `?bench=1` is set). Skipping the wire means the renderer
   *  never creates the query-set write into the render pass, so the whole timestamp path is
   *  zero-cost for a normal viewer session. Called from `ensureRenderer` (initial wire) and from
   *  a watch on `openSection` (state change). */
  function wireFrameTimings(r: VolumeRenderer | null) {
    lastWiredRenderer = r
    if (r?.setOnFrameTimings === undefined) return
    const on = benchEnabled.value || d.debugOpen()
    if (!on) { r.setOnFrameTimings(null); return }
    r.setOnFrameTimings(sample => {
      benchGpuFrames.value = benchEnabled.value
        ? [...benchGpuFrames.value, sample]
        : [...benchGpuFrames.value.slice(-(PERF_RING - 1)), sample]
    })
  }
  function benchReset() {
    benchT0.value = performance.now()
    benchFirstFrameMs.value = null
    benchFrames.value = []
    benchBytes.value = 0
    benchWrites.value = []
    benchGpuFrames.value = []
  }
  /** Brick-scheduler quality tier → `maxIntersect` (core-brick ceiling in the over-fetch guard).
   *  Balanced = `MAX_INTERSECT_BRICKS` shipped default. Quick halves it (wider viewports stay
   *  coarser but drop fewer bricks); Detailed doubles it — do NOT read that as a validated safe
   *  maximum, per KILN_BRICK_PLAN.md #705 the values were tuned against two reference images and
   *  the upper end is where f8gzA2's shader-scaling regression (200ms drawP95) lives for any large
   *  single-level volume routed through bricks. */
  const BRICK_TIER_THRESHOLD: Record<'quick' | 'balanced' | 'detailed', number> = {
    quick: 128,
    balanced: 256,
    detailed: 512,
  }
  /** Core-brick ceiling actually shipped to the scheduler. URL `?brickThr=N` wins so a dev
   *  measurement pass isn't overwritten by the tier control; otherwise the tier decides. */
  const effectiveMaxIntersect = computed(() =>
    brickKnobThrFromUrl ? brickKnobThr : BRICK_TIER_THRESHOLD[settings.viewerBrickTier])
  /** Predicts whether the tier can change ANY level pick on the current image. The over-fetch
   *  guard (`guardIntersectCost` in `brickScheduler.ts`) only coarsens the SSE-picked level when
   *  the core brick count exceeds the tier's `maxIntersect`. If the store's L0 grid — the largest
   *  the scheduler ever intersects — is smaller than Quick's threshold (128), no viewport can
   *  ever trigger the guard, and Quick / Balanced / Detailed all resolve to the same level pick.
   *  Dml3RG at 1060 × 1039 lands at 9 × 9 = 81 bricks per plane → guard is dead code on this image.
   *  Brick XY size pinned at 128 per BRICK_INTEGRATION_PLAN.md Decision 2; brick Z clamps at nZ so
   *  a thin store has one z-brick regardless of the atlas's brickZ preference. */
  const tierHasNoEffect = computed<boolean>(() => {
    const m = d.meta.value
    if (m === null || !bricksEnabled.value) return false
    const brickXY = 128
    const zBricks = Math.max(1, Math.ceil(m.nZ / Math.max(1, Math.min(m.nZ, 37))))
    const maxCore = Math.ceil(m.nX / brickXY) * Math.ceil(m.nY / brickXY) * zBricks
    return maxCore < BRICK_TIER_THRESHOLD.quick
  })
  /** Cache size options — chips, not a spinner. Bytes are the honest currency (unlike Quality tier,
   *  where the safe range isn't measured), but a spinner offering arbitrary MB values implies
   *  "any value is fine" — same trap. */
  /** Fallback for Auto when no adapter is known yet (renderer not constructed). Conservative;
   *  matches `webgpuProbe`'s pattern of "never claim a value you don't have." */
  const AUTO_CACHE_MB_FALLBACK = 512
  /** Auto derivation: integrated → 512 MB, discrete → 2 GB. Both capped at `VRAM_SAFETY` of the
   *  browser's `maxBufferSize` — the atlas is one big 3D texture and can't exceed the biggest
   *  allocatable buffer. */
  // Uses `stableAdapterReport` — the hardware's limits don't change under us, and using the LIVE
  // adapter here re-entered `bricksEnabled`'s oscillator via `effectiveCacheBytes` (destroying the
  // renderer collapsed Auto back to 512 MB, which flipped the brick classifier back on).
  const AUTO_CACHE_MB = computed(() => {
    const a = stableAdapterReport.value
    if (!a) return AUTO_CACHE_MB_FALLBACK
    const target = a.looksDiscrete ? 2048 : 512
    const cap = Math.floor((a.maxBufferSize * VRAM_SAFETY) / (1024 * 1024))
    return Math.min(target, Math.max(128, cap))
  })
  // ChipSelect takes string values; the setting stores a number. Convert at the boundary.
  // Options list is a computed — the numeric chips get `disabled` when they exceed what the
  // browser's `maxBufferSize` will actually allocate (`VRAM_SAFETY` margin, same as `AUTO_CACHE_MB`),
  // so a user on a 256-MB-buffer laptop can't pick 4 GB and hit the renderer's own OOM guard.
  // Renderers self-guard: `volumeRenderer.ts:729` and `brickAtlasTexture.ts:87` both catch
  // `out-of-memory` on the underlying texture allocation. Disabling oversized chips is UX (don't
  // let the user pick a value that WILL trip that guard), not correctness.
  const BASE_CACHE_OPTIONS: Array<{ value: string; label: string; mb: number; tip: string }> = [
    { value: 'auto', label: 'Auto', mb: 0, tip: 'The shipped default' },
    { value: '512', label: '512 MB', mb: 512, tip: 'Small — leaves VRAM for other apps' },
    { value: '1024', label: '1 GB', mb: 1024, tip: '' },
    { value: '2048', label: '2 GB', mb: 2048, tip: 'Large — more timepoints / bricks resident' },
    { value: '4096', label: '4 GB', mb: 4096, tip: 'Fills one atlas at Chromium/Dawn\'s ~4 GiB buffer cap' },
    // S4 (WEBGPU_MULTI_ATLAS_SHADER_VARIANTS_PLAN.md): budgets above ~4 GiB spill into
    // additional atlas textures — one shader variant compiles per N ∈ 1..MAX_ATLASES so
    // the picker's choice is bound only by hardware. Chip disabled/enabled state and the
    // N annotation on the label communicate the trade-off per device.
    { value: '8192',  label: '8 GB',  mb: 8192,  tip: 'Two atlases — needs a discrete GPU with headroom' },
    { value: '12288', label: '12 GB', mb: 12288, tip: 'Three atlases — workstation-class VRAM' },
    { value: '16384', label: '16 GB', mb: 16384, tip: 'Four atlases — MAX_ATLASES ceiling' },
  ]
  /** One atlas in whole MiB. Chromium reports `maxBufferSize` as 2³² − 4 B, so a plain floor read it
   *  as 4095 MiB and the 16 GB chip (4 × 4096) came out 4 MiB over the ceiling and disabled. The
   *  picker caps each atlas at `maxBufferSize` anyway, so rounding to the nearest MiB can't
   *  over-allocate. */
  const perAtlasMB = computed(() => {
    const a = stableAdapterReport.value
    return a ? Math.max(1, Math.round(a.maxBufferSize / (1024 * 1024))) : 0
  })
  /** Hard cap for the cache chips: `MAX_ATLASES × maxBufferSize`. No VRAM_SAFETY here —
   *  the safety margin only exists for AUTO's conservative default (leave VRAM for other apps);
   *  a user explicitly picking a chip should be able to hit the full multi-atlas ceiling.
   *  Renderers still self-guard against actual OOM at texture allocation. */
  const cacheHardCapMB = computed(() => {
    const a = stableAdapterReport.value
    return a ? perAtlasMB.value * MAX_ATLASES : Infinity
  })
  /** How many atlases the picker will allocate for this budget on this hardware — the picker's own
   *  `atlasCountForBudget`, capped at MAX_ATLASES. The real picker in
   *  `frontend/src/utils/brickAtlas.ts` can return fewer if a single brick already exceeds the
   *  per-atlas budget (pathological cases only) — for the chip strip this budget-only estimate
   *  is close enough, and doesn't depend on which image is loaded. */
  function estimateAtlasesForBudget(budgetMB: number): number {
    if (perAtlasMB.value <= 0 || budgetMB <= 0) return 1
    return Math.min(MAX_ATLASES, atlasCountForBudget(budgetMB, perAtlasMB.value))
  }
  const CACHE_MB_OPTIONS = computed(() => BASE_CACHE_OPTIONS.map(o => {
    const overCap = o.mb > 0 && o.mb > cacheHardCapMB.value
    // Auto chip labels itself with its resolved value (matches the "Auto shows what was picked"
    // convention); the resolved budget uses AUTO_CACHE_MB, not the user's mb=0 sentinel.
    const resolvedMB = o.mb > 0 ? o.mb : AUTO_CACHE_MB.value
    const nAtlases = estimateAtlasesForBudget(resolvedMB)
    // Only annotate N when it's > 1 — the strip already has 8 chips and "1×" on every
    // single-atlas option is pure clutter. Multi-atlas chips carry the N because that's the
    // trade-off the user needs to see before picking.
    const nSuffix = nAtlases > 1 ? `, ${nAtlases}×` : ''
    const label = o.value === 'auto'
      ? `Auto · ${formatCacheMB(resolvedMB)}${nSuffix}`
      : `${o.label}${nSuffix}`
    return {
      value: o.value,
      label,
      disabled: overCap,
      tip: overCap
        ? `Would need ${atlasCountForBudget(o.mb, Math.max(1, perAtlasMB.value))} atlases — beyond this GPU's ${cacheHardCapMB.value} MB ceiling (max ${MAX_ATLASES} × maxBufferSize)`
        : o.tip,
    }
  }))
  /** Short MB → GB formatter for chip labels ("2 GB" not "2048 MB", "512 MB" stays as-is). */
  function formatCacheMB(mb: number): string {
    return mb >= 1024 ? `${Math.round(mb / 1024)} GB` : `${mb} MB`
  }
  /** Human-readable resolved values for the "Using: X" captions under the Advanced chips. Applies
   *  whether the user picked Auto or forced a value — a caption that only appears under Auto would
   *  jump the layout on every flip. */
  const effectiveRendererLabel = computed(() => bricksEnabled.value ? 'Brick' : 'Flat')
  const effectiveCacheMBLabel = computed(() => {
    const mb = Math.round(effectiveCacheBytes.value / (1024 * 1024))
    const n = estimateAtlasesForBudget(mb)
    return `${mb} MB across ${n} ${n === 1 ? 'atlas' : 'atlases'}`
  })
  /** Colour class for the cache-size caption: green when the pick is comfortably below the GPU's
   *  buffer cap, amber when it's within the top half of the safe range. Chips above `cacheHardCapMB`
   *  are already disabled, so amber flags "you're picking large for this GPU", not "you'll crash". */
  const cacheSeverity = computed(() => {
    const cap = cacheHardCapMB.value
    if (!Number.isFinite(cap)) return 'ok'
    const pickedMB = effectiveCacheBytes.value / (1024 * 1024)
    return pickedMB > cap * 0.5 ? 'warn' : 'ok'
  })
  const cacheMBAsString = computed(() =>
    settings.viewerCacheMB > 0 ? String(settings.viewerCacheMB) : 'auto')
  /** URL override for the cache size. `?cacheMB=N` wins over the persisted setting (same shape as
   *  `?brickThr=`). Empty = defer to setting. */
  const cacheMBFromUrl = String(d.query.cacheMB ?? '') !== ''
  const cacheMBUrl = parseNumQuery(d.query.cacheMB, AUTO_CACHE_MB_FALLBACK)
  /** Effective VRAM budget in BYTES for `setImage`. URL wins, then the persisted setting, then Auto. */
  const effectiveCacheBytes = computed(() => {
    if (cacheMBFromUrl) return Math.max(1, cacheMBUrl) * 1024 * 1024
    const mb = settings.viewerCacheMB
    return (mb > 0 ? mb : AUTO_CACHE_MB.value) * 1024 * 1024
  })
  /** Effective scheduler bias — user's URL knob plus two conditional bumps:
   *  - When the user explicitly picks a level from the dropdown, add that pick so SSE cannot go
   *    finer than the pick. `scheduleBricks`'s `floor` alone is a CAP on coarseness (`chosen =
   *    min(biased, floor)`), not a pin — SSE picks 0 based on zoom, `min(0, 2)` returns 0, and the
   *    "L2" dropdown loads L0 anyway.
   *    Adding `pick` to bias pushes SSE's raw pick past `pick`, then the clamp at `[0, nLevels-1]`
   *    lands biased at `min(sse+pick, nLevels-1)` — coarser or equal to `pick`, never finer.
   *  - During playback, force coarsest available. Blocky-but-in-motion beats sharp-but-frozen —
   *    same reason every video player drops quality on playback.
   *  Both are `max`-ed together with `brickKnobBias` so an explicit dropdown pick coexists with
   *  playback (playback wins if it's coarser). No-op on single-level stores (`nLevels-1 = 0`,
   *  `userPick` clamped to 0). */
  const effectiveSchedulerBias = computed(() => {
    const nLevels = d.meta.value?.levels?.length ?? 1
    const maxLevel = Math.max(0, nLevels - 1)
    let extra = 0
    if (d.playing()) extra = Math.max(extra, maxLevel)
    const userPick = settings.viewerVolumeLevel
    if (userPick >= 0) extra = Math.max(extra, Math.min(userPick, maxLevel))
    return brickKnobBias + extra
  })
  /** Re-target the frame-timings wiring at the last renderer it was given — for the Debug/bench toggles. */
  const rewireFrameTimings = () => wireFrameTimings(lastWiredRenderer)
  return {
    stableAdapterReport,
    gpuDiag,
    adapterRows,
    classifiedByLabel,
    bricksForcedByOom,
    flatForcedByOom,
    bricksEnabled,
    brickKnobThr,
    brickKnobThrFromUrl,
    brickKnobBias,
    brickKnobHold,
    benchEnabled,
    PERF_RING,
    benchT0,
    benchFirstFrameMs,
    benchFrames,
    benchBytes,
    benchWrites,
    benchGpuFrames,
    benchLive,
    wireFrameTimings,
    rewireFrameTimings,
    benchReset,
    effectiveMaxIntersect,
    tierHasNoEffect,
    CACHE_MB_OPTIONS,
    effectiveRendererLabel,
    effectiveCacheMBLabel,
    cacheSeverity,
    cacheMBAsString,
    cacheMBFromUrl,
    cacheMBUrl,
    effectiveCacheBytes,
    effectiveSchedulerBias,
  }
}
