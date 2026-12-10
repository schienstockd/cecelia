<!--
  The in-browser volume viewer, in its own window (docs/todo/WEB_VIEWER_PLAN.md → P1/P2). A WebGPU MIP
  raycast: drag to rotate, wheel to zoom, per-channel contrast and visibility, and a scrubbable /
  playable timecourse over a VRAM cache.

  WHY ITS OWN WINDOW. A side-by-side comparison needs a second view surface — same idiom as the
  console and the Task Manager: a named window (`lib/popout.ts`) opened from the header Viewer chip or the image table's ↗.

  WHAT IT IS TOLD, and why. A popup is a fresh app instance with no project open, so the image comes
  from the `?project=&image=&valueName=` seed written when the window was opened. Unlike the Task
  Manager it does NOT follow the main window's switches: it is a comparison surface, and a view you are
  measuring against must not move under you because someone clicked another row.

  WHERE THE CONTRAST COMES FROM, and why it is not persisted here. The server answers it — the
  autosaved props file when the image has one (originally the viewer's shape, still consumed), otherwise
  a percentile from a fixed (t, z) sample — so a reload restores the authoritative value rather than
  a stale local copy. That is the opposite of the usual "persist every user-settable option" case,
  whose bug is an option silently RESETTING; here the reset IS the correct value, and the alternative
  would be two disagreeing sources of truth for the same on-disk shape. The options that are
  genuinely this window's — raycast steps, wire encoding, playback fps and loop, the VRAM budget —
  live in the settings store, so they survive a reload.

  SHOWING AND FETCHING ARE SEPARATE, and that is the design, not tidiness. `showT` is synchronous: it
  binds a cached timepoint and paints. `pump` is the async half that fills the prefetch window around
  it. Folding them together — awaiting the window fill before painting — is the obvious shape and it
  makes playback advance only once a whole window of up to `capacity` timepoints has loaded, i.e. once
  per several seconds instead of once per frame.
-->
<script setup lang="ts">
import { ref, computed, watch, shallowRef, toRaw, onMounted, onUnmounted } from 'vue'
import { profileStorage } from '../utils/profileStorage'
import { usePopRunFilter, popRuns, runListed, shownRuns, runGroupKey, runEyeFlips } from '../utils/popRuns'
import { useRoute } from 'vue-router'
import { useSettingsStore } from '../stores/settings'
import { bulkTurnsOn } from '../utils/tableSelection'
import { useViewerStore } from '../stores/viewer'
import { useLogStore } from '../stores/log'
import { useWsStore } from '../stores/ws'
import { useLivePreview } from '../composables/useLivePreview'
import { useGpuLend } from '../composables/useGpuLend'
import { useViewerPickSelection } from '../composables/useViewerPickSelection'
import { pickLayerSelections, pickOutlineLabels } from '../utils/viewer/pickSelection'
import { isStepMode, stepRgbFor, trackClassesUrl, type TrackClassInfo } from '../utils/viewer/trackClass'
import { visibleRegion as computeVisibleRegion, type VisibleRegion } from '../utils/viewer/visibleRegion'
import { soloVisibility, stepChannel } from '../utils/viewer/channelSolo'
import { reconcilePopEyes, reconcileRibbonEyes, samePopEyes, setAllPopEyes, soloPopEyes, popEyeOn,
         eyeKey, flipPopEye, offPaths, reconcileTrackclustEyes, trackclustRibbonRows,
         eyeTurnedOn, type PopEyes, type ListedPop, type TrackclustEyePop } from '../utils/viewer/popEyes'
import { toggleFlip, nextAllCompact, defaultCompact } from '../utils/viewer/channelCards'
import { buildViewState, applyViewStateToBrowser, type ViewerViewState } from '../utils/viewer/viewState'
import { mergeViewState, replyToRequest } from '../utils/viewer/viewerRequest'
import { awaitIdle } from '../utils/awaitIdle'
import { readGatingCurrent as readGatingCurrentFor } from '../utils/viewer/viewerLook'
import { drawSpecOf, type DrawSpecSource, type ViewerDrawSpec } from '../utils/viewer/drawSpec'
import { usePlotResize, observeBoxChanges } from '../composables/usePlotResize'
import { useVwPlayback } from '../composables/useVwPlayback'
import { useSingleOpenSection } from '../composables/useSingleOpenSection'
import { debouncedLatest } from '../utils/debouncedLatest'
import { rafCoalesce } from '../utils/rafCoalesce'
import {
  createVolumeRenderer, WebGpuUnavailable,
  // Kiln brick renderer (KILN_BRICK_PLAN.md P5) — dev-flagged via `?bricks=1`. Same interface
  // as `createVolumeRenderer`; P5a's build is a proof-of-plumbing that clears the canvas
  // magenta so a screenshot proves the swap works before the shader lands.
  type VolumeRenderer, type UniformState, type FrameSample, type AdapterReport,
} from '../lib/webgpu/volumeRenderer'
import { createBrickVolumeRenderer, type BrickSource } from '../lib/webgpu/brickVolumeRenderer'
import { createTileRenderer, type TileRenderer, type TileDraw } from '../lib/webgpu/tileRenderer'
import {
  tileKeyStr, tileFetchRect, tilesInHalo, tileEvictions, viewportCentreTile, levelMeta,
  tileGridDims, tileMaskSourceId, retryWhenMaskMoved, channelRuns, splitChannelSlab, planeNeedsTiling,
  tilePrefetchDepth, tilePlaybackTimepoints,
  type TileKey, type ViewportL0,
} from '../utils/tileViewer'
import { publishUiLog } from '../lib/uiLogChannel'
import { onViewerImageMeta } from '../lib/viewerImageMetaChannel'
import { fetchCaptureEnvelope } from '../utils/kiwiCaptures'
import { onViewerCacheClear, publishViewerCacheClear, readViewerCacheClearRev,
         viewerCacheClearMatches, mergeCacheClearJobs, cacheClearReload,
         type CacheClearJob } from '../lib/viewerCacheClearChannel'
import { sampleCanvas, type CanvasSample } from '../utils/canvasSample'
import { adapterNameText, classifiedByText, collectGpuDiagnostics, groupAdapterDiags, probeWebGpu, type GpuDiagnostics } from '../utils/webgpuProbe'
import { MAX_ATLASES, atlasCountForBudget } from '../utils/brickAtlas'
import { markViewerAttempt, clearViewerAttempt, viewerCrashedLastTime } from '../utils/viewerCrashGuard'
import {
  metaUrl, slabUrl, slabShapeError, extentUm, fitCamera, carryCamera, rotateQuarter, quarterTurns, orbitDrag, panDrag, orbitZoom, contrastFromSlab,
  slabMax, slabView, contrastCeiling, stridedSamples, slabZ, loadedPlanes, heldPlanes, canMovePlanesInPlace, zControlsForLoaded, visibleExtentUm, lutFromHex, pickVolumeLevel, pickTileLevel,
  shouldUseBricks, CACHE_BUDGET_BYTES, VRAM_SAFETY, labelDimsMismatch, labelLevelsShort, changedStores, refreshMetaInPlace,
  VIEW_HALF_ANGLE, MAX_CHANNELS,
  type ViewerMeta, type OrbitCamera,
} from '../utils/volumeViewer'
import {
  prefetchWindow, prefetchDepth, walkPrefetch, stripCells, cacheRuns, readoutWidth,
} from '../utils/volumeCache'
import type { PlaybackHint } from '../utils/pageTable'
import {
  playHealthSummary, trimSamples, type PlayHealthSample,
} from '../utils/playHealth'
import { distinctChannelHexes } from '../utils/viewerColormap'
import { captureViewState, applyViewState, loadViewerProps, saveViewerProps, isToggleChannelHex } from '../utils/viewerProps'
import {
  screenToImagePx, cameraViewL0, l0RectToScreen, l0BoxToScreen, l0BoxCorners, BOX_EDGES, screenToL0, type L0Rect,
} from '../utils/viewerPick'
import { placeBox } from '../utils/anchorPosition'
import { peekPoint, fmtPosition, fmtMeasure, rulerLength, labelPopIndex, readoutChannels, READOUT_CHANNEL_ROWS } from '../utils/viewer/cursorReadout'
import { lensFetchChannels, lensChipCounts, lensCountLayer, type LensCountLayer, lensRadiusWheel, lensFocusView } from '../utils/viewer/channelLens'
import { useVwLens } from '../composables/useVwLens'
import { useVwLensQuery } from '../composables/useVwLensQuery'
import { BOX_HANDLES, resizeBox, drawnBox, squareBox, previewBoxNeeded, type BoxHandle, type BoxLimits } from '../utils/viewer/previewBox'
import { cropTaskBox, type CropPick } from '../utils/viewer/cropPick'
import ViewerCropBar from '../components/ViewerCropBar.vue'
import { overviewNeedsLoad, overviewKey } from '../utils/viewer/overviewThumb'
import { beginRect, updateRect, finishRect, type RectDraft } from '../utils/drawGeometry'
import { debouncedSave } from '../utils/debouncedSave'
import { isViewerOom } from '../utils/gpuErrors'
import {
  overlaysUrl, popTypesUrl, type PresentPopTypes, buildPointBufferLayers, pooledColourScale, overlayLayersSummary,
  buildMultiTrackBuffer, filterPayloadByLabels, filterPayloadByTracks, trackedLabelCount,
  filterPayloadByTrackSource, appendSkeletonLines, skeletonsUrl, SKELETON_BY_TYPE, spatialGraphsUrl, graphCoversFrame, graphEdgesBetween, regionEdgesUrl,
  type SkeletonPayload, type SpatialGraphPayload, type RegionEdgePayload, type OverlayPayload, type OverlayPop, type PointBuffer, type SegmentBuffer, type MultiTrackResult,
  type OverlayPopsPayload,
} from '../utils/viewerOverlays'
import { OVERLAY_TICK_KEY, parseOverlayTick, patchPopsLook, layerFetches, type OverlayTick, type PopLook } from '../utils/viewer/overlayTick'
import { heatUnit, seedRendererOverlays, setOverlayWindow, overlayPlaneWindow, type OverlayStyle,
         isTrackDrawable, type TrackColorMode, type UntrackedDots } from '../utils/viewerOverlays'
import { captureOverlayLayers, trackPopSourceKey, type CapturedLayer } from '../utils/overlayLayers'
import { popTypeInfo } from '../plots/popTypeRegistry'
import { CELL_POP_TYPES } from '../utils/overlayAutoShow'
import { widenLabelSlab, labelBpv, maskStoreFor, maskStoreQuery, drawnMaskVn, landscapeLabelsVn,
         shownLabelFiles, type MaskStore } from '../utils/viewerLabels'
import { maskPopTable, popsMaskLayer, trackclustMaskLayer, colourByMaskLayer, maskLayerShowsAny, type MaskPopLayer } from '../utils/maskPopTable'
import {
  buildBlob as buildBenchBlob, benchFilename, summarize as summarizeBench,
  type BenchSample, type BenchMeta, type BenchVram, type BenchWriteSample,
  type GpuFrameSample,
} from '../utils/benchRecorder'
import { toHex as rgbHex } from '../utils/colour'
import { PALETTES, POPULATION_PALETTE } from '../plots/plot'
import StillOverlay from '../components/StillOverlay.vue'
import GridOverlay from '../components/GridOverlay.vue'
import LandscapeOverlay from '../components/LandscapeOverlay.vue'
import TileMarkOverlay from '../components/TileMarkOverlay.vue'
import { computeLandscape, readCanvasImageData, augmentLandscape, landscapeViewL0, imageTileGrid, screenTileIds,
         type LandscapeResult, type AugmentTile } from '../utils/landscape'
import { plotHostToImageURL, loadImg, downloadDataUrl, fitPngLongSide } from '../plots/export'
import { screenshotFilename, isScreenshotChrome } from '../utils/viewerScreenshot'
import DrawSurface from '../components/DrawSurface.vue'
import VwLensChip from '../components/viewerWindow/VwLensChip.vue'
import { figureSpecFromView } from '../utils/figureSpec'
import VwLensesSection from '../components/viewerWindow/VwLensesSection.vue'
import { applyLensLook, lensLookOf, type LensLook } from '../utils/viewer/lensQuery'
import { lookForRender, viewerLook } from '../utils/viewer/viewerLook'
import { lensReadiness, type LensReadiness } from '../utils/viewer/lensReadiness'
import { openTaskInMainWindow } from '../lib/popout'
import { useTaskDefsStore } from '../stores/taskDefs'
import CaptureViewSurface from '../components/CaptureViewSurface.vue'
import { buildCaptureAddress, captureTimeS, resolveStoredAddress, type OverlayMark, type CaptureAddress } from '../utils/captureAddress'
import { composeFrameWithOverlay } from '../utils/overlayCompose'
import { announceShareOutcome, shareFailMessage } from '../utils/shareOutcome'
import AxesGizmo from '../components/AxesGizmo.vue'
import { elapsedLabel } from '../utils/stillOverlay'
import CcToggle from '../components/CcToggle.vue'
import ChipSelect from '../components/ChipSelect.vue'
import RangeSlider from '../components/RangeSlider.vue'
import CollapsibleSection from '../components/CollapsibleSection.vue'
import RoiSection from '../components/RoiSection.vue'
import type { RoiSpot } from '../utils/rois'
import VwLookBox from '../components/viewerWindow/VwLookBox.vue'
import TeleportPopover from '../components/TeleportPopover.vue'
import VwHeader from '../components/viewerWindow/VwHeader.vue'
import ComingSoonBadge from '../components/ComingSoonBadge.vue'
import VwPlaybackBar from '../components/viewerWindow/VwPlaybackBar.vue'
import VwOnImageOverlay from '../components/viewerWindow/VwOnImageOverlay.vue'
import VwConsoleRow from '../components/viewerWindow/VwConsoleRow.vue'
import VwTimeControls from '../components/viewerWindow/VwTimeControls.vue'
import VwOverlayToggles from '../components/viewerWindow/VwOverlayToggles.vue'
import VwAnnotationsSection from '../components/viewerWindow/VwAnnotationsSection.vue'
import VwSegmentationSection from '../components/viewerWindow/VwSegmentationSection.vue'
import VwTracksSection from '../components/viewerWindow/VwTracksSection.vue'
import VwChannelsSection from '../components/viewerWindow/VwChannelsSection.vue'
import VwPopulationsSection, { type VwPopLayer } from '../components/viewerWindow/VwPopulationsSection.vue'
import { viewerRefFor } from '../utils/kiwiTurn'
import { useCaptureDestination } from '../composables/useCaptureDestination'
import { useKiwiStore } from '../stores/kiwi'
import { MEDIA_BG } from '../plots/fixedColours'
import { ApiError, apiFetch, errorMessage, getBuffer, getJson, postJson, tryApi } from '../utils/api'

const route = useRoute()
const settings = useSettingsStore()
// Task-preview integration (P7): publishes what this viewer has open + its visible region for the
// task-preview store to feed into `/api/preview/run`, and reads back the active preview labels flag
// so the labels slab URL flips to the scratch `<vn>__preview.ome.zarr` when a preview is showing.
const viewerStore = useViewerStore()
const logStore = useLogStore()

const projectUid = String(route.query.project ?? '')
const imageUid = String(route.query.image ?? '')

// KIWI_CAPTURE_AND_BLACKBOARD_PLAN P1: DrawSurface's two capture-destination toggles resolve
// through this composable (persists to settings, refreshes pairing state on WS broadcasts).
const captureDest = useCaptureDestination(() => projectUid)
const kiwiStore = useKiwiStore()

// The cache-clear rev — bumped by `useViewerAutoUpdate` on task completion (or by any other publisher on
// the channel). Threaded into `sourceId` (tile atlas) and `BrickSource.rev` (brick page table) so a
// same-store rewrite invalidates the same way a version swap does: #779's mechanism reused, one
// more field. Reallocate() is called from the subscribe callback, so the atlas drops on the next
// tick. Read at mount so a viewer opened AFTER a publish still starts on the current rev.
const cacheClearRev = ref(readViewerCacheClearRev())
/** The mask's half of the rev: every mask fetch and mask id carries this one, so a rewritten mask (a
 *  segmentation finishing on the open image) refetches the mask alone and the channels stay. An image
 *  reload bumps both. */
const maskRev = ref(cacheClearRev.value)
/** Last cache-clear event handled — dedupes events that matched but didn't need a reload. */
let seenClearRev = ''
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
const bricksOverride = String(route.query.bricks ?? '')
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
/**
 * Which renderer kind currently backs `renderer.value` / `tileRenderer.value`. Consulted inside
 * `ensureRenderer` to decide "reuse vs. destroy+recreate" atomically, so a `bricksEnabled` flip
 * that races with an in-flight `reallocate` can't leave both callers looking at a null renderer.
 *
 * Why this exists: the previous design put the destroy in the watcher and let `ensureRenderer`
 * early-return on `renderer.value` truthiness. Between the truthiness check and the awaited
 * continuation, the watcher fired, nulled `renderer.value`, and the resuming reallocate's
 * `if (!r) return` bailed silently — a hang on 3D→2D toggle for images that need a renderer swap
 * ("when i switch to 3d and then back to 2d. it gets stuck on loading
 * timepoint again"). Now the destroy sits INSIDE the ensureRenderer IIFE, gated on kind mismatch,
 * so the create branch runs whenever the desired kind isn't already live.
 */
const currentRendererKind = ref<'brick' | 'flat' | 'tile' | null>(null)
/** Session OOM-fallback flags — bidirectional AND mode-scoped. When the FLAT (or TILE) renderer
 *  surfaces an OOM under mode `m`, `bricksForcedByOom` holds that `m`; the fallback then only
 *  applies while `mode.value === m`. Scoping matters: 3D flat legitimately OOMs on a big volume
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
 *  because `reallocate` guards on `meta.value` being non-null first, and a mode / setting /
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
  // Nullness gate is load-bearing: `mode` is declared LATER in the setup, so touching `mode.value`
  // during the initial `watch(bricksEnabled)` dep-collect throws a TDZ ReferenceError. When both
  // flags are null (the setup-time state), we cannot possibly be forcing anything anyway.
  const brf = bricksForcedByOom.value
  const flf = flatForcedByOom.value
  if (brf !== null && brf === mode.value) return true
  if (flf !== null && flf === mode.value) return false
  const m = meta.value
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
  return shouldUseBricks(m, mode.value, budget, zWindowActive.value ? 2 * zWindowHalf.value + 1 : 1)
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
const brickKnobThr = parseNumQuery(route.query.brickThr, 256)
// URL param present? Only then does `?brickThr` win over the persisted quality tier — an unset
// param must NOT collapse to 256 and freeze the tier control, which is why the raw string is
// checked here rather than trusting `brickKnobThr`'s fallback.
const brickKnobThrFromUrl = String(route.query.brickThr ?? '') !== ''
const brickKnobBias = parseNumQuery(route.query.brickBias, 0)
const brickKnobHold = String(route.query.brickHold ?? '1') !== '0'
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
const benchEnabled = ref(String(route.query.bench ?? '') === '1')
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
  const on = benchEnabled.value || openSection.value === 'debug'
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
/** Save the current bench state as a JSON download. Filename encodes mode + image + iso date
 *  so a directory of them doesn't collide across images or renderers. */
function benchSave() {
  const m = meta.value
  if (!m) return
  const iso = new Date().toISOString()
  const benchMeta: BenchMeta = {
    projectUid, imageUid, valueName: valueName.value || '',
    nT: m.nT, nC: m.nC, nZ: m.nZ, nY: m.nY, nX: m.nX,
    nLevels: m.levels?.length ?? 1,
    bytesPerVoxel: m.bytesPerVoxel,
  }
  const r = renderer.value
  const br = r?.brickResidency?.()
  const vram: BenchVram | null = r ? {
    cacheCapacity: r.cache.capacity,
    cacheBytesPerTimepoint: r.cache.bytesPerTimepoint,
    cacheZDepth: r.cache.zDepth,
    residentTimepoints: r.residentTimepoints().length,
    brickCurrentLevel: br?.currentLevel ?? -1,
    residentBricks: br?.resident.length ?? 0,
    brickSizeVox: br?.brickSizeVox ?? [0, 0, 0],
  } : null
  // Full Debug-panel snapshot — everything else the panel currently shows, so the saved blob is
  // self-contained rather than "here are numbers, ask the user what they were looking at".
  const debug: Record<string, unknown> = {
    gpu: {
      // What the cache/renderer decisions used, then the raw per-powerPreference readout.
      stable: stableAdapterReport.value,
      active: activeAdapter.value,
      diag: gpuDiag.value,
    },
    shader: shader.value,
    bricks: br ?? null,
    imageInfo: {
      slabLevel: slabLevel.value,
      renderNX: renderNX.value,
      renderNY: renderNY.value,
      resident: resident.value.length,
      capacity: gpu.value.capacity,
      capped: gpu.value.capped,
      hits: hits.value,
      misses: misses.value,
      lastMissMs: lastMissMs.value,
      lastTiming: timing.value,
      contrastSource: m.contrastSource ?? null,
    },
    knobs: {
      viewerSteps: settings.viewerSteps,
      viewerCacheFrames: settings.viewerCacheFrames,
      viewerCompress: settings.viewerCompress,
      opaqueCanvas: opaqueCanvas.value,
      testPattern: testPattern.value,
      brickKnobThr, brickKnobBias, brickKnobHold,
      brickKnobThrFromUrl, effectiveMaxIntersect: effectiveMaxIntersect.value,
      viewerBrickTier: settings.viewerBrickTier,
      // Included in the bench save so two saves at different playback rates are distinguishable.
      viewerFps: settings.viewerFps,
    },
    // Play-health rolling window as captured at Save time — plus the summary so a reader does
    // not have to re-derive it. Empty when no play session was active in the window.
    playHealth: {
      summary: playHealth.value,
      samples: playHealthSamples.value,
      windowMs: PLAY_HEALTH_WINDOW_MS,
      maxSamples: PLAY_HEALTH_MAX_SAMPLES,
    },
  }
  const blob = buildBenchBlob({
    mode: bricksEnabled.value ? 'brick' : 'flat',
    meta: benchMeta,
    t0: benchT0.value,
    savedAt: performance.now(),
    isoDate: iso,
    firstFrameMs: benchFirstFrameMs.value,
    frames: benchFrames.value,
    bytesFetched: benchBytes.value,
    vram,
    writes: benchWrites.value,
    gpuFrames: benchGpuFrames.value,
    debug,
  })
  const json = JSON.stringify(blob, null, 2)
  const url = URL.createObjectURL(new Blob([json], { type: 'application/json' }))
  const a = document.createElement('a')
  a.href = url
  a.download = benchFilename(blob.mode, imageUid, iso)
  document.body.appendChild(a); a.click(); a.remove()
  // Free after the click has been dispatched — Firefox drops the download if we revoke sync.
  setTimeout(() => URL.revokeObjectURL(url), 1000)
  vlog('info', `Bench saved: ${a.download}`,
       `${blob.summary.nFrames} frames · ${(blob.bytesFetched / 1e6).toFixed(1)} MB · ` +
       `first ${blob.firstFrameMs?.toFixed(0) ?? '—'} ms`)
}
/**
 * Which VERSION of the image is on screen. The picker is the header's provenance chip (VwHeader). On
 * mount, prefer the shared bag over the URL query — the URL was frozen when the popup opened; the bag
 * is what has been picked since.
 *
 * Empty means "whatever the server resolves", which is the ACTIVE version (what a task would run
 * against). The meta response says which one that was.
 */
const valueName = ref(
  settings.getImageVersion(imageUid) || String(route.query.valueName ?? ''),
)
/**
 * The image's SET and display name are both server-owned (`/api/viewer/meta`, 2026-08-28). The URL
 * used to carry them so the pop-out had a title and per-set prefs before the first fetch; that
 * grew the query to five keys, and the server always knew both, so the round trip became the one
 * source. Both start empty and populate once `meta` resolves — one frame of window-local defaults
 * for per-set prefs before the real values land, which is not perceptible next to the slab fetch.
 *
 * Per-set preferences (point size, colour-by, which population type is shown) live in
 * `settings.getPointSize` and friends, keyed on `setUid.value`. Empty setUid = a viewer opened
 * without a set context (rare — export path) → window-local defaults, same fallback as before.
 */
const setUid = computed(() => meta.value?.setUid ?? '')
const imageName = computed(() => meta.value?.name ?? '')

/**
 * A second click on a DIFFERENT image's eye — the main window opens the viewer with the same window
 * NAME, so the browser reuses this popup and only updates its hash. `projectUid`/`imageUid` above are
 * `const`s captured at setup, so a hash change on its own leaves the viewer painting the FIRST image
 * for ever. We already have a full re-init pipeline — mounting — so hard-reload the popup when the
 * query names a new image and let it run.
 */
watch(() => route.query.image, next => {
  const nextUid = String(next ?? '')
  if (nextUid && nextUid !== imageUid) window.location.reload()
})

const canvas = ref<HTMLCanvasElement | null>(null)
/** The canvas's CSS size, as reactive state — `clientWidth/Height` are plain DOM reads, so a computed
 *  that reads them is not re-run by a window resize and its overlay stays where the old size put it.
 *  Written by the frame closure (`usePlotResize`, which the canvas's ResizeObserver drives); every
 *  overlay positioned in canvas px reads this instead. */
const canvasSize = ref({ w: 0, h: 0 })
const renderer = shallowRef<VolumeRenderer | null>(null)
/**
 * The 2D pan/zoom viewer for whole-slide images (`docs/todo/VIEWER_TILES_PLAN.md` → Phase C).
 *
 * Lives alongside the volume renderer, NOT instead of it: swapping every code path over would break
 * the timecourse view that already works. Instead the tile pipeline turns on for the case it exists
 * to serve — a large plane whose whole-fetch does not fit — and the whole-plane MIP shader keeps the
 * timecourse and small-image cases untouched.
 *
 * A pop-out canvas has ONE WebGPU context, so `renderer` and `tileRenderer` are alternates: whichever
 * mode is active owns the canvas, and swapping mode destroys one before creating the other. Same cost
 * as a `reallocate` today — mode swap is already a full refetch.
 */
const tileRenderer = shallowRef<TileRenderer | null>(null)
const meta = ref<ViewerMeta | null>(null)
const error = ref('')
const starting = ref('')
/** The timepoint asked for. `shownT` is what is actually on the canvas — they differ while loading. */
const t = ref(0)
const shownT = ref(-1)
const resident = ref<number[]>([])
const loadingT = ref<number[]>([])
const playing = ref(false)
/**
 * Brightest voxel SEEN SO FAR per channel, from the timepoints this client has actually loaded. The
 * slider's ceiling is derived from it (`contrastCeiling`) rather than being the dtype maximum, which
 * would put a real 0–545 range in the first 1% of the slider's travel.
 *
 * It only ever grows, and that is the fix rather than an optimisation: taken from the FIRST timepoint
 * and held, it clipped the slider below the data whenever later frames were brighter. It also
 * deliberately survives a mode or plane change — a ceiling that dropped would re-scale the slider
 * under a value the user had already set.
 */
const seenMax = ref<number[]>([])
/**
 * Per-channel monotone ceiling of `ch.hi` values the user (or Reset) has actually asked for.
 *
 * Why it exists: the slider's `max` used to be `max(chMax, ch.hi, 1)`. When `hi > chMax` — the
 * usual state right after "Reset to full bit range", which sets `hi = dtypeMax` on data whose
 * `seenMax` is a fraction of that — every drag of `hi` downward pulled the slider's ceiling down
 * with it, so the handle appeared pinned at the right edge and the whole travel range collapsed
 * under the pointer, with no way to drag `hi` back up.
 *
 * `hiCeiling` grows monotonically to include every `ch.hi` ever set — via slider drag, Reset, or
 * a restored autosave — so the slider max never shrinks under a value the user has seen. Auto is
 * the ONE deliberate exception: it explicitly shrinks the ceiling back to `autoWin.max` (via
 * `shrinkHiCeilingToAuto`) because Auto's semantics are "put me at a smart window on the data",
 * pair to Reset's "put me at the raw sensor range". Reset to meta change (with `seenMax`) so a
 * fresh image doesn't inherit the previous one's range.
 */
const hiCeiling = ref<number[]>([])
const chMax = computed(() =>
  seenMax.value.map(v => contrastCeiling(v, meta.value?.bytesPerVoxel ?? 2)))
/** Per-channel percentile window of the first timepoint loaded, behind the "Auto" button. Taken ONCE
 *  per image, like the server's: recomputed per timepoint, playback flickers as the window chases each
 *  frame's own distribution (WEB_VIEWER_PLAN.md decision 5). */
const autoWin = ref<({ lo: number; hi: number; max: number } | undefined)[]>([])
/** Stash of the LAST fetch's raw per-channel buffers + the row length + bytes-per-voxel needed to
 *  interpret them. Kept so `viewerAutoContrastPercent` can recompute `autoWin` in place without
 *  waiting for the next scrub — the reason the previous "just clear it" approach silently no-op'd
 *  the Auto button. `shallowRef` because the elements are big ArrayBuffers
 *  we never mutate, only replace whole. */
const lastFetchedBufs = shallowRef<(ArrayBuffer | undefined)[] | null>(null)
const lastFetchedRowLen = ref(1)
const lastFetchedBpv = ref(2)
/** Per-channel strided subsample of the last-fetched slab, drawn as the histogram behind each
 *  contrast slider's rail. `shallowRef` because the elements are big typed arrays we never mutate.
 *  Populated in the same place as `lastFetchedBufs` so the histogram lands the moment the pixels
 *  do; null while nothing has landed yet (brick renderer path never populates — see the
 *  `setOnBrickLoaded` callback, which only sees per-channel maxima, not the pixels). */
const channelSamples = shallowRef<((Uint16Array | Uint8Array) | undefined)[] | null>(null)
/** `bufs` may have holes — a tile fetch brings only the visible channels. A hole keeps the channel's
 *  previous buffer when it has the same row length (same geometry), so a hidden channel's histogram
 *  survives the next tile; otherwise it stays empty until that channel is fetched. */
function stashForAutoRecompute(bufs: readonly (ArrayBuffer | undefined)[], rowLength: number, bpv: number) {
  const prev = lastFetchedRowLen.value === rowLength && lastFetchedBpv.value === bpv
    ? lastFetchedBufs.value : null
  const merged = Array.from({ length: Math.max(bufs.length, prev?.length ?? 0) },
                            (_, c) => bufs[c] ?? prev?.[c])
  lastFetchedBufs.value = merged
  lastFetchedRowLen.value = rowLength
  lastFetchedBpv.value = bpv
  channelSamples.value = merged.map(b => (b ? stridedSamples(slabView(b, bpv), rowLength) : undefined))
}
function recomputeAutoWin() {
  const bufs = lastFetchedBufs.value
  if (!bufs) { autoWin.value = []; return }
  autoWin.value = bufs.map(b => (b
    ? contrastFromSlab(slabView(b, lastFetchedBpv.value), lastFetchedRowLen.value,
                       undefined, settings.viewerAutoContrastPercent)
    : undefined))
}
/** The channels' `lo`/`hi` as the SERVER shipped them (autosaved or first-load percentile) — the
 *  reset target. Snapshot once at meta load; a drag on the slider only changes the live values, so
 *  restoring these gets the user back to a picture they know worked. */
const initialContrast = ref<{ lo: number; hi: number }[]>([])
/** Same snapshot for the per-channel LUT (the colour), so the "Distinct colours" toggle can be
 *  turned OFF and put every channel back to the server default. Deep-copied — the toggle mutates
 *  `channels[c].lut` in place. */
const initialLUTs = ref<number[][][]>([])
/**
 * Assign each channel its `distinctChannelHexes` hue (utils/viewerColormap.ts — the house `distinctColors`
 *  golden-angle helper, as hex; the movie picker reads the same list). Same idiom as `randomcoloR::distinctColorPalette`
 *  in the old R viewer. Toggle off restores the server-shipped colours.
 *
 * A preference (`settings.viewerDistinctColours`, default ON), so a fresh image opens in distinct hues —
 *  `loadVersion` applies it before the first frame. Saved view state still wins for a colour the user
 *  PICKED; see `isToggleChannelHex` (utils/viewerProps.ts).
 */
const distinctChannelColours = computed({
  get: () => settings.viewerDistinctColours,
  set: (on: boolean) => { settings.viewerDistinctColours = on },
})
function applyChannelColours(m: ViewerMeta, on: boolean) {
  if (on) {
    const nch = Math.min(m.nC, MAX_CHANNELS)
    distinctChannelHexes(nch).forEach((hex, c) => { m.channels[c].lut = lutFromHex(hex) })
  } else {
    m.channels.forEach((ch, c) => {
      const init = initialLUTs.value[c]
      if (init) ch.lut = init.map(stop => [...stop])
    })
  }
}
watch(distinctChannelColours, on => {
  const m = meta.value
  if (!m) return
  applyChannelColours(m, on)
  pushChannels()
})
const timing = ref<{ fetchMs: number; uploadMs: number; serverMs: number } | null>(null)
/**
 * The uniform block as the shader last received it — Debug only.
 *
 * A frame that draws nothing has no other evidence to offer: the fetch reports bytes, the cache reports
 * residency, and both can be perfect while the box is the wrong size or the camera is somewhere else
 * entirely. This is the one readout that separates "the data never arrived" from "the data is there and
 * the camera is not looking at it".
 */
const shader = ref<UniformState | null>(null)

/**
 * Clear the canvas to magenta and draw nothing — Debug only, off by default.
 *
 * The one question the offscreen probe cannot answer: it renders into its own texture, so it proves
 * the shader works without proving anything reaches the SCREEN. This uses the real swap chain and the
 * simplest operation on it. Magenta appears → the canvas composites, and the fault is between the
 * draw and the swap-chain texture. Magenta does not appear → nothing this canvas draws is ever shown,
 * and the fault is below us: the browser, the compositor, or something filtering the page.
 */
const testPattern = ref(false)
/**
 * Composite the canvas as `opaque` instead of `premultiplied` — Debug only, off by default.
 *
 * The shader writes alpha 1 on every path, so the two are pixel-identical; they differ only in which
 * compositor path the browser takes. `opaque` is the mode that can be refused or mishandled, and on
 * this machine it showed nothing at all — including a magenta clear with no shader involved, and in a
 * standalone WebGPU page sharing only that one line. Kept as a switch so the comparison stays
 * available rather than becoming folklore.
 */
const opaqueCanvas = ref(false)

/**
 * With the test fill on, read the CANVAS ELEMENT back and say what it holds.
 *
 * This is the end of the line for the blank-viewer diagnosis. The fill clears the real swap-chain
 * texture to magenta with no pipeline, no bind group and no shader — the simplest thing WebGPU can be
 * asked to do. If the element then reads magenta while the screen is black, the canvas holds the
 * colour and is not being composited: nothing in this repo can fix that. If the element reads black
 * too, the clear never reached the swap chain, which IS ours.
 */
async function checkFill() {
  if (!canvas.value) return
  // Two frames of grace: the clear is submitted from a rAF and the snapshot must see the result of it,
  // not of the frame before.
  await new Promise(r => requestAnimationFrame(() => requestAnimationFrame(r)))
  const c = await sampleCanvas(canvas.value)
  const pct = (v: number) => (v * 100).toFixed(1) + '%'
  vlog('warn',
       testPattern.value
         ? `Test fill ON — canvas element holds ${c ? `${pct(c.lit)} lit / max ${pct(c.max)}` : 'nothing readable'}`
         : `Test fill OFF — canvas element holds ${c ? `${pct(c.lit)} lit / max ${pct(c.max)}` : 'nothing readable'}`,
       testPattern.value
         ? 'The fill clears the swap-chain texture to magenta with no shader involved. Lit here + a ' +
           'black screen = the canvas is not being composited, which is below this app. Black here = ' +
           'the clear never reached the swap chain, which is ours.'
         : 'Baseline, for comparison with the fill.')
}

/**
 * The browser renders but does not DISPLAY — set when the shader produced an image and the canvas
 * element came back black.
 *
 * Not a debug field: it is the difference between a viewer that looks broken and one that says what is
 * wrong. This state is unfixable from here — the pixels exist, the canvas holds nothing, and no shader,
 * uniform or pipeline change moves it (Firefox 154 / Wayland / Mesa iris, both `alphaMode` paths, and a
 * standalone WebGPU page sharing none of this code: all black, 2026-08-25). What it needs is a
 * sentence, because a black rectangle reads as "this image is empty".
 */
const displayFault = ref(false)

/** What the shader last actually produced — see `sampleFrame`. Debug only. */
const probe = ref<FrameSample | null>(null)
/** What the CANVAS ELEMENT holds after that draw — see `utils/canvasSample.ts`. The pair is the whole
 *  diagnosis: shader lit + canvas black is a swap-chain problem, both lit is a compositing one. */
const canvasProbe = ref<CanvasSample | null>(null)
/**
 * Say it in the app's console, not just in this window.
 *
 * This is a pop-out — a second app instance with its own store and NO console rail (App.vue renders one
 * only for the shell) — so a `logStore` call here would go somewhere nobody can read. The channel puts
 * the line in the app's console you already watch, which is the whole ask: "can't we print this to
 * the console".
 */
const vlog = (level: 'info' | 'warn' | 'error', message: string, detail?: string) =>
  publishUiLog({ level, message, detail, source: 'viewer' })
/** Announce the geometry once per box, not once per frame — set wherever the box is (re)built. */
const announce = ref(true)
/**
 * The last attempt at THIS image never reached a frame — see `utils/viewerCrashGuard.ts`.
 *
 * The probe below cannot see this case: the adapter answers, `r16uint` checks out, and the driver
 * segfaults later anyway, taking the browser with it before any handler runs. Reopening the window
 * lands on the same URL, so the next click is the same crash. We start held instead.
 */
const heldAfterCrash = ref(false)
/** The GPU verdict, shown WITH the hold. Sending someone to Settings → Diagnostics from a pop-out
 *  means finding another window; the probe is one call and the answer belongs next to the question. */
const heldProbe = ref('')

/**
 * The population layers: one h5ad-derived overlays payload per (segmentation × cell pop type that is
 * on). Only the MASK is one segmentation at a time; populations are not a property of the shown
 * segmentation, so every segmentation's flow / clust / region pops draw together
 * (docs/todo/VIEWER_OVERLAY_PARITY_PLAN.md).
 *
 * Fetched whole, not per timepoint, because each is small — measured at 2.0 MB for the largest cell
 * table in the dev projects and 0.13 MB for the typical one, against 8.8 MB for a single 2D slab. So
 * there is no request path here that a scrub can spam, and nothing to keep coherent with the
 * timepoint cache.
 */
type PopLayer = VwPopLayer
const popLayers = ref<PopLayer[]>([])
/** Which pop types this image has pops of (`/api/viewer/pop-types`) — "On the image" shows a switch
 *  only for those. `null` until answered. Refetched with every overlay load, so a gate write or a
 *  finished task updates it on the same pings. */
const presentPopTypes = ref<PresentPopTypes | null>(null)
async function loadPresentPopTypes() {
  if (!projectUid || !imageUid) return
  try {
    presentPopTypes.value = await getJson<PresentPopTypes>(popTypesUrl({ projectUid, imageUid }),
                                                           { cache: 'no-store', quiet: true })
  } catch { /* keep the last answer: a failed probe must not hide switches */ }
}
/** A pop's key across layers — paths collide between segmentations and pop types (`/qc` on two). */
const popKey = (vn: string, popType: string, path: string) => `${vn}::${popType}::${path}`
/** Whether a layer's pop is DRAWN — its eye (`hiddenPops`) is the only authority; the manager's
 *  `show` only seeds a pop the viewer has no stored eye for. The points, the capture snapshot and the landscape counts all ask
 *  here, so they agree on what is on screen. */
const popDrawn = (l: PopLayer, path: string) => !hiddenPops.value.has(popKey(l.vn, l.popType, path))
/** A layer's hidden pop paths — `popDrawn`'s complement, the shape the points and the mask table take. */
const layerHidden = (l: PopLayer) => new Set(l.payload.pops.filter(p => !popDrawn(l, p.path)).map(p => p.path))
/** Whether a layer's pop draws a cell-track ribbon — its OWN eye, not the point eye: the "Show
 *  cell-track ribbons" chip on, the segmentation not stood down for trackclust, a track-drawable pop
 *  (`isTrackDrawable`), its ribbon eye on (`ribbonEyes` — kept over the manager's `show` like the
 *  point eye, so the eye is the one authority). The ribbons ask here; the capture snapshot reads the
 *  sources they built (`trackSources`). */
function popRibbonDrawn(l: PopLayer, p: OverlayPop): boolean {
  if (!spec.showGatedTracks) return false
  if (trackclustHolds(l.vn)) return false
  return isTrackDrawable(p) && popEyeOn(ribbonEyes.value, l.vn, l.popType, p.path, p.show)
}
/** Trackclust is drawing this segmentation, which stands its cell-track ribbons down. */
function trackclustHolds(vn: string): boolean {
  return !!spec.popVisible.trackclust && trackclustPayloads.value.has(vn)
}
const overlaysErr = ref('')
/**
 * Track ribbons are drawn from PER-SEGMENTATION payloads, one per vn the panel's track eye has
 * ticked — so a user can see coastalFg's tracks AND coastalSm15's tracks at the same time, whatever
 * segmentation the pop manager is on. Cached across renders so a repeat toggle is instant; refreshed when trackVisibility
 * changes or the viewer is pinged for an overlay update. Viewer draws one Tracks layer per vn;
 * this is the WebGPU analogue.
 */
const trackPayloads = ref<Map<string, OverlayPayload>>(new Map())
/** Trackclust pops payload per ticked vn — a SECOND cache, keyed on the same vns but fetched with
 *  `popType=trackclust` so `pops` carries the track-cluster populations for that vn. Populated on
 *  loadTracks when the panel's Trackclust master toggle is on; used by rebuildOverlays to add one
 *  filtered-by-pop-labels source per trackclust pop with `pop.colour`. See
 *  VIEWER_CONTROLS_SPLIT_PLAN.md → P7 tail. */
const trackclustPayloads = ref<Map<string, OverlayPayload>>(new Map())
/** The colour-by column `trackclustPayloads` were fetched with (`fetchTrackclustPayload`). */
let trackclustPayloadsCb = ''
/** Per-source (per-vn) counts + palette hex from the last `buildMultiTrackBuffer` result. Feeds the
 *  Tracks legend so a viewer with several ticked eyes shows a swatch key rather than a rainbow with
 *  no reading. */
const trackSources = ref<MultiTrackResult['sources']>([])
/** Speed range in µm per hop (Δt = 1 frame), or null when the mode isn't speed. Feeds the ramp
 *  legend under the Tracks control block, same shape as the point colour-by numeric scale. */
const trackSpeedRange = ref<[number, number] | null>(null)
/** The cell pop types the panel has on — the ones `loadOverlays` fetches, for every segmentation.
 *  Reactive through `_setPrefs`, which the storage bridge updates whenever the panel toggles an icon. */
const shownPopTypes = computed(() => {
  const on = spec.popVisible
  return CELL_POP_TYPES.filter(pt => on[pt])
})
const popsPanelOn = computed(() => shownPopTypes.value.length > 0)
/** Track colour mode — persisted per set. Empty setUid = a viewer opened without a set context
 *  (rare); falls back to the default 'track'. */
const trackColorMode = computed<TrackColorMode>({
  get: () => spec.trackColourMode as TrackColorMode,
  set: (v) => { if (setUid.value) settings.setTrackColorMode(setUid.value, v); rebuildOverlays() },
})
/** Untracked dots while tracks are drawn (per set): dim ("Tracked only", the default), hide or show —
 *  `spec.dimUntracked` / `spec.hideUntracked` follow it. */
const untrackedDots = computed<UntrackedDots>({
  get: () => !setUid.value ? 'dim'
    : !settings.getDimUntracked(setUid.value) ? 'show'
    : settings.getHideUntracked(setUid.value) ? 'hide' : 'dim',
  set: (v) => {
    if (!setUid.value) return
    settings.setDimUntracked(setUid.value, v !== 'show')
    settings.setHideUntracked(setUid.value, v === 'hide')
  },
})
/** Set the per-source override colour (Solid mode legend picker). No-op without a setUid, since the
 *  override is per set — a rare viewer opened without one just keeps the palette default. */
function setTrackSourceColour(vn: string, hex: string) {
  if (!setUid.value) return
  settings.setTrackSourceColour(setUid.value, vn, hex)
  rebuildOverlays()
}
/**
 * The pop manager's CURRENT (valueName, popType) for THIS image. Published to `cc.gatingCurrent`
 * by the gating store (main window) on selectImage + on any (valueName, popType) change, and
 * refreshed here on `storage` events. Read by `loadOverlays` so the viewer draws the pops the
 * user is authoring, not the pops of the "active segmentation" resolved server-side. Empty
 * strings = fall back to the server default (`_resolve_vn` + popType=flow) — the previous
 * behaviour, preserved for a viewer opened before the pop manager has selected anything.
 * "why do you have flowtom as the only pop source for fXgbTl. it should
 * switch depending on the pop manager not depending on the segmentation being shown on the image".
 */
const readGatingCurrent = () => readGatingCurrentFor(imageUid ?? '')
/** The segmentations overlays draw from — every one with a cell table, mask or not. */
const cellTableNames = () => meta.value?.cellTableNames ?? meta.value?.labelNames ?? []
const gatingCurrent = ref(readGatingCurrent())
/** What this viewer draws (`utils/viewer/drawSpec.ts`) — the one reader of the settings that decide
 *  the picture, the same one every recording reads. Each field is a getter: reading one tracks only
 *  its own settings. Eye reconciles and write-backs still go to the settings store. */
const specSource: DrawSpecSource = {
  get imageUid() { return imageUid ?? '' },
  get setUid() { return setUid.value },
  get labelNames() { return meta.value?.labelNames ?? [] },
  get trackNames() { return cellTableNames() },
  get branchNames() { return meta.value?.branchNames ?? [] },
  get spatialGraphNames() { return meta.value?.spatialGraphNames ?? [] },
  get regionEdgeNames() { return meta.value?.regionEdgeNames ?? [] },
  get channelNames() { return meta.value?.channels.map(c => c.name) ?? [] },
  get nZ() { return meta.value?.nZ ?? 0 },
  get nT() { return meta.value ? meta.value.nT : undefined },
  get version() { return meta.value?.valueName ?? valueName.value ?? '' },
  get viewState() { return (viewerStore.viewState ?? null) as unknown as ViewerDrawSpec['viewState'] },
  get gating() { return gatingCurrent.value },
}
const spec = drawSpecOf(specSource, settings)
// The pop-type and ribbon switches are also set in THIS window now ("On the image",
// docs/todo/VIEWER_ON_THE_IMAGE_PLAN.md), and a window's own localStorage write fires no `storage`
// event here — so the window watches the switches itself rather than waiting for a ping. Mask and label-file
// choices need no watch: the mask is read through `spec`, reactively.
watch(() => shownPopTypes.value.join(','), () => { void loadOverlays() })
watch(() => [spec.showGatedTracks, !!spec.popVisible.trackclust, ...Object.entries(spec.trackVisible).filter(([, v]) => v).map(([k]) => k)].join(','),
      () => { void loadTracks() })
// "Tracked only" dims untracked dots of the segmentations whose tracks are drawn — a recolour of the
// points, so a rebuild, no fetch
watch(() => [spec.dimUntracked.join(','), spec.hideUntracked.join(',')].join('|'), () => rebuildOverlays())

/**
 * `settings.viewerSelectMode` reactivity ACROSS windows. The popup viewer is its own Pinia
 * instance, so a change to `viewerSelectMode` in the main window's settings store does NOT
 * propagate — a localStorage `storage` event does. Same idiom as `cc.gatingCurrent` above and
 * `cc.viewerOverlaysTick` below. Kept as a local ref rather than reading `settings.viewerSelectMode`
 * so the storage listener has a single obvious target.
 */
const selectModeActive = ref<boolean>(
  (typeof localStorage !== 'undefined' && localStorage.getItem('cc.viewerSelectMode') === 'select')
  || settings.viewerSelectMode === 'select',
)
function readSelectMode(): boolean {
  if (typeof localStorage === 'undefined') return false
  return localStorage.getItem('cc.viewerSelectMode') === 'select'
}
/** Flip the mode from the viewer itself — mirrors what the gating toolbar's pointer does, so a user
 *  can stay in the viewer window without reaching back to the module page. Writes both the local
 *  ref (immediate) AND localStorage (the main-window's settings store watches this key). */
function toggleSelectMode() {
  const next = !selectModeActive.value
  selectModeActive.value = next
  try { localStorage.setItem('cc.viewerSelectMode', next ? 'select' : 'off') } catch { /* noop */ }
}
/** The population rows' eyes, per segmentation (`utils/viewer/popEyes.ts`). PERSISTED per
 *  (imageUid × vn) via `settings.getPopEyes` and separate from the manager's `show`, which only seeds
 *  a pop with no stored eye — so a gate edit (which refetches) no longer resets what the user chose. */
const popEyes = ref<Map<string, PopEyes>>(new Map())
/** Which clustering runs the populations list shows, per layer (`utils/popRuns.ts`) — the newest until
 *  picked; a pop of a hidden run is neither listed nor drawn (`hiddenPops`). Shared with the canvas
 *  picker, per project. Only a layer whose pops come from two or more runs gets a row of run chips. */
const popRunFilter = usePopRunFilter(() => projectUid)
const layerRuns = (picks: typeof popRunFilter.picks.value, layers: readonly PopLayer[]) =>
  new Map(layers.map(l => [runGroupKey(l.vn, l.popType),
                           { all: popRuns(l.payload.pops), shown: shownRuns(picks, l.vn, l.popType, l.payload.pops) }]))
const popLayerRuns = computed(() => layerRuns(popRunFilter.picks.value, popLayers.value))
const runListedIn = (l: PopLayer, run: string | undefined) =>
  runListed(popLayerRuns.value.get(runGroupKey(l.vn, l.popType))?.shown ?? [], run)
/** Populations whose eye is off, by `popKey` — what the points, capture and landscape ask. */
const hiddenPops = computed(() => new Set(popLayers.value.flatMap(l => l.payload.pops
  .filter(x => !popEyeOn(popEyes.value, l.vn, l.popType, x.path, x.show)
               || !runListedIn(l, x.run))
  .map(x => popKey(l.vn, l.popType, x.path)))))
/**
 * The Tracks rows' eyes — a pop's RIBBONS, separate from its POINTS (`popEyes`). A user showing points
 * for `/qc/CD169-/cells` and hiding its tracks is a valid state — collapsing the two would silently link
 * them, which the plan (MULTI_POP_TRACKING_PLAN.md Decision 5) rejects.
 *
 * Same shape and rules as the point eyes (`utils/viewer/popEyes.ts`, #1766): PERSISTED per
 * (imageUid × vn) via `settings.getPopEyes(…, 'ribbons')`, the manager's `show` only seeds a pop with no
 * stored eye, and a refetch (the manager pings on every gate write) reconciles rather than reseeds.
 * The off paths are published to `settings.setTrackPopHidden` for the movie recorder (`viewerLook`).
 */
const ribbonEyes = ref<Map<string, PopEyes>>(new Map())
/** Store the ribbon eyes of every segmentation that changed, and publish their off paths. */
function storeRibbonEyes(next: Map<string, PopEyes>) {
  if (imageUid) for (const [vn, e] of next) {
    if (!samePopEyes(settings.getPopEyes(imageUid, vn, 'ribbons'), e)) settings.setPopEyes(imageUid, vn, e, 'ribbons')
    const off = offPaths(e), published = settings.getTrackPopHidden(imageUid, vn)
    if (off.length !== published.size || off.some(x => !published.has(x)))
      settings.setTrackPopHidden(imageUid, vn, new Set(off))
  }
  ribbonEyes.value = next
}
/**
 * Point size, SHARED with the panel when the set is known. `computed` with a setter so every read
 * and write goes to the one store the panel already uses — the same image cannot then look different
 * depending on which eye opened it. Falls back to the window's own setting when there is no set uid.
 */
const pointSize = computed({
  get: () => spec.pointSize,
  set: (v: number) => setUid.value ? settings.setPointSize(setUid.value, v) : (settings.viewerPointSize = v),
})
// Screen-px width of the black outline drawn around every point. 0 disables it, so the default keeps
// the existing rendering pixel-identical. Shares `pointSize`'s per-set/global fallback.
const pointBorder = computed({
  get: () => spec.pointBorder,
  set: (v: number) => setUid.value ? settings.setPointBorder(setUid.value, v) : (settings.viewerPointBorder = v),
})
/**
 * Which obs column shades the points, '' for the population colour. **Read only** in the viewer —
 * locked decision 3. The CHOICE is the "On the image" colour-by select (VwOnImageOverlay), keyed per
 * set in `settings.setColourBy`. A change here
 * is a request for the server (the values come from disk), so a watch refetches the overlays.
 * See docs/todo/VIEWER_CONTROLS_SPLIT_PLAN.md P4.
 */
const colourBy = computed(() => spec.colourBy)
// the track-cluster payloads carry the column too (ribbons + mask), so they refetch with it
watch(colourBy, () => { void loadOverlays(); if (spec.popVisible.trackclust) void loadTracks() })
/**
 * Which segmentation's MASK is drawn, '' for none.
 *
 * The CHOICE is the mask eye in "On the image" (VwOnImageOverlay), keyed per image in
 * `settings.getLabelVisibility`. Here we read whichever vn is ticked on and render it.
 *
 * STILL ONE AT A TIME. Multi-mask rendering (multi-texture bind group) is a later phase; if the
 * panel has more than one ticked, the first one wins deterministically. This is the visible
 * limitation the row hint below spells out.
 */
/** The `bricksEnabled` the latest `reallocate()` started with — see the `bricksEnabled` watcher. */
let allocatedBricks: boolean | null = null
/** The held-plane block (`zHeld`) the latest `reallocate()` / z move gave the renderer — the z pump
 *  moves the planes in place only while the depth still matches, and refetches only when the first
 *  plane moved. `null` before the first allocation. */
let allocatedZDepth: number | null = null
let allocatedZLo: number | null = null
const labelName = computed(() => spec.maskValueName)
/** `/Pick selection` for this image — marked on the viewer (dimmed backdrop + outline), not only on
 *  the plots. Read under the segmentation a pick goes to (the `pickCellAt` vn rule). */
const pickSelection = useViewerPickSelection(projectUid, imageUid,
  () => labelName.value || gatingCurrent.value.valueName || '')
/** The mask a meta about to land would draw — `spec.maskValueName` over `names`, before `meta` is set. */
function pickLabelName(names: string[]): string {
  return drawSpecOf({ ...specSource, labelNames: names }, settings).maskValueName
}
// The task preview's mask for THIS image, '' when none. It wins over the ticked mask while it exists:
// a preview is "show me what these params do, here", and losing it under a ticked segmentation made it
// look like it never ran. Clearing the preview falls back to the ticked one (`previewLabelsKey`).
const previewVn = computed(() => {
  const p = viewerStore.previewLabels
  return p && p.imageUid === imageUid ? p.valueName : ''
})
// A running segmentation's store the user asked to watch (the ⚡ row in "On the image", `useLivePreview`) — read from the run's staging store, refetched on each re-stamp (`maskSourceId`).
const liveVn = computed(() => {
  const l = viewerStore.liveLabels
  return l && l.imageUid === imageUid ? l.valueName : ''
})
const maskName = computed(() => previewVn.value || liveVn.value || labelName.value)
/** Which store a mask's bytes come from (`maskStoreFor`) plus that store's rewrite stamp — the
 *  cache-buster every mask fetch path sends. */
function maskStoreOf(vn: string): {
  store: MaskStore | undefined; storeId: number | undefined; liveSince: string | undefined
} {
  const store = maskStoreFor(vn, previewVn.value, liveVn.value)
  return { store, storeId: store === 'preview' ? viewerStore.previewLabels?.updateId
    : store === 'live' ? viewerStore.liveLabels?.updateId : undefined,
    // when the run started — lets the server serve the store a composite's segment step already
    // promoted (see `live_labels_store_path`)
    liveSince: store === 'live' ? viewerStore.liveLabels?.startedAt : undefined }
}
/** The segmentation's derived files (`halo`, `nuc`) packed into its mask — the panel's file chips,
 *  `settings.getLabelFilesHidden` (docs/todo/MASK_FILE_LAYERS_PLAN.md). Every mask fetch sends them and
 *  the mask id carries them, so a toggle refetches the mask alone. */
function maskFilesOf(vn: string): string[] {
  return shownLabelFiles(vn, meta.value?.labelFiles?.[vn],
    imageUid ? settings.getLabelFilesHidden(imageUid, vn) : new Set(), maskStoreOf(vn).store)
}
// The region the task preview last segmented, for THIS image, in the plane view — what seeds the
// user's preview box (`previewBox`) the first time a preview lands.
const previewedRegion = computed(() => {
  const own = (r: { imageUid: string; region?: VisibleRegion } | null | undefined) =>
    r && r.imageUid === imageUid ? r.region : undefined
  const reg = own(viewerStore.previewLabels)
    ?? own(viewerStore.previewImages?.find(p => p.imageUid === imageUid))
  return reg?.ndisplay === 2 ? reg : null
})
// Session-only on/off for the mask on screen, so it can be compared against the signal it was drawn
// from. Display state only — the mask stays loaded, so flipping it is a redraw, not a refetch.
const maskHidden = ref(false)
// The mask on screen as one id (`tileMaskSourceId`): which segmentation, from which store, at which
// rewrite stamp. A change of it is a MASK change — ticked off, another segmentation, a preview re-run,
// a live run's re-stamp — and only the mask is refetched: every renderer stamps its slots with the id
// their mask came from, and the channels already on the GPU stay (docs/todo/MASK_DECOUPLE_PLAN.md).
// `hidden` is left out: hiding is a redraw at opacity 0, not a different mask.
const maskSourceId = computed(() => tileMaskSourceId({
  vn: maskName.value, hidden: false, ...maskStoreOf(maskName.value), rev: maskRev.value,
  files: maskFilesOf(maskName.value),
}))
// The flat renderer budgets a timepoint WITH its mask whenever the image has a segmentation, so ticking
// one on never changes how many timepoints fit — which would be a reallocate.
const maskRoom = computed(() => !!maskName.value || (meta.value?.labelNames?.length ?? 0) > 0)
/** The `maskRoom` the latest `reallocate()` budgeted — see `applyMaskSource`. */
let allocatedMaskRoom = false
/** The `maskSourceId` the renderer was last pointed at, by `reallocate()` or `applyMaskSource`. A path
 *  that changes the id AND reallocates itself (a cache clear bumps `rev`) must not be applied twice. */
let appliedMaskSource: string | null = null
// `starting.value` guard: `maskName` recomputes when `meta.value` is set during `loadVersion`, which is
// about to run its own reallocate reading the mask at call time.
watch(maskSourceId, () => { if (!starting.value) applyMaskSource() })
// The shown mask's track-cluster pops, for *Colour: Track clusters* — fetched for the mask's
// segmentation whatever the trackclust ribbon chip says (the ribbons' `trackclustPayloads` is only
// filled while it is on). Kept with an empty `pops`, so a segmentation without track clusters draws
// its cells grey, as a movie's mask does (`mask_pop_colours`).
const maskTrackclust = ref<{ vn: string; payload: OverlayPayload } | null>(null)
// The shown mask's colour-by payload, for a mask coloured by every cell's value (`maskColourFor` → `colourBy`) (`loadMaskColourBy`).
const maskColourBy = ref<{ vn: string; colourBy: string; payload: OverlayPayload } | null>(null)
// The mask's *Colour* (`settings.viewerMaskColour`): the shown mask's colour table from the population
// layers on ITS segmentation (`utils/maskPopTable.ts` — deepest visible pop wins, parents pale, the
// rest grey) — the cell pop types on, or the segmentation's track clusters (`maskTrackclust`). `null` =
// the per-id palette: *Cell id*, no mask, no pops loaded for it, or a preview / live store, whose ids
// are not the cell table's. Every renderer takes it per frame; the same object is a no-op there.
const maskPopLayers = computed<MaskPopLayer[]>(() => {
  const vn = drawnMaskVn(maskName.value, maskHidden.value)
  if (!vn || maskStoreOf(vn).store) return []
  // a colour-by shades the shown pops' cells (`popsMaskLayer`), as it shades their dots, on the dots'
  // pooled scale (`colourLegend`; the movie: `dot_segmentations`). The every-cell and track-cluster
  // masks keep their own segmentation's scale: their payloads are not among the dots' layers
  if (spec.maskColour === 'pops')
    return popLayers.value.filter(l => l.vn === vn).map(l => popsMaskLayer(l.payload, layerHidden(l),
      l.payload.colourBy && l.payload.colourBy === colourBy.value ? POPULATION_PALETTE : null, colourLegend.value))
  if (spec.maskColour === 'colourBy') {
    const cb = maskColourBy.value
    return cb?.vn === vn && cb.colourBy === colourBy.value ? [colourByMaskLayer(cb.payload, POPULATION_PALETTE)] : []
  }
  const tc = maskTrackclust.value
  // a colour-by shades the shown clusters' cells (`trackclustMaskLayer`), as the movie (`colourLabels`)
  const shade = tc?.payload.colourBy && tc.payload.colourBy === colourBy.value ? POPULATION_PALETTE : null
  return spec.maskColour === 'trackclust' && tc?.vn === vn
    ? [trackclustMaskLayer(tc.payload, (path, show) => popEyeOn(popEyes.value, vn, 'trackclust', path, show), shade)] : []
})
/** The trackclust pops last fetched per segmentation — the `prev` a reconcile tells a delete by. */
const trackclustSeen = new Map<string, TrackclustEyePop[]>()
/**
 * Reconcile one segmentation's trackclust eyes (points + ribbons, the two bags the manager's button
 * writes) against a fresh `popType=trackclust` payload. `loadOverlays` never fetches trackclust, so
 * without this a deleted cluster pop's eye outlived it and a pop recreated at its path inherited it.
 */
function reconcileTrackclustEyesFor(vn: string, payload: OverlayPayload) {
  if (!imageUid) return
  const next = (payload.pops ?? []).map(p => ({ path: p.path, uid: p.uid, show: p.show }))
  const prev = trackclustSeen.get(vn) ?? []
  trackclustSeen.set(vn, next)
  const points = reconcileTrackclustEyes(settings.getPopEyes(imageUid, vn), prev, next)
  if (!samePopEyes(settings.getPopEyes(imageUid, vn), points)) settings.setPopEyes(imageUid, vn, points)
  popEyes.value = new Map(popEyes.value).set(vn, points)
  const ribbons = reconcileTrackclustEyes(settings.getPopEyes(imageUid, vn, 'ribbons'), prev, next)
  storeRibbonEyes(new Map(ribbonEyes.value).set(vn, ribbons))
}
/** A track-cluster colour / show change (`look` tick): patched onto the held payloads, ribbons and
 *  mask alike — nothing is refetched. The eyes are re-read either way: the manager's viewer toggle
 *  writes them and sends a `look` tick. */
function applyTrackclustLook(vn: string, look: Record<string, PopLook>) {
  let tc = trackclustPayloads.value.get(vn)
  if (tc) {
    const pops = patchPopsLook(tc.pops, look)
    if (pops !== tc.pops) {
      tc = { ...tc, pops }
      trackclustPayloads.value = new Map(trackclustPayloads.value).set(vn, tc)
    }
  }
  const m = maskTrackclust.value
  if (m?.vn === vn) {
    const pops = patchPopsLook(m.payload.pops, look)
    if (pops !== m.payload.pops) maskTrackclust.value = { vn, payload: { ...m.payload, pops } }
  }
  const held = tc ?? (maskTrackclust.value?.vn === vn ? maskTrackclust.value.payload : null)
  if (held) reconcileTrackclustEyesFor(vn, held)
  rebuildOverlays()
}
const maskTable = computed(() => maskPopLayers.value.length ? maskPopTable(maskPopLayers.value) : null)
watch(maskTable, () => frame.redraw())
/** One segmentation's track-cluster pops (`popType=trackclust`) — the ribbons' and the mask's one
 *  fetch. `null` when it failed (no cell table); a segmentation without track clusters has `pops: []`.
 *  Carries the colour-by column's values, so the ribbons ('colour by' mode) and the mask shade by it as
 *  the dots do; `trackclustPayloadsCb` is the column the cached ribbons' payloads were fetched with. */
async function fetchTrackclustPayload(vn: string, cb: string): Promise<OverlayPayload | null> {
  if (!projectUid || !imageUid) return null
  try {
    return await getJson<OverlayPayload>(overlaysUrl({ projectUid, imageUid, valueName: vn, popType: 'trackclust',
                                                       colourBy: cb || undefined }), { cache: 'no-store' })
  } catch { return null }
}
async function loadMaskTrackclust() {
  const vn = spec.maskColour === 'trackclust' ? maskName.value : ''
  const cb = colourBy.value
  if (!vn || !projectUid || !imageUid) { maskTrackclust.value = null; return }
  // null = no cell table: the palette, as for pops. The ribbons' payload only when fetched with this column.
  const cached = trackclustPayloadsCb === cb ? trackclustPayloads.value.get(vn) : undefined
  const payload = cached ?? await fetchTrackclustPayload(vn, cb)
  if (payload && !cached) reconcileTrackclustEyesFor(vn, payload)
  // a later mask / mode / column change has overtaken this fetch
  if (spec.maskColour !== 'trackclust' || maskName.value !== vn || colourBy.value !== cb) return
  maskTrackclust.value = payload ? { vn, payload } : null
}
watch([() => spec.maskColour, maskName, colourBy], () => { void loadMaskTrackclust() })
// The shown mask's colour-by values, for a mask coloured by every cell's value (`maskColourFor` → `colourBy`) — every cell of its segmentation with its
// value of the column (a pop layer of it already carries them; else one fetch). No column, or no cell
// table: the per-id palette, as the movie's (`movie_mask`). `maskColourBy` is declared beside
// `maskTrackclust`.
async function loadMaskColourBy() {
  const vn = spec.maskColour === 'colourBy' ? maskName.value : ''
  const cb = colourBy.value
  if (!vn || !cb || !projectUid || !imageUid) { maskColourBy.value = null; return }
  const have = popLayers.value.find(l => l.vn === vn && l.payload.colourBy === cb)?.payload
  let payload: OverlayPayload | null = have ?? null
  if (!payload) {
    try {
      payload = await getJson<OverlayPayload>(overlaysUrl({ projectUid, imageUid, valueName: vn, popType: 'flow', colourBy: cb }),
                                              { cache: 'no-store' })
    } catch { payload = null }
  }
  // a later mask / mode / column change has overtaken this fetch
  if (spec.maskColour !== 'colourBy' || maskName.value !== vn || colourBy.value !== cb) return
  maskColourBy.value = payload ? { vn, colourBy: cb, payload } : null
}
watch([() => spec.maskColour, maskName, colourBy], () => { void loadMaskColourBy() })
// Renderer swap when the classification flips — user toggled `viewerBricksMode`, or `mode`
// crossed the plane/volume threshold on a Dml3RG-shape store (2D fits flat, 3D doesn't; auto
// picks per view). `ensureRenderer` now owns the destroy+recreate atomically (see
// `currentRendererKind`), so the watcher just kicks a reallocate. Destroying here directly
// raced with an in-flight `reallocate` from `onModeChange` and both callers ended up bailing on
// `!renderer.value` — a hang on 3D→2D toggle for images that need a kind swap.
// Guard against firing during `bricksEnabled`'s initial computation when meta is still null.
// `starting.value` guard: `bricksEnabled` recomputes on the `meta.value = m` assignment inside
// loadVersion, and loadVersion's own reallocate reads `bricksEnabled.value` at ensureRenderer
// time. A watcher-driven reallocate here would race that primary one — same Vulkan OOM shape
// as the show3D racer below.
// `allocatedBricks`: a cache-clear meta refresh that changes dims
// enough to flip this already reallocates itself, reading the new value.
// SETUP-ORDER-OK: bricksEnabled returns before reading `mode` & co. while meta is null (setup time)
watch(bricksEnabled, b => {
  if (meta.value === null || starting.value || b === allocatedBricks) return
  reallocate()
})
// Self-healing for the OOM-fallback flags. During a two-way oscillation at startup (auto pick →
// brick atlas OOM → force flat → flat uploadFrame OOM → force brick → brick atlas SUCCEEDS this
// time because the flat teardown freed memory) both flags flip and would keep steering Auto away
// from a renderer that has since proven itself. On the first frame land, clear the flag whose
// failure claim is contradicted by observed success — the OTHER renderer's last-known state
// stays recorded, so Auto still avoids it. Cheap: writing an already-null ref is a no-op.
watch(shownT, v => {
  if (v < 0) return
  if (currentRendererKind.value === 'brick') flatForcedByOom.value = null
  else if (currentRendererKind.value === 'flat') bricksForcedByOom.value = null
})
// Cache size change → full reallocate (atlas / timepoint textures resize). Keep the renderer
// instance — only `setImage` needs to re-run at the new byte budget; the eviction/growth path is
// what `setImage` was written to do. Skips URL-override case since that's frozen at mount.
// `starting.value` guard: defensive against a user-driven cache-size change landing in the same
// tick as loadVersion; loadVersion's own reallocate reads `effectiveCacheBytes.value` fresh.
watch(() => settings.viewerCacheMB, () => {
  if (cacheMBFromUrl || starting.value) return
  reallocate()
})
// 3D projection flip is a uniform write — cheap. No reallocate: the shader already contains both
// paths and `setOrthographic` just flips the `ortho` bit. In 2D the value is fixed to orthographic
// by `reallocate`, so this watcher is a no-op there.
watch(() => settings.viewerVolumeProjection, v => {
  if (mode.value !== 'volume') return
  const r = renderer.value
  if (!r) return
  r.setOrthographic(v === 'ortho')
  frame.redraw()
})
// P7: refetch whenever the preview labels for THIS image change — a fresh reply (plane change /
// param edit / toggle-on) or a toggle-off. Watch a NUMERIC key derived from `previewLabels`:
//   * `updateId` (>0) when the current preview matches this image
//   * `0`                otherwise
// A primitive watch is bulletproof against the object-identity subtleties of accessing a Pinia
// ref through the store proxy — earlier attempts (boolean, object reference) missed re-runs on
// the same image, so the mask on screen stayed pinned to the first run's plane.
const previewLabelsKey = computed(() => {
  const p = viewerStore.previewLabels
  return p && p.imageUid === imageUid ? p.updateId : 0
})
// A fresh preview result is shown even if the last one was hidden — that is what was asked for. The
// refetch itself is `maskSourceId`'s: the preview's stamp is part of it.
watch(previewLabelsKey, () => { maskHidden.value = false })

// P7.1: refetch whenever the AF preview for THIS image changes — a new AF run, a parameter edit or
// a toggle-off. Every entry in the array shares one `updateId` (the store stamps them together), so
// the key can key off any entry; use the first. Same primitive-watch discipline as previewLabelsKey.
// Which source channels are being swapped can change between runs (different `afCombinations`), so
// the shape of the set — not just the stamp — matters. Encode both as `"<updateId>:<c1>,<c2>,…"`.
const previewImagesKey = computed(() => {
  const arr = viewerStore.previewImages
  if (!arr || arr.length === 0) return ''
  const forThis = arr.filter(m => m.imageUid === imageUid)
  if (forThis.length === 0) return ''
  const chans = forThis.map(m => m.sourceChannel).sort((a, b) => a - b).join(',')
  return `${forThis[0].updateId}:${chans}`
})
watch(previewImagesKey, () => {
  // A new AF run (or a toggle-off) resets every "show original" suspension — the corrected channels
  // this run picked can be different from the last, so a stale entry could suspend a channel that
  // is not corrected at all now.
  afSuspended.value = new Set()
  reallocate()
})

/** Per-channel A/B toggle: click the AF badge to read the SOURCE bytes for that ONE channel while the
 *  other corrected channels stay swapped. Local to this viewer window — the state doesn't cross the
 *  cross-window bridge because it's a per-viewer view choice, not a preview-run output.
 *  `previewImagesKey`'s watch resets it whenever a new run lands. */
const afSuspended = ref<Set<number>>(new Set())
function toggleAfSuspended(c: number) {
  const next = new Set(afSuspended.value)
  next.has(c) ? next.delete(c) : next.add(c)
  afSuspended.value = next
  reallocate()
}

/** Fast lookup: source channel → the AF preview entry that overrides it for this image. Recomputed
 *  in the render loop, but the array is tiny (one entry per corrected channel, typically 1–4) so
 *  this stays a plain `.find` — no map cache needed. Returns null when the user has clicked the
 *  badge to suspend the swap on THIS channel (A/B). */
function previewImageFor(c: number) {
  if (afSuspended.value.has(c)) return null
  const arr = viewerStore.previewImages
  return arr?.find(m => m.imageUid === imageUid && m.sourceChannel === c) ?? null
}
/** Does an AF correction EXIST for this channel? Distinguishes an uncorrected channel (no badge)
 *  from a corrected-but-user-flipped-to-source channel (dim badge). */
function hasAfPreview(c: number) {
  const arr = viewerStore.previewImages
  return !!arr?.some(m => m.imageUid === imageUid && m.sourceChannel === c)
}
/** The badge text for this channel's preview — which task it previews (AF correction, smoothing). */
function previewBadge(c: number): string {
  return viewerStore.previewImages?.find(m => m.imageUid === imageUid && m.sourceChannel === c)?.badge ?? 'AF'
}
/** How many segmentations the panel has ticked on. Drives the "N ticked, showing one" hint below —
 *  when it's above 1, the visible limitation gets named rather than the extras silently dropping. */
const shownLabelCount = computed(() => {
  const names = meta.value?.labelNames ?? []
  if (!imageUid || !names.length) return 0
  const vis = settings.getLabelVisibility(imageUid, names)
  return names.filter(n => vis[n]).length
})
let points: PointBuffer = { data: new Float32Array(0), ranges: new Map(), count: 0 }
const EMPTY_SEGMENTS: SegmentBuffer = {
  data: new Float32Array(0), firstAt: new Int32Array(1), endAt: new Int32Array(1), count: 0,
}
let segments: SegmentBuffer = EMPTY_SEGMENTS
const pointCount = ref(0)
const segCount = ref(0)
/** The point + track settings every renderer's overlay draw reads (`setOverlayWindow`). The z
 *  tolerance exists because a cell spans several planes: a marker only on its CENTROID's plane shows a
 *  handful of points against a mask full of cells, which reads as random rather than as a strict slice. */
const overlayStyle = computed<OverlayStyle>(() => ({
  pointPx: pointSize.value, borderPx: pointBorder.value, umPerSize: meta.value?.voxelUm[0] ?? 0,
  pointZTol: spec.pointZTol,
  tailFrames: spec.tailLength, tailPx: spec.tailWidth, trackZTol: spec.trackZTol,
}))
const summary = computed(() => overlayLayersSummary(popLayers.value))
/**
 * Ribbon-drawable pops from the current overlays payload — pops the Tracks section enumerates as
 * per-pop layer rows (swatch/name/count/eye), mirroring the Populations section. A pop qualifies
 * when it was TYPED as a track pop (`isTrack`) OR when it currently holds cells with `track_id > 0`
 * (`hasTracks`, MULTI_POP_TRACKING_PLAN.md Decision 2) — whatever the manager's `show`: a pop it hides
 * lists with its ribbon eye off, so it can be turned on here. Sorted by path so the ordering is stable
 * across refetches. `count` is the pop's label count from the payload — a cell-level number that
 * matches what the Populations section shows for the same pop, so the two sections read the same.
 */
const trackDrawablePops = computed(() =>
  popLayers.value.flatMap(l => l.payload.pops
    .filter(isTrackDrawable)
    .map(p => ({ vn: l.vn, popType: l.popType, path: p.path, show: p.show,
                 key: popKey(l.vn, l.popType, p.path), name: p.name,
                 colour: p.colour, count: p.labels.length, tracked: trackedLabelCount(l.payload, p.labels),
                 drawn: popRibbonDrawn(l, p), clusterHeld: trackclustHolds(l.vn) })))
    .sort((a, b) => a.vn.localeCompare(b.vn) || a.path.localeCompare(b.path)))
/** The track-cluster pops' ribbon rows — listed while the "Track-cluster ribbons" switch is on (the
 *  ribbons draw from the same payloads), each with its own eye as the gated pops have. */
const trackclustRows = computed(() =>
  spec.popVisible.trackclust ? trackclustRibbonRows(trackclustPayloads.value, ribbonEyes.value) : [])
/** Every row of the Tracks section: the gated pops, then the track-cluster pops. */
const trackRibbonRows = computed(() => [...trackDrawablePops.value, ...trackclustRows.value])
/** Ribbons by sub-population ("sub-population" / "dominant sub-population" colour modes): each drawn
 *  flow ribbon's track classes (`GET /api/gating/track-classes`), by row key. Fetched while such a mode
 *  is on — again after a payload refetch (a gate edit) or a stored threshold change — and read by
 *  `rebuildOverlays` through `stepRgbFor` (docs/todo/TRACK_SUBPOP_GATING_PLAN.md P6). */
const trackClassInfo = shallowRef(new Map<string, TrackClassInfo>())
let trackClassSeq = 0
async function loadTrackClasses() {
  const seq = ++trackClassSeq
  const want = isStepMode(trackColorMode.value) && projectUid && imageUid
    ? trackDrawablePops.value.filter(r => r.popType === 'flow' && r.drawn) : []
  const next = new Map<string, TrackClassInfo>()
  await Promise.all(want.map(async r => {
    try {
      next.set(r.key, await getJson<TrackClassInfo>(trackClassesUrl({ projectUid, imageUid, valueName: r.vn, pop: r.path }),
                                                    { cache: 'no-store', quiet: true }))
    } catch { /* that ribbon keeps its population colour */ }
  }))
  if (seq !== trackClassSeq || (!next.size && !trackClassInfo.value.size)) return
  trackClassInfo.value = next
  rebuildOverlays()
}
watch(() => [trackColorMode.value, popLayers.value,
             trackDrawablePops.value.filter(r => r.drawn).map(r => r.key).join()], () => loadTrackClasses())
/** Store a ribbon population's class setting (`trackClass` on the pop, so the plots and a recording
 *  read the same), then re-read its classes. */
async function setTrackClass(key: string, patch: { threshold?: number; level?: number }) {
  const row = trackDrawablePops.value.find(r => r.key === key)
  const cur = trackClassInfo.value.get(key)
  if (!row || !cur) return
  const res = await tryApi(postJson('/api/gating/pop/update',
    { projectUid, imageUid, valueName: row.vn, popType: 'flow', path: row.path,
      trackClass: { threshold: patch.threshold ?? cur.threshold, level: patch.level ?? cur.level } }, { quiet: true }))
  if (!res.ok) { logStore.error(`Could not save the track class for ${row.name}: ${res.error}`, { source: 'viewer' }); return }
  loadTrackClasses()
}
/** The population layers with something to list, for the Populations section — a segmentation
 *  header above each group when more than one segmentation draws. */
const listedPopLayers = computed(() => popLayers.value.filter(l => l.payload.pops.length > 0).map(l => {
  const pops = l.payload.pops.filter(p => runListedIn(l, p.run))
  return pops.length === l.payload.pops.length ? l : { ...l, payload: { ...l.payload, pops } }
}))
/** Show only `shown` of a layer's runs; the watch below turns the run's eyes off or on. */
function setPopLayerRuns(l: PopLayer, shown: string[]) {
  popRunFilter.setShown(l.vn, l.popType, l.payload.pops, shown)
  rebuildOverlays()
}
// A pop of a hidden run gets its eye turned OFF, however the run came to be hidden — by default (not the
// newest), here, from the canvas picker (the picks are shared), or a new pop of a hidden run arriving on
// a refetch. The eyes are what a recording draws (`drawSpec.popEyes`), so a run hidden on screen must
// not appear in a movie. The eyes the filter turned off come back on when their run is listed again
// (`runEyeFlips`); one the user turned off stays off. Kept per image so a reload can give them back.
watch(() => [popRunFilter.picks.value, popLayers.value] as const, ([picks, layers]) => {
  const runs = layerRuns(picks, layers)
  const { flips, offByRuns } = runEyeFlips(
    layers.flatMap(l => l.payload.pops.map(p => ({ vn: l.vn, popType: l.popType, path: p.path, run: p.run,
                                                   eye: popEyeOn(popEyes.value, l.vn, l.popType, p.path, p.show) }))),
    (vn, pt) => runs.get(runGroupKey(vn, pt))?.shown ?? [], settings.getRunEyesOff(imageUid))
  const was = settings.getRunEyesOff(imageUid)
  if (offByRuns.size !== was.size || [...offByRuns].some(id => !was.has(id))) settings.setRunEyesOff(imageUid, offByRuns)
  if (!flips.length) return
  const next = new Map(popEyes.value)
  for (const f of flips) next.set(f.vn, { ...next.get(f.vn) ?? {}, [eyeKey(f.popType, f.path)]: f.on })
  applyPopEyes(next)
})
const popLayerSegs = computed(() => new Set(listedPopLayers.value.map(l => l.vn)).size)
const popLayerTypes = computed(() => new Set(listedPopLayers.value.map(l => l.popType)).size)
/** The colour-by legend: the one scale every layer's points are shaded with (`pooledColourScale`,
 *  as `buildPointBufferLayers`) — levels and range over every segmentation drawn. */
const colourLegend = computed(() => pooledColourScale(popLayers.value.map(l => l.payload)))
/** The ramp as a CSS gradient, from the same 256-entry lookup the points are shaded with — a legend
 *  built from a different set of stops would be a second answer about the same scale. */
const rampStyle = computed(() => {
  const stops = Array.from({ length: 12 }, (_, i) =>
    rgbHex(heatUnit(i / 11).map(v => v * 255)))
  return { background: `linear-gradient(to right, ${stops.join(', ')})` }
})

const cam = ref<OrbitCamera>({ yaw: 0, pitch: 0, dist: 1, panX: 0, panY: 0 })
const fitDist = ref(1)
/** Wheel-zoom band per mode, as multiples of `fitDist` — see `onWheel` for why 2D goes deeper. */
const ZOOM_BAND = {
  plane: { min: 0.005, max: 6 },
  volume: { min: 0.05, max: 6 },
} as const
/**
 * The level the current textures were ALLOCATED for. `slabLevel` is a derived value that reacts to
 * camera zoom; when the two disagree the level watch fires `reallocate(false)` (debounced), so a wheel
 * gesture that crosses two thresholds refetches once. Set inside `reallocate()` right after `setImage`
 * so the watch cannot chase a level that has already been picked up.
 */
const loadedLevel = ref(-1)
/**
 * `plane` shows ONE z plane, `volume` the whole stack as a MIP. Plane is the default for anything with
 * a z axis, because it is what a timecourse is actually watched in — and it is the only one that plays:
 * on `Dml3RG` a plane timepoint is 8.8 MB against 326 MB, so the whole 181-frame movie is 1.59 GB and
 * fits in the budget, where the volume is 59 GB and never can.
 */
const mode = ref<'plane' | 'volume'>('plane')
const zPlane = ref(0)
// what the side panel's "Add to Kiwi" would attach right now (utils/kiwiTurn.ts::viewerRefFor)
const kiwiViewRef = computed(() => viewerRefFor({
  imageUid, t: t.value, z: zPlane.value, plane: mode.value === 'plane',
  tracks: viewerStore.trackHighlight, cells: viewerStore.pickHighlight,
  lens: lensPin.value ? lensCircle.value : null,   // a pinned lens: "look at the lens"
  lensChannels: lensPin.value ? lensChannelNames() : [],
}))
/** Cache hits and misses since the last (re)allocation, and how long the last miss took end to end.
 *  The plan's headline scrub number was measured with capacity larger than the movie, i.e. with
 *  eviction impossible — so the shipped cache needs its OWN numbers, from real use. */
const hits = ref(0)
const misses = ref(0)
const lastMissMs = ref(0)
/** The frame playback is waiting on, or -1. A 3D loop advances at the speed of the server (~400 ms a
 *  timepoint), so without saying so on screen a working playback is indistinguishable from a hang. */
const waitingFor = ref(-1)
const lostDevice = ref(false)
/** The GPU lent to an offline movie render (`useGpuLend`): the renderer is destroyed — all its VRAM
 *  freed — and `ensureRenderer` builds nothing until it comes back. Placed before every renderer path
 *  so none can run ahead of it. */
const { lentTo: gpuLentTo, takeBack: takeBackGpu } = useGpuLend({
  holding: () => renderer.value !== null || tileRenderer.value !== null,
  release: () => {
    stopPlay()
    pump.cancel(); zPump.cancel(); tilePump.cancel()
    for (const ac of aborts.values()) ac.abort()
    aborts.clear(); inflight.clear()
    for (const ac of tileAborts.values()) ac.abort()
    // Nulled before the device-lost promises resolve, so their handlers read this as OUR destroy.
    renderer.value?.destroy(); renderer.value = null
    tileRenderer.value?.destroy(); tileRenderer.value = null
    currentRendererKind.value = null
    shownT.value = -1
    vlog('info', `GPU lent to a movie render: ${gpuLentTo.value ?? ''}`)
  },
  reclaim: () => {
    vlog('info', 'GPU back from the movie render — reloading')
    void reallocate()
  },
})
/**
 * The error chip clears itself after 20 s while the viewer is still showing a frame — the same error is
 * already in the log rail, so a stale chip only covers the image. It STAYS while nothing is on the
 * canvas or the GPU is gone: there the chip is the only explanation for a blank viewer.
 */
const ERROR_CHIP_MS = 20_000
let errorChipTimer: number | null = null
watch(() => [error.value, lostDevice.value, shownT.value >= 0] as const, ([msg, lost, live]) => {
  if (errorChipTimer) { clearTimeout(errorChipTimer); errorChipTimer = null }
  if (!msg || lost || !live) return
  errorChipTimer = window.setTimeout(() => { error.value = ''; errorChipTimer = null }, ERROR_CHIP_MS)
})
onUnmounted(() => { if (errorChipTimer) clearTimeout(errorChipTimer) })
const nChannels = computed(() => Math.min(meta.value?.nC ?? 0, MAX_CHANNELS))
const clipped = computed(() => (meta.value?.nC ?? 0) > MAX_CHANNELS)
const nT = computed(() => meta.value?.nT ?? 0)
/**
 * Planes the 3D view actually loads, `[lo, hi]` inclusive — the suggestion (2026-08-24) and the
 * thing that makes the volume view usable at all. Every cost is linear in the count, so 8 of 41 planes
 * is a ~0.6 s fetch rather than ~5.8 s, and five times as many timepoints fit the VRAM budget.
 *
 * Defaults to the full stack: a MIP over part of a stack is a different picture, and silently
 * narrowing it would change what the view MEANS to make it fast.
 */
const zRange = ref<[number, number]>([0, 0])
/** Depth slider at the whole stack — nothing to reset. */
const zRangeFull = computed(() =>
  zRange.value[0] <= 0 && zRange.value[1] >= Math.max((meta.value?.nZ ?? 1) - 1, 0))
/**
 * The ±n WINDOW around `zPlane` — in 2D a top-down MIP of the planes either side of the one you are
 * on, in 3D the same box rotatable, with the Plane slider moving it through the stack. Replaces the
 * Depth range while on. `half` survives the toggle so switching it back on restores the width. Off on
 * the 2D tile path: a whole-slide plane is already past what one texture holds, so `2n+1` of them
 * cannot be the answer there.
 */
const zWindowOn = ref(false)
const zWindowHalf = ref(2)
/** The ± slider's value under the pointer — committed to `zWindowHalf` on release (`commitZWindow`). */
const zWindowDraft = ref(2)
const zWindowActive = computed(() => {
  const m = meta.value
  return zWindowOn.value && !!m && m.nZ > 1 && (mode.value === 'volume' || !needsTiling.value)
})
/** The planes SHOWN, `[lo, hi]` inclusive — the box, overlay z-cut and view state read this, never
 *  `zPlane`/`zRange` directly; fetches and the texture origin read `zHeld`. See `loadedPlanes`. */
const zLoaded = computed<[number, number]>(() => loadedPlanes(
  mode.value, zPlane.value, zRange.value,
  zWindowActive.value ? zWindowHalf.value : 0, meta.value?.nZ ?? 1))
const zDepth = computed(() => zLoaded.value[1] - zLoaded.value[0] + 1)
/** The planes FETCHED and held by the renderer — `zLoaded` plus, for a window at a stack end, the
 *  planes that keep it `2n+1` deep, so z moves never change the texture shape. The renderer draws
 *  only `zLoaded` of them (`setShownPlanes`). See `heldPlanes`. */
const zHeld = computed<[number, number]>(() => heldPlanes(
  mode.value, zPlane.value, zRange.value,
  zWindowActive.value ? zWindowHalf.value : 0, meta.value?.nZ ?? 1))
const zHeldDepth = computed(() => zHeld.value[1] - zHeld.value[0] + 1)
/** A single plane on screen — the 2D view without a window. Steps = 1, fast plane switch, no MIP. */
const singlePlane = computed(() => mode.value === 'plane' && !zWindowActive.value)
/**
 * L0 image pixels per DEVICE pixel — the zoom the LOD picker takes. Derived from `cam.dist`: the
 * plane view is orthographic with visible height = `2 · dist · VIEW_HALF_ANGLE` µm at every depth
 * (`visibleExtentUm`), which converts to L0 pixels via `voxelUm[1]` and divides by device-pixel canvas
 * height. `zoom > 1` = one device pixel shows multiple L0 pixels (zoomed out — coarser level cheaper
 * and no detail lost); `zoom ≤ 1` = magnified past 1:1 (stay on L0).
 */
const camZoom = computed(() => {
  const c = canvas.value
  const m = meta.value
  if (!c || !m) return 1
  const visibleHeightUm = visibleExtentUm(cam.value.dist, 1)[1]
  const visibleL0Y = visibleHeightUm / (m.voxelUm[1] || 1)
  // `canvasSize` makes a resize re-pick the level; the DOM read covers the moments before the first frame
  const devicePxY = Math.max((canvasSize.value.h || c.clientHeight) * (window.devicePixelRatio || 1), 1)
  return visibleL0Y / devicePxY
})
/**
 * Pyramid level the current view fetches at. 3D Auto depends on the renderer (`pickVolumeLevel`):
 * brick gets the deepest level as its SSE FLOOR; flat gets the finest level whose one-timepoint
 * texture fits the adapter's limits and the cache budget. User-overridable via
 * `settings.viewerVolumeLevel`.
 *
 * The 2D plane view is ZOOM-DRIVEN — `pickTileLevel(camZoom, meta)` at every camera dist. That is the
 * whole point of the pyramid: at fit-to-window on a 20k×17k image, one device pixel already covers
 * ~20 L0 pixels, so fetching L0 ships pixels the screen cannot show — L4 is the coarsest level whose
 * native pixel is still ≤ one device pixel and it is 256× cheaper on the wire. As the user zooms in
 * past a `floor(log2(zoom))` threshold, `slabLevel` drops and the level watch reallocates. Level swaps
 * are debounced through `levelPump` so a wheel gesture that crosses two thresholds refetches once.
 * Still a whole-plane-per-level fetch (Phase B of `docs/todo/VIEWER_TILES_PLAN.md`); per-viewport tiles
 * come next.
 */
const slabLevel = computed(() => {
  const m = meta.value
  if (!m) return 0
  if (mode.value === 'plane') {
    const o = settings.viewerPlaneLevel
    if (o >= 0) return Math.max(0, Math.min((m.levels?.length ?? 1) - 1, Math.floor(o)))
    // Anchor on `loadedLevel` (what's on the GPU) so hysteresis biases against thrashing the
    // whole plane on a wobble around a `floor(log2(zoom))` boundary. `loadedLevel = -1` before
    // the first `reallocate` falls through to the classic floor picker — see `pickTileLevel`.
    return pickTileLevel(camZoom.value, m, loadedLevel.value)
  }
  const override = settings.viewerVolumeLevel
  // Flat 3D fits against the hardware. `stableAdapterReport` is pinned at the first renderer
  // build, which `reallocate` awaits before reading this — so the allocation sees the real limits.
  const a = stableAdapterReport.value
  const fit = !bricksEnabled.value && a
    ? { maxBufferSize: a.maxBufferSize, maxTextureDimension3D: a.maxTextureDimension3D,
        budgetBytes: effectiveCacheBytes.value }
    : undefined
  return pickVolumeLevel(m, override < 0 ? undefined : override, fit)
})
/** The XY dims actually being fetched — level-0's `meta.nX`/`nY`, or the coarser level's dims. */
const renderNX = computed(() =>
  meta.value?.levels?.[slabLevel.value]?.nX ?? meta.value?.nX ?? 0)
const renderNY = computed(() =>
  meta.value?.levels?.[slabLevel.value]?.nY ?? meta.value?.nY ?? 0)
/** Whether the 2D plane goes through the tile pipeline — `planeNeedsTiling` holds the two triggers
 *  (bytes, and a plane wider than the GPU's 3D-texture limit). The limit comes from
 *  `stableAdapterReport`, which the GPU probe seeds before the first renderer is built, so the pick does
 *  not flip once the adapter lands; `undefined` before that falls back to the WebGPU default. */
const needsTiling = computed(() => {
  const m = meta.value
  return m ? planeNeedsTiling(m, stableAdapterReport.value?.maxTextureDimension3D) : false
})
const useTiles = computed(() =>
  mode.value === 'plane' && needsTiling.value)
/** Whichever renderer is currently alive — for template reads that don't care which one. */
const activeAdapter = computed(() =>
  renderer.value?.adapter ?? tileRenderer.value?.adapter ?? null)
/** A contrast window edit from the Channels section. */
function setChannelRange(c: number, lo: number, hi: number) {
  const ch = meta.value?.channels[c]
  if (!ch) return
  ch.lo = lo; ch.hi = hi
  pushChannels()
}
/**
 * Channel colour, through the shared `ColourPicker` — the pop manager's design (a swatch you click,
 * not a labelled dropdown; `SwatchSelect` spells the option out in text and had squeezed the channel
 * names to one character each) with the CHANNEL colours rather than the population palette. Both halves
 * are the call (2026-08-24): the house palette is tuned for telling populations apart on a plot,
 * whereas these are the colormaps a channel is actually rendered in, and the batch-movie panel already
 * offers exactly this set.
 *
 * A picked colour becomes a two-stop black→colour LUT, which is EXACT for a channel: `image_render.jl`
 * verified every channel colormap is a linear ramp from black. It is a SESSION-LOCAL override — the
 * server still ships the real stops on load (`resolved_display_specs`, which handles the perceptual maps
 * a two-stop ramp cannot).
 */
function setChannelColour(c: number, hex: string) {
  const m = meta.value
  if (!m) return
  m.channels[c].lut = lutFromHex(hex)
  pushChannels()
}

/** What a click on the image does: View moves the view, Select picks cells (the same knob, and
 *  glyph, as the pop manager's pointer button), Edit is the slot the redesigned correction tools fill (GUI_LAYOUT_PLAN
 *  Decision 5, V5): it reserves the place and edits nothing yet, so a click there behaves as View. */
const INTERACT_MODES = [
  { value: 'view', name: 'Move', icon: 'pi pi-hand', tip: 'Drag moves the view' },
  { value: 'select', name: 'Select', icon: 'pi pi-mouse-pointer', tip: 'A click picks a cell' },
  { value: 'measure', name: 'Measure', icon: 'pi pi-measure', tip: 'Drag a line to read its length' },
  { value: 'edit', name: 'Edit', icon: 'pi pi-pencil', tip: 'Correction tools, coming soon' },
]
// One button showing the current mode; the three sit in a menu under it — a "which mode am I in"
// readout does not need three buttons' width beside 2D / 3D.
const interactMode = computed(() =>
  editMode.value ? 'edit' : measureMode.value ? 'measure' : selectModeActive.value ? 'select' : 'view')
const interactShown = computed(() => INTERACT_MODES.find(m => m.value === interactMode.value) ?? INTERACT_MODES[0])
const interactOpen = ref(false)
const interactBtn = ref<HTMLElement | null>(null)
/** The Edit slot is open. Not persisted: it edits nothing yet, so a reload lands back on the view. */
const editMode = ref(false)
/** Measure mode is on, and its ruler in L0 pixels (`rulerScreen` draws it). Not persisted, as Edit. */
const measureMode = ref(false)
const ruler = ref<{ a: [number, number]; b: [number, number] } | null>(null)
function setInteractMode(v: string) {
  editMode.value = v === 'edit'
  // Measure is a tool, not a remembered mode (like Edit): leaving it clears the ruler
  measureMode.value = v === 'measure'
  if (!measureMode.value) ruler.value = null
  if ((v === 'select') !== selectModeActive.value) toggleSelectMode()
}
const MODES = [
  { value: 'plane', label: '2D', tip: 'One z plane — the only view that plays a whole timecourse' },
  { value: 'volume', label: '3D', tip: 'Max projection through the whole stack' },
]
// 3D projection toggle — Imaris-style. Ortho is the default (matches the offline movie renderer and
// reads more head-on for intravital movies, ); Persp adds foreshortening depth cue.
const PROJECTIONS = [
  // Flat square = head-on / no depth cue; angled box = converging depth. Tooltips carry the
  // full name — the glyphs are the recognisable shortcut once you know which is which.
  { value: 'ortho', label: '', icon: 'pi pi-stop', tip: 'Orthographic — head-on, no foreshortening (matches movie output)' },
  { value: 'persp', label: '', icon: 'pi pi-box', tip: 'Perspective — closer geometry looks larger' },
]
/** The *Colour* column's cluster populations (`valueGroups`) — the legend's rows when it has them. */
const colourLegendGroups = computed(() => popLayers.value.find(l => l.payload.valueGroups?.length)?.payload.valueGroups ?? null)
/** Why the mask (as the points, `maskColourFor`) draws the palette or all grey — '' when it draws what was asked. */
const maskColourNote = computed(() => {
  const mode = spec.maskColour
  if (mode === 'id') return ''
  if (previewVn.value || liveVn.value) return 'Not for a preview mask'
  if (mode === 'pops') return maskTable.value ? '' : 'No populations shown on this mask'
  if (mode === 'colourBy') return maskTable.value ? '' : 'No values on this mask'
  const tc = maskTrackclust.value, vn = maskName.value
  // by the eyes the mask draws by (`maskPopLayers`), not `show`
  return tc?.vn === vn && maskLayerShowsAny(trackclustMaskLayer(tc.payload,
    (path, show) => popEyeOn(popEyes.value, vn, 'trackclust', path, show))) ? ''
    : 'No track clusters on this mask'
})
/** 3D renderer selection. Auto uses `shouldUseBricks(meta)`; the two overrides are the safety
 *  valves for images the predicate gets wrong. Copy stays short — "Auto/Brick/Flat" reads faster
 *  than "Auto-select/Force brick/Force flat" in a segmented control. All three chips stay
 *  enabled even after an OOM fallback — the flag is mode-scoped, so a 3D flat OOM does not
 *  block a 2D flat pick, and an explicit user pick beats the fallback in `bricksEnabled`. */
const BRICKS_MODES = [
  { value: 'auto', label: 'Auto', tip: 'Pick based on image size vs cache' },
  { value: 'brick', label: 'Brick', tip: 'Force per-viewport streaming' },
  { value: 'flat', label: 'Flat', tip: 'Force per-timepoint cache' },
]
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
const BRICK_TIERS = [
  { value: 'quick', label: 'Quick', tip: 'Fewer bricks per view — faster on wide zooms, coarser' },
  { value: 'balanced', label: 'Balanced', tip: 'Shipped default' },
  { value: 'detailed', label: 'Detailed', tip: 'More bricks per view — finer at cost' },
]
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
  const m = meta.value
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
const cacheMBFromUrl = String(route.query.cacheMB ?? '') !== ''
const cacheMBUrl = parseNumQuery(route.query.cacheMB, AUTO_CACHE_MB_FALLBACK)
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
  const nLevels = meta.value?.levels?.length ?? 1
  const maxLevel = Math.max(0, nLevels - 1)
  let extra = 0
  if (playing.value) extra = Math.max(extra, maxLevel)
  const userPick = settings.viewerVolumeLevel
  if (userPick >= 0) extra = Math.max(extra, Math.min(userPick, maxLevel))
  return brickKnobBias + extra
})
// Live-apply the tier + bias without reallocating the renderer. Ignored on the flat renderer
// (setter is optional). Nudge the frame pump so the new threshold takes effect on the next draw
// — otherwise `tickScheduler` doesn't re-run until the user moves the camera (2026-08-31
// "are you sure you're reloading").
watch([effectiveMaxIntersect, effectiveSchedulerBias], ([v, b]) => {
  renderer.value?.setSchedulerKnobs?.({ maxIntersect: v, bias: b })
  frame.redraw()
})
// Clear the play-health sample buffer on play START so a fresh session does not average against
// the previous one; leaves samples in place on STOP so Save captures the run just finished (the
// whole point of the readout — bench12 use case, 2026-09-10).
watch(playing, on => { if (on) playHealthSamples.value = [] })
/**
 * The renderer's own numbers, SNAPSHOT into a ref rather than read through a computed.
 *
 * `computed(() => renderer.value?.cache.capacity)` looks equivalent and is not: the renderer is a
 * `shallowRef` and its capacity is a closure variable, so Vue has nothing to invalidate on when it
 * changes. The computed cached the boot value and the panel then reported `cache 3 / 169` for a cache
 * that actually held four — which is exactly the reading that made a stale READOUT look like a stale
 * geometry (2026-08-24). Updated in `syncCacheState`, which already runs at every moment these change.
 */
const gpu = ref({ capacity: 0, bytesPerTimepoint: 0, zDepth: 1, capped: false })
/**
 * Something is being fetched right now — the dot's whole job.
 *
 * It used to light up only while PLAYBACK was stalled, so a manual scrub or the 2D/3D switch showed
 * nothing at all, and those are the slow ones: "I'm left hanging, did it load? is it loading? I have no
 * idea". A timepoint in flight is the honest signal, whoever asked for it.
 */
const busy = computed(() => loadingT.value.length > 0 || waitingFor.value >= 0)
const cells = computed(() => stripCells(
  nT.value, new Set(resident.value), new Set(loadingT.value), shownT.value))

/** The pick outline both renderers draw (volume and tiles): an explicit `pickHighlight` on this image,
 *  else the viewer's own pick selection when the drawn mask is the picked one, else none. */
function applyPickSet(r: { setPickSet(labels: readonly number[], focusId?: number, contourPx?: number): void }) {
  const hlPick = viewerStore.pickHighlight
  const pickMatches = !!hlPick && hlPick.imageUid === imageUid
  const ownPick = pickMatches ? [] : pickOutlineLabels(pickSelection.value, labelName.value)
  if (pickMatches)         r.setPickSet(hlPick!.labels, hlPick!.focusId, 2)
  else if (ownPick.length) r.setPickSet(ownPick, 0, 2)
  else                     r.setPickSet([], 0, 0)
}

// One paint per frame however fast the pointer or a slider fires, and no paint for a box that did not
// change — the canonical helper for exactly this (`usePlotResize`), not a second hand-rolled
// ResizeObserver. `redraw()` is the camera/contrast/timepoint path (the box is identical but the frame
// is not); `schedule()` is the resize path, which the size guard owns.
const frame = usePlotResize(canvas, () => {
  const cel = canvas.value
  if (cel && (cel.clientWidth !== canvasSize.value.w || cel.clientHeight !== canvasSize.value.h))
    canvasSize.value = { w: cel.clientWidth, h: cel.clientHeight }
  // Tile mode owns the canvas when a whole-slide plane is active — see `useTiles`. Dispatched HERE
  // rather than upstream because every camera/pointer path funnels through this closure; a second
  // dispatch site would drift from this one.
  if (useTiles.value) { drawTiles(); syncLensScale(); return }
  const r = renderer.value
  if (!r) return
  r.resize()
  syncLensScale()
  // The scale bar is a function of the camera, so it is recomputed exactly where the frame is — not in
  // a watcher that could disagree with what is on screen.
  seen.value = visibleExtentUm(cam.value.dist, canvasAspect())
  r.setCamera(cam.value)
  r.setSteps(singlePlane.value ? 1 : spec.steps)
  // The overlay slice for the frame ACTUALLY on screen, not the one asked for — same rule as the
  // timestamp. The planes are the ones actually LOADED: one in the 2D view, the crop range or ±n window
  // otherwise. Not "-1 for 3D" — a view cropped to eight planes would then draw the whole stack's cells
  // against a box holding eight.
  setOverlayWindow(r, points, segments, shownT.value, zLoaded.value, overlayStyle.value, mode.value)
  // Mask style, here for the same reason as the rest: it is display state, and a watcher that set it
  // elsewhere could disagree with the frame on screen. Opacity 0 with no segmentation picked is what
  // switches the shader's label path off — the placeholder texture stays bound, because a bind group
  // has to be complete.
  // P7: a task preview writes a labels-shaped scratch store for its output vn; render it even when the
  // user hasn't picked a labels layer (a first-time segmentation has no picker entry to select).
  const showLabels = !!drawnMaskVn(maskName.value, maskHidden.value)
  r.setLabelStyle(showLabels ? spec.labelOpacity : 0, spec.labelContour)
  r.setLabelTable(maskTable.value)
  // Pick highlight — the correction cockpit's "what am I editing right now" answer. Scoped to the
  // matching imageUid only; vn is not enforced because the outline is drawn AGAINST the visible
  // mask (`labelName`), and a picked id that doesn't exist in the visible mask simply produces no
  // matching fragment — the shader silently draws nothing for it. Strict vn equality was making
  // the cockpit's picker choice fight the viewer's ticked-visible segmentation.
  // Contour thickness is fixed at 2 px here; the shader's `labPickContourPx()` returns 0 when the
  // buffer is empty, which short-circuits the composite branch.
  applyPickSet(r)
  r.setAlphaMode(opaqueCanvas.value ? 'opaque' : 'premultiplied')
  r.setTestPattern(testPattern.value)
  // Draw-time recording is gated on Debug being open (or `?bench=1` for the full-session
  // workflow). Debug is a diagnostic surface — no reason to pay per-frame `performance.now()`
  // + a GPU timestamp-query resolve when the panel isn't visible. Under `?bench=1` arrays grow
  // unbounded; otherwise they roll over PERF_RING.
  const recording = benchEnabled.value || openSection.value === 'debug'
  const drawT0 = recording ? performance.now() : 0
  r.draw()
  if (recording) {
    const drawT1 = performance.now()
    const sample: BenchSample = { atMs: drawT1, drawMs: drawT1 - drawT0 }
    // shallowRef on an array — replace with a new array so consumers reacting to it see the
    // change (mutating in place wouldn't trigger the computed).
    benchFrames.value = benchEnabled.value
      ? [...benchFrames.value, sample]
      : [...benchFrames.value.slice(-(PERF_RING - 1)), sample]
    if (benchFirstFrameMs.value === null && benchT0.value > 0) {
      benchFirstFrameMs.value = drawT1 - benchT0.value
    }
  }
  // Read back AFTER the draw, so Debug shows the numbers the frame on screen was rendered from rather
  // than the ones the next frame will use.
  const st = r.uniformState()
  shader.value = st
  // A frame is on screen, so whatever the driver was going to do to us, it did not. This is the only
  // place the breadcrumb is cleared: clearing it at device creation would clear it before the line
  // that crashes.
  if (shownT.value >= 0) clearViewerAttempt()
  // Once per box: the numbers only change when the mode, the plane or the crop does, and a line per
  // frame is not a log.
  if (announce.value && shownT.value >= 0) {
    announce.value = false
    vlog('info',
         `Viewer drawing ${meta.value?.nX}×${meta.value?.nY}×${meta.value?.nZ}, ` +
         `${st.nch} ch, ${singlePlane.value ? 'plane ' + zPlane.value
           : mode.value === 'plane' ? `planes ${zLoaded.value[0]}–${zLoaded.value[1]}` : '3D'}`,
         `box ${st.ext.map(v => v.toFixed(1)).join(' × ')} µm · camera ${st.dist.toFixed(0)} µm · ` +
         `pan ${st.pan[0].toFixed(0)},${st.pan[1].toFixed(0)} · ${st.steps} step(s) · ` +
         (st.ortho ? 'orthographic' : 'perspective') +
         ` · canvas ${st.canvas[0]}×${st.canvas[1]}`)
    // And what it actually PRODUCED. A blank viewer has two completely different causes — the shader
    // drew black, or it drew an image the screen never got — and nothing else told them apart: the
    // fetch reports bytes, the cache reports residency, the uniforms read back correct, and the canvas
    // is black either way.
    // THREE measurements, because there are three places the pixels can be lost and each pair of them
    // is ambiguous on its own: the volume alone, the volume WITH the overlays (which share the render
    // pass and can invalidate all of it), and the canvas element itself.
    void Promise.all([r.sampleFrame(false), r.sampleFrame(true), sampleCanvas(canvas.value!)])
      .then(([vol, full, el]) => {
        probe.value = full ?? vol
        canvasProbe.value = el
        const pct = (v: number) => (v * 100).toFixed(1) + '%'
        const say = (f: FrameSample | CanvasSample | null) =>
          f ? `${pct(f.lit)} lit / max ${pct(f.max)}` : 'not sampled'
        const [pts, tails] = r.overlayCounts()
        // The one reading that names a cause outright: the volume draws, and adding the overlays to
        // the same pass loses it. An invalid overlay pipeline or an instanced draw past the end of its
        // buffer discards the whole pass, including what was already in it.
        const overlaysKill = !!vol && vol.max > 0 && !!full && full.max === 0
        // Rendered but not displayed. Only claimed when BOTH probes answered: a null canvas read means
        // the browser would not snapshot the canvas, which is not the same as the canvas being black.
        displayFault.value = !!full && full.max > 0 && !!el && el.max === 0
        vlog(overlaysKill || (!!full && full.max > 0 && !!el && el.max === 0) ? 'warn' : 'info',
             `Viewer pixels — volume: ${say(vol)} · +overlays: ${say(full)} · canvas: ${say(el)}`,
             `${pts} point + ${tails} tail instances` +
             (overlaysKill
               ? ' — THE OVERLAYS ARE DISCARDING THE PASS: the volume renders and adding them to the' +
                 ' same pass loses everything in it.'
               : !!full && full.max > 0 && !!el && el.max === 0
                 ? ' — the draw is not reaching the swap-chain texture.'
                 : !!el && el.max > 0
                   ? ' — the canvas element holds the image, so anything blank on screen is below us.'
                   : ''))
      })
  }
})

/**
 * Rebuild the instance buffer and hand it to the GPU. Called when the DATA or the visibility changes —
 * never per frame, and never per timepoint: the buffer is ordered by timepoint, so a frame is a range
 * inside it (see `buildPointBuffer`).
 */
function rebuildOverlays() {
  // categories (a cluster column) default to the population palette, the one the UMAP and Julia's
  // `category_colours` default to
  const dimmed = spec.dimUntracked, dropped = spec.hideUntracked
  // the viewer's pick selection: the dots outside it dim, so the picked cells stand out
  const picked = pickLayerSelections(pickSelection.value, popLayers.value.map(l => l.vn))
  points = buildPointBufferLayers(popLayers.value.map((l, i) => ({ payload: l.payload, hidden: layerHidden(l),
                                                             dimUntracked: dimmed.includes(l.vn),
                                                             hideUntracked: dropped.includes(l.vn),
                                                             selected: picked[i] })),
                                 meta.value, POPULATION_PALETTE)
  pointCount.value = points.count
  // Track ribbons are drawn from EVERY ticked vn's own payload (see `trackPayloads`), not from the
  // population layers — one Tracks layer per segmentation, several at once. P7 of
  // docs/todo/VIEWER_CONTROLS_SPLIT_PLAN.md.
  // Source list mixes THREE track kinds, in this order:
  //   1. Per-vn base tracks — from `trackPayloads`, the panel's "directions" eye per segmentation.
  //      Colour-cycled by track id (or per-source solid, or heat by speed — the mode picker).
  //   2. Cell-track ribbons — one filtered payload per shown pop with `isTrack || hasTracks`, from
  //      every population layer (`popLayers` — each segmentation × visible pop type), not the
  //      per-vn track eye, so a segmentation with no eye ticked still shows its cells' tracks. Gated by
  //      `settings.getShowGatedTracks(setUid)` (setting key kept for continuity; the toggle
  //      label is "Show cell-track ribbons"). Distinct from "gated tracks" — a future
  //      track-poptype pop gated on TRACK measures; see docs/TRACKING.md → deferred 3d/3e.
  //   3. Trackclust ribbons — from `trackclustPayloads` (every segmentation's), gated by
  //      `settings.getPopVisible(setUid, 'trackclust')`. Fetched with `popType=trackclust` in
  //      `loadTracks`; same filter-by-pop-labels treatment. See VIEWER_CONTROLS_SPLIT_PLAN.md → P7.
  const trackclustOn = !!spec.popVisible.trackclust
  const overrides = spec.trackSourceColours
  const sources: Parameters<typeof buildMultiTrackBuffer>[0][number][] = []
  // If a track highlight is set for THIS image + this vn, narrow the per-vn source to just those
  // ids. Restores the pre-napari-retire behaviour (`showTracksInNapari` went out with napari
  // without a browser-viewer equivalent). CRUCIAL fallback: when the filter matches zero cells (stale
  // highlight, wrong vn/type, ids from a previous run), FALL BACK to the full payload rather than
  // dropping the source — a stale highlight that blanks every ribbon looked to the user like
  // "tracks are completely broken", which they weren't.
  const hl = viewerStore.trackHighlight
  const hlActive = hl && hl.imageUid === imageUid && hl.trackIds.length > 0
  const hlSet = hlActive ? new Set(hl!.trackIds) : null
  const hlVn = hlActive ? hl!.valueName : null
  // Track ids are per-vn — the same integer means different tracks in different segmentations —
  // so we ONLY narrow sources whose vn matches `hlVn`. For the per-vn base tracks that is the
  // trackPayloads key; for cell-track and trackclust ribbons it is the segmentation of the layer
  // they come from.
  //
  // Was: only the per-vn base tracks source was narrowed. When the user also had the "Show
  // cell-track ribbons" (or the trackclust) toggle on, those additional ribbons kept rendering
  // ALL their tracks unfiltered — a Show that picked 3 tracks then looked like "random tracks
  // are highlighted" because the highlighted 3 were drawn on top of the full unfiltered
  // gated-tracks layer. .
  let hlKept = 0                 // cells retained by the highlight across all narrowed sources
  let hlTotal = 0                // cells that would have rendered on those sources without highlight
  let hlSources = 0              // sources the highlight touched (all three kinds counted together)
  let hlFallback = false         // per-vn source's own fallback to full — see the note there
  function narrowByHighlight(vn: string, payload: OverlayPayload,
                             opts: { allowFallback: boolean }): OverlayPayload | null {
    if (!hlSet || !hlVn || hlVn !== vn) return payload
    const before = payload.nCells
    const filtered = filterPayloadByTracks(payload, hlSet)
    hlSources++; hlTotal += before; hlKept += filtered.nCells
    if (filtered.nCells > 0) return filtered
    // Per-vn base source ONLY falls back to full — a stale highlight there should not blank the
    // ribbons ("all my tracks disappeared" was the pre-fallback bug). Cell-track / trackclust
    // ribbons are secondary sources that the user opted into separately, so dropping their
    // ribbon when the highlight zeroes it is the correct semantic — Show should NOT show a
    // ribbon that has no highlighted track.
    if (opts.allowFallback) { hlFallback = true; return payload }
    return null
  }

  for (const [vn, payload] of trackPayloads.value.entries()) {
    // If trackclust ribbons are also being drawn for THIS vn, suppress the plain per-vn ribbon —
    // trackclust splits the same tracks by cluster pop, so drawing both stacks two ribbons per
    // track ("they double up on the viewer"). Trackclust wins because it is the more specific
    // authoring: the plain source is "all tracks of vn, one colour", trackclust is "the same
    // tracks, coloured by which cluster pop they belong to". Only suppresses the per-vn source
    // for vns the server returned trackclust pops on; a trackclust toggle on for a vn with no
    // trackclust pops (empty payload → not cached) still shows the plain ribbon.
    if (trackclustOn && trackclustPayloads.value.has(vn)) continue
    const p = narrowByHighlight(vn, payload, { allowFallback: true })
    if (p) sources.push({ vn, payload: p, colour: overrides[vn] })
  }
  // Cell-track ribbons: every population layer's track-drawable pops — every segmentation, every pop
  // type that is on, not just the pop manager's. Same suppression rule as the per-vn plain ribbons
  // above: where trackclust is drawing on a segmentation, its cell-track ribbons draw the SAME tracks
  // in a lump colour, so they stand down. Trackclust off, or no trackclust pops on that segmentation
  // (empty payload → not cached) → the cell-track ribbons draw.
  for (const layer of popLayers.value) {
    const lvn = layer.vn
    for (const pop of layer.payload.pops ?? []) {
      if (!popRibbonDrawn(layer, pop)) continue
      // Compose label + track_source filters: keep cells in this pop's gate AND authored by
      // (or unattributed under) this pop. Without the second filter, a cell that's in /qc/test's
      // gate but whose track_id came from an earlier /qc/CD169- run drew the CD169- ribbon under
      // /qc/test's colour — the "tracks don't match the pop" bug. See
      // docs/todo/MULTI_POP_TRACKING_ORPHANS_PLAN.md + `filterPayloadByTrackSource`. Legacy
      // servers (no pop.uid or no cells.trackSource) fall back to labels-only.
      const byLabels = filterPayloadByLabels(layer.payload, new Set(pop.labels))
      const filtered = pop.uid ? filterPayloadByTrackSource(byLabels, pop.uid) : byLabels
      if (!filtered.nCells) continue
      const p = narrowByHighlight(lvn, filtered, { allowFallback: false })
      if (!p) continue
      const key = trackPopSourceKey(lvn, layer.popType, pop.path)
      const stepRgb = isStepMode(trackColorMode.value)
        ? stepRgbFor(trackColorMode.value, trackClassInfo.value.get(popKey(lvn, layer.popType, pop.path)), p, layer.payload.pops)
        : null
      sources.push({ vn: key, payload: p, colour: overrides[key] ?? pop.colour,
                     popColour: pop.colour, stepRgb })
    }
  }
  if (trackclustOn) {
    // Iterate every cached trackclust vn (see `loadTracks`) — was `trackclustPayloads.get(popMgrVn)`,
    // which only ever drew ribbons for the pop manager's active vn. A user with B and T both tracked
    // + trackclust pops on both saw ribbons for popMgrVn only; now each vn's pops render as their
    // own sources with their own colours.
    for (const [tcVn, tcPayload] of trackclustPayloads.value.entries()) {
      for (const pop of tcPayload.pops ?? []) {
        // drawn by its ribbon eye, which the Population Manager's button reads and writes — `show`
        // only for a pop with no eye (`reconcileTrackclustEyesFor`)
        if (!popEyeOn(ribbonEyes.value, tcVn, 'trackclust', pop.path, pop.show) || !pop.labels?.length) continue
        // Trackclust pops are FILTERS on a `clusters.{suffix}` column — the tracks they cover are
        // by construction the tracks of the segmentation's tracked cells (see popmanager/pop_df.jl).
        // No per-pop attribution to filter by; labels-only is correct here.
        const byLabels = filterPayloadByLabels(tcPayload, new Set(pop.labels))
        if (!byLabels.nCells) continue
        const p = narrowByHighlight(tcVn, byLabels, { allowFallback: false })
        if (!p) continue
        const key = trackPopSourceKey(tcVn, 'trackclust', pop.path)
        sources.push({ vn: key, payload: p, colour: overrides[key] ?? pop.colour,
                       popColour: pop.colour })
      }
    }
  }
  // Surface the highlight's actual outcome to the log rail — the "Highlighting N tracks"
  // message from showTracksInViewer.ts is the INTENT; this is what the renderer actually kept.
  // Kept behind `hlSources > 0` so an unrelated redraw is silent; short (single sentence) so
  // it lives in the rail without churn. Fires once per redraw where the highlight was active,
  // by design — the rebuild happens on the events that matter (dataset change, highlight
  // change, visibility change), not per frame.
  if (hlSources > 0) {
    logStore.info(hlFallback
      ? `Highlight kept ${hlKept}/${hlTotal} cell${hlTotal === 1 ? '' : 's'} on ${hlVn}` +
        ` across ${hlSources} source${hlSources === 1 ? '' : 's'} — one source had no match` +
        ` and fell back to full.`
      : `Highlight kept ${hlKept}/${hlTotal} cell${hlTotal === 1 ? '' : 's'} on ${hlVn}` +
        ` across ${hlSources} source${hlSources === 1 ? '' : 's'}.`,
      { source: 'viewer' })
  }
  if (sources.length) {
    // 'cell': ribbons on the points' colour-by scale + palette, so a hop and its dot agree
    const result = buildMultiTrackBuffer(sources, meta.value, PALETTES.cecelia, trackColorMode.value,
                                         { scale: colourLegend.value, palette: POPULATION_PALETTE })
    segments = result.segments
    trackSources.value = result.sources
    trackSpeedRange.value = result.speedRange
  } else {
    segments = EMPTY_SEGMENTS
    trackSources.value = []
    trackSpeedRange.value = null
  }
  // the skeletons ride in the same buffer, after the tracks (`appendSkeletonLines`)
  segments = appendSkeletonLines(segments, [...shownSkeletons(), ...shownGraphs(), ...shownEdges()], meta.value)
  segCount.value = segments.count
  // Whichever renderer owns the canvas draws them — the volume ones or the 2D tile one.
  if (renderer.value) seedRendererOverlays(renderer.value, points, segments)
  if (tileRenderer.value) seedRendererOverlays(tileRenderer.value, points, segments)
  frame.redraw()
}

/** The colour-by column each held population layer was fetched with, by `vn::popType` — what tells a
 *  scoped refresh it can reuse the layer's cells (`layerFetches`). */
const layerColourBy = new Map<string, string>()
/** The latest `look` tick applied, and when: a fetch that started before it lands with the colours it
 *  read then, so the look goes back on top (`loadOverlays`). */
let lastLook: { tick: OverlayTick; at: number } | null = null
let overlaysClock = 0

/**
 * Fetch the population layers and draw them. `tick` scopes the refresh (`utils/viewer/overlayTick.ts`):
 * absent or `all` refetches every layer whole; `pops` refetches only the edited layer's populations and
 * reuses the cells every layer already holds; `look` fetches nothing.
 */
async function loadOverlays(tick: OverlayTick = { imageUid: imageUid ?? '', scope: 'all' }) {
  if (!projectUid || !imageUid) return
  if (tick.scope !== 'look') void loadPresentPopTypes()
  overlaysErr.value = ''
  const started = ++overlaysClock
  // Every segmentation × every cell pop type the panel has on. The pop manager's selection is what it
  // EDITS, not what the viewer draws — populations are not a property of the shown segmentation.
  // With no segmentation list yet (meta not loaded), the pop manager's is the one we know of.
  // A pop type the panel has off is not fetched at all: that is what the toggle promises — no pops of
  // that type, not "pops listed but invisible". Empty `setUid` (a viewer opened without a set
  // context — rare, export path) = every type off, matching `settings.getPopVisible`'s default.
  const vns = cellTableNames().length ? cellTableNames()
    : (gatingCurrent.value.valueName ? [gatingCurrent.value.valueName] : [])
  const wanted = vns.flatMap(vn => shownPopTypes.value.map(popType => ({ vn, popType })))
  const cb = colourBy.value
  const plan = layerFetches(wanted, layerColourBy, cb, tick)
  const errors: string[] = []
  // A held layer as it stands when the fetch LANDS, not when it started: an overlapping refresh may
  // have replaced it meanwhile.
  const heldLayer = (vn: string, popType: string) => popLayers.value.find(l => l.vn === vn && l.popType === popType)
  const fetched = await Promise.all(wanted.map(async ({ vn, popType }, i): Promise<PopLayer | null> => {
    const whole = async (): Promise<PopLayer> => {
      // quiet: a failure is collected into `errors` and shown with the others below
      const payload = await getJson<OverlayPayload>(overlaysUrl({ projectUid, imageUid, colourBy: cb, valueName: vn, popType }),
                                                    { cache: 'no-store', quiet: true })
      layerColourBy.set(`${vn}::${popType}`, cb)
      return { vn, popType, payload }
    }
    try {
      // a layer no longer held (its last fetch failed) has no cells to reuse: fetched whole
      if (plan[i] === 'full' || !heldLayer(vn, popType)) return await whole()
      if (plan[i] === 'pops') {
        const { pops } = await getJson<OverlayPopsPayload>(overlaysUrl({ projectUid, imageUid, valueName: vn, popType, part: 'pops' }),
                                                           { cache: 'no-store', quiet: true })
        const held = heldLayer(vn, popType)
        return held ? { vn, popType, payload: { ...held.payload, pops } } : await whole()
      }
      // `reuse` — a `look` tick patches the edited document's colours + show onto what is held
      const held = heldLayer(vn, popType)!
      const look = tick.scope === 'look' && vn === tick.valueName && popType === tick.popType ? tick.look : undefined
      const pops = look ? patchPopsLook(held.payload.pops, look) : held.payload.pops
      return pops === held.payload.pops ? held : { vn, popType, payload: { ...held.payload, pops } }
    } catch (e) {
      // One segmentation without a cell table must not take the others down.
      errors.push(`${vn}: ${e instanceof Error ? e.message : String(e)}`)
      return null
    }
  }))
  // a look applied while this was in flight is newer than the colours a fetch read: put it back on top
  if (tick.scope === 'look') lastLook = { tick, at: started }
  const lt = tick.scope !== 'look' && lastLook && lastLook.at > started ? lastLook.tick : null
  const next = fetched.filter((l): l is PopLayer => l !== null).map(l =>
    lt?.look && l.vn === lt.valueName && l.popType === lt.popType
      ? { ...l, payload: { ...l.payload, pops: patchPopsLook(l.payload.pops, lt.look) } } : l)
  // An overlay failure must not take the IMAGE down — the viewer's job is the pixels, and a missing
  // cell table is a normal state for an unsegmented image. Said only when nothing came back.
  if (!next.length && errors.length) overlaysErr.value = errors[0]
  // Point eyes are user intent, persisted per segmentation: RECONCILE against the fresh payloads
  // (rename follows the uid, delete drops, a new pop seeds from the manager's `show`) rather than
  // rebuild from `show` — the manager pings this window on every gate write, and a rebuild reset
  // every toggle the user had made.
  const eyePops = (layers: PopLayer[], vn: string) => layers.filter(l => l.vn === vn)
    .flatMap(l => l.payload.pops.map(x => ({ popType: l.popType, path: x.path, uid: x.uid, show: x.show })))
  const eyesNext = new Map(popEyes.value)
  for (const vn of new Set(next.map(l => l.vn))) {
    const stored = settings.getPopEyes(imageUid, vn)
    const kept = reconcilePopEyes(stored, eyePops(popLayers.value, vn), eyePops(next, vn),
                                  next.filter(l => l.vn === vn).map(l => l.popType), soloPop.value)
    eyesNext.set(vn, kept)
    if (!samePopEyes(stored, kept)) settings.setPopEyes(imageUid, vn, kept)
  }
  // One-at-a-time spans every segmentation, so a pop the manager switched on (it writes the stored
  // eye, read just above) takes over the one-pop view here, not per segmentation.
  const turned = soloPop.value ? eyeTurnedOn(popEyes.value, eyesNext) : null
  if (turned) {
    const listed = listPops(next)
    const solo = soloPopEyes(eyesNext, listed, listed.findIndex(p =>
      p.vn === turned.vn && p.popType === turned.popType && p.path === turned.path))
    for (const [vn, e] of solo) if (!samePopEyes(eyesNext.get(vn) ?? {}, e)) settings.setPopEyes(imageUid, vn, e)
    popEyes.value = solo
  } else popEyes.value = eyesNext
  // Ribbon eyes: the same reconcile, their own bag (#1766) — a gate edit no longer resets them.
  const ribbonNext = new Map(ribbonEyes.value)
  for (const vn of new Set(next.map(l => l.vn))) {
    ribbonNext.set(vn, reconcileRibbonEyes(settings.getPopEyes(imageUid, vn, 'ribbons'),
      settings.getTrackPopHidden(imageUid, vn), eyePops(popLayers.value, vn), eyePops(next, vn),
      next.filter(l => l.vn === vn).map(l => l.popType)))
  }
  storeRibbonEyes(ribbonNext)
  popLayers.value = next
  rebuildOverlays()
}

/** Every pop row the section lists, in list order — what the master row's all / solo act on. */
const listPops = (layers: readonly PopLayer[]): ListedPop[] => layers.flatMap(l =>
  l.payload.pops.map(x => ({ vn: l.vn, popType: l.popType, path: x.path })))
const listedPops = computed<ListedPop[]>(() => listPops(listedPopLayers.value))
const listedPopOn = (p: ListedPop) => !hiddenPops.value.has(popKey(p.vn, p.popType, p.path))
/** True when every listed pop is on; a mixed state reads "not all on", as for channels. */
const allPopsVisible = computed(() => listedPops.value.length > 0 && listedPops.value.every(listedPopOn))
const popsTurnOn = computed(() => bulkTurnsOn(listedPops.value.filter(listedPopOn).length, listedPops.value.length,
                                              settings.bulkToggleClearsFirst))
/** One-at-a-time for populations: switching a pop ON switches every other listed one OFF. Kept per
 *  image, like the eyes it drives. */
const popSoloKey = `cc.vw.popSolo.${imageUid}`
const soloPop = ref(profileStorage.getItem(popSoloKey) === 'true')
watch(soloPop, on => {
  profileStorage.setItem(popSoloKey, String(on))
  if (!on) return
  applyPopEyes(soloPopEyes(popEyes.value, listedPops.value, listedPops.value.findIndex(listedPopOn)))
})
/** Store the eyes of every segmentation that changed, then redraw. */
function applyPopEyes(next: Map<string, PopEyes>) {
  if (imageUid) for (const [vn, e] of next) {
    const was = popEyes.value.get(vn)
    if (!was || !samePopEyes(was, e)) settings.setPopEyes(imageUid, vn, e)
  }
  popEyes.value = next
  rebuildOverlays()
}
function setAllPops(visible: boolean) {
  // "All on" asks for more than one pop, so it ends one-at-a-time mode (as for channels).
  if (visible) soloPop.value = false
  applyPopEyes(setAllPopEyes(popEyes.value, listedPops.value, visible))
}
function setPopEye(l: PopLayer, pop: OverlayPop, visible: boolean) {
  if (visible && soloPop.value) {
    const i = listedPops.value.findIndex(p => p.vn === l.vn && p.popType === l.popType && p.path === pop.path)
    applyPopEyes(soloPopEyes(popEyes.value, listedPops.value, i))
    return
  }
  const next = new Map(popEyes.value)
  next.set(l.vn, { ...next.get(l.vn) ?? {}, [eyeKey(l.popType, pop.path)]: visible })
  applyPopEyes(next)
}
// Ribbon eye for one pop — separate from its point eye on purpose (see `ribbonEyes`).
// The row shows `drawn`, so with the cell-track ribbons off every row reads off: switching one on
// turns the ribbons on with only that pop shown, rather than releasing every pop whose eye was on.
function toggleTrackPop(pop: { vn: string; popType: string; path: string; show: boolean }) {
  const su = setUid.value
  // a track-cluster row: its switch is on (it is listed only then), so its eye is all there is
  if (su && pop.popType !== 'trackclust' && !settings.getShowGatedTracks(su)) {
    const listed = trackDrawablePops.value
    storeRibbonEyes(soloPopEyes(ribbonEyes.value, listed, listed.findIndex(p =>
      p.vn === pop.vn && p.popType === pop.popType && p.path === pop.path)))
    settings.setShowGatedTracks(su, true)
    rebuildOverlays()
    return
  }
  storeRibbonEyes(flipPopEye(ribbonEyes.value, pop.vn, pop.popType, pop.path, pop.show))
  rebuildOverlays()
}

/**
 * Fetch one overlays payload per ticked track vn — the panel's per-segmentation "directions" eye.
 * Cached across renders (`trackPayloads` map): a repeat toggle needs no refetch, and an un-ticked
 * vn drops from the map so a follow-up rebuild draws only what is still on. Fires alongside
 * `loadOverlays` and again whenever the panel writes trackVisibility (see the storage listener).
 *
 * The endpoint reuses `/api/viewer/overlays`; only `cells.{t,x,y,z,track}` is read here, so the
 * popType is a don't-care and the pops on that payload are ignored — this is a tracks-only path.
 * If the server payload has no `track` array (the vn has no tracked segmentation), we still cache
 * the payload so ticking that eye repeatedly doesn't retry the fetch every time.
 */
/** Each shown skeleton's lines (`/api/viewer/skeletons`), by segmentation — fetched once per
 *  skeleton, dropped when its eye goes off, refetched after a task (`force`). */
const skeletonPayloads = ref<Map<string, SkeletonPayload>>(new Map())
const skeletonVns = computed(() => {
  const vis = spec.branchVisible
  return (meta.value?.branchNames ?? []).filter(vn => vis[vn])
})
const shownSkeletons = () => skeletonVns.value.flatMap(vn => {
  const payload = skeletonPayloads.value.get(vn)
  return payload ? [{ payload, colour: SKELETON_BY_TYPE }] : []
})
async function loadSkeletons(force = false) {
  if (!projectUid || !imageUid) return
  const want = skeletonVns.value
  const next = new Map<string, SkeletonPayload>()
  await Promise.all(want.map(async vn => {
    const cached = force ? undefined : skeletonPayloads.value.get(vn)
    if (cached) { next.set(vn, cached); return }
    try {
      const payload = await getJson<SkeletonPayload>(skeletonsUrl({ projectUid, imageUid, valueName: vn }), { cache: 'no-store' })
      next.set(vn, payload)
      // a table written before branching stored its paths: say so rather than draw nothing silently
      if (payload.note) overlaysErr.value = `Skeleton ${vn}: ${payload.note}`
    } catch (e) {
      // no lines for this one (the rest still draw) — and say why, not an empty panel
      overlaysErr.value = `Skeleton ${vn}: ${errorMessage(e)}`
    }
  }))
  // a later eye change has overtaken this fetch
  if (want.join('\n') !== skeletonVns.value.join('\n')) return
  skeletonPayloads.value = next
  rebuildOverlays()
}
watch(() => skeletonVns.value.join('\n'), () => { void loadSkeletons() })

/** Each shown neighbour graph's edges (`/api/viewer/spatial-graphs`), by run suffix — the skeletons'
 *  lifecycle: fetched when its switch goes on, dropped when it goes off, refetched after a task. A
 *  time-lapse graph comes a window of frames at a time (`tLo`..`tHi`, around the frame on screen):
 *  fetched again once the frame leaves it. */
const graphPayloads = ref<Map<string, SpatialGraphPayload>>(new Map())
const graphSuffixes = computed(() => {
  const vis = spec.graphVisible
  return (meta.value?.spatialGraphNames ?? []).filter(sfx => vis[sfx])
})
/** The cells of every pop drawn as a point, by segmentation — `popDrawn`, the eye the points obey. */
function shownPopCells(): Map<string, Set<number>> {
  const out = new Map<string, Set<number>>()
  for (const l of popLayers.value)
    for (const p of l.payload.pops) {
      if (!popDrawn(l, p.path)) continue
      const set = out.get(l.vn) ?? new Set<number>()
      for (const lab of p.labels) set.add(lab)
      out.set(l.vn, set)
    }
  return out
}
const shownGraphs = () => {
  // "only between shown populations": both cells of an edge in a drawn pop (the movie's `spatial_graph_between`)
  const cells = spec.graphPopsOnly ? shownPopCells() : null
  return graphSuffixes.value.flatMap(sfx => {
    const payload = graphPayloads.value.get(sfx)
    if (!payload) return []
    return [{ payload: cells ? graphEdgesBetween(payload, cells) : payload, colour: spec.graphColour, width: spec.graphWidth }]
  })
}
async function loadGraphs(force = false) {
  if (!projectUid || !imageUid) return
  const want = graphSuffixes.value
  const frame = t.value
  const next = new Map<string, SpatialGraphPayload>()
  let fetched = false
  await Promise.all(want.map(async sfx => {
    const cached = force ? undefined : graphPayloads.value.get(sfx)
    if (cached && graphCoversFrame(cached, frame)) { next.set(sfx, cached); return }
    fetched = true
    try {
      const payload = await getJson<SpatialGraphPayload>(spatialGraphsUrl({ projectUid, imageUid, suffix: sfx, t: frame }), { cache: 'no-store' })
      next.set(sfx, payload)
      // edges it could not draw (across frames, cells gone from their table): say so
      if (payload.note) overlaysErr.value = `Graph ${sfx}: ${payload.note}`
    } catch (e) {
      // no lines for this one (the rest still draw) — and say why, not an empty panel
      overlaysErr.value = `Graph ${sfx}: ${errorMessage(e)}`
    }
  }))
  // a later switch has overtaken this fetch
  if (want.join('\n') !== graphSuffixes.value.join('\n')) return
  if (!fetched && next.size === graphPayloads.value.size) return
  graphPayloads.value = next
  rebuildOverlays()
}
watch(() => graphSuffixes.value.join('\n'), () => { void loadGraphs() })
// A frame outside a shown graph's window fetches its next window — one fetch at a time: frames that
// pass during it (playback) are caught up once it lands, from wherever the frame is by then.
let graphWindowLoading = false
async function followGraphWindow() {
  if (graphWindowLoading) return
  graphWindowLoading = true
  try {
    while ([...graphPayloads.value.values()].some(g => !graphCoversFrame(g, t.value))) {
      const before = graphPayloads.value
      await loadGraphs()
      if (graphPayloads.value === before) break   // nothing came back (an error, or overtaken)
    }
  } finally { graphWindowLoading = false }
}
watch(t, () => { void followGraphWindow() })
// A new colour or width redraws the lines already fetched — no refetch. The width slider writes on
// release, and the redraw is coalesced to one per frame, so a burst of picks rebuilds the buffer once.
const graphRestyle = rafCoalesce(() => { if (graphSuffixes.value.length) rebuildOverlays() })
watch(() => [spec.graphColour, spec.graphWidth, spec.graphPopsOnly], () => graphRestyle.schedule())
onUnmounted(() => graphRestyle.cancel())

/** Each shown region boundary (`/api/viewer/region-edges`), by run name — the graphs' lifecycle:
 *  fetched once per run, dropped when its switch goes off, refetched after a task. */
const edgePayloads = ref<Map<string, RegionEdgePayload>>(new Map())
const edgeNames = computed(() => {
  const vis = spec.edgeVisible
  return (meta.value?.regionEdgeNames ?? []).filter(n => vis[n])
})
const shownEdges = () => edgeNames.value.flatMap(n => {
  const payload = edgePayloads.value.get(n)
  return payload ? [{ payload, colour: spec.edgeColour, width: spec.edgeWidth }] : []
})
async function loadEdges(force = false) {
  if (!projectUid || !imageUid) return
  const want = edgeNames.value
  const next = new Map<string, RegionEdgePayload>()
  await Promise.all(want.map(async n => {
    const cached = force ? undefined : edgePayloads.value.get(n)
    if (cached) { next.set(n, cached); return }
    try {
      next.set(n, await getJson<RegionEdgePayload>(regionEdgesUrl({ projectUid, imageUid, suffix: n }), { cache: 'no-store' }))
    } catch (e) {
      // no line for this one (the rest still draw) — and say why, not an empty panel
      overlaysErr.value = `Region edge ${n}: ${errorMessage(e)}`
    }
  }))
  if (want.join('\n') !== edgeNames.value.join('\n')) return
  edgePayloads.value = next
  rebuildOverlays()
}
watch(() => edgeNames.value.join('\n'), () => { void loadEdges() })
const edgeRestyle = rafCoalesce(() => { if (edgeNames.value.length) rebuildOverlays() })
watch(() => [spec.edgeColour, spec.edgeWidth], () => edgeRestyle.schedule())
onUnmounted(() => edgeRestyle.cancel())

async function loadTracks() {
  if (!projectUid || !imageUid) return
  const names = cellTableNames()
  const vis = spec.trackVisible
  const wantVns = names.filter(vn => vis[vn])
  // Drop cached vns no longer ticked
  const next = new Map<string, OverlayPayload>()
  for (const vn of wantVns) {
    const cached = trackPayloads.value.get(vn)
    if (cached) next.set(vn, cached)
  }
  // Fetch newly-ticked vns in parallel — typically 1-3 at once
  const missing = wantVns.filter(vn => !next.has(vn))
  await Promise.all(missing.map(async vn => {
    try {
      next.set(vn, await getJson<OverlayPayload>(overlaysUrl({ projectUid, imageUid, valueName: vn }), { cache: 'no-store' }))
    } catch (e) {
      // no tracks for this one (the rest still draw) — and say why (the row cap, a 404), not an empty layer
      overlaysErr.value = `Tracks ${vn}: ${errorMessage(e)}`
    }
  }))
  trackPayloads.value = next
  // Trackclust payloads — a SECOND fetch (different popType) per vn, only when the panel's
  // Trackclust master toggle is on. Fetch for EVERY trackable segmentation the image knows about
  // (not just the ticked-directions vns): the trackclust master says "show my track clusters",
  // and a user turning OFF a plain directions eye shouldn't also silently hide that vn's
  // trackclust ribbons. The server returns `pops: []` for a vn with no trackclust pops, and those
  // entries are skipped below — so this widening costs at most one round trip per vn without
  // trackclust pops (typically none, since a segmentation the user hasn't clustered has none).
  // Refetch every call — `loadTracks` fires on `cc.viewerOverlaysTick`, which the pop manager
  // pings on any gating edit; a cached-only path would draw stale ribbons after the user changes
  // a trackclust pop. Payloads are small; the round trip is cheaper than deciding which
  // mutations are safe to skip.
  const trackclustOn = !!spec.popVisible.trackclust
  if (trackclustOn) {
    const tcVns = names   // every trackable vn, not just the ticked-eyes set
    const tcNext = new Map<string, OverlayPayload>()
    const cb = colourBy.value
    await Promise.all(tcVns.map(async vn => {
      // one vn's failure must not take the others down (`null`)
      const payload = await fetchTrackclustPayload(vn, cb)
      // an empty one too: its pops were all deleted, and their eyes go with them
      if (payload) reconcileTrackclustEyesFor(vn, payload)
      // Skip vns with no trackclust pops — an empty entry adds nothing in `rebuildOverlays`
      // but would show up as a source count if it made it into the map.
      if (payload && (payload.pops ?? []).length) tcNext.set(vn, payload)
    }))
    trackclustPayloads.value = tcNext
    trackclustPayloadsCb = cb
  } else if (trackclustPayloads.value.size) {
    // toggle-off drops the cache so a re-toggle-on refetches (a stale payload after a gating edit
    // would draw the wrong ribbons; the cost of the refetch is one small request per vn).
    trackclustPayloads.value = new Map()
  }
  rebuildOverlays()
  // after the ribbons' fetch, whose payload it reuses — and on every gating ping, as they refresh
  void loadMaskTrackclust()
  void loadMaskColourBy()
}

function pushChannels() {
  const m = meta.value
  if (!m) return
  renderer.value?.setChannels(m.channels)
  tileRenderer.value?.setChannels(m.channels)
  frame.redraw()
  // Same LUT + contrast on the thumbnail so it moves with the main view — a background image the
  // main viewer disagrees with reads as broken.
  renderOverview()
}

/** Flip every channel's visibility in one go — a 24-channel image would otherwise want 23 toggle
 *  clicks to hide-then-solo a marker. */
function setAllChannels(visible: boolean) {
  const m = meta.value
  if (!m) return
  // "All on" is an explicit ask for more than one channel, so it ends one-at-a-time mode.
  if (visible) soloChannel.value = false
  for (const ch of m.channels) ch.visible = visible
  pushChannels()
}
/** One-at-a-time mode: switching a channel ON switches every other one OFF, so stepping through
 *  markers is one click each instead of on-this-then-off-that. Turning the mode on keeps the first
 *  visible channel (or the first channel, if none is) and hides the rest. */
const soloChannel = ref(false)
/** Compact channel cards (name, colour, toggle — no histogram), so a 38-channel panel fits on screen.
 *  The section-wide mode starts from the channel count (`defaultCompact`); once the user picks one with
 *  the compact-all button it persists for THIS image. One-card flips are session-local. */
const chCompactKey = `cc.vw.chCompact.${imageUid}`
const storedCompact = profileStorage.getItem(chCompactKey)
const channelsCompactPick = ref<boolean | null>(storedCompact === null ? null : storedCompact === 'true')
const channelsCompact = computed(() => channelsCompactPick.value ?? defaultCompact(nChannels.value))
const channelFlips = ref<Set<number>>(new Set())
const allCardsCompact = computed(() => !nextAllCompact(channelsCompact.value, channelFlips.value, nChannels.value))
function toggleAllCards() {
  const next = nextAllCompact(channelsCompact.value, channelFlips.value, nChannels.value)
  channelsCompactPick.value = next
  profileStorage.setItem(chCompactKey, String(next))
  channelFlips.value = new Set()
}
/** Put a channel in (or take it out of) the channel lens — its own set, independent of `visible`. */
function setChannelLens(c: number, inLens: boolean) {
  const ch = meta.value?.channels[c]
  if (!ch) return
  ch.lens = inLens
  pushChannels()
}
/** Every shown channel in the lens, or none (the spotlight lens — `shaders/lens.wgsl`). */
function setAllChannelsLens(inLens: boolean) {
  const m = meta.value
  if (!m) return
  for (const ch of m.channels.slice(0, MAX_CHANNELS)) ch.lens = inLens
  pushChannels()
}
function setChannelVisible(c: number, visible: boolean) {
  const m = meta.value
  if (!m) return
  if (visible && soloChannel.value) m.channels.forEach((ch, i) => { ch.visible = i === c })
  else m.channels[c].visible = visible
  pushChannels()
}
function applySolo(m: ViewerMeta, keep = m.channels.findIndex(ch => ch.visible)) {
  if (!soloChannel.value) return
  const vis = soloVisibility(m.channels.length, keep)
  m.channels.forEach((ch, i) => { ch.visible = vis[i] })
}
/** Step the shown channel up/down the list (wraps) — the canvas chip's arrows and ↑/↓. */
function stepSolo(dir: 1 | -1) {
  const m = meta.value
  if (!m) return
  const next = stepChannel(m.channels.findIndex(ch => ch.visible), dir, Math.min(m.channels.length, MAX_CHANNELS))
  if (next >= 0) setChannelVisible(next, true)
}
/** Index of the channel on screen in one-at-a-time mode, for the canvas chip; -1 when none is. */
const soloIndex = computed(() =>
  (meta.value?.channels.slice(0, MAX_CHANNELS) ?? []).findIndex(ch => ch.visible))
watch(soloChannel, on => {
  const m = meta.value
  if (!on || !m) return
  applySolo(m)
  pushChannels()
})
/** True when every channel is on — the every-eye's lit state. Which way its next click goes from a
 *  mixed state is the user's preference (`bulkTurnsOn`), as for every other bulk toggle. */
const allChannelsVisible = computed(() =>
  (meta.value?.channels ?? []).every(ch => ch.visible))
const channelsTurnOn = computed(() => {
  const chs = meta.value?.channels ?? []
  return bulkTurnsOn(chs.filter(ch => ch.visible).length, chs.length, settings.bulkToggleClearsFirst)
})

// ── Fetching a timepoint ─────────────────────────────────────────────────────────
// One entry per in-flight timepoint, so a prefetch already running is joined rather than started
// again, and one that falls outside the window is aborted rather than left to finish into a cache that
// no longer wants it.
const inflight = new Map<number, Promise<boolean>>()
const aborts = new Map<number, AbortController>()
const syncCacheState = () => {
  const r = renderer.value
  resident.value = r?.residentTimepoints() ?? []
  loadingT.value = [...inflight.keys()]
  if (r) gpu.value = { ...r.cache, capped: r.vramCapped() }
  // Brick renderer only: pull the atlas snapshot so the mini map redraws from the same tick as
  // the time strip. Cheap — `brickResidency` is a `pageTable.entries()` walk plus a Set snapshot.
  const br = r?.brickResidency?.()
  if (br) {
    brickResidents.value = br.resident
    brickInflight.value = br.inflight
    brickCurrentLevel.value = br.currentLevel
    brickSizeVox.value = br.brickSizeVox
    brickDisplayValid.value = br.displayValid
    brickMissing.value = br.missing ?? 0
    brickMissingAtBoundT.value = br.missingAtBoundT ?? 0
    brickDisplayT.value = br.displayT
    brickBoundT.value = br.boundT
    brickNAtlases.value = br.nAtlases ?? 0
    brickPerAtlasCapacity.value = br.perAtlasCapacity ?? 0
    brickAtlasBytes.value = br.atlasBytes ?? 0
    brickLabelAtlasBytes.value = br.labelAtlasBytes ?? 0
    brickLabelsEnabled.value = br.labelsEnabled ?? false
    // Record a play-health sample when playback is active — one per syncCacheState call, which
    // fires on the same rhythm as the tick pump plus incidental redraws. `trimSamples` bounds
    // both the age (2 s rolling window) and the count (300 hard cap) so a long play doesn't
    // grow the array without bound.
    if (playing.value) {
      const now = performance.now()
      playHealthSamples.value = trimSamples(
        [...playHealthSamples.value, {
          timeMs: now, displayT: br.displayT, boundT: br.boundT,
          missingAtDisplay: br.missing ?? 0,
        }],
        now, PLAY_HEALTH_WINDOW_MS, PLAY_HEALTH_MAX_SAMPLES,
      )
    }
  }
}

/**
 * One timepoint's mask slab, widened to u32 — `null` when the mask has nothing to draw here (another
 * image version's dims, fewer levels than the image, a 409). Sized like the channel slabs: same depth,
 * level and render dims the renderer currently holds. Shared by the full-frame fetch and the mask-only
 * fetch a mask change sends for a frame already resident.
 */
async function fetchMaskSlab(
  tp: number, vn: string, m: ViewerMeta, signal: AbortSignal,
): Promise<{ buf: ArrayBuffer; serverMs: number } | null> {
  const r = renderer.value
  if (!r) return null
  const zd = r.cache.zDepth
  const zq = slabZ(zd, m.nZ, zPlane.value, zHeld.value[0])
  const lvl = slabLevel.value
  const expectNX = renderNX.value, expectNY = renderNY.value
  const enc = settings.viewerCompress ? 'zstd' : 'identity'
  if (!vn) return null
  // Mask store segmented on a DIFFERENT image version keeps its old spatial dims (drift
  // correct expands the canvas, crop shrinks it). Overlaying it on the current version
  // either mis-strides the label texture (silent wrong render) or trips the shape guard,
  // and resample-to-fit would render a spatially-shifted overlay. Skip the fetch and let
  // the sidebar flag speak — the image frame keeps rendering. Preview writes match the
  // current image dims by construction (the worker uses the open image), so bypass this
  // check for previews.
  const ms = maskStoreOf(vn)
  if (!ms.store && m.labelDims && labelDimsMismatch(m, vn)) {
    return null
  }
  // A mask with fewer levels than the image has nothing at this zoom — skip it so the image
  // still draws; the sidebar flags the row. The server refuses the read (409) either way.
  const short = labelLevelsShort(m, vn)
  if (short && lvl >= short.nLevels) return null
  // P7: when a task-preview is showing labels for THIS vn, flip to the scratch
  // `<vn>__preview.ome.zarr` — same reader, same headers, same shape guard, only the file on
  // disk differs. The taskPreview store clears `previewLabelsActive` on stop/error.
  const url = slabUrl({
    projectUid, imageUid, valueName: valueName.value, t: tp, c: 0, ...zq, enc, labels: vn, level: lvl,
    ...maskStoreQuery(ms.store, ms.storeId, ms.liveSince), labelFiles: maskFilesOf(vn),
    // The mask's cache-buster for the durable labels store's own rewrites.
    rev: maskRev.value || undefined,
  })
  // quiet: the timepoint's catch logs a failure; a 409 is "nothing to draw here", not one
  let res: Response
  try { res = await apiFetch(url, { signal, quiet: true }) }
  catch (e) {
    if (e instanceof ApiError && e.status === 409) return null
    throw e
  }
  const buf = await res.arrayBuffer()
  // Same geometry as the image, its OWN dtype — so the guard is asked at the mask's width, which
  // the server reports. A store narrower than UInt32 is widened rather than refused: at half the
  // width it would render as a plausible mask of something else.
  const bpv = labelBpv(res.headers.get('X-Slab-Bpv'))
  const bad = slabShapeError(
    res.headers.get('X-Slab-Shape'), buf.byteLength, m, zd, bpv, expectNX, expectNY)
  if (bad) throw new Error(`Mask "${vn}" could not be loaded (${bad})`)
  return { buf: widenLabelSlab(buf, bpv), serverMs: Number(res.headers.get('X-Server-Read-Ms')) || 0 }
}

/** Resident and holding the mask on screen — nothing to fetch. A resident frame whose mask is another
 *  source's (the mask was ticked on or switched) still needs work: its mask, alone. */
function frameComplete(tp: number): boolean {
  const r = renderer.value
  return !!r && r.hasTimepoint(tp) && !r.needsLabel?.(tp)
}

function fetchTimepoint(tp: number): Promise<boolean> {
  const r = renderer.value, m = meta.value
  if (!r || !m) return Promise.resolve(false)
  if (frameComplete(tp)) { r.touch(tp); return Promise.resolve(true) }
  const missStart = performance.now()
  const running = inflight.get(tp)
  if (running) return running

  const ac = new AbortController()
  aborts.set(tp, ac)
  const enc = settings.viewerCompress ? 'zstd' : 'identity'
  // The channels are already on the GPU: fetch the mask alone. `vn`/`src` are read once so a picker
  // change mid-flight cannot install this response under another segmentation's name.
  const maskOnly = r.hasTimepoint(tp)
  // A job outlived by its mask (a preview landing mid-fetch) leaves this frame without the current one,
  // and a caller handed it as `running` waits on it too — so the frame is pumped again when it settles.
  const jobSrc = maskSourceId.value
  const job = retryWhenMaskMoved((maskOnly ? (async () => {
    const vn = maskName.value, src = maskSourceId.value
    const got = await fetchMaskSlab(tp, vn, m, ac.signal)
    await r.uploadLabel?.(tp, got?.buf ?? null, src)
    r.touch(tp)
    return true
  })() : (async () => {
    const t0 = performance.now()
    let serverMs = 0
    // The channels go in parallel — independent reads on the server's thread pool, and serially they
    // would cost the sum rather than the max (~250 ms per channel on the real target). Timepoints go
    // one at a time (see `pump`), so the server is never asked for more than one volume at once.
    // Sized from the depth the texture ACTUALLY has, so a request can never be a shape the cache is
    // not holding — see `slabZ`. The view mode authors that depth (via `reallocate`); it does not get a
    // second say in what is fetched.
    const zd = r.cache.zDepth
    const zq = slabZ(zd, m.nZ, zPlane.value, zHeld.value[0])
    const lvl = slabLevel.value
    const expectNX = renderNX.value, expectNY = renderNY.value
    // The MASK goes with the channels, in the same round trip and into the same timepoint's slot, which
    // is stamped with the mask source it came from (`src`) — an outline over the wrong frame or from
    // the wrong segmentation is worse than none: it still looks like an answer. Read once here so a
    // picker change mid-flight cannot label this response with a different segmentation's name.
    // P7: the preview's vn when a task-preview is showing labels for THIS image (see `maskName`) — a
    // first-time segmentation preview must render even without a picker entry.
    const vn = maskName.value, src = maskSourceId.value
    const [bufs, labelBuf] = await Promise.all([
      Promise.all(Array.from({ length: nChannels.value }, async (_, c) => {
        // P7.1: when an AF preview run has this channel in its corrected set, retarget its slab onto
        // the scratch AF store — same geometry (the store is channel-less full-image), so the
        // texture and the shape guard are unchanged; only the file on disk differs. `valueName`
        // stays the SOURCE image's vn so `resolve_image_version` finds the image dir the scratch
        // sits in; `previewValueName` carries the AF task's `outputValueName` (the scratch's key).
        const afPrev = previewImageFor(c)
        const url = slabUrl({
          projectUid, imageUid, valueName: valueName.value, t: tp, c, ...zq, enc, level: lvl,
          preview_af: !!afPrev,
          sourceChannel: afPrev ? c : undefined,
          previewValueName: afPrev?.valueName,
          // Same cache-bust as the labels preview: identical (vn, t, z, preview_af=1) URL across
          // two runs would otherwise return the FIRST run's bytes from disk cache.
          previewAfId: afPrev?.updateId,
          // Store-rewrite cache-buster for the underlying image store — a drift-correct re-run leaves
          // slab URLs unchanged but the on-disk bytes and dims differ; `_r` invalidates the browser
          // HTTP cache alongside the client-side atlas.
          rev: cacheClearRev.value || undefined,
        })
        const res = await apiFetch(url, { signal: ac.signal, quiet: true })   // quiet: the catch below logs it
        const buf = await res.arrayBuffer()
        // The guard, not a formality: a mismatched slab uploads fine and renders the wrong thing. At a
        // coarser level the server returns a smaller frame, so the shape assertion needs the LEVEL's
        // dims (`renderNX`/`renderNY`), not L0's — otherwise every coarse-level fetch fails the guard.
        const bad = slabShapeError(
          res.headers.get('X-Slab-Shape'), buf.byteLength, m, zd, m.bytesPerVoxel, expectNX, expectNY)
        if (bad) throw new Error(bad)
        serverMs = Math.max(serverMs, Number(res.headers.get('X-Server-Read-Ms')) || 0)
        return buf
      })),
      fetchMaskSlab(tp, vn, m, ac.signal).then(got => {
        if (got) serverMs = Math.max(serverMs, got.serverMs)
        return got?.buf ?? null
      }),
    ])
    const fetchMs = performance.now() - t0

    // The auto WINDOW is taken from the first timepoint only and then held — recomputed per frame it
    // chases each frame's own distribution and playback flickers (decision 5). The slider's RANGE is
    // not the same question and does follow the data: a max-only pass, no sort, ~1 ms a channel.
    if (autoWin.value.length === 0) {
      autoWin.value = bufs.map(b =>
        contrastFromSlab(slabView(b, m.bytesPerVoxel), m.nX, undefined, settings.viewerAutoContrastPercent))
    }
    stashForAutoRecompute(bufs, m.nX, m.bytesPerVoxel)
    seenMax.value = bufs.map((b, c) =>
      Math.max(seenMax.value[c] ?? 0, slabMax(slabView(b, m.bytesPerVoxel), m.nX)))

    const t1 = performance.now()
    await r.uploadFrame(tp, bufs, t.value, labelBuf, src)
    timing.value = {
      fetchMs: Math.round(fetchMs), uploadMs: Math.round(performance.now() - t1), serverMs,
    }
    lastMissMs.value = Math.round(performance.now() - missStart)
    return true
  })()).catch((e: unknown) => {
    // An abort is the normal outcome for a prefetch the user scrubbed away from — not an error to show.
    if (e instanceof DOMException && e.name === 'AbortError') return false
    error.value = e instanceof Error ? e.message : String(e)
    vlog('error', 'Viewer timepoint ' + tp + ': ' + error.value)
    return false
  }).finally(() => {
    // Only our own entries: after a `reallocate` the same `tp` may already be refetching for the new
    // allocation, and dropping ITS abort controller leaves the next reallocate unable to stop it.
    if (inflight.get(tp) === job) inflight.delete(tp)
    if (aborts.get(tp) === ac) aborts.delete(tp)
    syncCacheState()
  }), jobSrc, () => maskSourceId.value, () => schedulePump(t.value))

  inflight.set(tp, job)
  syncCacheState()
  return job
}

// ── Showing / pumping ────────────────────────────────────────────────────────────

/** Bind `tp` and paint if it is cached. Synchronous, and deliberately a no-op when it is not: keeping
 *  the previous frame on screen while the next loads reads far better than blanking to black. */
function showT(tp: number): boolean {
  t.value = tp
  const r = renderer.value
  if (!r || !r.show(tp)) { misses.value++; return false }
  hits.value++
  shownT.value = tp
  frame.redraw()
  return true
}

/**
 * Fill the cache around `tp`, in the direction of travel, one timepoint at a time.
 *
 * Through `debouncedLatest`, the canonical scheduler for a request, and it is load-bearing rather than
 * tidy. A slider fires per pixel of travel, and each position wants a DIFFERENT prefetch window — so a
 * hand-rolled version starts a fetch per event before it can notice it has been superseded. Dragging
 * across 100 timepoints then puts 100 concurrent volume fetches in flight (400 requests), which is
 * exactly the spam the rule exists to stop. The scheduler collapses a burst, runs one at a time, and
 * hands `isCurrent()` so a superseded walk stops at its next checkpoint instead of filling a cache
 * around a timepoint the user has left. That last part only became true when `debouncedLatest` was
 * fixed to treat a QUEUED request as superseding — before that a 170-frame walk ran to completion
 * wherever the user went, which is what made a jump wait for every frame before it and stopped
 * playback dead. This walk is why the hole was found; every other consumer had it too.
 *
 * `wait: 0` on purpose: there is nothing to tune. A burst inside one macrotask collapses to its last
 * position, and anything arriving during a run queues as the single latest — which is the whole
 * requirement, for a drag and for playback alike.
 */
let lastT = 0
/** How many timepoints ahead are worth pre-paying for — the whole window for a plane, only the frame
 *  asked for while a volume costs 1.5 s, unless playback needs the buffer. */
const depth = () => {
  const r = renderer.value
  return r ? prefetchDepth(r.cache.capacity, r.cache.bytesPerTimepoint, playing.value) : 1
}
const pump = debouncedLatest<number>(async (tp, isCurrent) => {
  const r = renderer.value, m = meta.value
  if (!r || !m) return
  const dir = travelDir(tp)
  lastT = tp

  // The walk itself is `walkPrefetch` — see there for the stale-walk race that left the first frame
  // loaded but unpainted. `schedulePump` aborts the in-flight fetch a new window has no use for.
  await walkPrefetch(prefetchWindow(tp, dir, m.nT, depth()), {
    isCurrent,
    has: frameComplete,
    touch: u => r.touch(u),
    fetch: async u => { const ok = await fetchTimepoint(u); syncCacheState(); return ok },
    target: () => t.value,
    // No `shownT !== u` guard: after `r.setZPlane` bumps `planeVersion`, every slot is stale so
    // showT(t.value) failed (shownT stayed on the OLD-plane t.value), and skipping the paint left the
    // new bytes bound but unpainted — the z slider looked dead until the user nudged t. showT is
    // idempotent for an already-bound slot, and only the target is painted, so playback's per-tick
    // paint isn't disturbed.
    paint: u => { showT(u) },
    // Symptom-based OOM guard for the FLAT path only. Flat's `uploadFrame` catches VRAM OOMs
    // INSIDE its own error scope: on failure it silently returns without adding a slot, and the
    // promise resolves truthy — `hasTimepoint(u)` is the only reliable "did the upload actually
    // land" signal. Gated on `currentRendererKind === 'flat'` because brick's `hasTimepoint`
    // returns false during normal LOD paging (bricks arrive per-view, not per-timepoint), which
    // spuriously fired the flat-OOM fallback with a bricks renderer already active (dismissed
    // chip kept re-firing in bricks mode).
    lostUpload: u => {
      if (currentRendererKind.value !== 'flat' || r.hasTimepoint(u)) return false
      handleRendererError('flat', 'flat renderer out of memory: uploaded frame is not resident')
      return true
    },
  })
}, { wait: 0, onError: e => { error.value = e instanceof Error ? e.message : String(e) } })

/**
 * Every request goes through here, because scheduling is not the only thing a new target has to do: it
 * also abandons an in-flight fetch the new window has no use for.
 *
 * That has to happen HERE and not inside the walk. The walk is *awaiting* that fetch, so by the time it
 * reaches its next checkpoint the request has already been paid for — aborting is what makes the
 * checkpoint arrive early. It matters most where a request is dear: a 3D timepoint is ~400 ms and the
 * cache holds four of them, so a jump genuinely lands outside the window.
 */
function schedulePump(tp: number) {
  const m = meta.value
  if (m) {
    const keep = new Set(prefetchWindow(tp, travelDir(tp), m.nT, depth()))
    for (const [k, ac] of [...aborts]) if (!keep.has(k)) ac.abort()
  }
  pump.schedule(tp)
}

/** Direction of travel towards `tp`, for the prefetch window. Playback only runs forward — going
 *  by `tp - lastT` read the loop wrap (last → 0) as reverse and fetched behind the playhead. */
function travelDir(tp: number): number {
  return playing.value ? 1 : Math.sign(tp - lastT) || 1
}

/** While playing, tells the brick atlas to evict by next use rather than LRU — so a loop that
 *  overflows the cache refetches only the overflow, not every frame. `null` when not playing. */
function playbackHint(nT: number): PlaybackHint | null {
  return playing.value ? { dir: 1, nT, loop: settings.viewerLoop } : null
}

/** Paint immediately, fetch on the scheduler — the documented split: a paint is coalesced per frame,
 *  a request is collapsed and serialised.
 *
 *  Tile mode is different: there is no per-timepoint texture to bind, because the atlas holds
 *  mixed-t tiles and `drawTiles` filters resident tiles by `t.value`. So `gotoT` just moves `t`,
 *  blanks `shownT` (so the still-overlay chip reappears while the current-t tiles come in), and
 *  schedules the tile pump — which fetches for the new `t` and aborts stale-t fetches via
 *  `evictionKeepSet` (Phase F, decision 6). */
function gotoT(tp: number) {
  if (useTiles.value) {
    t.value = tp
    shownT.value = -1
    scheduleTilePump()
    frame.redraw()
    return
  }
  showT(tp)
  schedulePump(tp)
  // Brick renderer only: hint the playback window so the tick loop prefetches upcoming
  // timepoints. The flat renderer's `pump` already prefetches via `uploadFrame`; the brick
  // renderer streams per-viewport per-t, so the hint lives here rather than inside the pump.
  const r = renderer.value; const m = meta.value
  if (r?.setPrefetchTimepoints && m) {
    const dir = travelDir(tp)
    // Cap requested: 4 during playback (~½ s buffer at 8 fps), 1 otherwise. The renderer clamps
    // to whatever fits alongside boundT in the atlas — a small cache or a big-L0 image (Dml3RG
    // shape) rounds this down so prefetch bricks can't LRU-evict boundT bricks. Regression guard
    // for the rectangular-black-holes symptom observed 2026-09-02.
    const requested = playing.value ? 4 : 1
    const cap = r.maxSafePrefetchDepth?.(requested) ?? requested
    r.setPrefetchTimepoints(prefetchWindow(tp, dir, m.nT, cap), playbackHint(m.nT))
  }
}

// ── Tile mode: per-viewport fetching with a halo prefetch ────────────────────────
//
// The 2D whole-slide code path (Phase C). Parallel to the timepoint pump above — visible tiles
// first, then a ring around them so a small pan is instant — one request at a time through the same
// `debouncedLatest` scheduler that runs the timepoint pump, so a fast wheel gesture across level
// thresholds cannot pile up requests. Same reason the timepoint pump exists.
//
// Load discipline mirrors the timepoint work: the visible tiles LOAD first (row-major inside the
// viewport), then one halo ring outward at Chebyshev distance 1. A tile is fetched with the VISIBLE
// channels only, one `cTo` request per contiguous run (`channelRuns`): fetching every channel made a
// 60-channel PhenoCycler slide pull 60× the bytes for its one visible marker. A channel switched on
// later is fetched for the resident tiles alone (`missingChannels`) and draws black until it lands;
// one switched off and back on is still resident and costs nothing.

/** One outward ring of tiles beyond the viewport is prefetched. Two rings quadruples the fetch
 *  count for a marginal gain — an outward pan is asymmetric like a scrub, but pans in every
 *  direction are equally likely so there is no direction to bias for. Halo 1 turns a small pan into
 *  a paint of resident bytes; anything more is a bet on the user's next gesture. */
const HALO_RINGS = 1

/** Frames tile-mode playback reads ahead of the playhead, before `tilePrefetchDepth` clamps it to the
 *  atlas — the brick path's playback depth. Scrubbing reads none ahead (VIEWER_TILES_PLAN Phase F). */
const TILE_PLAYBACK_AHEAD = 4

/**
 * Aborts for tile fetches in flight, keyed by tile-key string. A zoom/pan mid-fetch cancels tiles the
 * new viewport has no use for. Separate from `aborts` so the timepoint path is untouched.
 */
const tileAborts = new Map<string, AbortController>()

/**
 * Viewport in L0 pixels — the input `tilesInHalo` and `viewportTiles` take. Derived from the camera,
 * the canvas size and the image's µm-per-voxel. Null when the layout has not settled — asking the
 * server for L0 of a 20k×17k image before the client knows its own size is exactly the 687 MB request
 * this exists to avoid.
 */
function computeViewportL0(): ViewportL0 | null {
  const m = meta.value
  const el = canvas.value
  if (!m || !el || el.clientHeight <= 0 || el.clientWidth <= 0) return null
  const v = cameraViewL0(cam.value, m, el.clientWidth, el.clientHeight)
  return { x0: Math.floor(v.x0), y0: Math.floor(v.y0), x1: Math.ceil(v.x1), y1: Math.ceil(v.y1) }
}

/** Tiles the tile renderer needs BUT DOES NOT YET HAVE, in fetch order — visible first, then halo.
 *  Keys bind `t.value` — a scrub past a resident (wrong-t) tile does NOT count as a hit; the pump
 *  fetches the current-t version and the ranker keeps the near-t entry around for a scrub back
 *  (see `docs/todo/VIEWER_TILES_PLAN.md` Phase F). */
function missingTiles(): TileKey[] {
  const tr = tileRenderer.value
  if (!tr) return []
  const want = tileChannels()
  const out: TileKey[] = []
  for (const key of viewportTileKeys()) {
    if (tileComplete(tr, key, want)) { tr.touchTile(key); continue }
    out.push(key)
  }
  return out
}

/** Resident AND holding every visible channel — the ONE test of "nothing to fetch", for the list of
 *  missing tiles and the pump alike. A resident tile missing a channel switched on since it landed is
 *  NOT complete: `fetchTile` brings that channel alone. */
function tileComplete(tr: TileRenderer, key: TileKey, want = tileChannels()): boolean {
  return tr.hasTile(key) && tr.missingChannels(key, want).length === 0
}

/** The channels a tile fetch brings: the visible ones the atlas holds a layer for, plus the lens
 *  ones while the lens is on (a lens-only channel unfetched draws black inside it). */
function tileChannels(): number[] {
  const m = meta.value
  if (!m) return []
  return lensFetchChannels(m.channels, lensOn.value, Math.min(m.nC, MAX_CHANNELS))
}

/** The KEEP set for `tileEvictions` — every tile the current viewport wants right now, so an eviction
 *  round cannot take a tile that is either on screen or being drawn NEXT. Both, because during a pan
 *  those two disagree — the same lesson `lruEvictions` learned in the timecourse work. Current-t only
 *  by design (Phase F, decision 4 — no cross-t halo in MVP). */
/** The store the tile atlas is filled from — see `tileRenderer.setImage`'s `sourceId`. ONE
 *  derivation, because a tile fetch snapshots it to prove its bytes still belong to the atlas. */
const tileSourceId = () => `${imageUid}/${valueName.value}/${cacheClearRev.value}`

function evictionKeepSet(): Set<string> {
  return new Set([...viewportTileKeys(), ...tilePrefetchKeys()].map(tileKeyStr))
}

/** Every tile the current viewport wants at the current level and plane — at `tp` (the playhead by
 *  default), visible + `halo` rings. */
function viewportTileKeys(tp = t.value, halo = HALO_RINGS): TileKey[] {
  const tr = tileRenderer.value, m = meta.value
  if (!tr || !m) return []
  const level = slabLevel.value
  const lvl = levelMeta(m, level)
  const vp = computeViewportL0()
  if (!lvl || !vp) return []
  const zp = zPlane.value
  return tilesInHalo(vp, level, lvl, halo).map(([tx, ty]) => ({ t: tp, z: zp, level, tx, ty }))
}

/**
 * Playback's read-ahead in tile mode: the VISIBLE tiles of the next frames, as many frames as fit in the
 * atlas beside the current one (`tilePrefetchDepth`). Without it each frame was fetched only once the
 * playhead reached it and aborted when it moved on, so nothing was ever cached and every frame of every
 * loop loaded anew. In the keep set too, so neither an eviction nor `scheduleTilePump` drops them. Empty
 * while scrubbing — the current frame only, as before.
 */
function tilePrefetchKeys(): TileKey[] {
  const m = meta.value
  if (!playing.value || !m) return []
  const visible = viewportTileKeys(t.value, 0)
  return tilePlaybackTimepoints(t.value, m.nT, tileReadAheadDepth(), settings.viewerLoop)
    .flatMap(u => visible.map(k => ({ ...k, t: u })))
}

/** Frames playback can read ahead right now — 0 when the atlas holds no more than the current frame. */
function tileReadAheadDepth(): number {
  const tr = tileRenderer.value
  if (!tr) return 0
  return tilePrefetchDepth(tr.slotCapacity(), viewportTileKeys().length,
                           viewportTileKeys(t.value, 0).length, TILE_PLAYBACK_AHEAD)
}

/** Whether frame `tp` can be shown whole: every visible tile resident with all shown channels, and its
 *  mask when one is on (or the mask failed for good) — tile-mode playback waits for this, as the flat
 *  path waits for `frameComplete`. Always true when nothing can be read ahead: no fetch would ever bring
 *  the next frame in early, so playback steps on and each frame loads as it is reached. */
function tileFrameReady(tp: number): boolean {
  const tr = tileRenderer.value
  if (!tr || tileReadAheadDepth() === 0) return true
  const src = tileMaskSource.value
  return viewportTileKeys(tp, 0).every(k => tileComplete(tr, k)
    && (!tr.needsLabel(k) || tileLabelFailed.has(`${src}@${tileKeyStr(k)}`)))
}

/** Fetch one tile's channels in parallel and hand them to the atlas. Aborted by `tileAborts` when the
 *  viewport moves; a re-scheduled pump then queues the same tile again if it is still needed. */
async function fetchTile(key: TileKey): Promise<boolean> {
  const tr = tileRenderer.value, m = meta.value
  if (!tr || !m) return false
  const lvl = levelMeta(m, key.level)
  if (!lvl) return false
  const kStr = tileKeyStr(key)
  const existing = tileAborts.get(kStr)
  if (existing) return false                 // already in flight; the pump joins rather than races
  const ac = new AbortController()
  tileAborts.set(kStr, ac)
  // The store these bytes come from — a version switch or a same-store rewrite during the fetch makes
  // them another store's pixels, and the atlas refuses them rather than caching them under the new one.
  const sourceId = tileSourceId()
  // Sync AT fetch start (not just at fetch end) so the mini tile-map's amber cells appear the moment
  // a request goes out, not after it lands. Cheap: one shallow copy of a bounded key set.
  syncTileCacheState()
  const enc = settings.viewerCompress ? 'zstd' : 'identity'
  const nch = Math.min(m.nC, MAX_CHANNELS)
  const rect = tileFetchRect(key.tx, key.ty, lvl)
  // Only the visible channels this tile does not hold yet. None (every channel hidden) still uploads
  // the tile, so it counts as resident and the loading chip clears.
  const want = tr.missingChannels(key, tileChannels())
  // An AF-preview channel comes from its own store, so it is a request of its own.
  const runs = channelRuns(want, c => !!previewImageFor(c))
  try {
    // Runs in parallel — independent reads on the server's thread pool. One contiguous slab per
    // response, channel slowest, cut back into one buffer per channel.
    const got = await Promise.all(runs.map(async ([c, cTo]) => {
      const afPrev = previewImageFor(c)
      const url = slabUrl({
        projectUid, imageUid, valueName: valueName.value, t: key.t, c, enc, level: key.level,
        cTo: cTo > c ? cTo : undefined,
        // 2D view is one plane; server drops z from the response. Follows the plane control (only
        // reachable at nZ > 1). `t` comes from the tile key so a scrub past a resident tile fetches
        // the current-t version — the atlas caches across timepoints (Phase F).
        z: zPlane.value,
        x: rect.x, xTo: rect.xTo, y: rect.y, yTo: rect.yTo,
        // P7.1: same AF preview swap as the volume path — one entry per corrected channel, keyed on
        // the source channel index.
        preview_af: !!afPrev,
        sourceChannel: afPrev ? c : undefined,
        previewValueName: afPrev?.valueName,
        previewAfId: afPrev?.updateId,
        // Same-store rewrite cache-buster for the tile atlas — see the fetchTimepoint call above.
        rev: cacheClearRev.value || undefined,
      })
      const res = await apiFetch(url, { signal: ac.signal, quiet: true })   // quiet: the catch below logs it
      return { c, parts: splitChannelSlab(await res.arrayBuffer(), cTo - c + 1) }
    }))
    // Indexed by channel; a channel not fetched is a hole.
    const bufs: (ArrayBuffer | undefined)[] = new Array(nch)
    for (const { c, parts } of got) parts.forEach((b, i) => { bufs[c + i] = b })
    // Grow `seenMax` from the tile's own bytes — same discipline as `fetchTimepoint`. Without this
    // the contrast slider's ceiling fell back to `Math.max(ch.hi, 1)`, so dragging `hi` down shrank
    // the slider until it collapsed to 0-1 with no way back. Only ever grows —
    // a ceiling that shrinks re-scales the slider under a value the user set.
    const rowLen = rect.xTo - rect.x + 1
    const nextMax = seenMax.value.slice()
    bufs.forEach((b, c) => {
      if (b) nextMax[c] = Math.max(nextMax[c] ?? 0, slabMax(slabView(b, m.bytesPerVoxel), rowLen))
    })
    if (got.length) seenMax.value = nextMax
    // Seed the auto-window, per channel, off the first tile that brings it — same p01/p999
    // percentile pass as the volume path (`contrastFromSlab`). Once, held: recomputed per tile the
    // window would chase each tile's own distribution and Auto would land somewhere new every time.
    if (bufs.some((b, c) => b && !autoWin.value[c])) {
      const next = autoWin.value.slice()
      bufs.forEach((b, c) => {
        if (b && !next[c]) {
          next[c] = contrastFromSlab(slabView(b, m.bytesPerVoxel), rowLen, undefined,
                                     settings.viewerAutoContrastPercent)
        }
      })
      autoWin.value = next
    }
    if (got.length) stashForAutoRecompute(bufs, rowLen, m.bytesPerVoxel)
    // Compute the evict list right BEFORE upload, not when the fetch started: the viewport may have
    // moved during the fetch, so the RIGHT tiles to evict now are different from the ones to evict
    // then. The ranker penalises cross-level distance too, so a stale coarser-level tile is dropped
    // before a fresh finer-level neighbour.
    //
    // `slotCapacity - 1` — NOT `slotCapacity` — so the ranker leaves one slot free for the tile we
    // are about to upload. Passing the full capacity meant `tileEvictions` returned nothing whenever
    // the atlas was full (its threshold is `entries.length <= capacity`); `uploadTile` then found no
    // free slot and returned -1, and the ring of tiles the new zoom needed never landed — the "right
    // half never resolves" case observed at L1 on f8gzA2 (2026-08-26).
    const vp = computeViewportL0()
    const centre = vp && lvl ? viewportCentreTile(vp, key.level, lvl) : { tx: key.tx, ty: key.ty }
    const keep = evictionKeepSet()
    const evictions = tileEvictions(
      tr.residentTiles(), Math.max(1, tr.slotCapacity() - 1), keep,
      { t: key.t, z: key.z, level: key.level, tx: centre.tx, ty: centre.ty },
    )
    const slot = await tr.uploadTile(key, bufs, keep, evictions, sourceId)
    return slot >= 0
  } catch (e) {
    if (e instanceof DOMException && e.name === 'AbortError') return false
    error.value = e instanceof Error ? e.message : String(e)
    vlog('error', 'Viewer tile ' + kStr + ': ' + error.value)
    return false
  } finally {
    if (tileAborts.get(kStr) === ac) tileAborts.delete(kStr)   // ours only — see `fetchTimepoint`
    syncTileCacheState()
  }
}

/** The mask the tile view shows, as the id the tile renderer tags each slot's mask layer with —
 *  `''` when none is shown. Carries the store (preview / live / durable) and its rewrite stamp, so a
 *  preview re-run or a durable-store rewrite is a NEW source: the renderer then reports every slot's
 *  mask stale and the pump refetches the mask bytes alone, never the image's channels. */
const tileMaskSource = computed(() => tileMaskSourceId({
  vn: maskName.value, hidden: maskHidden.value, ...maskStoreOf(maskName.value), rev: maskRev.value,
  files: maskFilesOf(maskName.value),
}))
const tileLabelAborts = new Map<string, AbortController>()
/** `<source>@<tile key>` of mask fetches that failed — not retried for that source, or every redraw
 *  of a mask the server cannot serve (a store with fewer levels, a 409) would refetch it. */
const tileLabelFailed = new Set<string>()

/** Fetch one resident tile's mask and hand it to the renderer's mask atlas. Same geometry as the
 *  tile's image fetch; the dtype is the mask's own, widened to u32 like the flat path's. A fetch the
 *  mask moved on from meanwhile is dropped, and the pump runs again to ask for the current one. */
function fetchTileLabel(key: TileKey): Promise<boolean> {
  return retryWhenMaskMoved(fetchTileLabelOnce(key), tileMaskSource.value,
    () => tileMaskSource.value, scheduleTilePump)
}
async function fetchTileLabelOnce(key: TileKey): Promise<boolean> {
  const tr = tileRenderer.value, m = meta.value
  const source = tileMaskSource.value, vn = maskName.value
  if (!tr || !m || !source || !tr.needsLabel(key)) return false
  const lvl = levelMeta(m, key.level)
  if (!lvl) return false
  const kStr = tileKeyStr(key)
  const failKey = `${source}@${kStr}`
  if (tileLabelAborts.has(kStr) || tileLabelFailed.has(failKey)) return false
  // Same skips as the flat path: a durable mask segmented on another version has other dims, and a
  // mask with fewer levels than the image has nothing at this zoom. Previews and live stores are
  // written at the open image's geometry by construction.
  const ms = maskStoreOf(vn)
  const short = labelLevelsShort(m, vn)
  if ((!ms.store && m.labelDims && labelDimsMismatch(m, vn))
      || (short && key.level >= short.nLevels)) {
    tileLabelFailed.add(failKey)
    return false
  }
  const ac = new AbortController()
  tileLabelAborts.set(kStr, ac)
  const rect = tileFetchRect(key.tx, key.ty, lvl)
  try {
    const url = slabUrl({
      projectUid, imageUid, valueName: valueName.value, t: key.t, c: 0, z: key.z, level: key.level,
      enc: settings.viewerCompress ? 'zstd' : 'identity', labels: vn,
      x: rect.x, xTo: rect.xTo, y: rect.y, yTo: rect.yTo,
      ...maskStoreQuery(ms.store, ms.storeId, ms.liveSince), labelFiles: maskFilesOf(vn),
      rev: maskRev.value || undefined,
    })
    // quiet: every failure is logged here
    let res: Response
    try { res = await apiFetch(url, { signal: ac.signal, quiet: true }) }
    catch (e) {
      if (!(e instanceof ApiError) || e.status === 0) throw e
      tileLabelFailed.add(failKey)
      // 409 is "no mask to draw here" (a live store promoted mid-fetch, a short pyramid) — not an error.
      if (e.status !== 409) vlog('error', `Mask "${vn}" tile ${kStr} could not be loaded (${e.status})`)
      return false
    }
    const ids = widenLabelSlab(await res.arrayBuffer(), labelBpv(res.headers.get('X-Slab-Bpv')))
    // The source may have moved on during the fetch (a newer preview); tagging these bytes with the
    // new source would show the old mask as current.
    if (tileMaskSource.value !== source) return false
    const ok = await tr.uploadLabel(key, ids, source)
    if (!ok && tr.hasTile(key)) tileLabelFailed.add(failKey)
    return ok
  } catch (e) {
    if (e instanceof DOMException && e.name === 'AbortError') return false
    tileLabelFailed.add(failKey)
    vlog('error', `Mask "${vn}" tile ${kStr}: ${e instanceof Error ? e.message : String(e)}`)
    return false
  } finally {
    tileLabelAborts.delete(kStr)
  }
}

/** Resident tiles of the current viewport and of playback's read-ahead whose mask layer is not the
 *  mask on screen — the read-ahead too, or a mask ticked on mid-movie never reaches the frames playback
 *  waits on (`tileFrameReady`). */
function tilesNeedingLabels(): TileKey[] {
  const tr = tileRenderer.value
  if (!tr || !tileMaskSource.value) return []
  return [...viewportTileKeys(), ...tilePrefetchKeys()].filter(key =>
    tr.needsLabel(key) && !tileLabelFailed.has(`${tileMaskSource.value}@${tileKeyStr(key)}`))
}

/** Per-tile cache readout for Debug + the mini tile map (the spatial analog of the timecourse strip).
 *  `tileResidents` is a snapshot of the atlas entries — the mini map filters it by `t + slabLevel` at
 *  paint time. `tileLoadingKeys` is a snapshot of the in-flight abort map, used the same way.
 *  Snapshotting rather than sharing the live structures so Vue reactivity fires on set. */
const tileResidentCount = ref(0)
const tileSlotCap = ref(0)
const tileInflight = ref(0)
const tileResidents = shallowRef<{ t: number; z: number; level: number; tx: number; ty: number }[]>([])
const tileLoadingKeys = shallowRef<Set<string>>(new Set())
function syncTileCacheState() {
  const tr = tileRenderer.value
  const res = tr?.residentTiles() ?? []
  tileResidentCount.value = res.length
  tileSlotCap.value = tr?.slotCapacity() ?? 0
  tileInflight.value = tileAborts.size
  tileResidents.value = res.map(e => ({ t: e.t, z: e.z, level: e.level, tx: e.tx, ty: e.ty }))
  tileLoadingKeys.value = new Set(tileAborts.keys())
}

/** Brick residency grid — one nBx × nBy panel per Z slice at the CURRENT level + `boundT` (via
 *  `shownT.value` which tracks the frame actually painted). Null when brick mode is off, the meta
 *  hasn't loaded, the atlas hasn't ticked at least once, or the tile renderer has taken over the
 *  canvas. Template checks with `v-if`.
 *
 *  Active-renderer gate: the brick renderer runs whenever `bricksEnabled` is true AND the tile
 *  renderer isn't active (`useTiles`). That INCLUDES 2D plane mode on movies too big for the flat
 *  cache (Dml3RG, 29.5 GB total: bricks in 2D too). In whole-slide 2D the tile renderer takes
 *  over instead — `syncCacheState` then never touches the brick residency snapshot, so the map
 *  would freeze on the last 3D state (f8gzA2: "brick map stays and doesn't
 *  change after 3D→2D").
 *
 *  Grid dims are computed here from meta + `brickSizeVox` + `2^level` rather than plumbed back
 *  from the renderer, so a level swap doesn't need a second round trip. */
const brickMapGrid = computed(() => {
  const m = meta.value
  const lvl = brickCurrentLevel.value
  if (!bricksEnabled.value || useTiles.value || !m || lvl === undefined) return null
  const [bx, by, bz] = brickSizeVox.value
  const scale = Math.pow(2, lvl)
  // A single plane fetches one z-brick per t (brickZ collapses to 1 in the renderer); 3D and the
  // ±n window span the held depth.
  const zd = zHeldDepth.value
  const nBx = Math.max(1, Math.ceil(m.nX / (bx * scale)))
  const nBy = Math.max(1, Math.ceil(m.nY / (by * scale)))
  const nBz = Math.max(1, Math.ceil(zd / (bz * scale)))
  return { nBx, nBy, nBz, level: lvl }
})

/** Cap on the mini-map's DISPLAY grid dimension per axis. At L0 on SispLk-shape (62×57) or
 *  f8gzA2-shape (159×132), an unaggregated map is thousands of ~1px cells — unreadable
 *  ("way too fine grained ... a bit more coarser when there are a ton of
 *  brick to load"). Above this, cells aggregate `bucket × bucket` real bricks into one visual
 *  cell. `resident` if any inside are resident, `loading` if any loading and none resident,
 *  `absent` if all absent — biases toward "loading progress visible", same convention as the
 *  tile map. */
const BRICKMAP_MAX_CELLS_PER_AXIS = 8

/** Per-Z-slice residency cells at the current level + target `t`. One entry per slice; each
 *  entry is a row-major grid, aggregated to `BRICKMAP_MAX_CELLS_PER_AXIS` per axis when the
 *  underlying brick grid exceeds it. Also carries the display dims so the template's CSS grid
 *  matches. */
const brickMapSlices = computed(() => {
  const g = brickMapGrid.value
  if (!g) return { displayNBx: 0, displayNBy: 0, gridCols: 1,
    slices: [] as { z: number; cells: { key: string; state: 'absent' | 'loading' | 'resident' }[] }[] }
  // Filter by the TARGET t (`t.value`), same convention the tile map uses. The map is a
  // loading-progress indicator: what the user wants to see is bricks fetching toward the t
  // they just scrubbed to, not what the shader is still drawing. Filtering by `displayT`
  // (the timepoint the shader currently paints) made progress invisible during scrub-past-cold
  // — `displayT` stays on the OLD t until enough of the NEW t lands, so the map read "all
  // resident" while fetches were firing for boundT ("the map only shows
  // loading progress on initial image load and never after").
  const tp = t.value
  const residentAtHere = new Set<string>()
  for (const e of brickResidents.value) {
    if (e.t === tp && e.level === g.level) residentAtHere.add(`${e.bx},${e.by},${e.bz}`)
  }
  const loadingAtHere = new Set<string>()
  for (const e of brickInflight.value) {
    if (e.t === tp && e.level === g.level) loadingAtHere.add(`${e.bx},${e.by},${e.bz}`)
  }
  // Aggregation: each display cell covers `bucketX × bucketY` real bricks. `ceil` so no brick
  // is uncounted. When the grid already fits, bucket is 1 and this is a straight passthrough.
  const bucketX = Math.max(1, Math.ceil(g.nBx / BRICKMAP_MAX_CELLS_PER_AXIS))
  const bucketY = Math.max(1, Math.ceil(g.nBy / BRICKMAP_MAX_CELLS_PER_AXIS))
  const displayNBx = Math.max(1, Math.ceil(g.nBx / bucketX))
  const displayNBy = Math.max(1, Math.ceil(g.nBy / bucketY))
  const slices: { z: number; cells: { key: string; state: 'absent' | 'loading' | 'resident' }[] }[] = []
  for (let bz = 0; bz < g.nBz; bz++) {
    const cells: { key: string; state: 'absent' | 'loading' | 'resident' }[] = []
    for (let dy = 0; dy < displayNBy; dy++) {
      for (let dx = 0; dx < displayNBx; dx++) {
        let anyResident = false, anyLoading = false
        const byLo = dy * bucketY, byHi = Math.min(g.nBy, byLo + bucketY)
        const bxLo = dx * bucketX, bxHi = Math.min(g.nBx, bxLo + bucketX)
        for (let by = byLo; by < byHi && !anyResident; by++) {
          for (let bx = bxLo; bx < bxHi; bx++) {
            const k = `${bx},${by},${bz}`
            if (residentAtHere.has(k)) { anyResident = true; break }
            if (loadingAtHere.has(k)) anyLoading = true
          }
        }
        const state: 'absent' | 'loading' | 'resident' = anyResident ? 'resident'
          : anyLoading ? 'loading' : 'absent'
        cells.push({ key: `${dx},${dy},${bz}`, state })
      }
    }
    slices.push({ z: bz, cells })
  }
  // Wrap the per-Z slices into a roughly square grid so the whole map keeps a similar
  // FOOTPRINT regardless of nBz — the point of gridding out (: "i thought
  // we gridded them out for cases with multiple maps"). `ceil(sqrt)` gives 1×1 at nBz=1,
  // 2×2 at 4, 3×3 at 9, 4×4 at 16; non-perfect-squares (nBz=6 → 3×2) are close to square.
  const gridCols = Math.max(1, Math.ceil(Math.sqrt(slices.length)))
  return { displayNBx, displayNBy, gridCols, slices }
})

/** Grid dims of the current level — drives the mini tile map's aspect + cell count. Null when tile
 *  mode is off or the meta hasn't loaded yet, which the template checks with `v-if`. */
const tileMapGrid = computed(() => {
  const m = meta.value
  if (!m || !useTiles.value) return null
  const lvl = levelMeta(m, slabLevel.value)
  if (!lvl) return null
  const { nTx, nTy } = tileGridDims(lvl)
  if (nTx <= 0 || nTy <= 0) return null
  return { nTx, nTy, level: slabLevel.value }
})

/** Per-cell state at the current level + timepoint — one entry per tile in row-major order. Filters
 *  the resident and loading snapshots by `t + level` inline (cheaper than computing a Set of
 *  strings per cell). */
const tileMapCellsView = computed(() => {
  const g = tileMapGrid.value
  if (!g) return []
  const tp = t.value, zp = zPlane.value, lv = g.level
  const residentAtHere = new Set<string>()
  for (const e of tileResidents.value) {
    if (e.t === tp && e.z === zp && e.level === lv) residentAtHere.add(`${e.tx},${e.ty}`)
  }
  const loading = tileLoadingKeys.value
  const cells: { key: string; state: 'absent' | 'loading' | 'resident' }[] = []
  for (let ty = 0; ty < g.nTy; ty++) {
    for (let tx = 0; tx < g.nTx; tx++) {
      const kL = tileKeyStr({ t: tp, z: zp, level: lv, tx, ty })
      const state = loading.has(kL) ? 'loading'
        : residentAtHere.has(`${tx},${ty}`) ? 'resident' : 'absent'
      cells.push({ key: `${tx},${ty}`, state })
    }
  }
  return cells
})

/**
 * Fill the atlas around the current viewport — visible + halo, ALL IN PARALLEL. The browser's per-
 * origin concurrency cap (typically 6) throttles the HTTP fanout naturally, and tiles arriving in
 * different orders is not a correctness issue — the atlas caches by key. Serialising was a mistake
 * for the whole-slide case: 12 halo tiles × ~200 ms is ~2.4 s instead of ~500 ms, and this was
 * reported ("takes ages to load. this should take a few seconds"). A stale pump's fetches are
 * aborted by `scheduleTilePump` via `tileAborts` — the abort has to happen at the mid-flight fetch,
 * not at a serial checkpoint, and this shape makes that its ONLY point of cancellation.
 */
const tilePump = debouncedLatest<null>(async (_, isCurrent) => {
  const tr = tileRenderer.value
  if (!tr) return
  const want = missingTiles()
  // Masks for tiles already resident (a mask switched on, or a preview re-run) — fetched alongside.
  const labelWant = tilesNeedingLabels()
  const labelJobs = labelWant.map(async key => {
    if (isCurrent() && await fetchTileLabel(key)) frame.redraw()
  })
  const fetchOne = async (key: TileKey) => {
    if (!isCurrent()) return
    if (tileComplete(tr, key)) { tr.touchTile(key); return }
    const ok = await fetchTile(key)
    if (!ok) return
    // Its mask follows the image — drawn without one until it lands, never with another tile's.
    if (tr.needsLabel(key)) void fetchTileLabel(key).then(got => { if (got) frame.redraw() })
    // NO `isCurrent()` guard here — the tile is in the atlas either way, and painting it against
    // the CURRENT viewport is always correct (drawTiles filters by residency). Previously the
    // `drawTiles → scheduleTilePump` rescheduler made the pump supersede itself: `isCurrent` went
    // false mid-run, so tiles that landed after did NOT flip `shownT` and did NOT call
    // `frame.redraw`. Result: the chip stayed on "Loading image…" while the atlas was full, and
    // the canvas was blank until the user panned. The gate came from the
    // timepoint pump where painting the wrong frame matters — here it never matters.
    // Flip on the first CURRENT-t tile to land — a stale-t fetch racing in after the user scrubbed
    // must not clear the loading chip. `t.value` at fetch time was baked into `key.t`; if they still
    // agree, the tile is fresh for what the user is looking at (Phase F, decision 6).
    if (key.t === t.value && shownT.value !== key.t) shownT.value = key.t
    frame.redraw()
  }
  await Promise.allSettled([...labelJobs, ...want.map(fetchOne)])
  // Then playback's read-ahead, a frame at a time in playing order, so the next frame lands first and
  // the current frame's tiles never queue behind later ones (`tilePrefetchKeys`).
  const ahead = tilePrefetchKeys()
  for (const u of [...new Set(ahead.map(k => k.t))]) {
    if (!isCurrent()) return
    await Promise.allSettled(ahead.filter(k => k.t === u).map(fetchOne))
  }
}, { wait: 0, onError: e => { error.value = e instanceof Error ? e.message : String(e) } })

/**
 * Cancel tile fetches the new viewport has no use for, then reschedule the pump. Same shape as
 * `schedulePump` — the abort has to happen HERE and not inside the walk, because the walk is
 * `await`-ing the fetch by the time it reaches its next checkpoint.
 */
function scheduleTilePump() {
  const keep = evictionKeepSet()
  for (const [k, ac] of [...tileAborts]) if (!keep.has(k)) ac.abort()
  for (const [k, ac] of [...tileLabelAborts]) if (!keep.has(k)) ac.abort()
  tilePump.schedule(null)
}

/** The tiles to draw for the (t, z) on screen, coarsest first — what `drawTiles` paints and what
 *  `readViewerFrame` renders offscreen, from one list so a saved frame matches the screen. */
function tileDrawList(tr: TileRenderer, m: ViewerMeta): TileDraw[] {
  // Coarsest-first so finer tiles overpaint the coarse ones as they arrive — the whole point of
  // keeping cross-level tiles resident across a zoom threshold. The tile shader is opaque, so
  // "under" here is literal draw order: the coarse layer only shows where finer tiles have not yet
  // landed, and vanishes seamlessly the moment they do.
  //
  // Filter to CURRENT-(t, z) entries: the atlas caches across timepoints (Phase F) AND across
  // planes (SispLk/35uedD, 2026-08-27) so the ranker can prefer near-(t,z) tiles on a scrub back,
  // but painting a stale-t or stale-z tile would show wrong content. Without the z filter, changing
  // z past a tile that had already been swapped once left two co-located instances at the same
  // level in the draw list, and the second z-swap became visually a no-op because the underlying
  // instanced draw order was undefined between them.
  const entries = tr.residentTiles().filter(e => e.t === t.value && e.z === zPlane.value).slice()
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

/**
 * Draw whatever tiles are resident, at the current camera. Never blanks — a level swap keeps the old
 * level's tiles resident while the new level's tiles stream in, so the frame is progressive rather
 * than empty-then-fresh. (The current MVP flushes the atlas on level swap, so this is aspirational
 * until Phase D — but the draw call already accepts a mixed-level list.)
 */
function drawTiles() {
  const tr = tileRenderer.value, m = meta.value
  if (!tr || !m) return
  const resized = tr.resize()
  seen.value = visibleExtentUm(cam.value.dist, canvasAspect())
  tr.setCamera(cam.value.panX, cam.value.panY, cam.value.dist, cam.value.roll ?? 0)
  // The mask on screen and its style — the same settings the volume path's frame closure applies.
  tr.setLabelSource(tileMaskSource.value)
  tr.setLabelStyle(tileMaskSource.value ? spec.labelOpacity : 0, spec.labelContour)
  tr.setLabelTable(maskTable.value)
  applyPickSet(tr)   // the same pick outline as the volume view
  // A canvas resize changes what fits in the viewport — new edge tiles come into view without any
  // pointer input. Same trigger for both dimensions of size change.
  if (resized) scheduleTilePump()
  // Anything still missing → schedule the pump. Covers the initial-mount race where the first
  // `reallocate` fired the pump before the canvas had CSS layout (viewport was null, so nothing
  // was fetched) — after which the atlas stayed empty until the user moved the mouse. Debounced
  // through `tilePump`, so a redraw per pointer notch does not spam.
  if (missingTiles().length > 0 || tilesNeedingLabels().length > 0) scheduleTilePump()
  const tp = t.value
  const zp = zPlane.value
  // Overlays for the (t, z) on screen — the one plane the tile view shows.
  setOverlayWindow(tr, points, segments, tp, [zp, zp], overlayStyle.value, 'plane')
  const draws = tileDrawList(tr, m)
  tr.draw(draws)
  // The still overlay's `shownT >= 0` gate flips on when the first tile lands (`tilePump` handler).
  if (announce.value && shownT.value >= 0) {
    announce.value = false
    vlog('info',
         `Viewer drawing ${m.nX}×${m.nY} plane (tile mode)`,
         `${draws.length} tile(s) resident of ${tileSlotCap.value} slots · ` +
         `L${slabLevel.value} · pan ${cam.value.panX.toFixed(0)},${cam.value.panY.toFixed(0)} · ` +
         `dist ${cam.value.dist.toFixed(0)} µm`)
  }
  if (shownT.value >= 0) clearViewerAttempt()
}

// ── Playback ─────────────────────────────────────────────────────────────────────
// The loop lives in composables/useVwPlayback.ts; the window keeps the state it reads.
const { stopPlay, togglePlay } = useVwPlayback({
  playing, waitingFor, t,
  nT: () => nT.value,
  useTiles: () => useTiles.value,
  bricksEnabled: () => bricksEnabled.value,
  renderer: () => renderer.value,
  loop: () => settings.viewerLoop,
  fps: () => settings.viewerFps,
  gotoT, schedulePump, frameComplete,
  tileFrameReady, scheduleTilePump,
  redraw: () => frame.redraw(),
  playbackHint,
})

// ── Pointer ──────────────────────────────────────────────────────────────────────
/**
 * Drag ROTATES in 3D and PANS in 2D, and shift always pans.
 *
 * Rotation in the plane view is not a lesser feature, it is a wrong one: the 2D view is one z plane
 * seen face-on under an orthographic projection, and tilting it shows that plane edge-on — a black
 * frame, from a control that looks like it should work. So the plane view spends its drag on the thing
 * it does have, which is where in the image you are looking. Without a pan there was no way to move
 * around at all once zoomed in.
 */
const pans = (e: PointerEvent | MouseEvent) => mode.value === 'plane' || e.shiftKey
// `dragFrom` is the pointer's LAST position (updated per move so `onMove` computes per-event delta).
// `dragStart` is where the gesture began — untouched by move, used by `onUp` to decide click vs drag.
// The two are separate because collapsing them would need `onMove` to re-derive the total from a
// running sum, and a pan that started with a tap would then never register as a click.
let dragFrom:  { x: number; y: number } | null = null
let dragStart: { x: number; y: number } | null = null
/** Pointer-travel threshold below which a mouseup is a CLICK (px, cursor space). Tuned to match
 *  the OS's own drag-vs-click deadband — cursors jitter a pixel or two on click. */
const CLICK_MAX_TRAVEL_PX = 4
/** Visible rectangle overlay while a select-mode drag is in flight, in CANVAS pixel space.
 *  Null while nothing is being drawn; set on the first move that crosses the click deadband. */
const dragRect = ref<{ x: number; y: number; w: number; h: number } | null>(null)
function onDown(e: PointerEvent) {
  if (boxDrawDown(e)) return
  if (rulerDown(e)) return
  hoverAt.value = null   // the readout steps aside while a drag is in flight
  dragFrom  = { x: e.clientX, y: e.clientY }
  dragStart = { x: e.clientX, y: e.clientY }
  ;(e.target as HTMLElement).setPointerCapture?.(e.pointerId)
}
function onMove(e: PointerEvent) {
  trackLens(e)   // the lens follows the pointer through a pan too — the image slides under it
  if (boxDrawMove(e)) return
  if (rulerMove(e)) return
  if (!dragFrom) trackHover(e)
  if (!dragFrom || !canvas.value) return
  const dx = e.clientX - dragFrom.x, dy = e.clientY - dragFrom.y
  dragFrom = { x: e.clientX, y: e.clientY }
  // Select-mode + plain drag = RECTANGLE selection. Shift+drag stays a pan (the escape hatch when
  // you need to reposition while a selection tool is active). Anything else = the old pan / rotate
  // path. Two separate gestures on the same button, disambiguated by the mode and the modifier.
  if (selectModeActive.value && mode.value === 'plane' && !e.shiftKey && dragStart && canvas.value) {
    const rect = canvas.value.getBoundingClientRect()
    const x0 = dragStart.x - rect.left, y0 = dragStart.y - rect.top
    const x1 = e.clientX   - rect.left, y1 = e.clientY   - rect.top
    dragRect.value = { x: Math.min(x0, x1), y: Math.min(y0, y1),
                       w: Math.abs(x1 - x0), h: Math.abs(y1 - y0) }
    return
  }
  cam.value = pans(e)
    ? panDrag(cam.value, dx, dy, canvas.value.clientHeight)
    : orbitDrag(cam.value, dx, dy, canvas.value.clientWidth)
  frame.redraw()
  // Pan in tile mode changes what tiles the viewport needs — schedule the fetch. The frame just
  // painted uses whatever is already resident (which is why the pan feels instant); missing tiles
  // stream in behind it. `scheduleTilePump` cancels fetches the new viewport does not want first.
  if (useTiles.value) scheduleTilePump()
}
function onUp(e: PointerEvent) {
  if (boxDrawUp(e)) return
  if (rulerUp()) return
  // A click is a mouseup that did not travel — the pick fires here rather than on `onDown` so a
  // pan gesture that started with the same button is not misread as a pick. `dragStart` was
  // captured on `onDown` in canvas space; a small travel (see `CLICK_MAX_TRAVEL_PX`) IS a click.
  const start = dragStart
  dragFrom = null; dragStart = null
  if (!start) return
  const dx = e.clientX - start.x, dy = e.clientY - start.y
  const travelled = Math.hypot(dx, dy)
  // Two release paths in SELECT mode: a small-travel release is a CLICK → single-cell pick,
  // anything larger with a live `dragRect` is a RECTANGLE release → all labels in the rect.
  // Both route to the same endpoint (single-cell as a rect degenerates to one voxel); keeping
  // them separate here means a jittery click cannot accidentally become an empty rect fetch.
  const rect = dragRect.value
  dragRect.value = null
  // the lens's click: pin it to the tissue, or unpin it (select mode keeps the click for picking)
  if (lensOn.value && !selectModeActive.value && travelled <= CLICK_MAX_TRAVEL_PX) { toggleLensPin(e); return }
  if (mode.value !== 'plane' || !selectModeActive.value) return
  const pickMode: 'replace' | 'add' | 'toggle' =
    e.altKey ? 'toggle' : e.shiftKey ? 'add' : 'replace'
  if (travelled <= CLICK_MAX_TRAVEL_PX) {
    void pickCellAt(e, pickMode)
  } else if (rect && rect.w >= 4 && rect.h >= 4) {
    void pickRectAt(rect, pickMode)
  }
}

/** A pick on a mask with no level at this zoom (409) — the cell can't be read where it's drawn. */
const MASK_ZOOM_IN = 'This mask has no level at this zoom — zoom in to pick cells'
/** A pick on a mask segmented on another image version (drift correct / crop): the viewer hides it,
 *  and a click would read this version's coords on the old mask — a shifted or edge-clamped cell. */
const MASK_OTHER_VERSION = 'This mask was segmented on another image version — re-segment to pick cells'

/** The ticked mask is a durable store from another image version (same test the renderers skip on). */
function pickMaskMismatched(m: ViewerMeta, vn: string): boolean {
  return !!vn && !maskStoreOf(vn).store && !!m.labelDims && labelDimsMismatch(m, vn)
}

/** Log a refused pick: 409 = no mask level at this zoom; 422 = the server's reason (no cell table,
 *  another image version); anything else by status. */
function warnPickRefused(e: ApiError, what: string) {
  if (e.status === 409) { vlog('warn', MASK_ZOOM_IN); return }
  const msg = e.status === 422 ? (e.body as { error?: string } | null)?.error : undefined
  vlog('warn', msg ?? `${what} failed: ${e.status}`)
}

/**
 * Send a pick request to the server for the pixel under the pointer. The gating store's `pop tree`
 * broadcast lights up the transient pop on the plots — this window never touches the gating store
 * directly. See docs/todo/VIEWER_CONTROLS_SPLIT_PLAN.md → P8.
 */
async function pickCellAt(e: PointerEvent, pickMode: 'replace' | 'add' | 'toggle' = 'replace') {
  const c = canvas.value, m = meta.value
  if (!c || !m) return
  // A preview or live mask on screen has no cell table to pick from, and picking under the ticked
  // store would outline whichever preview cell happens to share the id. Nothing to pick until it's gone.
  if (previewVn.value || liveVn.value) return
  if (pickMaskMismatched(m, labelName.value)) { vlog('warn', MASK_OTHER_VERSION); return }
  const rect = c.getBoundingClientRect()
  const cx = e.clientX - rect.left
  const cy = e.clientY - rect.top
  const lvl = slabLevel.value
  const p = screenToImagePx(cx, cy, c.clientWidth, c.clientHeight, cam.value, m,
                            renderNX.value, renderNY.value)
  if (!p.in) return   // black margin around a zoomed-out image — nothing to pick
  const gc = gatingCurrent.value
  // `valueName` follows the pop manager's active segmentation — pick and plot must read the same
  // label store, else two different label number spaces yield unrelated cells on the plot.
  // `level` matches the display's LOD so nearest-neighbour label downsampling doesn't pick a
  // neighbour of the visible cell.
  // Pick against the vn the user has VISIBLE on the viewer (`labelName.value`) — falling back to
  // the pop manager's vn, then the server default. Otherwise a picked cell's id lands under vn A
  // (pop manager) while any downstream reader (correction cockpit, plots) that queries under vn B
  // (the visible segmentation) sees stale-or-empty membership and highlights the wrong cells. See
  // COCKPIT_INTERACTIVITY_PLAN.md — "what has the pop manager to do with segmentation" muddle.
  const body = {
    projectUid, imageUid,
    valueName: labelName.value || gc.valueName || undefined,
    popType:   gc.popType   || 'flow',
    t: Math.max(0, Math.round(t.value)),
    z: Math.max(0, Math.min(m.nZ - 1, Math.round(zPlane.value))),
    x: p.x, y: p.y,
    level: lvl,
    mode: pickMode,
    // the dims this version is drawn at — the server refuses a mask from another version
    imageNX: m.nX, imageNY: m.nY,
  }
  try {
    // quiet: every refusal is logged here
    const res = await apiFetch('/api/viewer/pick-cell', { json: body, quiet: true })
    // `/Pick selection` membership changed on the server — wake same-window (Pinia ref) and
    // cross-window (localStorage) subscribers. The correction cockpit watches this to re-fetch
    // membership; without it the cockpit only refreshed on mode/vn change, so a pick never
    // updated the panel until you switched modes.
    viewerStore.bumpPickSelectionTick()
    const j = await res.json() as { label?: number; nSelected?: number }
    if (!j.label) vlog('info', 'Pick: background (no cell)')
  } catch (err) {
    if (err instanceof ApiError && err.status > 0) { warnPickRefused(err, 'Pick'); return }
    vlog('warn', 'Pick error: ' + (err instanceof Error ? err.message : String(err)))
  }
}

/**
 * Rectangle-drag pick: POST /api/viewer/pick-rect with the image-pixel rect the user drew.
 * `rect` is in CANVAS pixel space (from `onMove`); converted to image px through the same
 * `screenToImagePx` the click path uses so a rect and a click on the same cell agree. The server
 * reads the mask over the rect at the current (t, z) and extracts unique labels.
 */
async function pickRectAt(rect: { x: number; y: number; w: number; h: number },
                          pickMode: 'replace' | 'add' | 'toggle' = 'replace') {
  const c = canvas.value, m = meta.value
  if (!c || !m) return
  if (previewVn.value || liveVn.value) return   // same as `pickCellAt`
  if (pickMaskMismatched(m, labelName.value)) { vlog('warn', MASK_OTHER_VERSION); return }
  const lvl = slabLevel.value
  const nx = renderNX.value, ny = renderNY.value
  const p1 = screenToImagePx(rect.x,          rect.y,          c.clientWidth, c.clientHeight, cam.value, m, nx, ny)
  const p2 = screenToImagePx(rect.x + rect.w, rect.y + rect.h, c.clientWidth, c.clientHeight, cam.value, m, nx, ny)
  // Clamp inside the image and normalise order — a rect drawn from lower-right to upper-left
  // arrives with p2 < p1, and the server expects the low/high pair. Bail on an empty rect after
  // clamping (a drag entirely on the black margin around a zoomed-out image).
  const cl = (v: number, hi: number) => Math.max(0, Math.min(hi - 1, v))
  const x1 = Math.min(cl(p1.x, nx), cl(p2.x, nx))
  const x2 = Math.max(cl(p1.x, nx), cl(p2.x, nx))
  const y1 = Math.min(cl(p1.y, ny), cl(p2.y, ny))
  const y2 = Math.max(cl(p1.y, ny), cl(p2.y, ny))
  if (x1 === x2 && y1 === y2) return
  const gc = gatingCurrent.value
  const zc = Math.max(0, Math.min(m.nZ - 1, Math.round(zPlane.value)))
  // Z scope for the rect: the gating store publishes `cc.pickZScope = {mode, window}`; 'slice'
  // adds `zLo`/`zHi` to the POST so the reader spans that inclusive range instead of just `z`.
  // 'stack' or an absent bag falls through to the single-plane read. Read on demand — the scope
  // rarely changes during a single drag, and a per-frame subscription for a value we only need at
  // release is churn we don't need. See `CellSelectionTools.vue`.
  let zLo: number | undefined
  let zHi: number | undefined
  if (typeof localStorage !== 'undefined') {
    try {
      const s = JSON.parse(profileStorage.getItem('cc.pickZScope') ?? '{}') as
                { mode?: string; window?: number }
      if (s.mode === 'slice') {
        const w = Math.max(0, Math.floor(Number(s.window) || 0))
        zLo = Math.max(0, zc - w)
        zHi = Math.min(m.nZ - 1, zc + w)
      }
    } catch { /* garbage bag → single-plane read */ }
  }
  // Same vn discipline as `pickCellAt` — pick under the VISIBLE segmentation, not the pop
  // manager's. Otherwise pick-rect stores membership under one vn and every downstream reader
  // that queries under the visible vn sees stale (or empty) data.
  const body = {
    projectUid, imageUid,
    valueName: labelName.value || gc.valueName || undefined,
    popType:   gc.popType   || 'flow',
    t: Math.max(0, Math.round(t.value)),
    z: zc,
    x1, y1, x2, y2,
    level: lvl,
    mode: pickMode,
    imageNX: m.nX, imageNY: m.nY,   // see `pickCellAt`
    ...(zLo !== undefined && zHi !== undefined ? { zLo, zHi } : {}),
  }
  try {
    // quiet: every refusal is logged here
    const res = await apiFetch('/api/viewer/pick-rect', { json: body, quiet: true })
    viewerStore.bumpPickSelectionTick()  // see the note on the pick-cell twin
    const j = await res.json() as { nLabels?: number; nSelected?: number }
    vlog('info', `Rect picked ${j.nLabels ?? 0} cells (${j.nSelected ?? 0} in selection)`)
  } catch (err) {
    if (err instanceof ApiError && err.status > 0) { warnPickRefused(err, 'Rect pick'); return }
    vlog('warn', 'Rect pick error: ' + (err instanceof Error ? err.message : String(err)))
  }
}

/**
 * Wheel zooms; SHIFT+wheel steps the z plane in the 2D view.
 *
 * Stepping z is the one control the plane view has that the wheel was not already spending, and it is
 * the natural pair to shift+drag panning. Not in the 3D view: there the wheel's job is the dolly and
 * the depth RANGE is a two-ended thing a single wheel cannot express.
 *
 * The plane change is scheduled, not applied per notch. Changing z drops every cached texture and
 * refetches, so firing per notch would queue a fetch the user has already scrolled past. The number
 * moves immediately (the readout must track the pointer) and the refetch collapses to the last
 * position through `debouncedLatest`, the canonical scheduler for exactly this.
 *
 * The z SLIDER shares this pump, on `@input`. It used to commit on `@change` — one refetch, on
 * release — which is not how a z slider reads: you drag it to find a plane, so the planes have to go
 * past. The wait that makes stepping a wheel feel live is the same wait that makes dragging feel
 * live, and the scheduler already guarantees the run that lands is the position the pointer stopped
 * at, so a drag costs one refetch too. The time slider is deliberately NOT on this path: `gotoT`
 * paints from a cache and is cheap enough to run per pointer move.
 */
// `maxWait` is the "planes go past while I scrub" cadence: a plain trailing debounce (what this
// was) resets its timer on every `@input` event, so a continuous drag never fires until the pointer
// stops — the release-only symptom observed 2026-08-31. `maxWait: 220` fires at most once per
// ~220 ms during a sustained drag with the latest z, which is long enough that the average slab
// fetch (~50-150 ms) has a chance to complete before the next `setZPlane` aborts inflight, and
// short enough that the user sees planes moving past rather than a step-then-freeze. Canonical
// primitive — do not hand-roll a scrub throttle. See `utils/debouncedLatest.ts` and docs/UI.md →
// *Continuous controls*.
const zPump = debouncedLatest<number>(async () => {
  // Fast plane switch — both renderers implement setZPlane, so skip the full reallocate
  // (which destroys textures / atlas — a 200 ms-2 s main-thread freeze, and with the ±n window
  // on, a fresh multi-GB brick atlas per step that out-ran Dawn's deferred free into
  // VK_ERROR_OUT_OF_DEVICE_MEMORY). The renderer HOLDS `zHeld`, which keeps one depth as the window
  // moves — stack ends included — so a move is at most a re-point (`setZPlane`) plus the shown
  // sub-range (`setShownPlanes`); near an end, where the held block stops moving, it is the shown
  // range alone, with nothing to refetch. Abort any in-flight slab fetches before a re-point: their
  // URLs carry the OLD planes and would land in a slot stamped with the NEW planeVersion, leaving
  // wrong bytes on a "fresh" slot.
  // The planes are `zHeld`/`zLoaded`, which already read the latest `zPlane` — not the scheduled arg.
  const r = renderer.value
  if (canMovePlanesInPlace(!!r?.setZPlane, useTiles.value, zHeldDepth.value, allocatedZDepth)) {
    const [lo, hi] = zLoaded.value
    if (zHeld.value[0] === allocatedZLo) {
      r!.setShownPlanes?.(lo, hi)
      frame.redraw()
      return
    }
    for (const ac of aborts.values()) ac.abort()
    aborts.clear()
    inflight.clear()
    pump.cancel()
    allocatedZLo = zHeld.value[0]
    r!.setZPlane!(allocatedZLo)
    r!.setShownPlanes?.(lo, hi)
    gotoT(t.value)
    return
  }
  await reallocate()
}, { wait: 120, maxWait: 220 })
/** Move to a plane: the readout follows the pointer, the refetch follows the pump. */
function stepZ(next: number) {
  if (next === zPlane.value) return
  zPlane.value = next
  zPump.schedule(next)
}
/** The ±n window can't run on the 2D tile path (see `zWindowActive`). */
const zWindowBlocked = computed(() => mode.value === 'plane' && needsTiling.value)
/** ±half the stack from the middle already covers all of it. */
const zWindowMax = computed(() => Math.max(1, Math.floor((meta.value?.nZ ?? 1) / 2)))
/**
 * Apply a window change and reallocate ONCE. The window's width feeds `bricksEnabled`, whose own
 * watcher reallocates when it flips — a second reallocate on top would rebuild the atlas the first
 * just allocated (the OOM shape documented at `loadVersion`). So reallocate here only when it did not.
 */
function commitZWindow(apply: () => void) {
  const before = bricksEnabled.value
  apply()
  zWindowHalf.value = Math.max(1, Math.min(zWindowMax.value, zWindowHalf.value))
  zWindowDraft.value = zWindowHalf.value
  if (bricksEnabled.value === before) void reallocate()
}
const setZWindow = (on: boolean) => commitZWindow(() => { zWindowOn.value = on })
/** 3D with no ± window: z is a depth range to project, not a plane. */
const zDepthMode = computed(() => mode.value === 'volume' && !zWindowActive.value)
/** The pill's z readout sized for its longest form (a range at the top of the stack), so it keeps one width. */
const zPillWidth = computed(() => {
  const n = Math.max((meta.value?.nZ ?? 1) - 1, 0)
  return readoutWidth(`z ${n}–${n} / ${n}`)
})
/** The bar's z readout sized for its longest form plus the 3D depth reset button, always — so it keeps
 *  one width when ± or 2D / 3D changes what it shows. */
const zRowWidth = computed(() => {
  const n = Math.max((meta.value?.nZ ?? 1) - 1, 0)
  return `calc(${readoutWidth(`${n}–${n} / ${n}`)} + 1.2rem)`
})
const zWindowPopOpen = ref(false)
const zWindowAnchor = ref<HTMLElement | null>(null)
/** The folded bar's hairline (`VwPlaybackBar` `line`): the cache and t on a timecourse, else where the
 *  shown planes sit in the stack. */
const pillLine = computed(() => {
  const m = meta.value
  if (!m) return null
  if (nT.value > 1) return { runs: cacheRuns(cells.value), at: [t.value / nT.value, (t.value + 1) / nT.value] as [number, number] }
  if (m.nZ <= 1) return null
  const [lo, hi] = zDepthMode.value ? zRange.value : zLoaded.value
  return { runs: [], at: [lo / m.nZ, (hi + 1) / m.nZ] as [number, number] }
})
function resetZRange() {
  zRange.value = [0, Math.max((meta.value?.nZ ?? 1) - 1, 0)]
  void reallocate()
}
/**
 * 2D pyramid LOD swap on zoom. A wheel gesture crossing a `floor(log2(zoom))` threshold changes the
 * `slabLevel` computed, and the watch pumps a reallocate at that new level. Debounced (150 ms) because
 * a single gesture emits an event per pixel of travel — the smallest wait that lets a fast wheel scroll
 * settle before we refetch. Same discipline as the z pump: value moves immediately (the readout tracks
 * the pointer), refetch collapses to the last position through `debouncedLatest`.
 *
 * `loadedLevel` gates against the initial mount: a first `reallocate(true)` sets `loadedLevel` to the
 * fit-appropriate level; only DRIFT from that level fires a second reallocate.
 */
const levelPump = debouncedLatest<number>(async () => {
  // `starting.value` guard: if `slabLevel` changed on `cam.value = fit` inside loadVersion and
  // the 150 ms debounce elapsed while loadVersion is still awaiting saved props / its own
  // reallocate, firing here would race the primary reallocate for the same atlas — same Vulkan
  // OOM shape as the show3D racer. loadVersion's reallocate reads `slabLevel.value` fresh and
  // sets `loadedLevel = slabLevel.value`, so a follow-up here would be a no-op anyway.
  if (starting.value) return
  // A mode switch reallocates on its own; if that already picked the level up, refetching here
  // would only drop the cache it just filled.
  if (slabLevel.value === loadedLevel.value) return
  await reallocate(false)
}, { wait: 150 })
watch(slabLevel, (newLvl) => {
  // Brick 3D takes the level as a floor (watch below), not a reallocation. Flat 3D reallocates
  // when its fit moves (cache size changed) — its fetches are sized by `renderNX`, so a level
  // the textures were not allocated for would fail every upload.
  if (!meta.value || starting.value || (mode.value !== 'plane' && bricksEnabled.value)) return
  if (newLvl !== loadedLevel.value) levelPump.schedule(newLvl)
})
/** Brick renderer: use the dropdown as a FLOOR (coarsest allowed), letting SSE pick finer as
 *  the user zooms in. Auto = coarsest possible = no effective restriction. Replaces 8b780fd's
 *  pin, which blocked adaptive LOD entirely and left SispLk stuck at L5 on deep zoom
 *  (screenshot 2026-08-29). Over-fetch on wide viewports (f8gzA2 fit distance) is now bounded
 *  by `MAX_INTERSECT_BRICKS` inside the scheduler. Fires whether or not the volume path is
 *  active — the setter is a no-op when the flat renderer is on and cheap when unchanged. */
watch(slabLevel, (newLvl) => {
  renderer.value?.setLevelFloor?.(newLvl)
}, { immediate: true })
function onWheel(e: WheelEvent) {
  e.preventDefault()
  const m = meta.value
  if (e.shiftKey && (mode.value === 'plane' || zWindowActive.value) && m && m.nZ > 1) {
    const step = e.deltaY > 0 ? 1 : -1
    stepZ(Math.max(0, Math.min(m.nZ - 1, zPlane.value + step)))
    return
  }
  // Alt+wheel over the lens's view sizes the lens (the Annotations slider's value, ±10% a notch)
  if (e.altKey && lensOn.value && lensRange.value) {
    settings.viewerLensRadiusUm = lensRadiusWheel(lensRadiusUmNow.value, e.deltaY < 0, lensRange.value)
    return
  }
  // 2D plane view is a bounded rectangle → wider zoom-in band so the user can reach 1:1 (and past)
  // and `pickTileLevel` gets down to L0. 3D volume band widened 0.15 → 0.05 (:
  // "can't zoom in enough for L0 to be used") — with the brick renderer honouring SSE per zoom
  // there's a genuine payoff for going deeper, whereas the pre-brick pin made a deep zoom just
  // slower for the same L5 pixels. Rotation can still lose the box off-screen; Reset view is one
  // click away.
  const band = ZOOM_BAND[mode.value]
  // Cursor-anchored zoom (ImageJ): 2D plane only. The 3D wheel is a dolly on the orbit and adding
  // a pan-shift under a rotated basis moves the volume sideways in a way the user did not ask for.
  let anchor: { ndcX: number; ndcY: number; aspect: number } | undefined
  const c = canvas.value
  if (c && mode.value === 'plane') {
    const rect = c.getBoundingClientRect()
    const w = Math.max(rect.width, 1), h = Math.max(rect.height, 1)
    anchor = {
      ndcX: (2 * (e.clientX - rect.left)) / w - 1,
      ndcY: 1 - (2 * (e.clientY - rect.top)) / h,
      aspect: w / h,
    }
  }
  cam.value = orbitZoom(cam.value, e.deltaY, fitDist.value, band, anchor)
  frame.redraw()
  // Zoom exposes/hides tiles (extent changes and level may swap). Level swap is handled by the
  // `slabLevel` watcher → `levelPump` → reallocate; the tile pump handles the same-level case where
  // a smaller field of view drops some tiles and a larger one gains new ones.
  if (useTiles.value) scheduleTilePump()
}

/** What the canvas responds to. One list, rendered in the popover AND nowhere else — a shortcut that
 *  only exists in someone's memory is a shortcut nobody uses. */
/** Per-mode table so the popover can be read as "in mode X, what does gesture Y do". The same
 *  gesture (Drag, Click) means different things depending on pan vs select mode AND 2D vs 3D, so a
 *  flat list of `keys → what` conflated four contexts. `—` = a no-op in that context. */
const SHORTCUTS: { keys: string; pan: string; select: string }[] = [
  { keys: 'Drag',          pan: '2D: pan · 3D: rotate',   select: 'Rectangle (2D)' },
  { keys: 'Shift + drag',  pan: 'Pan',                    select: 'Pan (escape hatch)' },
  { keys: 'Wheel',         pan: 'Zoom',                   select: 'Zoom' },
  { keys: 'Shift + wheel', pan: 'Step z (2D, or 3D z-window)', select: 'Step z (2D, or 3D z-window)' },
  { keys: 'Alt + wheel',   pan: 'Lens on: size the lens', select: 'Lens on: size the lens' },
  { keys: 'Click',         pan: 'Lens on: pin / unpin it', select: 'Pick cell (replace)' },
  { keys: 'Shift + click', pan: '—',                      select: 'Add cell to selection' },
  { keys: 'Alt + click',   pan: '—',                      select: 'Toggle cell in selection' },
  { keys: 'Space',         pan: 'Play / pause',           select: 'Play / pause' },
  { keys: '← / →',         pan: 'Prev / next frame',      select: 'Prev / next frame' },
  { keys: '↑ / ↓',         pan: 'Prev / next channel, or ROI with ROIs open', select: 'Prev / next channel, or ROI with ROIs open' },
  { keys: 'A / R / F / U', pan: 'ROIs open: accept / reject / flag / undo', select: 'ROIs open: accept / reject / flag / undo' },
  { keys: '1–9',           pan: 'ROIs open: set the label', select: 'ROIs open: set the label' },
  { keys: 'Esc',           pan: 'Clear the ruler',        select: 'Clear the ruler' },
  { keys: 'Mode icon',     pan: 'Switch to select',       select: 'Switch to pan' },
]
const keysOpen = ref(false)
const keysBtn = ref<HTMLElement | null>(null)
// Help ▾ opens the same popover; with the side panel folded its foot button is hidden (zero rect), so
// that path anchors under the header instead
const vwHeader = ref<{ $el: HTMLElement } | null>(null)
const keysAnchor = ref<HTMLElement | null>(null)
function openKeys(from: 'header' | 'foot') {
  keysAnchor.value = from === 'header' ? vwHeader.value?.$el ?? null : keysBtn.value
  keysOpen.value = from === 'header' ? true : !keysOpen.value
}

/**
 * ONE panel section open at a time.
 *
 * Not tidiness: with several open, expanding Overlays pushed the 2D/3D toggle off the top of the panel
 * — "once i expand overlays the 2d/3d toggles disappear". The sections that stay
 * put (View, Timepoint) are deliberately not in the accordion, because they are the ones you reach for
 * while looking at something else.
 *
 * The sections are one `CollapsibleSection accordion="cc.vw.section"` group; this script reads the
 * SAME state (`useSingleOpenSection` with that keyword) to wire the Debug readouts. '' is a real
 * state (everything collapsed), persisted like every other user-settable option.
 */
const { open: openSection } = useSingleOpenSection('cc.vw.section', 'channels')
// Re-wire the renderer's frame-timings callback when Debug opens/closes OR when the bench
// toggle flips, so the query-set resolve path is only paid when someone is looking at the
// readouts. The bench toggle also gates whether the arrays grow unbounded (save-blob) or roll.
watch([openSection, benchEnabled], () => wireFrameTimings(lastWiredRenderer))
/**
 * Scale bar + elapsed time, through the SAME component the captured stills and the animation timeline
 * use (`StillOverlay` / `elapsedLabel` / `niceScaleBar`) — a fourth implementation of a scale bar
 * is how three of them end up disagreeing.
 *
 * The extent passed is what the camera can SEE, not the image, so the bar shrinks as you zoom in. The
 * component's SVG letterboxes its viewBox exactly as an `object-fit: contain` image would, which is a
 * no-op here because the visible extent has the canvas's own aspect — the bar lands where it is drawn.
 */
const seen = ref<[number, number]>([0, 0])

/**
 * QuPath-style overview minimap in the top-right of the canvas.
 *
 * A schematic: the whole image as a bordered rect, the current viewport as an inner rect. No tissue
 * thumbnail yet — the whole-slide coarsest level for f8gzA2 is still ~1300×1000 × 24 ch × 2 B ≈ 60 MB,
 * which is a lot of bytes to fetch for a corner overlay. The rectangle alone answers "where in the
 * slide am I" and "where do I want to be next", which is the ask.
 *
 * Click or drag anywhere on the minimap → re-center the camera at that image point. Persists like
 * every other user-settable option; only rendered when there is a real slide to navigate (tile mode).
 */
const overviewShown = ref(profileStorage.getItem('cc.vw.overview') !== 'false')
watch(overviewShown, v => profileStorage.setItem('cc.vw.overview', String(v)))
/** 3D orientation gizmo — the volume-mode peer of the plane-mode overview. Same top-right slot,
 *  same persist-in-localStorage pattern; default ON because "which way is Z" is a real question
 *  the moment the volume rotates away from face-on. */
const gizmoShown = ref(profileStorage.getItem('cc.vw.gizmo') !== 'false')
watch(gizmoShown, v => profileStorage.setItem('cc.vw.gizmo', String(v)))
/** The Debug section, switched on from ⚙ (GUI_LAYOUT_PLAN V3) — a developer's panel, off by default. */
const debugShown = ref(profileStorage.getItem('cc.vw.debug') === 'true')
/** Where the floating boxes start: On the image (top left) and How it looks (top right) sit level,
 *  under the timestamp (left) or the overview / axes (right), whichever reaches lower. The widget's
 *  height is measured: the overview's follows the image aspect, the axes carry a readout row. */
const navEl = ref<HTMLElement | null>(null)
const navH = ref(0)
let navRo: ResizeObserver | null = null
watch(navEl, el => {
  navRo?.disconnect(); navRo = null; navH.value = 0
  if (!el) return
  navH.value = el.offsetHeight
  navRo = observeBoxChanges(el, () => { navH.value = el.offsetHeight })
})
onUnmounted(() => navRo?.disconnect())
const overlayClearTop = computed(() => Math.max(
  spec.timestamp && shownT.value >= 0 ? spec.timestampPx + 8 : 0,
  navH.value > 0 ? navH.value + 8 : 0))
const overlayTop = computed(() => `calc(0.75rem + ${overlayClearTop.value}px)`)
watch(debugShown, v => profileStorage.setItem('cc.vw.debug', String(v)))
/** Fit-relative zoom for the gizmo readout — 1.0 at Reset view, >1 zoomed in. `fitDist` is set on
 *  every allocate + refit, and Reset writes `cam.dist = fitDist`, so this reads a clean 1× at rest
 *  (no leftover breathing-room factor). */
const volumeZoom = computed(() => fitDist.value / Math.max(cam.value.dist, 1e-6))
/** Advanced viewer popover — open state + anchor. NOT persisted: a popover that's OPEN on
 *  reload is a distinct bug from a slider whose value should survive. Anchor is the trigger
 *  button so `TeleportPopover` positions from its rect. */
const advancedOpen = ref(false)
const advancedTrigger = ref<HTMLElement | null>(null)
/** Auto-contrast tuning popover — anchor + open state. Same pattern as `advancedOpen`; not
 *  persisted because a popover that reopens on reload is a distinct bug from a slider whose value
 *  should survive. */
/** Tile-cache map, drawn in the Debug section. Off by default: a renderer diagnostic, not something
 *  to look at while looking at the image (GUI_LAYOUT_PLAN → Narrow windows). */
const tilesMapShown = ref(profileStorage.getItem('cc.vw.tilemap') === 'true')
watch(tilesMapShown, v => profileStorage.setItem('cc.vw.tilemap', String(v)))
/** Brick-atlas residency map — the tile map's peer for the brick renderer, in the Debug section, off
 *  by default; the atlas is 3D, so the map draws one nBx × nBy grid per Z slice. */
const bricksMapShown = ref(profileStorage.getItem('cc.vw.brickmap') === 'true')
watch(bricksMapShown, v => profileStorage.setItem('cc.vw.brickmap', String(v)))
/** Snapshot of the brick atlas — refreshed on the same tick that syncs the time strip. Kept as a
 *  plain array + Set so cell painting is O(nBx × nBy × nBz) at the CURRENT boundT + level. */
const brickResidents = shallowRef<{ t: number; level: number; bx: number; by: number; bz: number }[]>([])
const brickInflight = shallowRef<{ t: number; level: number; bx: number; by: number; bz: number }[]>([])
/** Bench diagnostic: how many bricks at the CURRENT atlas level are resident vs still fetching.
 *  Filters by target `t` (matches the mini-map convention). Populated only when `bricksEnabled`. */
const brickResidentsAtLevel = computed(() => {
  const lv = brickCurrentLevel.value; const tp = t.value
  if (lv === undefined) return 0
  let n = 0
  for (const e of brickResidents.value) if (e.level === lv && e.t === tp) n++
  return n
})
const brickInflightAtLevel = computed(() => {
  const lv = brickCurrentLevel.value; const tp = t.value
  if (lv === undefined) return 0
  let n = 0
  for (const e of brickInflight.value) if (e.level === lv && e.t === tp) n++
  return n
})
const brickCurrentLevel = ref<number | undefined>(undefined)
/** Diagnostic mirror of `brickResidency().missing` — how many CORE viewport bricks the shader
 *  wants that aren't in the atlas. Feeds the bench chip so we can spot the "stalled" case
 *  (missing > 0 AND inflight == 0). */
const brickMissing = ref<number>(0)
/** Same as `brickMissing` but at `boundT` — the timepoint the scheduler is chasing rather than
 *  the one drawn. Splits "chip stuck because we're waiting on the target frame's bricks"
 *  (`missingAtBoundT > 0`) from "chip stuck despite the shader having what it needs"
 *  (both 0 → suggests the auto-advance path). */
const brickMissingAtBoundT = ref<number>(0)
/** Timepoint currently on the canvas (mirror of `brickResidency().displayT`). */
const brickDisplayT = ref<number>(-1)
/** Timepoint the scheduler is chasing (mirror of `brickResidency().boundT`). */
const brickBoundT = ref<number>(0)
/** Atlas layout snapshot — mirrors of `brickResidency()`'s S4 additions. All zero when no
 *  atlas is allocated. Feed the Debug panel's "Atlas" row so a user can see which shader
 *  variant is live and what it's costing in VRAM. */
const brickNAtlases = ref<number>(0)
const brickPerAtlasCapacity = ref<number>(0)
const brickAtlasBytes = ref<number>(0)
const brickLabelAtlasBytes = ref<number>(0)
const brickLabelsEnabled = ref<boolean>(false)
/** Human-readable atlas summary for the Debug panel. Shape: "3× 1024 slots · 6.0 GB
 *  (5.0 img + 1.0 lab)" or "3× 1024 slots · 5.0 GB img" when labels are off. Dash when
 *  no atlas is allocated. Answers the question "which variant is running and what's it
 *  costing in VRAM?" the shader-variants workstream introduces. */
const brickAtlasSummary = computed(() => {
  const n = brickNAtlases.value
  if (n === 0) return '—'
  const capPerAtlas = brickPerAtlasCapacity.value
  const imgMB = brickAtlasBytes.value / (1024 * 1024)
  const labMB = brickLabelAtlasBytes.value / (1024 * 1024)
  const totalMB = (imgMB + labMB) * n
  const asGB = (mb: number) => mb >= 1024 ? `${(mb / 1024).toFixed(2)} GB` : `${mb.toFixed(0)} MB`
  const breakdown = brickLabelsEnabled.value
    ? ` (${asGB(imgMB * n)} img + ${asGB(labMB * n)} lab)`
    : ' img'
  return `${n}× ${capPerAtlas} slots · ${asGB(totalMB)}${breakdown}`
})
/** Rolling window of play-health samples. Fed by `syncCacheState` while `playing.value` is true;
 *  reduced by `playHealthSummary` for the debug readout. Sized to give p95 headroom without
 *  growing unbounded on a long play — see `trimSamples`. */
const PLAY_HEALTH_WINDOW_MS = 2000
const PLAY_HEALTH_MAX_SAMPLES = 300
const playHealthSamples = shallowRef<PlayHealthSample[]>([])
/** Summary of the rolling window. `playing`-gated so a fresh play cleanly re-samples rather than
 *  showing yesterday's numbers between sessions. */
const playHealth = computed(() => playHealthSummary(playHealthSamples.value))
const brickSizeVox = shallowRef<readonly [number, number, number]>([128, 128, 1])
/** Whether the canvas reflects the target the user asked for AND is complete — see the JSDoc
 *  on `brickResidency().displayValid`. False covers both hold-on-cold stale frames (shader
 *  drawing an OLDER t while the scheduler chases the target) and unblank partial frames
 *  (target t drawn with `EMPTY_SLOT` holes). Drives the canvas-invalid chip. Initial `true`
 *  = we haven't drawn anything yet, so nothing to warn about. */
const brickDisplayValid = ref<boolean>(true)
/** Bricks path only: is the canvas out of sync with the target? True gates the amber chip.
 *  `shownT >= 0` gate = don't fire during initial load (the "Loading timepoint…" chip
 *  already owns that state). */
const canvasPartial = computed(() =>
  bricksEnabled.value && shownT.value >= 0 && !brickDisplayValid.value)
/** Fractional viewport rect within the image, clamped to [0, 1]. Reads from `cam` and `meta`, so
 *  it re-derives every time either changes without a separate signal. Empty when the viewport is
 *  degenerate — the SVG then draws just the outer frame. */
// ── The preview box (#1554) ───────────────────────────────────────────────────
// The task preview's region is a box on the image the user owns: seeded from the first preview (the
// view, capped), then panning leaves it alone and a parameter change re-runs the same box. Edges and
// corners resize, the grip moves, the pencil draws a new one (`drawGeometry`'s rect gesture). Geometry
// is `utils/viewer/previewBox.ts`; the box itself is bridged through `viewerStore.previewBox`.
// An image that fits the budget has no box: the whole image is the region (`previewRegionBox`).
const boxNeeded = computed(() => !!meta.value && previewBoxNeeded(meta.value.nX, meta.value.nY)
  // a preview of the whole image (split into tissues) ignores the region, so a box would mislead
  && !(viewerStore.previewLabels?.imageUid === imageUid && viewerStore.previewLabels?.wholeImage))
const ownPreviewBox = computed(() => {
  const b = viewerStore.previewBox
  return boxNeeded.value && b && b.imageUid === imageUid ? b : null
})
/** The box the region is computed from: the user's, or the whole image when it needs none — so a pan
 *  doesn't re-run the preview there either. */
const previewRegionBox = computed<L0Rect | null>(() => {
  const m = meta.value
  if (m && !boxNeeded.value) return { x0: 0, y0: 0, x1: m.nX, y1: m.nY }
  return ownPreviewBox.value
})
/** a drag in flight — drawn locally, written to the store on release so the preview re-runs once */
const boxDraft = ref<L0Rect | null>(null)
/** the pencil was pressed: the next canvas drag draws a new box */
const boxDrawing = ref(false)
let boxRectDraft: RectDraft | null = null

// ── Crop mode ─────────────────────────────────────────────────────────────────
// A crop task form asked for an area on THIS image (`utils/viewer/cropPick.ts`): the same box, with
// no budget and optionally square, edits the crop area instead of the preview region until Use or
// Cancel. The box is in the L0 px of the version on screen, so Use waits for the form's version.
const cropPickHere = computed<CropPick | null>(() => {
  const p = viewerStore.cropPick
  return p && p.status === 'drawing' && p.imageUid === imageUid ? p : null
})
// The version whose pixels the box is in: the LOADED meta's, not the picker's — `changeVersion` sets
// `valueName` before the new meta lands, and until then nX/nZ/nT are still the old version's.
const cropShownVersion = computed(() => meta.value?.valueName || valueName.value || '')
const cropVersionOk = computed(() => {
  const p = cropPickHere.value, shown = cropShownVersion.value
  return !p || !p.valueName || !shown || p.valueName === shown
})
// A box drawn over one version is in that version's pixels; any version change drops it (and re-arms
// the pencil), so a box can never carry over to another extent.
watch(cropShownVersion, (now, before) => {
  if (!cropPickHere.value || !before || now === before) return
  if (cropPickHere.value.box) patchCropPick({ box: null })
  boxDraft.value = null; boxRectDraft = null
  boxDrawing.value = true
})
const cropBlocked = computed(() =>
  !cropVersionOk.value ? `Show version ${cropPickHere.value?.valueName} to crop it`
  : mode.value !== 'plane' ? 'Switch to 2D to draw'
  : !cropPickHere.value?.box ? 'Draw the area first'
  : '')
function patchCropPick(patch: Partial<CropPick>) {
  const p = cropPickHere.value
  if (!p) return
  const next = { ...p, ...patch }
  // Square switched on over an existing box: square it now, not on the next drag.
  if (patch.square && next.box) next.box = squareBox(next.box, boxLimits())
  viewerStore.setCropPick(next)
}
function useCropPick() {
  const p = cropPickHere.value, m = meta.value
  if (!p?.box || !m || cropBlocked.value) return
  viewerStore.setCropPick({ ...p, status: 'done', result: cropTaskBox(p.box, p.z, p.t, m.nZ, m.nT) })
}
// Entering crop mode with no area yet arms the pencil, so the first drag draws it.
watch(() => cropPickHere.value?.requestId, id => {
  boxDraft.value = null; boxRectDraft = null
  boxDrawing.value = !!id && !cropPickHere.value?.box
}, { immediate: true })

/** The box the handles edit: the crop area in crop mode, else the preview region. */
const activeBox = computed<L0Rect | null>(() =>
  cropPickHere.value ? cropPickHere.value.box : ownPreviewBox.value)
function commitBox(b: L0Rect) {
  if (cropPickHere.value) patchCropPick({ box: b })
  else viewerStore.setPreviewBox({ imageUid, ...b })
}
const boxLimits = (): BoxLimits => {
  const lim = { imageW: meta.value?.nX ?? 1, imageH: meta.value?.nY ?? 1 }
  const p = cropPickHere.value
  return p ? { ...lim, maxSide: Infinity, square: p.square } : lim
}
const boxNoun = computed(() => cropPickHere.value ? 'crop area' : 'preview region')

// Seed: the first preview that lands for this image becomes the box.
watch(previewedRegion, r => {
  if (!r || !boxNeeded.value || ownPreviewBox.value) return
  viewerStore.setPreviewBox({ imageUid, x0: r.xy.X[0], x1: r.xy.X[1], y0: r.xy.Y[0], y1: r.xy.Y[1] })
})

/** The box (or the drag in flight) in canvas CSS px — follows pan and zoom, it is anchored to the image. */
const previewBoxScreen = computed(() => {
  const r = boxDraft.value ?? activeBox.value
  const m = meta.value, { w, h } = canvasSize.value
  if (!r || !m || mode.value !== 'plane' || h <= 0) return null
  return l0RectToScreen(r, cam.value, m, w, h)
})
/** The ROI under review (RoiSection's `focus`) and its box in canvas CSS px — the spotlight dims the
 *  rest of the image. Anchored to the image like the preview box, so pan and zoom keep it on the ROI. */
const roiSection = ref<{ step: (dir: 1 | -1) => void, onKey: (e: KeyboardEvent) => boolean } | null>(null)
const roiSpot = ref<RoiSpot | null>(null)
const roiSpotScreen = computed(() => {
  const r = roiSpot.value, m = meta.value, { w, h } = canvasSize.value
  if (!r || !spec.roiSpotlight || !m || mode.value !== 'plane' || h <= 0) return null
  return l0BoxToScreen(r.box, cam.value, m, zLoaded.value, true, w, h)
})
/** 3D: the ROI's box itself — its twelve edges through the shaders' projection, so it turns with the
 *  volume (docs/todo/ROI_TRIAGE_PLAN.md → Spotlight). */
const roiBoxLines = computed(() => {
  const r = roiSpot.value, m = meta.value, { w, h } = canvasSize.value
  if (!r || !spec.roiSpotlight || !m || mode.value !== 'volume' || h <= 0) return null
  const c = l0BoxCorners(r.box, cam.value, m, zLoaded.value, settings.viewerVolumeProjection !== 'persp', w, h)
  if (!c) return null
  const top = c.reduce((a, b) => (b.y < a.y ? b : a))
  return { lines: BOX_EDGES.map(([a, b]) => ({ x1: c[a].x, y1: c[a].y, x2: c[b].x, y2: c[b].y })), top }
})
/** the box's button bar, measured once it renders — `placeBox` needs its size */
const pboxBarSize = ref({ width: 0, height: 0 })
function measurePboxBar(el: unknown) {
  if (!(el instanceof HTMLElement)) return
  const { offsetWidth: width, offsetHeight: height } = el
  if (width !== pboxBarSize.value.width || height !== pboxBarSize.value.height) pboxBarSize.value = { width, height }
}
/** The bar above the box's top-left corner, kept inside the canvas — the box is clipped to it, so a
 *  bar that followed the corner off-screen would take the controls with it. */
const previewBarStyle = computed(() => {
  const b = previewBoxScreen.value, { w, h } = canvasSize.value
  if (!b) return undefined
  const p = placeBox({
    anchor: { left: b.x, top: b.y, width: b.w, height: b.h }, box: pboxBarSize.value,
    viewport: { width: w, height: h },
    placement: 'top-start', gap: 6, margin: 4, fallbacks: [],
  })
  return { left: p.left + 'px', top: p.top + 'px' }
})

/** canvas-relative L0 point under a pointer event */
function eventL0(e: PointerEvent): [number, number] | null {
  const c = canvas.value, m = meta.value
  if (!c || !m) return null
  const rect = c.getBoundingClientRect()
  return screenToL0(e.clientX - rect.left, e.clientY - rect.top, cam.value, m, c.clientWidth, c.clientHeight)
}

let boxGrab: { handle: BoxHandle; from: [number, number]; box: L0Rect } | null = null
function onBoxDown(e: PointerEvent, handle: BoxHandle) {
  const b = activeBox.value, p = eventL0(e)
  if (!b || !p) return
  boxGrab = { handle, from: p, box: { x0: b.x0, y0: b.y0, x1: b.x1, y1: b.y1 } }
  ;(e.currentTarget as HTMLElement).setPointerCapture?.(e.pointerId)
}
function onBoxMove(e: PointerEvent) {
  const p = boxGrab && eventL0(e)
  if (!boxGrab || !p) return
  boxDraft.value = resizeBox(boxGrab.box, boxGrab.handle, p[0] - boxGrab.from[0], p[1] - boxGrab.from[1],
                             boxLimits())
}
function onBoxUp() {
  if (boxGrab && boxDraft.value) commitBox(boxDraft.value)
  boxGrab = null
  boxDraft.value = null
}
/** Drop the box back onto what is on screen (capped) — the "follow me here" escape after a long pan. */
function previewBoxToView() {
  const m = meta.value, c = canvas.value
  if (!m || !c) return
  if (cropPickHere.value) {
    // crop: what is on screen, clipped to the image — no budget
    const v = cameraViewL0(cam.value, m, Math.max(1, c.clientWidth), Math.max(1, c.clientHeight))
    commitBox(drawnBox([v.x0, v.y0], [v.x1, v.y1], boxLimits()))
    return
  }
  const r = computeVisibleRegion({
    view: cameraViewL0(cam.value, m, Math.max(1, c.clientWidth), Math.max(1, c.clientHeight)),
    imageW: m.nX, imageH: m.nY, currentZ: 0, currentT: 0, ndisplay: 2,
  })
  viewerStore.setPreviewBox({ imageUid, x0: r.xy.X[0], x1: r.xy.X[1], y0: r.xy.Y[0], y1: r.xy.Y[1] })
}
/** Canvas pointer hooks for the pencil's draw gesture. Return true when they consumed the event. */
function boxDrawDown(e: PointerEvent): boolean {
  if (!boxDrawing.value || mode.value !== 'plane') return false
  const p = eventL0(e)
  if (!p) return false
  boxRectDraft = beginRect(p)
  ;(e.target as HTMLElement).setPointerCapture?.(e.pointerId)
  return true
}
function boxDrawMove(e: PointerEvent): boolean {
  if (!boxRectDraft) return false
  const p = eventL0(e)
  if (p) {
    boxRectDraft = updateRect(boxRectDraft, p)
    boxDraft.value = drawnBox(boxRectDraft.start, p, boxLimits())
  }
  return true
}
function boxDrawUp(e: PointerEvent): boolean {
  if (!boxRectDraft) return false
  const p = eventL0(e)
  // click-vs-drag is judged in canvas px (the user's gesture), not L0 px
  const m = meta.value, c = canvas.value
  const toPx = (q: [number, number]): [number, number] => {
    const s = m && c ? l0RectToScreen({ x0: q[0], y0: q[1], x1: q[0], y1: q[1] }, cam.value, m,
                                       c.clientWidth, c.clientHeight) : { x: q[0], y: q[1] }
    return [s.x, s.y]
  }
  if (p && finishRect({ start: toPx(boxRectDraft.start), cur: toPx(p) }, toPx(p))) {
    commitBox(drawnBox(boxRectDraft.start, p, boxLimits()))
  }
  boxRectDraft = null
  boxDraft.value = null
  boxDrawing.value = false
  return true
}
// ── Measure mode: a ruler on the image (2D) ───────────────────────────────────────
// A drag draws a line, its length in the image's unit (`rulerLength` — x and y scaled by their own
// voxel size). Either end drags; a click or Esc clears it. Anchored in L0 pixels so pan and zoom keep
// it on the image. A tool on screen, like the select rectangle: not part of the look, not recorded.
let rulerGrab: 'a' | 'b' | null = null
/** How close (canvas px) a press must land to an end to drag it rather than start a new line. */
const RULER_GRAB_PX = 8
function l0ToCanvas(p: readonly [number, number]): { x: number; y: number } | null {
  const m = meta.value, { w, h } = canvasSize.value
  if (!m || h <= 0) return null
  const s = l0RectToScreen({ x0: p[0], y0: p[1], x1: p[0], y1: p[1] }, cam.value, m, w, h)
  return { x: s.x, y: s.y }
}
const rulerScreen = computed(() => {
  const r = ruler.value, m = meta.value
  if (!r || !m || mode.value !== 'plane') return null
  const a = l0ToCanvas(r.a), b = l0ToCanvas(r.b)
  if (!a || !b) return null
  const len = rulerLength(r.a, r.b, m)
  return { a, b, label: `${fmtMeasure(len.value)} ${len.unit}` }
})
function rulerDown(e: PointerEvent): boolean {
  // Shift+drag still pans, as in Select mode
  if (!measureMode.value || mode.value !== 'plane' || e.shiftKey) return false
  const p = eventL0(e), c = canvas.value
  if (!p || !c) return false
  const s = rulerScreen.value
  const rect = c.getBoundingClientRect()
  const near = (q: { x: number; y: number }) =>
    Math.hypot(e.clientX - rect.left - q.x, e.clientY - rect.top - q.y) <= RULER_GRAB_PX
  if (s && ruler.value && near(s.b)) rulerGrab = 'b'
  else if (s && ruler.value && near(s.a)) rulerGrab = 'a'
  else { ruler.value = { a: p, b: p }; rulerGrab = 'b' }
  ;(e.target as HTMLElement).setPointerCapture?.(e.pointerId)
  return true
}
function rulerMove(e: PointerEvent): boolean {
  if (!rulerGrab || !ruler.value) return false
  const p = eventL0(e)
  if (p) ruler.value = { ...ruler.value, [rulerGrab]: p }
  return true
}
function rulerUp(): boolean {
  if (!rulerGrab) return false
  rulerGrab = null
  // a click (no travel) clears rather than leaving a zero-length line
  const s = rulerScreen.value
  if (s && Math.hypot(s.b.x - s.a.x, s.b.y - s.a.y) < CLICK_MAX_TRAVEL_PX) ruler.value = null
  return true
}

// ── Cursor readout (opt-in, 2D) ──────────────────────────────────────────────────
// Position, every channel's intensity, the cell and its deepest populations under the pointer, in a
// box beside it. Position is computed here at once; intensities and the cell id come from
// `/api/viewer/peek` once the pointer rests (`debouncedLatest`), and only show while they belong to the
// pixel under the pointer. Populations come from the overlay payloads already drawn — no extra request.
const hoverAt = ref<{ cx: number; cy: number } | null>(null)
/** `vn`: the image version read — a version swap under a resting pointer must refetch, not keep the old values */
interface PeekKey { x: number; y: number; t: number; z: number; labels: string; vn: string }
const peeked = ref<{ key: PeekKey; values: number[]; label: number | null; note: string | null } | null>(null)
const readoutOn = computed(() => settings.viewerCursorReadout && mode.value === 'plane' && !!meta.value)
const taskDefs = useTaskDefsStore()   // the lens chip's readiness line names the task it opens
void taskDefs.ensureLoaded()
// The channel lens: state, pin, renderers' copy and MCP surface in `useVwLens`; the chip is
// `VwLensChip`. The window supplies what the chip counts — the drawn populations' cells inside it, on
// the frame and planes the markers show, cell pops, track clusters and regions each a group of its own.
const {
  lensOn, lensPin, lensAllFrames, lensAt, lensRange, lensRadiusUmNow, lensRadiusPx, lensCircle, lensChip,
  trackLens, toggleLensPin, applyLens, syncLensScale, lensChannelNames, recordedLens, savedPin: lensSavedPin,
  restorePin: restoreLensPin, lensReport, placeLens,
} = useVwLens({
  meta: () => meta.value,
  mode: () => mode.value,
  canvas: () => canvas.value,
  canvasSize: () => canvasSize.value,
  cam: () => cam.value,
  renderers: () => [renderer.value, tileRenderer.value],
  redraw: () => frame.redraw(),
  pushChannels: () => pushChannels(),
  counts: circle => {
    const m = meta.value!
    // the frame and planes the markers are drawn for — the tile view's own (t, z), else the loaded ones
    const tiled = !!tileRenderer.value
    const tt = lensAllFrames.value ? -1 : Math.max(0, Math.round(tiled ? t.value : shownT.value))   // -1 = every frame
    const planes = overlayPlaneWindow(tiled ? [zPlane.value, zPlane.value] : zLoaded.value, spec.pointZTol, 'plane')
    const layer = (l: PopLayer) => lensCountLayer(l.vn, l.payload, layerHidden(l))
    const isRegion = (l: PopLayer) => popTypeInfo(l.popType)?.category === 'region'
    return lensChipCounts({ pops: popLayers.value.filter(l => !isRegion(l)).map(layer),
                            regions: popLayers.value.filter(isRegion).map(layer),
                            tracks: nT.value > 1 ? lensTrackLayers() : [] },   // no track clusters on a still
                          circle, m.voxelUm, tt, planes)
  },
  // a regions / track-cluster group the chip cannot show: the layer is off, or never run
  readiness: () => lensReadiness({ present: presentPopTypes.value?.popTypes ?? null, visible: spec.popVisible,
                                   timecourse: nT.value > 1, taskLabel: f => taskDefs.labelFor(f) }),
})
/** The chip's readiness line: Show turns the existing layer on; the task opens its form, never runs. */
function onLensReady(r: LensReadiness) {
  if (r.state === 'notDrawn') { if (setUid.value) settings.setPopVisible(setUid.value, r.popType, true); return }
  void taskDefs.ensureLoaded().then(() => openTaskInMainWindow(r.fun, taskDefs.byFn.get(r.fun)))
}
// Find similar on the pinned chip: a score column over the region run, then the view coloured by it.
const lensQuery = useVwLensQuery({
  projectUid, imageUid, imageName: () => meta.value?.name ?? imageUid,
  setUid: () => setUid.value, segmentations: () => cellTableNames(),
  pinned: () => (lensPin.value ? lensCircle.value : null),
  // the frame whose cells form the lens — none (every frame) when the chip counts all frames
  frame: () => ((meta.value?.nT ?? 0) > 1 && !lensAllFrames.value ? Math.round(tileRenderer.value ? t.value : shownT.value) : null),
  figureBase: () => {
    const r = figureSpecFromView(liveViewState(), (meta.value?.channels ?? []).map(c => c.name),
                                 { valueName: valueName.value || undefined })
    return 'spec' in r ? r.spec : null
  },
  umPerPx: () => (meta.value?.calibrated.xy ? meta.value.voxelUm[0] : 0),
  look: () => lensLookOf({ viewState: liveViewState(), maskValueName: spec.maskValueName, labelNames: specSource.labelNames,
                           popVisible: spec.popVisible, popEyes: spec.popEyes, ribbonEyes: spec.ribbonEyes,
                           trackVisible: spec.trackVisible, graphVisible: spec.graphVisible,
                           showGatedTracks: spec.showGatedTracks }),
  movieLook: () => lookForRender(viewerLook(spec)),   // as Save as figure sends it (QuickMovie)
})
const lensQueryChip = computed(() => ({
  runs: lensQuery.runs.value, run: lensQuery.run.value ? lensQuery.runKey(lensQuery.run.value) : '',
  busy: lensQuery.busy.value, error: lensQuery.error.value, saved: lensQuery.saved.value,
}))
/** The track clusters the lens counts — as drawn: the ribbons (their eyes, their colours), else the
 *  mask coloured by track clusters (the point eyes, the pops' colours). */
function lensTrackLayers(): LensCountLayer[] {
  if (spec.popVisible.trackclust && trackclustPayloads.value.size) {
    const overrides = spec.trackSourceColours
    return [...trackclustPayloads.value].map(([vn, p]) => lensCountLayer(vn,
      { cells: toRaw(p.cells), pops: p.pops.map(x => ({ ...x, labels: toRaw(x.labels),
        colour: overrides[trackPopSourceKey(vn, 'trackclust', x.path)] ?? x.colour })) },
      new Set(p.pops.filter(x => !popEyeOn(ribbonEyes.value, vn, 'trackclust', x.path, x.show)).map(x => x.path))))
  }
  // the clusters' eyes, not the drawn layer's — a colour-by shades that one by value (`trackclustMaskLayer`)
  const tc = maskTrackclust.value
  return spec.maskColour === 'trackclust' && tc && maskPopLayers.value.length
    ? [lensCountLayer(tc.vn, tc.payload, trackclustMaskLayer(tc.payload,
        (path, show) => popEyeOn(popEyes.value, tc.vn, 'trackclust', path, show)).hidden ?? new Set<string>())] : []
}
/** The mask the readout names a cell in: the one drawn, never a preview / live store (no cell ids yet). */
const readoutMaskVn = computed(() =>
  previewVn.value || liveVn.value ? '' : drawnMaskVn(labelName.value, maskHidden.value))
const readoutPopIndex = computed(() => labelPopIndex(
  popLayers.value.filter(l => l.vn === readoutMaskVn.value)
    .flatMap(l => l.payload.pops.filter(p => popDrawn(l, p.path)))))   // the pops on screen, not hidden ones
const hoverPoint = computed(() => {
  const h = hoverAt.value, m = meta.value, { w, h: ch } = canvasSize.value
  if (!readoutOn.value || !h || !m || ch <= 0) return null
  const p = peekPoint(h.cx, h.cy, w, ch, cam.value, m, renderNX.value, renderNY.value)
  if (!p.in) return null
  const z = Math.max(0, Math.min(m.nZ - 1, Math.round(zPlane.value)))
  const tt = Math.max(0, Math.round(t.value))
  return { ...p, z, t: tt, key: { x: p.x, y: p.y, t: tt, z, labels: readoutMaskVn.value, vn: valueName.value } as PeekKey }
})
const samePeek = (a: PeekKey, b: PeekKey) =>
  a.x === b.x && a.y === b.y && a.t === b.t && a.z === b.z && a.labels === b.labels && a.vn === b.vn
const peekRequest = debouncedLatest<{ key: PeekKey; lx: number; ly: number; level: number }>(
  async ({ key, lx, ly, level }, isCurrent) => {
    const m = meta.value
    if (!m) return
    // quiet: fires on hover; a refused read shows no readout, and onError logs a backend with no reply
    let j: { values?: number[]; label?: number | null; labelNote?: string | null } | null
    try {
      j = await postJson('/api/viewer/peek', {
        projectUid, imageUid, valueName: key.vn, t: key.t, z: key.z, x: key.x, y: key.y,
        ...(key.labels ? { labels: key.labels, lx, ly, level, imageNX: m.nX, imageNY: m.nY } : {}),
      }, { quiet: true })
    } catch (e) {
      if (e instanceof ApiError && e.status > 0) return
      throw e
    }
    if (!isCurrent() || !j) return
    peeked.value = { key, values: j.values ?? [], label: j.label ?? null, note: j.labelNote ?? null }
  },
  { wait: 150, onError: err => vlog('warn', 'Readout: ' + (err instanceof Error ? err.message : String(err))) },
)
watch(hoverPoint, p => {
  if (!p) { peekRequest.cancel(); return }
  if (peeked.value && samePeek(peeked.value.key, p.key)) return
  peekRequest.schedule({ key: p.key, lx: p.lx, ly: p.ly, level: slabLevel.value })
})
function trackHover(e: PointerEvent) {
  if (!readoutOn.value || !canvas.value) { hoverAt.value = null; return }
  const rect = canvas.value.getBoundingClientRect()
  hoverAt.value = { cx: e.clientX - rect.left, cy: e.clientY - rect.top }
}
function onCanvasLeave() { hoverAt.value = null }
/** The readout's lines, or null when there is nothing to show. */
const readout = computed(() => {
  const p = hoverPoint.value, m = meta.value
  if (!p || !m) return null
  const got = peeked.value && samePeek(peeked.value.key, p.key) ? peeked.value : null
  const pops = got?.label ? readoutPopIndex.value.get(got.label) ?? [] : []
  const ch = got ? readoutChannels(got.values, m.channels) : null
  return {
    // what it is first, then what it reads, then where — the order a glance needs them in
    cell: !got || !p.key.labels ? null : got.note ? got.note : got.label ? `Cell ${got.label}` : 'Background',
    pops,
    channels: ch?.shown ?? null,
    rows: Math.min(READOUT_CHANNEL_ROWS, ch?.shown.length || 1),
    hidden: ch?.hidden ?? 0,
    position: fmtPosition(p, p.z, p.t, m),
  }
})
const readoutSize = ref({ width: 0, height: 0 })
function measureReadout(el: unknown) {
  if (!(el instanceof HTMLElement)) return
  const { offsetWidth: width, offsetHeight: height } = el
  if (width !== readoutSize.value.width || height !== readoutSize.value.height) readoutSize.value = { width, height }
}
/** Beside the pointer, never over it: right of it, flipping left at the canvas edge. */
const readoutStyle = computed(() => {
  const h = hoverAt.value, { w, h: ch } = canvasSize.value
  if (!h) return undefined
  const p = placeBox({
    anchor: { left: h.cx, top: h.cy, width: 0, height: 0 }, box: readoutSize.value,
    viewport: { width: w, height: ch }, placement: 'right-start', gap: 16, margin: 4,
  })
  return { left: p.left + 'px', top: p.top + 'px' }
})

const overviewRect = computed(() => {
  const m = meta.value, { w, h } = canvasSize.value
  if (!m || h <= 0 || w <= 0) return null
  const v = cameraViewL0(cam.value, m, w, h)
  const nX = Math.max(m.nX, 1), nY = Math.max(m.nY, 1)
  return {
    x: Math.max(0, Math.min(1, v.x0 / nX)),
    y: Math.max(0, Math.min(1, v.y0 / nY)),
    w: Math.max(0, Math.min(1, (v.x1 - v.x0) / nX)),
    h: Math.max(0, Math.min(1, (v.y1 - v.y0) / nY)),
  }
})
/** Fixed height in CSS px; the width follows the image aspect so the fractional rect maps 1:1. */
const OVERVIEW_H = 80
const overviewSize = computed(() => {
  const m = meta.value
  if (!m) return { w: 0, h: 0 }
  const vx = m.voxelUm[0] || 1
  const vy = m.voxelUm[1] || 1
  const asp = (m.nX * vx) / Math.max(m.nY * vy, 1)
  return { w: Math.min(160, Math.round(OVERVIEW_H * asp)), h: OVERVIEW_H }
})
/**
 * Tissue thumbnail behind the minimap rect. Fetched ONCE per image version — the deepest pyramid level's
 * whole slab, all channels — and composited on the CPU using the same LUTs the shader uses. Small
 * enough to be cheap: for a 20k×17k slide with 5 levels, the deepest is ~635×528 × 24 ch × 2 B ≈
 * 16 MB, one-off, and the composite is ~350k pixels × 24 ch ≈ 8M multiplies (~10-30 ms). Redrawn on
 * every channel change (visibility, contrast, colour) because pushChannels calls `renderOverview`.
 */
const overviewCanvas = ref<HTMLCanvasElement | null>(null)
const overviewChans = shallowRef<(Uint16Array | Uint8Array)[] | null>(null)
const overviewDims = ref<{ nX: number; nY: number } | null>(null)
/** `overviewKey` of the thumbnail held or in flight; `''` = none, so the next trigger fetches. */
let overviewLoadedKey = ''
async function loadOverviewThumbnail() {
  const m = meta.value
  const key = overviewKey(valueName.value, cacheClearRev.value)
  if (!overviewNeedsLoad({ mode: mode.value, shown: overviewShown.value, starting: !!starting.value,
                           hasMeta: !!m, key, loadedKey: overviewLoadedKey }) || !m) return
  overviewLoadedKey = key
  // Another version's tissue must not sit under this one while the new thumbnail is on its way.
  overviewChans.value = null
  overviewDims.value = null
  // Deepest pyramid level for multi-level stores; for a single-level store `m.levels` is empty and
  // L0 = meta.nX/nY is the only choice (SRPabw: no thumbnail because
  // `levels.length === 0` bailed here). L0 is bigger, but still bounded — SRPabw is 441×420×2 B ×
  // 4 ch ≈ 1.5 MB and 350k pixels to composite.
  const lvl = m.levels && m.levels.length > 0
    ? m.levels[m.levels.length - 1]
    : { level: 0, nX: m.nX, nY: m.nY }
  const nch = Math.min(m.nC, MAX_CHANNELS)
  const enc = settings.viewerCompress ? 'zstd' : 'identity'
  try {
    const bufs = await Promise.all(Array.from({ length: nch }, async (_, c) => {
      const url = slabUrl({
        projectUid, imageUid, valueName: valueName.value, t: 0, c, enc, level: lvl.level,
        z: zPlane.value,
        x: 0, xTo: lvl.nX - 1, y: 0, yTo: lvl.nY - 1,
        rev: cacheClearRev.value || undefined,
      })
      // quiet: the catch below logs it
      return slabView(await getBuffer(url, { quiet: true }), m.bytesPerVoxel)
    }))
    if (overviewLoadedKey !== key) return     // a newer version took over mid-flight
    overviewChans.value = bufs
    overviewDims.value = { nX: lvl.nX, nY: lvl.nY }
    renderOverview()
  } catch (e) {
    if (overviewLoadedKey === key) overviewLoadedKey = ''   // retry on the next trigger
    vlog('warn', 'Overview thumbnail unavailable', e instanceof Error ? e.message : String(e))
  }
}
// Fetch whenever the mini map can be seen without one: switching 3D → 2D, turning it on, a version
// swap or cache clear. A no-op once the key matches.
watch([mode, overviewShown, starting, meta, valueName, cacheClearRev], () => { void loadOverviewThumbnail() })
// The canvas is `v-if`'d off when Overview toggles off, so its ref goes null. A fresh canvas mounts
// blank when the user toggles back on — nothing repaints it until the next channel change, so the
// thumbnail stays black. Watch the ref: whenever it mounts (null → element),
// repaint. Cheap — one full pass per toggle.
watch(overviewCanvas, cv => { if (cv) renderOverview() })
function renderOverview() {
  const cv = overviewCanvas.value
  const dims = overviewDims.value
  const chans = overviewChans.value
  const m = meta.value
  if (!cv || !dims || !chans || !m) return
  const w = dims.nX, h = dims.nY
  if (cv.width !== w) cv.width = w
  if (cv.height !== h) cv.height = h
  const ctx = cv.getContext('2d')
  if (!ctx) return
  const img = ctx.createImageData(w, h)
  const px = img.data
  const nch = chans.length
  const specs = m.channels.slice(0, nch).map(ch => {
    const top = ch.lut[ch.lut.length - 1] ?? [1, 1, 1]
    return {
      visible: ch.visible, lo: ch.lo, span: Math.max(ch.hi - ch.lo, 1),
      r: top[0], g: top[1], b: top[2],
    }
  })
  const N = w * h
  for (let i = 0; i < N; i++) {
    let r = 0, g = 0, b = 0
    for (let c = 0; c < nch; c++) {
      const s = specs[c]
      if (!s.visible) continue
      const v = Math.max(0, Math.min(1, (chans[c][i] - s.lo) / s.span))
      r += v * s.r; g += v * s.g; b += v * s.b
    }
    const pi = i * 4
    px[pi] = Math.min(255, r * 255) | 0
    px[pi + 1] = Math.min(255, g * 255) | 0
    px[pi + 2] = Math.min(255, b * 255) | 0
    px[pi + 3] = 255
  }
  ctx.putImageData(img, 0, 0)
}
let overviewDragging = false
function overviewNavigate(e: PointerEvent) {
  const m = meta.value
  const el = e.currentTarget as HTMLElement | null
  if (!m || !el) return
  const rect = el.getBoundingClientRect()
  const fx = Math.max(0, Math.min(1, (e.clientX - rect.left) / rect.width))
  const fy = Math.max(0, Math.min(1, (e.clientY - rect.top) / rect.height))
  const vx = m.voxelUm[0] || 1
  const vy = m.voxelUm[1] || 1
  const ex = m.nX * vx
  const ey = m.nY * vy
  // Center the camera on the clicked image point. Reverses the panY sign convention (see
  // computeViewportL0): positive panY looks at SMALLER image_y.
  // The pan for an unturned view, then turned with the screen (`rotateQuarter`) so a turned view
  // centres on the same point.
  cam.value = rotateQuarter({ ...cam.value, roll: 0, panX: fx * ex - ex / 2, panY: -(fy * ey - ey / 2) },
                            Math.round(quarterTurns(cam.value)))
  frame.redraw()
  if (useTiles.value) scheduleTilePump()
}
function onOverviewDown(e: PointerEvent) {
  overviewDragging = true
  ;(e.currentTarget as HTMLElement).setPointerCapture?.(e.pointerId)
  overviewNavigate(e)
  e.stopPropagation()          // do not bubble to the canvas pan/orbit handlers
}
function onOverviewMove(e: PointerEvent) {
  if (!overviewDragging) return
  overviewNavigate(e)
  e.stopPropagation()
}
function onOverviewUp(e: PointerEvent) {
  overviewDragging = false
  ;(e.currentTarget as HTMLElement).releasePointerCapture?.(e.pointerId)
}
const overlayExtent = computed(() => {
  const m = meta.value
  if (!m || !m.calibrated.xy) return null          // uncalibrated: voxels, so there is no bar to draw
  return { x: seen.value[0], y: seen.value[1], unit: m.spaceUnit || 'µm' }
})
/**
 * In BOTH views and at any orientation — the rendered space is uniform in µm, so the bar is correct
 * wherever the camera is (see `visibleExtentUm`). `'clock'` for H:MM:SS.
 */
const timeLabel = computed(() => {
  const m = meta.value
  if (!m || m.nT <= 1) return ''
  // `shownT`, not `t`: anything drawn ON the image has to describe the PIXELS, and those two disagree
  // for as long as a load takes — deliberately, since keeping the previous frame up beats blanking to
  // black. Off `t` the clock jumped ahead of the picture the moment you scrubbed, which is a
  // mislabelled frame rather than a lag. The slider's own readout stays on `t`,
  // where it describes the control instead.
  return elapsedLabel(shownT.value, m.frameIntervalMin, 'min', 'clock')
})

const canvasAspect = () => {
  const el = canvas.value
  return el && el.clientHeight > 0 ? el.clientWidth / el.clientHeight : 1
}
const reload = () => location.reload()
/** The framing for the CURRENT mode. Three callers needed the same three arguments, and the third —
 *  the projection — is the one that is easy to forget and shows up as a 3D reset that clips.
 *  Perspective flag has to match the shader's projection: 3D+Persp needs the near-face margin, but
 *  3D+Ortho (Imaris-style head-on, no depth foreshortening) does NOT — passing `true` there leaves
 *  black margins around the volume. 2D is always ortho. */
const fitNow = (m: ViewerMeta) =>
  fitCamera(extentUm(m, zDepth.value), canvasAspect(),
            mode.value === 'volume' && settings.viewerVolumeProjection === 'persp', cam.value.roll ?? 0)
/** Reset keeps the turn: the picture's orientation is a choice, like the channels — the turn
 *  buttons undo it. */
function resetView() {
  cam.value = { ...fitNow(meta.value!) }
  frame.redraw()
}
/** Turn the picture a quarter clockwise (+1) or anticlockwise (−1), about the screen centre, then
 *  refit so a turned-sideways image fills the canvas. */
/** The turn on screen, clockwise degrees (0 = straight) — the Straighten button's label. */
const turnDeg = computed(() => Math.round(quarterTurns(cam.value)) % 4 * 90)
/** Back to straight, keeping the zoom and the point at screen centre (`rotateView`). */
function straightenView() { rotateView(-Math.round(quarterTurns(cam.value)) % 4) }
function rotateView(quarters: number) {
  const m = meta.value
  if (!m) return
  const turned = rotateQuarter(cam.value, quarters)
  const fit = fitCamera(extentUm(m, zDepth.value), canvasAspect(),
                        mode.value === 'volume' && settings.viewerVolumeProjection === 'persp', turned.roll)
  // Keep the zoom relative to the fit: at fit before → at fit after; zoomed in → as zoomed in.
  const rel = cam.value.dist / Math.max(fitDist.value, 1e-9)
  fitDist.value = fit.dist
  cam.value = { ...turned, dist: fit.dist * rel }
  frame.redraw()
  if (useTiles.value) scheduleTilePump()
}

/**
 * Route a WebGPU error surfaced by a renderer's `onError` (BRICK atlas allocation, TILE atlas
 * allocation) or its `setOnOom` (FLAT captured OOM in `uploadFrame`; the flat path swallows OOM
 * inside its own error scope and would otherwise never notify — see volumeRenderer's setOnOom
 * doc). Two things happen: the message lands in `error` (the bottom-left chip) and the console
 * log, and — when `isViewerOom(msg)` — a bidirectional session-flag fallback fires:
 *
 *   flat OOM  → force bricks (bricks page LOD in and out under a bounded atlas budget, so they
 *               can render an image whose flat working set does not fit in VRAM)
 *   brick OOM → force flat  (the flat renderer sizes textures per-timepoint at the CURRENT
 *               render level, so a coarser 2D plane view fits when a big-XY brick atlas will not)
 *   tile OOM  → force bricks (tile is the whole-slide 2D path; bricks is the general fallback)
 *
 * If BOTH flags are already true this session, we've tried both renderers — leave the chip
 * standing for the user to dismiss + lower cache MB. Reset in `start()`; a Try again re-arms.
 * Reported on 2h06xA in 2D mode: `Brick atlas: vkAllocateMemory failed with
 * VK_ERROR_OUT_OF_DEVICE_MEMORY`, canvas empty, manual toggle to the OTHER kind was the workaround.
 */
function handleRendererError(kind: 'flat' | 'brick' | 'tile', msg: string) {
  // Ignore errors from a renderer that has already been replaced. The brick renderer's atlas
  // `popErrorScope` and the flat renderer's `uploadFrame` scope both resolve ASYNCHRONOUSLY and
  // can fire AFTER `ensureRenderer` has swapped in the fallback — repopulating the chip on top
  // of a working canvas (: canvas loads as 3D flat fine, but the brick OOM
  // toast stayed). `currentRendererKind` null = mid-swap, still accept so nothing is silently
  // dropped during construction.
  if (currentRendererKind.value !== null && currentRendererKind.value !== kind) return
  error.value = 'GPU: ' + msg
  vlog('error', kind === 'tile' ? 'Tile GPU error: ' + msg : 'GPU error: ' + msg)
  if (!isViewerOom(msg)) return
  // Only fire the swap once PER MODE — a repeat OOM in the same mode means we've already tried
  // both renderers there. Cross-mode failures are independent (`bricksEnabled` scopes the flag).
  const canForceBricks = (kind === 'flat' || kind === 'tile') && bricksForcedByOom.value !== mode.value
  const canForceFlat = kind === 'brick' && flatForcedByOom.value !== mode.value
  if (canForceBricks) {
    bricksForcedByOom.value = mode.value
    vlog('warn', 'Viewer: falling back to the brick renderer after an out-of-memory allocation')
  } else if (canForceFlat) {
    flatForcedByOom.value = mode.value
    vlog('warn', 'Viewer: falling back to the flat renderer after an out-of-memory allocation')
  } else return                               // both tried already in this mode — leave the chip
  // Clear the chip on the way to the fallback — the reallocate the flag triggers will either
  // succeed (canvas paints, chip stayed clear) or fail again (a fresh OOM repopulates the chip).
  // Leaving the stale message under a working canvas was the reported bug.
  error.value = ''
}

/**
 * Ensure the RIGHT renderer for the current mode+image is alive. The canvas has one WebGPU context,
 * so the two renderers are alternates — swapping mode destroys one before creating the other.
 *
 * **Serialised against itself.** `start()` awaits it, `reallocate()` awaits it — but the level watch
 * fires `levelPump` which calls `reallocate` on a debounce, and if that fires DURING the first
 * `ensureRenderer` (a real race — the tile atlas allocation takes ~100 ms and the level watch fires
 * within 150 ms of the first `slabLevel` change), two `createTileRenderer` calls execute concurrently.
 * That is the source of the `TextureView … cannot be used with [Device]` error:
 * D1 configures the canvas, then D2 reconfigures it, and D1's draws now hit D2's canvas texture.
 * The guard turns the second call into an await on the first, and only ever creates one device.
 */
let _rendererCreating: Promise<void> | null = null
async function ensureRenderer() {
  if (_rendererCreating) return _rendererCreating
  if (gpuLentTo.value !== null) return
  _rendererCreating = (async () => {
    // Snapshot the DESIRED kind at IIFE-entry time. Any watcher-triggered flip that queues while
    // we're mid-await won't retroactively change what THIS creation targets — the next
    // `reallocate` will see the new desired kind and swap. Locking it here also means a
    // downstream reactive re-evaluate (e.g. `bricksEnabled` flipping during construct) doesn't
    // silently redirect the assignment. See `currentRendererKind`'s docstring for the race this
    // exists to close.
    const desiredKind: 'brick' | 'flat' | 'tile' = useTiles.value
      ? 'tile' : (bricksEnabled.value ? 'brick' : 'flat')
    // Reuse: current renderer already matches the desired kind. Kind-check gates the truthiness
    // check so a stale wrong-type renderer can't survive a swap.
    if (desiredKind === 'tile' && tileRenderer.value !== null && currentRendererKind.value === 'tile') return
    if (desiredKind !== 'tile' && renderer.value !== null && currentRendererKind.value === desiredKind) return
    // Fresh build: tear down whatever's there. Destroys are cheap and idempotent.
    if (renderer.value) { renderer.value.destroy(); renderer.value = null }
    if (tileRenderer.value) { tileRenderer.value.destroy(); tileRenderer.value = null }
    currentRendererKind.value = null
    if (desiredKind === 'tile') {
      const tr = await createTileRenderer(canvas.value!, msg => {
        handleRendererError('tile', msg)
      })
      tileRenderer.value = tr
      currentRendererKind.value = 'tile'
      // Same as the volume branch below: a new renderer's overlay buffers start empty.
      seedRendererOverlays(tr, points, segments)
      // Pin the adapter report so `bricksEnabled`'s budget gate doesn't lose it on a future
      // destroy — see `stableAdapterReport`'s docstring for the oscillator this prevents.
      if (stableAdapterReport.value === null) stableAdapterReport.value = tr.adapter
      // Capture THIS renderer so a later intentional destroy (kind swap in ensureRenderer) can
      // be told apart from an unexpected GPU loss: if `tileRenderer.value` has already moved on,
      // this `.lost` resolution is the cleanup for OUR own destroy, not a driver crash.
      // Without this guard, toggling 2D↔3D reported "Device was destroyed" every time and
      // forced a Reload click even though the swap had succeeded.
      const thisTr = tr
      void tr.lost.then(info => {
        if (tileRenderer.value !== thisTr) return
        tilePump.cancel()
        for (const ac of tileAborts.values()) ac.abort()
        lostDevice.value = true
        error.value = 'The GPU dropped the connection: ' + (info?.message || 'unknown')
        vlog('error', 'Viewer lost the GPU device', info?.message || 'no reason given')
      })
    } else {
      // `?bricks=1` swaps in the KILN_BRICK_PLAN P5 renderer instead of the flat volume one.
      // Same interface, different backing — the caller doesn't branch, only the constructor
      // does. P5a's brick renderer is a magenta-clear proof-of-plumbing; the real shader lands
      // in P5b.
      const construct = desiredKind === 'brick' ? createBrickVolumeRenderer : createVolumeRenderer
      const kindLabel: 'brick' | 'flat' = desiredKind
      const r = await construct(canvas.value!, msg => {
        handleRendererError(kindLabel, msg)
      })
      renderer.value = r
      currentRendererKind.value = desiredKind
      // The new renderer's overlay buffers are empty; `rebuildOverlays` only runs on a data or
      // visibility change, so re-upload what is already built or the dots vanish on a mode swap.
      seedRendererOverlays(r, points, segments)
      // Pin the adapter report so `bricksEnabled`'s budget gate doesn't lose it on a future
      // destroy — see `stableAdapterReport`'s docstring for the oscillator this prevents.
      if (stableAdapterReport.value === null) stableAdapterReport.value = r.adapter
      // Apply the initial LOD knobs. `maxIntersect` = URL override if present, else the
      // persisted quality tier; a subsequent tier change goes through the watcher below without
      // a reallocate. `bias`/`hold` stay URL-only (dev knobs). No-ops on the flat renderer.
      // See `parseNumQuery` block at the top of the module for the param names.
      r.setSchedulerKnobs?.({ maxIntersect: effectiveMaxIntersect.value, bias: effectiveSchedulerBias.value })
      r.setHoldFinerEnabled?.(brickKnobHold)
      // Flat-renderer OOM signal — the flat `uploadFrame` catches OOM in its OWN error scope and
      // would otherwise never notify. The bidirectional fallback in `handleRendererError` reads
      // this and swaps in the brick renderer. No-op on the brick renderer (its atlas OOM already
      // surfaces via the `onError` closure above).
      r.setOnOom?.(msg => handleRendererError(kindLabel, msg))
      // Brick renderer fetches asynchronously; a landed brick has to nudge the frame pump or
      // its bytes render one interaction late. Also refresh the residency snapshot — otherwise
      // the mini-map only updates on brick LAND (`setOnBrickLoaded`), and the "amber = fetching"
      // phase is invisible because `syncCacheState` only ever sees fetches that already
      // resolved. `syncCacheState` is a couple of linear walks; fine at rAF rate. No-op on the
      // flat renderer.
      r.setNeedsRedraw?.(() => { syncCacheState(); frame.redraw() })
      // Brick renderer only: grow `seenMax` from real data as bricks arrive — same discipline
      // the flat path runs in `pump`. Without it the contrast slider's ceiling stays at the
      // initial server-shipped `hi` and dragging `hi` below it locks the range.
      r.setOnBrickLoaded?.(perChannelMax => {
        seenMax.value = perChannelMax.map((v, c) => Math.max(seenMax.value[c] ?? 0, v))
        // Time-strip animation reads `resident.value` from `residentTimepoints()`. Bricks land
        // asynchronously, and the flat-path pump's `syncCacheState` calls don't run — refresh
        // here so the strip lights up as prefetch fills.
        syncCacheState()
      })
      // When a scrub past cold-cache advances the DISPLAYED t asynchronously (via the brick
      // scheduler auto-catch-up), sync `shownT` so overlays match. `showT` handles the
      // synchronous path directly; this covers the case where `show(t)` returned false and
      // residency finished later.
      r.setOnDisplayAdvanced?.(t => {
        if (shownT.value !== t) {
          shownT.value = t
          frame.redraw()
        }
      })
      // Per-writeBrick timings: only useful for save-blob analysis, kept gated on `?bench=1`.
      if (benchEnabled.value) {
        r.setOnBrickWritten?.((durationMs, bytes) => {
          benchWrites.value = [...benchWrites.value, {
            atMs: performance.now(), durationMs, bytes,
          }]
        })
      }
      // Per-frame GPU + sub-frame CPU timings: wired only when the Debug section is open (or
      // `?bench=1` is set). Wiring/unwiring lets the renderer skip the GPU query-set resolve
      // entirely when nothing is watching — Debug is a developer diagnostic surface, not
      // something a normal viewer session pays for. Delivered asynchronously (frame N+K).
      wireFrameTimings(r)
      // Capture THIS renderer so a later intentional destroy (kind swap in ensureRenderer) can
      // be told apart from an unexpected GPU loss: if `renderer.value` has already moved on, this
      // `.lost` resolution is the cleanup for OUR own destroy, not a driver crash. Same guard as
      // the tile branch above; see its comment for the 2D↔3D toggle regression this closes.
      const thisR = r
      void r.lost.then(info => {
        if (renderer.value !== thisR) return
        stopPlay()
        pump.cancel()
        for (const ac of aborts.values()) ac.abort()
        lostDevice.value = true
        error.value = 'The GPU dropped the connection: ' + (info?.message || 'unknown')
        vlog('error', 'Viewer lost the GPU device', info?.message || 'no reason given')
      })
    }
  })()
  try { await _rendererCreating } finally { _rendererCreating = null }
}

/**
 * Re-allocate for the current mode and z, then reload. Every cached texture goes: at a different depth
 * they are a different shape, and at a different z they hold different pixels. That is a full refetch —
 * ~4 s for a 181-frame plane movie, ~90 s for the volume — which is the honest cost of the switch and
 * the reason the plane view is the default rather than something you opt into.
 *
 * Handles both renderer types. Async because a mode swap can involve destroying the old device and
 * acquiring a new one; every caller either awaits or is fire-and-forget (the debounced pumps and the
 * chip/range handlers, all of which just want the effect to happen eventually).
 */
/** What the brick renderer fetches: the image's identity plus the mask on screen (`maskName`: preview,
 *  live store or the ticked one). No `labelName` when no mask is shown, so the brick loader skips label
 *  requests entirely on projects with no segmentation. */
function brickSource(): BrickSource {
  const vn = maskName.value
  const ms = maskStoreOf(vn)
  return {
    projectUid, imageUid,
    valueName: valueName.value || undefined,
    labelName: vn || undefined,
    labelStore: vn ? ms.store : undefined,
    labelStoreId: vn ? ms.storeId : undefined,
    liveSince: vn ? ms.liveSince : undefined,
    labelFiles: maskFilesOf(vn),
    // The rev flips on a same-store rewrite (task re-run overwrites `ccidSmoothed.ome.zarr` in place),
    // which the projectUid/imageUid/valueName identity can't detect on its own. `setBrickSource` treats
    // a rev change as an image switch and drops the atlas — same discipline as the tile atlas's
    // sourceId change.
    rev: cacheClearRev.value || undefined,
    labelRev: maskRev.value || undefined,
  }
}

/**
 * Point the renderer at the mask now on screen WITHOUT reallocating — the channels already on the GPU
 * stay. Tiles read `tileMaskSource` every draw; the brick renderer swaps its label atlases alone; the
 * flat renderer restamps its slots and the pump fetches each frame's mask by itself. The one reallocate:
 * the flat cache was budgeted without room for a mask and now needs one (a first preview on an image
 * with no segmentation).
 */
function applyMaskSource() {
  if (meta.value === null || maskSourceId.value === appliedMaskSource) return
  appliedMaskSource = maskSourceId.value
  if (useTiles.value) { frame.redraw(); return }
  const r = renderer.value
  if (!r) return
  if (r.setBrickSource) {
    r.setBrickSource(brickSource())
  } else {
    if (maskRoom.value && !allocatedMaskRoom) { void reallocate(); return }
    r.setLabelSource?.(maskSourceId.value)
    schedulePump(t.value)
  }
  frame.redraw()
}

async function reallocate(refit: boolean | ((fit: OrbitCamera) => OrbitCamera) = false) {
  const m = meta.value
  if (!m) return
  allocatedMaskRoom = maskRoom.value
  appliedMaskSource = maskSourceId.value
  allocatedBricks = bricksEnabled.value
  allocatedZDepth = zHeldDepth.value
  allocatedZLo = zHeld.value[0]
  // The VOLUME path is a hard boundary — mode/plane/depth change is a full refetch, everything on the
  // wire is for a shape we no longer want. The TILE path is progressive: a level swap keeps the atlas
  // (chunks are the same size at every level), keeps in-flight fetches (many will still be wanted at the
  // new viewport — `scheduleTilePump` selectively aborts what the new viewport does NOT want), and
  // keeps `shownT` so the overlay does not flash "Loading timepoint 0…" on every wheel notch. Without
  // this split, a burst of level swaps aborted every fetch mid-air and the pump got stuck retrying
  // aborted work — reported as "the loading got stuck and never returned".
  pump.cancel()
  tilePump.cancel()
  if (!useTiles.value) {
    for (const ac of aborts.values()) ac.abort()
    aborts.clear(); inflight.clear()
    shownT.value = -1
    hits.value = 0; misses.value = 0
    autoWin.value = []                     // Auto windows on what is loaded, so re-derive per plane
    waitingFor.value = -1
  }
  announce.value = true
  // Refit BEFORE `setImage`: `slabLevel` and `useTiles` react to `cam.dist`, so a stale distance
  // would allocate the pipeline for the wrong level (or the wrong pipeline entirely).
  const c = fitNow(m)
  fitDist.value = c.dist
  if (refit) cam.value = refit === true ? c : refit(c)

  await ensureRenderer()

  if (useTiles.value) {
    const tr = tileRenderer.value
    if (!tr) return
    const lvl = levelMeta(m, slabLevel.value)
    const nch = Math.min(m.nC, MAX_CHANNELS)
    // `sourceId` names the store the tiles are decoded from — `<imageUid>/<valueName>` — so the
    // tile atlas can tell a version swap on this image apart from a level swap or a channel/window
    // change. Without it, a fresh fetch key-collides with tiles decoded from the previous store and
    // the viewer serves old pixels. See `tileRenderer.setImage` docs.
    tr.setImage(m, slabLevel.value, effectiveCacheBytes.value,
                lvl?.chunkX ?? m.nX, lvl?.chunkY ?? m.nY, nch, tileSourceId())
    tr.setChannels(m.channels)
    tr.resize()
    applyLens()
    loadedLevel.value = slabLevel.value
    syncTileCacheState()
    scheduleTilePump()
    frame.redraw()
  } else {
    const r = renderer.value
    if (!r) return
    // The brick renderer allocates its label atlases for the mask on screen (and swaps them on its own
    // after); the flat one budgets each timepoint with room for a mask (`maskRoom`). P7: a preview
    // showing labels for THIS image counts, even without a picker selection.
    const wantLabels = r.setBrickSource ? !!maskName.value : maskRoom.value
    // `?bench=1`: reset the bench recorder BEFORE setImage so t0 stamps the actual boundary
    // between "nothing loaded" and "first user-visible frame". Any prior samples belonged to a
    // different image or a different mode swap and would poison the summary.
    if (benchEnabled.value) benchReset()
    r.setImage(m, effectiveCacheBytes.value, zHeldDepth.value,
               zHeld.value[0], wantLabels,
               renderNX.value, renderNY.value)
    r.setShownPlanes?.(zLoaded.value[0], zLoaded.value[1])
    // Channels/LUT: the renderer is freshly built (or its LUT texture was reset by a preceding
    // destroy). Without this, a mode-toggle swap (e.g. 2D→3D flat→brick) leaves the new
    // renderer's LUT at its zero-initialised state — the raycast accumulates zeros and the
    // canvas renders empty even though bricks are landing in the atlas.
    // On the initial load `loadVersion`'s post-restore `pushChannels()` also covers it; here
    // we make reallocate self-sufficient so the toggle path doesn't rely on that follow-up.
    r.setChannels(m.channels)
    applyLens()
    // Brick renderer only: give the fetch loop the base URL identity — projectUid, imageUid, vn.
    // No-op on the flat renderer via the optional chain. Flat only: the mask its slots should hold.
    r.setBrickSource?.(brickSource())
    r.setLabelSource?.(maskSourceId.value)
    // Brick scheduler floor = slabLevel (dropdown). SSE picks finer as user zooms in; over-fetch
    // on wide viewports is bounded by MAX_INTERSECT_BRICKS. See the slabLevel watcher above.
    r.setLevelFloor?.(slabLevel.value)
    loadedLevel.value = slabLevel.value
    r.setCapacity(settings.viewerCacheFrames || m.nT)
    r.setOrthographic(mode.value === 'plane' || settings.viewerVolumeProjection === 'ortho')
    r.setSteps(singlePlane.value ? 1 : spec.steps)
    syncCacheState()
    gotoT(t.value)
  }
}

/**
 * Reset a channel to the FULL bit range of the image — `[0, dtype_max]`. Deliberately not a
 * percentile / server-default restore: the semantics that make Reset useful is "put me back to
 * the raw sensor range so I can see what's actually there, unclipped". If a
 * user wants a smart window they hit Auto instead; Reset now can never LAND at Auto's numbers,
 * which was the redundancy that made both buttons look broken.
 */
function dtypeMax(): number {
  return (meta.value?.bytesPerVoxel ?? 2) >= 2 ? 65535 : 255
}
function resetContrast(c: number) {
  const m = meta.value
  if (!m) return
  m.channels[c].lo = 0
  m.channels[c].hi = dtypeMax()
  pushChannels()
}
/** Reset every channel to the raw bit range in one click — master pair to the per-channel button. */
function resetAllContrast() {
  const m = meta.value
  if (!m) return
  const hi = dtypeMax()
  for (let i = 0; i < m.channels.length; i++) {
    m.channels[i].lo = 0
    m.channels[i].hi = hi
  }
  pushChannels()
}
/** Auto-window a channel on the percentiles of the first frame/tile loaded — the ImageJ-style
 *  quick adjust. Feeds off `autoWin`, which is a one-shot per image (see `fetchTile` /
 *  `fetchTimepoint`) so consecutive presses land at the same place. Free — no refetch. */
function autoContrast(c: number) {
  const w = autoWin.value[c], m = meta.value
  if (!w || !m) return
  m.channels[c].lo = w.lo
  m.channels[c].hi = w.hi
  shrinkHiCeilingToAuto(c, w.max)
  pushChannels()
}
function autoAllContrast() {
  const m = meta.value
  if (!m) return
  const next = hiCeiling.value.slice()
  autoWin.value.forEach((w, c) => {
    if (!w || !m.channels[c]) return
    m.channels[c].lo = w.lo
    m.channels[c].hi = w.hi
    next[c] = Math.max(w.max, 1)
  })
  hiCeiling.value = next
  pushChannels()
}
/**
 * Auto is the pair to Reset — Reset grows the slider ceiling to the raw dtype range, Auto shrinks
 * it back to a data-appropriate range. Without this, after a Reset the ceiling stays at
 * dtypeMax forever and Auto's tight window (typically hi < 1% of dtypeMax on sparse microscopy)
 * lives in the leftmost sliver of the slider with no way back.
 * The `hiCeiling` monotone-grow watch would immediately raise this to the new `hi` if the shrink
 * target were smaller — but `w.max` is `>= w.hi` by construction, so this settles as written.
 */
function shrinkHiCeilingToAuto(c: number, wMax: number) {
  const next = hiCeiling.value.slice()
  next[c] = Math.max(wMax, 1)
  hiCeiling.value = next
}

// The top-percentile knob for Auto is a fetch-time computation. On change, recompute IN PLACE
// from the last-fetched buffers so pressing Auto right after picking a chip lands at the new
// percentile — the earlier "just clear it" approach silently no-op'd the button until the next
// scrub.
watch(() => settings.viewerAutoContrastPercent, () => { recomputeAutoWin() })

// Grow `hiCeiling` from every `ch.hi` we see — see the ref's docstring. All hi-writing paths
// (slider drag, Reset, Auto, autosave restore, undo) flow through `ch.hi = …`, so a single
// watch catches them and callers don't need to remember to grow the ceiling themselves.
watch(() => meta.value?.channels.map(c => c.hi) ?? [], his => {
  if (his.length === 0) return
  const cur = hiCeiling.value
  let changed = cur.length !== his.length
  const next = new Array<number>(his.length)
  for (let c = 0; c < his.length; c++) {
    const nv = Math.max(cur[c] ?? 0, his[c] ?? 0)
    next[c] = nv
    if (nv !== cur[c]) changed = true
  }
  if (changed) hiCeiling.value = next
}, { immediate: true })

// ── Lifecycle ────────────────────────────────────────────────────────────────────

// PY — per-image viewer props autosave. Legacy on-disk shape at
// `<task_dir>/data/<basename(zarr)>.json`, so an animation-card snapshot stays portable across
// viewers. The debounce is trailing so a slider/wheel gesture writes ONCE per settle, not per input
// event. `duringRestore` suppresses the echo when a load applies mutations that would otherwise
// trip these same watchers. See docs/todo/VIEWER_CONTROLS_SPLIT_PLAN.md → PY.
const propsSink = debouncedSave(async () => {
  const m = meta.value
  if (!m || !settings.viewerAutoSaveLayerProps) return
  const vs = captureViewState({
    meta: m, channels: m.channels, cam: cam.value,
    mode: mode.value, zPlane: zPlane.value, zRange: zRange.value,
    zWindow: { on: zWindowOn.value, half: zWindowHalf.value },
    t: t.value, valueName: valueName.value, lensPin: lensSavedPin.value,
    lens: { on: settings.viewerLens, rUm: settings.viewerLensRadiusUm, allFrames: lensAllFrames.value },
  })
  await saveViewerProps({ projectUid, imageUid, valueName: valueName.value || undefined }, vs)
}, { wait: 800 })

/**
 * Fetch meta for the current VERSION, allocate the right renderer (tile vs volume), and put the
 * first frame on screen. Called from `start()` (fresh window) AND from `changeVersion` (picker), so
 * every path through the viewer initialisation goes through here — one place that knows about tile
 * routing + PY restore + overlay/tracks kickoff. `refit` is true from `start` (no prior camera) and
 * false from `changeVersion` (the user's pose was for a related image and is worth carrying over).
 */
async function loadVersion(refit: boolean) {
  starting.value = 'Reading image'
  // quiet: both callers log a failure (vlog)
  let m: ViewerMeta
  try {
    m = await getJson<ViewerMeta>(metaUrl({ projectUid, imageUid, valueName: valueName.value }), { quiet: true })
  } catch (e) {
    // Self-heal a stale valueName pick that survived a re-import (which wipes and re-registers the
    // zarr store, leaving the persisted `cc.viewerImageVersion` or the frozen URL query pointing at
    // a name the server no longer knows). One retry with empty so the server resolves to active.
    if (!(e instanceof ApiError && e.status === 404 && valueName.value)) throw e
    settings.setImageVersion(imageUid, '')
    valueName.value = ''
    m = await getJson<ViewerMeta>(metaUrl({ projectUid, imageUid, valueName: '' }), { quiet: true })
  }
  // A fresh image arrives all-on; still one channel if one-at-a-time is on.
  applySolo(m)
  meta.value = m
  // What the server RESOLVED, so the picker shows the active version rather than an empty box. Only
  // when we asked for nothing in particular — otherwise this is already what we asked for.
  valueName.value ||= m.valueName ?? ''
  // Snapshot the server's contrast + LUTs so Reset Contrast has a target that survives every drag.
  initialContrast.value = m.channels.map(ch => ({ lo: ch.lo, hi: ch.hi }))
  initialLUTs.value = m.channels.map(ch => ch.lut.map(stop => [...stop]))
  // Distinct colours is a preference (default on): apply it before the first frame is allocated.
  if (distinctChannelColours.value) applyChannelColours(m, true)
  // Plane is the default in EVERY case. It's what plays, it's cheaper, and it's the view the pyramid
  // was wired for. 3D is opt-in via the View chip — the honest cost belongs behind a click.
  mode.value = 'plane'
  // Consult the per-set 3D flag directly as a DEFAULT before reallocate. The show3D watcher below
  // is suppressed while `starting` is truthy to avoid a mid-loadVersion reallocate race — the
  // watcher fires when `setUid` becomes valid on the meta assignment above, DURING the
  // `await loadViewerProps` boundary below, and would call reallocate a second time. The primary
  // reallocate then destroys the atlas the watcher's reallocate just built, and Vulkan can OOM
  // on the second createTexture before it has reclaimed the first (observed on
  // XcPcu8/LUkCpP: `Brick atlas: vkAllocateMemory failed with VK_ERROR_OUT_OF_DEVICE_MEMORY`
  // on initial open, worked on every subsequent manual 2D/3D toggle). Saved.mode still wins
  // when present (applied below).
  if (setUid.value && settings.getShow3D(setUid.value)) mode.value = 'volume'
  zPlane.value = Math.floor(Math.max(m.nZ - 1, 0) / 2)
  zRange.value = [0, Math.max(m.nZ - 1, 0)]
  zWindowOn.value = false
  autoWin.value = []                     // a different version has its own distribution
  seenMax.value = []
  hiCeiling.value = []                   // sibling of seenMax — a new image starts a fresh ceiling
  channelSamples.value = null            // histogram bars belong to the previous image's pixels
  lastFetchedBufs.value = null           // …and so do the buffers a tile's hidden channels fall back to
  // Fit BEFORE reallocate: `useTiles` and `slabLevel` derive from `cam.dist`, so a stale dist=1
  // would allocate the wrong pipeline for a big image. `fitDist` is seeded here so the reset button
  // works even if a saved camera pose is later restored on top.
  const fit = fitNow(m)
  cam.value = fit
  fitDist.value = fit.dist
  // PY — read saved viewer props BEFORE the reallocate, so pipeline-selecting fields (mode, zPlane,
  // zRange) are the RESTORED ones by the time `ensureRenderer` picks tile vs volume. If we let
  // reallocate run first on defaults and then applied a restored `mode = 'volume'`, the tile
  // pipeline picked for a whole-slide plane would be wrong and would need a second reallocate.
  // Post-alloc bits (channels, camera pose, T) go through `duringRestore` AFTER, since they don't
  // change which renderer gets built. See docs/todo/VIEWER_CONTROLS_SPLIT_PLAN.md → PY.
  const saved = settings.viewerAutoSaveLayerProps
    ? await loadViewerProps({ projectUid, imageUid, valueName: valueName.value || undefined })
    : null
  if (saved) {
    propsSink.duringRestore(() => {
      applyViewState(saved, m, {
        applyChannel: () => { /* deferred to the post-alloc apply below */ },
        applyCamera:  () => { /* deferred */ },
        applyMode:    md => { mode.value = md },
        applyZ:       (zp, zr) => {
          // Clamp restored z-state to THIS image's depth. A saved zRange from an image with a
          // deeper stack (or an off-by-one leaked into persistence) would otherwise flow through
          // as `zRange[1] = m.nZ`, making `zDepth = m.nZ + 1` and every brick payload get
          // rejected on shape mismatch.
          // Same clamp discipline `applyT` already has for t.
          const maxZ = Math.max(m.nZ - 1, 0)
          zPlane.value = Math.max(0, Math.min(zp, maxZ))
          zRange.value = [Math.max(0, Math.min(zr[0], maxZ)), Math.max(0, Math.min(zr[1], maxZ))]
        },
        applyZWindow: (on, half) => {
          zWindowOn.value = on
          zWindowHalf.value = zWindowDraft.value = Math.max(1, Math.min(half, Math.floor(m.nZ / 2) || 1))
        },
        // level-0 px on the tissue — no pipeline effect, but tile mode has no post-alloc restore
        applyLensState: ls => { settings.viewerLens = ls.on; settings.viewerLensRadiusUm = ls.rUm; lensAllFrames.value = !!ls.allFrames },
        applyLensPin: restoreLensPin,
        applyT:       () => { /* deferred — T is post-alloc, no pipeline effect */ },
      })
    })
  }
  // `reallocate(false)` creates the right renderer (tile vs volume via `ensureRenderer`), sets
  // image, sets channels, and kicks off the first fetch. Same code the mode-swap path uses, so the
  // two entry points cannot drift apart.
  await reallocate(false)
  // Post-alloc restore: channels + camera + T. Only applies to volume mode — tile mode has no
  // per-channel contrast surface or camera pose hooked into the sink today (VIEWER_TILES_PLAN.md →
  // open). Wrapped in `duringRestore` again so the autosave watchers below don't echo it back.
  const r = renderer.value
  const tBeforeRestore = t.value
  if (r && saved) {
    propsSink.duringRestore(() => {
      applyViewState(saved, m, {
        applyChannel: (c, patch) => {
          const ch = m.channels[c]; if (!ch) return
          if (patch.lo !== undefined) ch.lo = patch.lo
          if (patch.hi !== undefined) ch.hi = patch.hi
          if (patch.visible !== undefined) ch.visible = patch.visible
          if (patch.lens !== undefined) ch.lens = patch.lens
          // A saved toggle colour follows the toggle (already applied above); a picked one wins —
          // otherwise every image opened before the default flipped would keep its old colours.
          if (patch.hex && !isToggleChannelHex(patch.hex, initialLUTs.value[c], distinctChannelHexes(c + 1)[c]))
            ch.lut = lutFromHex(patch.hex)
        },
        applyCamera: c => { cam.value = { ...c } },
        applyMode:   () => { /* handled pre-alloc */ },
        applyZ:      () => { /* handled pre-alloc */ },
        applyT:      tp => { if (tp < m.nT) t.value = Math.max(0, Math.floor(tp)) },
      })
    })
    applySolo(m)     // restored visibility can carry several channels; one-at-a-time still wins
    pushChannels()   // channel mutations landed on `m.channels` — push them to the LUT texture
    // Reallocate's `gotoT` already fired for the PRE-restore t (usually 0). If the restore moved
    // t (usually because the panel remembered a mid-timecourse frame), kick a fresh pump so the
    // frame the user actually wants doesn't wait until they nudge a control. Without this, the
    // still-overlay reads "Loading timepoint N…" forever — the fetches for 0..prefetch fired
    // but the restored t never got its turn.
    if (t.value !== tBeforeRestore) gotoT(t.value)
  }
  if (refit) { /* nothing more — fitDist already seeded, cam already fit */ }
  starting.value = ''
  // After the first frame is on its way: overlays + track ribbons are separate, small requests and
  // must not delay the pixels. Tissue thumbnail for whole-slide (tile) view is the same idea.
  void loadOverlays()
  void loadTracks()
  // Also fired by its watcher on `starting`; this call just makes the open-in-2D order explicit.
  void loadOverviewThumbnail()
}

// Autosave triggers — every watcher settles into one write per debounce window. `deep` on channels
// because `pushChannels` mutates `meta.value.channels[c].{lo,hi,visible,lut}` in place.
watch(() => meta.value?.channels, () => propsSink.schedule(), { deep: true })
watch(cam,       () => propsSink.schedule(), { deep: true })
watch(mode,      () => propsSink.schedule())
watch(zPlane,    () => propsSink.schedule())
watch(zRange,    () => propsSink.schedule())
watch([zWindowOn, zWindowHalf], () => propsSink.schedule())
watch(t,         () => propsSink.schedule())
watch(valueName, () => propsSink.schedule())
watch([lensSavedPin, () => settings.viewerLens, () => settings.viewerLensRadiusUm, lensAllFrames], () => propsSink.schedule())

// `settings.setShow3D` (QuickMovie's 3D option, or another window via the `cc.viewerSetPrefs` bag sync —
// see `utils/viewerBagChannel.ts`) drives THIS viewer's mode: watch the setter's derived value here. Guarded on a real change to
// avoid re-entrant loops with `onModeChange` (chip → setShow3D).
//
// `starting.value` guard: during loadVersion, the trigger for this watcher is `setUid` becoming
// valid on the fresh image's meta — but loadVersion is about to run the primary reallocate itself
// and already consults `getShow3D` to seed the default mode. Firing here would race the primary
// reallocate: destroy its just-built atlas, then Vulkan OOMs on the second createTexture before
// the first is reclaimed. Live panel-toggle flips still
// fire because `starting.value` is `''` by then.
watch(() => setUid.value ? settings.getShow3D(setUid.value) : null, want => {
  if (want === null || starting.value) return
  const next: 'plane' | 'volume' = want ? 'volume' : 'plane'
  if (mode.value !== next) switchMode(next)
})

/** 2D↔3D keeps the place you were looking at and the zoom (`carryCamera`) — a refit here sent the
 *  view back to the whole image and the region had to be found again. */
function switchMode(next: 'plane' | 'volume') {
  const from = cam.value, fromFit = fitDist.value
  mode.value = next
  return reallocate(fit => carryCamera(from, fromFit, fit, ZOOM_BAND[next]))
}

/** View chip handler — flip the popup's mode AND reverse-sync to the panel's per-set setting so
 *  the two stay in lockstep (`settings.getShow3D` on the panel side, the watcher above on this
 *  side). The watcher short-circuits when `mode` already matches, so this write can't loop. */
function onModeChange(v: 'plane' | 'volume'): void {
  switchMode(v)
  if (setUid.value) settings.setShow3D(setUid.value, v === 'volume')
}

// ── Labels-vs-image dim mismatch → sidebar flag ─────────────────────────────
// A mask store segmented on a DIFFERENT image version (drift-expanded / cropped) keeps its old
// spatial dims; overlaying it on the current image version either
// mis-strides the label texture (silent wrong render — see volumeRenderer.uploadFrame's
// `bytesPerRow = imageNX * LABEL_BPV`) or trips the frontend shape guard ("Slab is AxBxC but
// XxYxZ was asked for"). Meta now carries per-vn L0 dims (`labelDims`); publish the mismatch set
// so "On the image" can flag the offending rows — the fix from #814 does
// not cover this case (a version SWITCH has a different URL, so the cache-bust never fires) and
// resample-to-fit would render a spatially-shifted overlay (see commit message).
// Also keyed on `labelDims` itself: a task-done that changed nothing drawn swaps it in place (no
// new `meta.value`), and a new segmentation from another version must still be flagged.
watch([meta, () => meta.value?.labelDims, () => meta.value?.labelFiles], ([m]) => {
  if (!m || !imageUid) return
  const dims = m.labelDims ?? {}
  const mismatched: string[] = []
  const byVn: Record<string, { nX: number; nY: number }> = {}
  for (const [vn, d] of Object.entries(dims)) {
    if (d.nX !== m.nX || d.nY !== m.nY) {
      mismatched.push(vn)
      byVn[vn] = { nX: d.nX, nY: d.nY }
    }
  }
  const shortLevels: Record<string, { nLevels: number; imageLevels: number }> = {}
  for (const vn of Object.keys(dims)) {
    const short = labelLevelsShort(m, vn)
    if (short) shortLevels[vn] = short
  }
  viewerStore.setLabelsDimMismatch({
    imageUid, valueName: valueName.value || (m.valueName ?? ''),
    imageNX: m.nX, imageNY: m.nY, mismatched, byVn, shortLevels, labelFiles: m.labelFiles ?? {},
  })
}, { immediate: true })

// ── Task-preview integration (P7) ─────────────────────────────────────────────
// One scheduler per this specific emit: pan/zoom fires per frame, but the preview API is expensive
// and its own store already debounces. This coalesces bursts so the store doesn't schedule per event.
const publishRegionSink = debouncedLatest<void>(async (_v, isCurrent) => {
  if (!isCurrent()) return
  const m = meta.value
  const c = canvas.value
  if (!m || !c) { viewerStore.setVisibleRegion(null); return }
  const region = computeVisibleRegion({
    view: cameraViewL0(cam.value, m, Math.max(1, c.clientWidth), Math.max(1, c.clientHeight)),
    box: previewRegionBox.value,
    imageW: m.nX, imageH: m.nY,
    // The ±n window's centre in 3D too — it IS where the user is looking, unlike mid-stack.
    currentZ: mode.value === 'plane' || zWindowActive.value ? zPlane.value : Math.floor((m.nZ - 1) / 2),
    currentT: t.value,
    ndisplay: mode.value === 'plane' ? 2 : 3,
  })
  // With a box, a pan publishes the same region — don't wake the preview for nothing.
  if (JSON.stringify(region) === JSON.stringify(viewerStore.visibleRegion)) return
  viewerStore.setVisibleRegion(region)
}, { wait: 100 })

watch([() => cam.value.panX, () => cam.value.panY, () => cam.value.dist, () => cam.value.roll,
       zPlane, t, mode, meta, zWindowActive, previewRegionBox],
      () => publishRegionSink.schedule(undefined))

// ── Publish a viewState alongside the visibleRegion ──────────────────────────
// Same signal set + same debounce as the region sink — a keyframe capture (AnimationPanel) or a
// title-card reader is a downstream subscriber of the SAME viewer state the region publishes,
// so they should coalesce identically. Shape lives in `utils/viewer/viewState.ts` so a bug in the
// arithmetic is a unit-test failure rather than a rendered-mp4 discovery. Emits `null` when meta /
// canvas aren't ready — same guard as the region sink.
/** The view on screen now, at timepoint `atT` (the slider's `t`, or `shownT` — the frame drawn), or
 *  null before meta and canvas are ready. One builder for the store, Share and the MCP. */
function liveViewState(atT: number = t.value): ViewerViewState | null {
  const m = meta.value
  const c = canvas.value
  if (!m || !c) return null
  return buildViewState({
    cam: cam.value, meta: m, t: atT, zPlane: zPlane.value, zLoaded: zLoaded.value,
    ndisplay: mode.value === 'plane' ? 2 : 3,
    canvasW: Math.max(1, c.clientWidth), canvasH: Math.max(1, c.clientHeight), viewHalfAngle: VIEW_HALF_ANGLE,
    perspective: settings.viewerVolumeProjection === 'persp',
    lens: recordedLens(),
  })
}
const publishViewStateSink = debouncedLatest<void>(async (_v, isCurrent) => {
  if (!isCurrent()) return
  viewerStore.setViewState(liveViewState())
}, { wait: 100 })

// Watch the SAME signals as the region sink, PLUS the per-channel contrast/visibility, because
// contrast_limits + visible are the two layer fields the offline renderer reads. `meta.channels`
// mutations in place fire meta reactively; the deep watch on channels catches the lo/hi updates
// that don't replace the array reference.
watch([() => cam.value.panX, () => cam.value.panY, () => cam.value.dist,
       () => cam.value.yaw, () => cam.value.pitch, () => cam.value.roll,
       zPlane, zLoaded, t, mode, meta, () => settings.viewerVolumeProjection],
      () => publishViewStateSink.schedule(undefined))
watch(() => meta.value?.channels?.map(ch => `${ch.name}|${ch.visible}|${ch.lens}|${ch.lo}|${ch.hi}`).join(','),
      () => publishViewStateSink.schedule(undefined))
// The lens is in the published state (`lens`) — a recording draws it where it was left.
watch([lensOn, lensAt, lensRadiusPx], () => publishViewStateSink.schedule(undefined))
// Canvas size is a viewState field (`canvas.width/height`), which the movie surfaces read as the
// size fields' placeholder. Without this a popout resize wouldn't refresh the placeholder — the
// existing watchers only cover cam / t / z / mode / meta / channel changes, and `usePlotResize` owns
// only its own render loop. Dedicated observer; the sink is `debouncedLatest`, so multiple sources
// coalesce.
let publishResizeObs: ResizeObserver | null = null
onMounted(() => {
  if (!canvas.value || typeof ResizeObserver === 'undefined') return
  // The preview region too: it is the canvas's rectangle of the image, so a resize changes it.
  publishResizeObs = new ResizeObserver(() => {
    publishViewStateSink.schedule(undefined)
    publishRegionSink.schedule(undefined)
  })
  publishResizeObs.observe(canvas.value)
})
onUnmounted(() => { publishResizeObs?.disconnect(); publishResizeObs = null })

// ── Consume a pending viewState from the AnimationPanel ──────────────────────
// AnimationPanel writes a `PendingViewState` when the user clicks a keyframe (Sync viewer on) or
// toggles Sync while a keyframe is selected. We convert the viewer-shaped snapshot back to the
// orbit-camera form via the SAME `applyViewStateToBrowser` reader the unit tests exercise, then
// apply — mutating cam / t / zPlane / mode / channels in place so the existing renderer paths
// (`pushChannels`, `frame.redraw`) handle the actual GPU update. Value is a signal, not a queue:
// the publisher immediately re-emits from the applied state, which is exactly what the user
// wants (the animation page's next capture would see the new state anyway).
// Track highlight sync — a Show press on the timeline writes viewerStore.trackHighlight, and the
// per-vn source in `rebuildOverlays` reads it. `updateId` is monotonic (see setTrackHighlight),
// so two identical Shows still trigger the watcher. The rebuild is cheap (filterPayloadByTracks
// on the cached payload, then buildMultiTrackBuffer), so no debounce needed.
watch(() => viewerStore.trackHighlight?.updateId ?? null, () => rebuildOverlays())

// Pick highlight sync — a click / rect-pick / cockpit chip-drop mutates `/Pick selection` and the
// cockpit publishes an updated `viewerStore.pickHighlight`. The per-frame path picks up the new
// buffer contents on the NEXT draw, but nothing else kicks a draw when only the highlight changed
// (camera, t, and z all stayed put). Kick one here so the outline redraws immediately instead of
// hanging on the previous pick until the user touches the viewer.
watch(() => viewerStore.pickHighlight?.updateId ?? null, () => frame.redraw())
// The viewer's own pick selection (`useViewerPickSelection`): the dots re-dim, the outline redraws.
watch(pickSelection, () => rebuildOverlays())

// Re-fires on updateId change (a fresh setPendingViewState arriving through the store setter or the
// storage bridge) AND on meta/canvas becoming ready — the store may seed pendingViewState from
// localStorage on init (an openViewerWindow handoff wrote it before the popup mounted), and the
// apply has to happen once the renderer's ready, not when the ref was seeded. `immediate: true` so
// a fresh popup with a seed applies as soon as meta and canvas resolve; the guard bails otherwise.
// Not while `starting`: the image's own saved view is restored after `meta` lands, across an await —
// a pending applied in that gap (a lens figure's Open on a fresh window) was then overwritten by it,
// camera and pin, and only a second Open stuck. `starting` clears once that restore is done.
watch(() => [viewerStore.pendingViewState?.updateId, !!meta.value, !!canvas.value, !!starting.value] as const, async () => {
  const pending = viewerStore.pendingViewState
  if (!pending || starting.value) return
  const m = meta.value
  const c = canvas.value
  if (!m || !c) return
  // imageUid filter — Kiwi Refocus / Blackboard attachment set this so a popup showing a
  // DIFFERENT image drops the pending. Zoom-to-source / keyframe apply omit it (the caller
  // already opened the target popup by name via openViewerWindow).
  if (pending.imageUid && pending.imageUid !== imageUid) return
  const applyingId = pending.updateId
  const focus = pending.focus
  // A Kiwi ref's pinned lens (2D): restore the view centred on it, then pin it there again below.
  const refLens = pending.lens && mode.value === 'plane' ? pending.lens : null
  // a lens is always centred: its saved view (a lens figure's look — channels, zoom) is the base, but
  // the camera it was saved with was wherever the user was when they clicked, not on the lens
  const saved = pending.viewState as ViewerViewState | undefined
  const vs = refLens ? lensFocusView(saved ?? liveViewState(), refLens, focus?.t ?? t.value) : saved

  if (vs) {
    // Full restore path — Zoom-to-source, keyframe apply, and a modern capture Refocus.
    const canvasH = Math.max(1, c.clientHeight)
    const applied = applyViewStateToBrowser({
      vs, meta: m, currentCam: cam.value, canvasH, viewHalfAngle: VIEW_HALF_ANGLE,
    })

    // Per-channel state first so the reallocated GPU pipeline picks up the visibility / contrast on
    // the next fetch — same order the initial mount uses (contrast/vis applied around reallocate).
    for (const src of applied.channels) {
      const dst = m.channels.find(ch => ch.name === src.name)
      if (!dst) continue
      dst.lo = src.lo
      dst.hi = src.hi
      dst.visible = src.visible
    }
    // An explicit view asking for several channels outranks one-at-a-time, as "All on" does.
    if (m.channels.filter(ch => ch.visible).length > 1) soloChannel.value = false

    // Camera pose is cheap — one write + a redraw; the draw loop reads `cam.value` inside.
    cam.value = applied.cam

    // Mode switch (2D ↔ 3D) needs a `reallocate` — the tile vs volume renderer chain is picked at
    // that moment (`ensureRenderer`). A bare `mode.value = ...` writes the ref but leaves the wrong
    // renderer active, which is what the user hit: controls updated but the canvas never redrew
    // because the plane renderer's watchers didn't fire for the new mode.
    const modeChanged = mode.value !== (applied.ndisplay === 3 ? 'volume' : 'plane')
    const bricksBefore = bricksEnabled.value
    mode.value = applied.ndisplay === 3 ? 'volume' : 'plane'

    // The planes the view had loaded: its ±n window, or its 3D Depth crop (`zControlsForLoaded`).
    // A snapshot without them leaves both as they are.
    let zChanged = false
    if (applied.zRange) {
      const zc = zControlsForLoaded(mode.value, applied.zPlane, applied.zRange, m.nZ)
      // the ± slider's own bound, as `commitZWindow` / the props restore clamp it
      zc.window.half = Math.min(zc.window.half, zWindowMax.value)
      if (zc.window.on !== zWindowOn.value || (zc.window.on && zc.window.half !== zWindowHalf.value)) {
        zWindowOn.value = zc.window.on
        if (zc.window.on) zWindowHalf.value = zWindowDraft.value = zc.window.half
        zChanged = true
      }
      if (zc.depth && (zc.depth[0] !== zRange.value[0] || zc.depth[1] !== zRange.value[1])) {
        zRange.value = zc.depth
        zChanged = true
      }
    }

    // z uses the canonical `stepZ` (writes the ref + schedules the reallocate pump); a bare
    // `zPlane.value = …` moves the number but leaves the tile atlas / volume texture on the old
    // plane. `gotoT` is the canonical t-setter for the same reason: it schedules the tile pump or
    // the timepoint pump depending on the render path, then redraws. A mode or window/Depth change
    // reallocates anyway, so the plane rides along on it — once: when the change flipped
    // `bricksEnabled`, its own watcher does the reallocate (see `commitZWindow`).
    if (modeChanged || zChanged) {
      zPlane.value = applied.zPlane
      if (modeChanged || bricksEnabled.value === bricksBefore) await reallocate(false)
    } else if (zPlane.value !== applied.zPlane) {
      stepZ(applied.zPlane)
    }

    if (t.value !== applied.t) gotoT(applied.t)
    pushChannels()
  } else if (focus) {
    // Seek-only path — legacy captures without `viewStateSnapshot`. Nudge t / z; leave camera,
    // channels, mode alone (a Refocus that reset those would erase the user's current view).
    if (typeof focus.t === 'number' && focus.t < m.nT && focus.t !== t.value) gotoT(focus.t)
    if (typeof focus.z === 'number' && focus.z < m.nZ && focus.z !== zPlane.value) zPlane.value = focus.z
  }

  if (refLens) {
    if (typeof focus?.z === 'number' && focus.z < m.nZ && focus.z !== zPlane.value) stepZ(focus.z)
    try { placeLens(refLens, null) } catch (e) { console.warn('[lens] could not pin the ref\'s lens', e) }
    // a lens figure's look: the segmentation, populations, tracks and graphs it was found with
    if (refLens.look) applyLensLook(refLens.look as LensLook, imageUid, setUid.value, settings)
  }

  // Reshow the frozen capture on top of the live view. Same pathway as the module-page reshow
  // (SummaryCanvas etc): mount CaptureViewSurface so the pencil chip → re-annotate → append-chain
  // route is present here too. The live viewer is still restored underneath (viewState / focus
  // above); the capture surface just sits over it. Fetching the envelope is one extra round-trip,
  // but it's the only way to get the PNG data URL to the popup — `setPendingViewState` crosses
  // windows via localStorage and can't carry a base64 frame reliably.
  const overlay = pending.overlay as { captureId: string, marks: OverlayMark[] } | undefined
  if (overlay?.captureId && projectUid) {
    const env = await fetchCaptureEnvelope(projectUid, overlay.captureId)
    if (env && env.frame) {
      const addr = resolveStoredAddress(env.address, projectUid)
      captureView.value = {
        captureId: env.captureId,
        frameDataUrl: env.frame,
        overlay: env.overlay,
        address: addr,
        addressLine: drawAddressLine.value,
        viewStateSnapshot: env.viewStateSnapshot,
        landscape: env.landscape as LandscapeResult | null,
        notes: env.notes,
      }
    }
  }

  // Consume the seed so a popup reload doesn't silently re-apply it. Idempotent: if a fresh
  // pending arrived mid-apply, `consumePendingViewState` sees a different `updateId` and no-ops.
  viewerStore.consumePendingViewState(applyingId)
}, { immediate: true })

// Open image → the store. Published from meta so `zarrPath`/`taskDir` reach the browser through the
// same route as the pixels: the meta response is the one authoritative resolution of an image
// version.
watch(meta, m => {
  if (!m) { viewerStore.setOpenImage(null); return }
  viewerStore.setOpenImage({
    projectUid, imageUid,
    valueName: m.valueName ?? valueName.value ?? '',
    zarrPath: m.zarrPath ?? '',
    taskDir: m.taskDir ?? '',
    nLevels: m.levels?.length ?? 1,
    labelNames: m.labelNames ?? [],
    trackNames: cellTableNames(),
    branchNames: m.branchNames ?? [],
    spatialGraphNames: m.spatialGraphNames ?? [],
    regionEdgeNames: m.regionEdgeNames ?? [],
  })
})

// The provenance chip (VwHeader) and `useViewerAutoUpdate` write `cc.viewerImageVersion` via
// `settings.setImageVersion`; a write from the main window rehydrates here through the storage
// bridge. Watch the getter so any change calls `changeVersion`. Skip when the value matches (initial rehydrate on mount, echo from our own writes).
watch(() => settings.getImageVersion(imageUid), vn => {
  if (vn && vn !== valueName.value) void changeVersion(vn)
})

/**
 * Switch version. Everything in flight is for the OLD pixels, so it is abandoned rather than allowed
 * to land in the new textures — a slab that arrives after the switch has the right shape and the
 * wrong content, which renders as a plausible image of something else.
 */
async function changeVersion(vn: string) {
  if (vn === valueName.value) return
  pump.cancel()
  tilePump.cancel()
  for (const ac of aborts.values()) ac.abort()
  aborts.clear(); inflight.clear()
  for (const ac of tileAborts.values()) ac.abort()
  tileAborts.clear()
  shownT.value = -1
  announce.value = true
  hits.value = 0; misses.value = 0
  waitingFor.value = -1
  valueName.value = vn
  try { await loadVersion(false) }
  catch (e) {
    error.value = e instanceof Error ? e.message : String(e)
    vlog('error', 'Viewer version ' + vn + ': ' + error.value)
    starting.value = ''
  }
}

async function start() {
  heldAfterCrash.value = false
  error.value = ''
  // Fresh attempt gets a fresh classification — Try again should not be locked into a fallback by
  // an earlier OOM that may not repeat (a lingering allocation from a killed tab, another app
  // freeing VRAM). Both fallback directions re-arm on the next OOM if it happens again.
  bricksForcedByOom.value = null
  flatForcedByOom.value = null
  try {
    starting.value = 'Checking the GPU'
    // ASKED BEFORE ANYTHING IS BUILT. `probeWebGpu` never throws — every failure is a report field —
    // so an adapter that cannot do what the viewer needs becomes a sentence here rather than a blank
    // canvas three steps later. It is the same probe as Settings → Diagnostics, so the two can never
    // disagree about this machine.
    const probe = await probeWebGpu()
    if (probe.verdict === 'unavailable') {
      error.value = probe.reason
      vlog('error', 'Viewer will not start: ' + probe.reason)
      starting.value = ''
      return
    }
    if (probe.verdict === 'reduced') vlog('warn', 'Viewer: ' + probe.reason)
    void collectGpuDiagnostics().then(d => {
      gpuDiag.value = d
      const names = groupAdapterDiags(d.adapters).map(r => `${r.prefs.join('/')}: ${r.text}`).join(' | ')
      vlog('info', 'Viewer GPU adapters — ' + names, JSON.stringify(d))
    })
    // Prime `stableAdapterReport` from the probe BEFORE any renderer is constructed. Without this,
    // `bricksEnabled`'s first classification uses the static-floor budget (1.5 GB), which said
    // "brick" for ldYr8J-plane's 1.75 GB working set — and once the brick renderer was up, the
    // adapter-derived budget (2 GB Auto) flipped it to "flat", destroying the brick, which fell
    // through to the static floor again, which said "brick", … a double-reallocate cascade that
    // sometimes left the flat pump inert. Seeding from the probe collapses that to a single
    // renderer creation with the correct classification. The probe already has the same limits +
    // `looksDiscrete` verdict `acquireGpuDevice` reports (both use `classifyAdapter`), so the two
    // paths agree by construction.
    if (probe.adapterFound && probe.limits && stableAdapterReport.value === null) {
      stableAdapterReport.value = {
        maxTextureDimension3D: probe.limits.maxTextureDimension3D,
        maxBufferSize: probe.limits.maxBufferSize,
        looksDiscrete: probe.looksDiscrete,
        subgroupMinSize: probe.subgroupMinSize,
        hasTimestamps: probe.hasTimestamps,
        name: probe.name,
        // The Settings-diagnostic probe doesn't have a device to test binding_array against —
        // the renderer path (`acquireGpuDevice`) fills this in with the real answer as soon as
        // the viewer opens. False here is the safe pre-answer default: it means the atlas sizer
        // clamps to N=1 until the renderer refreshes the report, which matches today's Chromium
        // ceiling. See WEBGPU_MULTI_ATLAS_PLAN.md → Decision 6.
        bindingArraySupported: false,
      }
    }

    // The breadcrumb goes down BEFORE the device is created, because that is the line the driver dies
    // on. Cleared when a frame is on screen, not here.
    markViewerAttempt(imageUid)
    // `loadVersion(true)` does the whole "meta → renderer → setImage → PY restore → first fetch"
    // sequence. It logs the adapter (via `reallocate` → `ensureRenderer`) and kicks off overlays,
    // tracks and (for whole-slide) the overview thumbnail. Same code the picker's version-swap uses.
    await loadVersion(true)
    const active = renderer.value ?? tileRenderer.value
    if (active) {
      const named = adapterNameText(active.adapter.name)
      const gpuDetail = `maxTextureDimension3D=${active.adapter.maxTextureDimension3D}, `
        + `timestamp-query=${active.adapter.hasTimestamps}` + (named ? '' : ', adapter reports no name')
      const gpuLine = 'Viewer GPU: ' + (named
        || (active.adapter.looksDiscrete ? 'looks discrete' : 'looks integrated'))
      vlog(active.adapter.looksDiscrete ? 'info' : 'warn', gpuLine, gpuDetail)
      console.info(gpuLine, gpuDetail)
    }
  } catch (e) {
    error.value = e instanceof WebGpuUnavailable
      ? e.message + ' — the viewer needs WebGPU'
      : (e instanceof Error ? e.message : String(e))
    vlog('error', 'Viewer failed to start: ' + error.value,
         e instanceof Error ? e.stack : undefined)
    clearViewerAttempt()          // it failed in a way we could catch: not the crash this guards
    starting.value = ''
  }
}

onMounted(() => {
  if (!projectUid || !imageUid) { error.value = 'No image — open one with its ↗ in the image table'; return }
  if (viewerCrashedLastTime(imageUid)) {
    heldAfterCrash.value = true
    void probeWebGpu().then(p => {
      heldProbe.value = p.reason + (adapterNameText(p.name) ? ' — ' + adapterNameText(p.name) : '')
      vlog(p.verdict === 'ready' ? 'info' : 'warn', 'Viewer held after a crash: ' + heldProbe.value)
    })
    return
  }
  void start()
})

/**
 * Keyboard, on the WINDOW rather than the canvas: this is a bare popup whose whole content is the
 * viewer, so demanding that the canvas be focused first would make the shortcuts feel broken. Skipped
 * while a field or a slider has focus, or space would type into a text box and the arrows would fight
 * the slider they are meant to be an alternative to.
 */
function onKey(e: KeyboardEvent) {
  const el = e.target as HTMLElement | null
  if (el && (el.isContentEditable || /^(INPUT|TEXTAREA|SELECT)$/.test(el.tagName))) return
  if (e.key === ' ') { e.preventDefault(); togglePlay(); return }
  // an Escape a popover or dialog on top already took is not the ruler's (utils/topmostSurface.ts)
  if (e.key === 'Escape' && ruler.value && !e.defaultPrevented) { ruler.value = null; return }
  // the ROIs section open: Up / Down step through its list (it takes them from a solo channel)
  if (openSection.value === 'rois' && roiSection.value && (e.key === 'ArrowUp' || e.key === 'ArrowDown')) {
    e.preventDefault()
    roiSection.value.step(e.key === 'ArrowUp' ? -1 : 1)
    return
  }
  // …and A / R / F / U / 1–9 review the ROI on screen
  if (openSection.value === 'rois' && roiSection.value?.onKey(e)) { e.preventDefault(); return }
  if (soloChannel.value && (e.key === 'ArrowUp' || e.key === 'ArrowDown')) {
    e.preventDefault()
    stepSolo(e.key === 'ArrowUp' ? -1 : 1)
    return
  }
  const step = e.key === 'ArrowRight' ? 1 : e.key === 'ArrowLeft' ? -1 : 0
  if (step === 0 || nT.value <= 1) return
  e.preventDefault()
  stopPlay()
  gotoT(Math.max(0, Math.min(nT.value - 1, t.value + step)))
}
onMounted(() => window.addEventListener('keydown', onKey))

/**
 * `?bench=1`: watch `PerformanceResourceTiming` entries for slab responses and add their
 * transferred bytes to the recorder. This catches BOTH renderers without a hook in either —
 * flat fetches, brick image bricks and brick label bricks all hit `/api/viewer/slab`. Kept
 * outside the resource-timing buffer default (which is bounded); listen live and read
 * `transferSize` per entry. `transferSize` is zero for a cache hit, which is the honest
 * network cost (repeat scrubs shouldn't inflate the fetch tally).
 */
let benchPerfObs: PerformanceObserver | null = null
onMounted(() => {
  // Attached unconditionally: bytes-fetched tallies for the Debug panel's Bytes readout, which
  // is visible even when the bench harness toggle is off. The observer filters to slab URLs so
  // it doesn't count other network traffic; overhead is a callback per slab response.
  try {
    benchPerfObs = new PerformanceObserver(list => {
      let sum = 0
      for (const e of list.getEntries()) {
        if (!(e instanceof PerformanceResourceTiming)) continue
        if (!e.name.includes('/api/viewer/slab')) continue
        sum += e.transferSize || e.encodedBodySize || 0
      }
      if (sum > 0) benchBytes.value += sum
    })
    benchPerfObs.observe({ type: 'resource', buffered: false })
  } catch (e) {
    vlog('warn', 'Bench: PerformanceObserver unavailable',
         e instanceof Error ? e.message : String(e))
  }
})
onUnmounted(() => {
  if (benchPerfObs) { benchPerfObs.disconnect(); benchPerfObs = null }
})

// The pop manager (in the main window) writes `pop.show` to the server and pings a localStorage
// key; this listener is the popup's side of the P5 bridge. The tick's value is `<imageUid>:<ts>`,
// so this window only refetches on changes to the image IT shows — a viewer on image A stays
// still when the user gates image B in the main window. See
// docs/todo/VIEWER_CONTROLS_SPLIT_PLAN.md P5.
function onOverlaysTick(e: StorageEvent) {
  if (e.key !== OVERLAY_TICK_KEY) return
  const tick = parseOverlayTick(e.newValue)
  if (!tick || tick.imageUid !== imageUid) return
  // The gating store writes `cc.gatingCurrent` BEFORE the tick, so re-read the current selection
  // here rather than in a separate storage listener — one storage event, one refetch.
  gatingCurrent.value = readGatingCurrent()
  // A gate write scopes its tick (`utils/viewer/overlayTick.ts`): a colour / show change fetches
  // nothing, a membership change only the edited layer's populations. Neither touches the cells or
  // the per-segmentation track payloads, so only a track-cluster document goes on to `loadTracks`.
  if (tick.scope !== 'all') {
    if (tick.popType === 'trackclust') {
      // a track-cluster map is lent to co-clustered segmentations (`_borrow_cluster_pop_tree`): with
      // another segmentation's track clusters held, they may be drawing this map relabelled — refetch
      const lent = [...trackclustPayloads.value.keys(), maskTrackclust.value?.vn ?? '']
        .some(vn => vn && vn !== tick.valueName)
      if (tick.scope === 'look' && tick.look && !lent) applyTrackclustLook(tick.valueName ?? '', tick.look)
      else void loadTracks()
      return
    }
    void loadOverlays(tick)
    return
  }
  void loadOverlays()
  // A track toggle from the main window (`showTracksInViewer`, the image strip) also fires this ping,
  // so refetching per-vn track payloads here is what gets ribbons on screen. Cheap when
  // the set of ticked vns is unchanged — `loadTracks` reuses the cache and only fetches new vns.
  void loadTracks()
}
// Cross-window mode sync — the gating toolbar's pointer writes `cc.viewerSelectMode`; here we
// mirror it into the local ref so the pointer path sees the update without a Pinia round trip.
function onSelectModeTick(e: StorageEvent) {
  if (e.key !== 'cc.viewerSelectMode') return
  selectModeActive.value = readSelectMode()
}

// Tell the main window which image THIS popup is on, so main-window state keyed on the open image
// follows the FOCUSED popup — not whichever image the ImageTable eye was last clicked. Written on mount + on every focus
// so switching between several open popups follows attention ("popup shows
// dots despite panel off" — panel keyed to M2b, popup to fXgbTl).
function publishViewerFocus() {
  if (imageUid && typeof localStorage !== 'undefined') {
    // Timestamp suffix so repeat focuses on the same popup fire the storage event too — the browser
    // only fires on VALUE CHANGE, and re-focusing the fXgbTl popup after clicking M2b's eye needs
    // to bounce the panel back to fXgbTl even though the payload is unchanged.
    localStorage.setItem('cc.viewerFocus', `${imageUid}:${Date.now()}`)
  }
}
// Cache-clear signals from `useViewerAutoUpdate` (main window) or any other publisher on the channel —
// pushed via localStorage across windows and via a same-window CustomEvent for this window's own
// Re-read from disk. A bumped rev threads into `sourceId`/`BrickSource.rev`, so the same
// invalidation logic #779 wired for a version swap fires for a same-store rewrite too.
let stopCacheClearWatch: (() => void) | null = null
/** The clears heard while one was being applied, folded into one (`mergeCacheClearJobs`); the
 *  scheduler runs one at a time and runs again for anything that arrived meanwhile. */
let clearJob: CacheClearJob | null = null
const cacheClears = debouncedLatest<void>(async () => {
  const job = clearJob
  clearJob = null
  if (job) await applyCacheClear(job)
}, { wait: 0 })

async function applyCacheClear(job: CacheClearJob): Promise<void> {
  // A same-store rewrite from a task can change output DIMS (drift correct's canvas expansion
  // recomputes per run, stackAlign, crop), so refetch meta before reallocating — otherwise the
  // renderer resizes against stale nX/nY/nZ and every slab trips the shape guard. Channel state
  // (lo/hi/lut) is preserved: a pixel-only task doesn't change channels.
  let m: ViewerMeta
  try {
    m = await getJson<ViewerMeta>(metaUrl({ projectUid, imageUid, valueName: valueName.value }), { quiet: true })   // quiet: logged below
  } catch (e) {
    vlog('warn', 'Meta refresh on cache-clear failed: ' + (e instanceof Error ? e.message : String(e)))
    cacheClearRev.value = job.rev   // can't tell what changed — reload, the pre-fingerprint answer
    maskRev.value = job.rev
    reallocate()
    return
  }
  const prev = meta.value
  const changed = prev ? changedStores(prev, m, pickLabelName(m.labelNames ?? [])) : { image: true, mask: true }
  const reload = cacheClearReload(job, changed)
  if (prev && reload !== 'image') {
    // The channels stay. Take the server's new store lists in place — a new segmentation becomes
    // tickable, and a mask ticked on for it (`labelName`) now resolves, which moves `maskSourceId`.
    // A segmentation that just gained a cell table: the overlay ping that came with this task
    // already ran against the old list, so re-fetch pops + tracks against the new one.
    if (refreshMetaInPlace(prev, m)) {
      void loadOverlays()
      void loadTracks()
    }
    // a branching re-run rewrites the lines under the same name
    void loadSkeletons(true)
    // a re-run neighbour graph rewrites its edges under the same suffix
    void loadGraphs(true)
    // a re-run region edge rewrites its boundary under the same name
    void loadEdges(true)
    // A rewritten mask: its new stamp moves `maskSourceId`, whose watcher refetches the mask alone.
    if (reload === 'mask') maskRev.value = job.rev
    return
  }
  cacheClearRev.value = job.rev
  maskRev.value = job.rev
  if (prev && prev.channels.length === m.channels.length) {
    for (let i = 0; i < m.channels.length; i++) {
      m.channels[i].lo = prev.channels[i].lo
      m.channels[i].hi = prev.channels[i].hi
      m.channels[i].lut = prev.channels[i].lut
    }
  }
  // Same-shape reload keeps the channel that was being shown.
  applySolo(m, prev && prev.channels.length === m.channels.length
    ? prev.channels.findIndex(ch => ch.visible) : undefined)
  meta.value = m
  // Clamp any z-state that outran the new depth. A shrunk nZ leaves zPlane/zRange indexing
  // past the end, which drives zDepth negative in `slabZ` and every request is rejected.
  const maxZ = Math.max(m.nZ - 1, 0)
  zPlane.value = Math.min(zPlane.value, maxZ)
  zRange.value = [Math.min(zRange.value[0], maxZ), Math.min(zRange.value[1], maxZ)]
  // Reallocate reads both revs fresh, so the new sourceId / rev flow through to the tile atlas and
  // the brick page table on this pass. `refit=false` keeps the camera put.
  reallocate()
}
let stopImageMetaWatch: (() => void) | null = null

// The frame on screen as a 2D canvas — the ONE reader of the viewer's pixels (Save PNG, the board
// strip, Share, the landscape). Rendered off the GPU by the active renderer (`readFrame`,
// `lib/webgpu/frameReadback.ts`) rather than snapshotted from the canvas: the browser's snapshot of
// a WebGPU canvas is the browser's business and can read back black while the screen shows the
// image. The snapshot stays as the fallback for a frame the GPU read cannot give (past the
// device's texture limit).
async function readViewerFrame(): Promise<HTMLCanvasElement | null> {
  const el = canvas.value
  if (!el) return null
  const tr = tileRenderer.value, m = meta.value
  const data = useTiles.value
    ? (tr && m ? await tr.readFrame(tileDrawList(tr, m)) : null)
    : (await renderer.value?.readFrame()) ?? null
  const out = document.createElement('canvas')
  const ctx2d = out.getContext('2d')
  if (!ctx2d) return null
  if (data) {
    out.width = data.width; out.height = data.height
    ctx2d.putImageData(data, 0, 0)
    return out
  }
  const img = await loadImg(el.toDataURL('image/png'))
  if (!img) return null
  out.width = el.width; out.height = el.height
  ctx2d.drawImage(img, 0, 0)
  return out
}

// Analysis-board "image strip" capture — the browser equivalent of napari's screenshot.
// A caller in the OPENER window (same-origin) reads the popup's `Window.__cceceliaViewerCapture`
// and gets back the viewer's current pixels (`readViewerFrame`), plus the physical extent so a downstream vector
// scale bar aligns with the image. Overlays (tracks / populations / mask outlines) are already baked
// into the canvas by the shader, so the capture matches what the user is looking at — no server
// re-render, no divergence, no 2D/3D branching. Set on mount, cleared on unmount so a closed viewer
// popup cleanly refuses.
//
// `overlayLayers` restores the napari-parity legend: `captureViewState` (`utils/viewerProps.ts`) only
// records CHANNEL layer entries — the pre-napari-retire snapshot also carried overlay layer NAMES
// (`(popType) (vn) path`, `(track) (vn) Tracks path`, `(vn) Labels`), which the strip's
// `parseOverlays` + `/api/viewer/overlay-legend` path uses to name populations and tracks in the
// legend. We synthesise those names here (only the ones actually drawn) so the strip's legend
// matches what the user sees, without threading pop/track state through the shared viewState.
interface ViewerCapture {
  png: string           // data URL (base64 PNG)
  extentUm: { x: number; y: number; unit?: string | null } | null
  imageUid: string
  valueName: string
  overlayLayers: Record<string, CapturedLayer>
}
;(window as unknown as { __cceceliaViewerCapture?: () => Promise<ViewerCapture> }).__cceceliaViewerCapture = async () => {
  const frame = await readViewerFrame()
  if (!frame) throw new Error('viewer canvas not ready')
  const ext = overlayExtent.value
  const layers = captureOverlayLayers({
    popLayers: popLayers.value.map(l => ({ layer: l, pops: l.payload.pops })),
    pointDrawn: (l, p) => popDrawn(l, p.path),
    trackVns: trackPayloads.value.keys(),
    trackclust: trackclustPayloads.value.entries(),
    drawn: new Map(trackSources.value.map(s => [s.vn, s.drawn])),   // source key → tails' colour
    labelName: drawnMaskVn(maskName.value, maskHidden.value),
  })
  return {
    png: frame.toDataURL('image/png'),
    extentUm: ext && ext.x > 0 && ext.y > 0 ? { x: ext.x, y: ext.y, unit: ext.unit ?? 'µm' } : null,
    imageUid, valueName: valueName.value, overlayLayers: layers,
  }
}

// User-facing "Save PNG" (napari-parity screenshot). Different from `__cceceliaViewerCapture`
// above — that one is the strip's canvas-pixels-only path, used by an internal reader that already
// draws its own scale bar / legend. This one is what a HUMAN wants when they hit a Screenshot button:
// the WebGPU canvas WITH StillOverlay's scale bar + timestamp composited on top — the look a movie or
// still records. Everything else in the canvas wrap (playback bar, overview minimap, grid, chips) is
// GUI chrome and stays out (`isScreenshotChrome`, an allow-list on `data-screenshot-keep`).
//
// Composited through `plots/export.ts::plotHostToImageURL` — the canonical canvas-pixels + HTML/SVG
// overlay compositor (the plot/board exports already use it): it clones the host, inlines computed
// styles onto the clone (Vue scoped styles do not survive `XMLSerializer` otherwise), rasterises
// the overlays through an SVG foreignObject wrapper, and drawImages canvas pixels + overlay onto
// one target. The WebGPU canvas is fed in via the `hiRes` hook as `readViewerFrame`'s GPU read —
// never the canvas itself, whose snapshot can read back blank.
async function viewerScreenshot(): Promise<{ png: string; imageName: string }> {
  const el = canvas.value
  if (!el) throw new Error('viewer canvas not ready')
  const host = el.parentElement as HTMLElement | null
  if (!host) throw new Error('viewer host not found')
  const frame = await readViewerFrame()
  if (!frame) throw new Error('viewer frame unavailable')
  const png = await plotHostToImageURL(host, MEDIA_BG, {
    hiRes: async (cv) => cv === el ? frame : null,
    exclude: (n) => isScreenshotChrome(n, host, el),
  })
  if (!png) throw new Error('screenshot composite failed')
  return { png, imageName: imageName.value ?? '' }
}
;(window as unknown as { __cceceliaViewerScreenshot?: typeof viewerScreenshot }).__cceceliaViewerScreenshot = viewerScreenshot
/** Share ▾ → Save image: the same composite, downloaded here. */
async function saveViewImage() {
  try {
    const { png, imageName: name } = await viewerScreenshot()
    downloadDataUrl(screenshotFilename(name), png)
  } catch (e) {
    showShareToast('fail', `Save image failed: ${e instanceof Error ? e.message : String(e)}`)
  }
}

// ── Share-in draw mode (BIDIR PR #3 of docs/todo/BIDIR_CONTEXT_PLAN.md) ────────────────────────
// Draw directly on the viewer (no modal, no frozen frame): Share ▾ → Draw and note (VwHeader) calls
// `beginDraw`, and the OPENER window (Kiwi's Share, via `stores/shareTarget.ts`) invokes
// `__cceceliaViewerBeginDraw()` on this popup. Either flips `drawMode` on. `DrawSurface.vue` mounts as a peer of the canvas + StillOverlay /
// GridOverlay, absolute-positioned to cover the canvas, and drives its own tools. On Save it
// hands back the overlay marks; we grab the CURRENT frame (`readViewerFrame`), build the address
// from live viewer state, and POST.
const drawMode  = ref(false)
const drawBusy  = ref(false)
// Post-save toast: the draw layer dismisses on Save, taking the "paste to Claude" hint with it,
// so we surface the same message inside the viewer itself for a few seconds — long enough to
// Cmd-Tab and paste. `ok` on success (clipboard prefilled), `fail` if the POST didn't land.
const shareToast = ref<{ kind: 'ok' | 'fail'; message: string } | null>(null)
let shareToastTimer: number | null = null
function showShareToast(kind: 'ok' | 'fail', message: string, ms = 7000) {
  shareToast.value = { kind, message }
  if (shareToastTimer) clearTimeout(shareToastTimer)
  shareToastTimer = window.setTimeout(() => { shareToast.value = null; shareToastTimer = null }, ms)
}
function dismissShareToast() {
  shareToast.value = null
  if (shareToastTimer) { clearTimeout(shareToastTimer); shareToastTimer = null }
}
const drawAddressLine = computed(() => {
  const bits: string[] = []
  if (imageUid) bits.push(imageUid)
  if (valueName.value) bits.push(valueName.value)
  if (shownT.value >= 0) bits.push(`t=${shownT.value}`)
  if (zPlane.value >= 0) bits.push(`z=${zPlane.value}`)
  return bits.join(' · ')
})
// Sharing over an already-open capture starts fresh: close the capture view so DrawSurface
// mounts on the LIVE viewer (what the user is currently looking at), not on the frozen PNG.
function beginDraw() { captureView.value = null; drawMode.value = true }
;(window as unknown as { __cceceliaViewerBeginDraw?: () => void }).__cceceliaViewerBeginDraw = beginDraw

// The frozen frame that survives Save (`CaptureViewSurface` renders it). Set here on a
// successful POST; cleared by the surface's close button or by a new draw.
interface CaptureView {
  captureId: string
  frameDataUrl: string
  overlay: OverlayMark[]
  // Full address envelope from the ORIGINAL capture — re-annotate reuses it so the refined
  // capture stays anchored to the same frame.
  address: CaptureAddress
  addressLine: string
  // Camera / channels / t / z snapshot from the ORIGINAL capture — same reasoning as `address`:
  // a re-annotate is more strokes on the same frame, so the refined capture inherits it verbatim
  // and a later Refocus takes the full-restore branch rather than the seek-only fallback.
  viewStateSnapshot: unknown | null
  // Landscape snapshotted at share time — same frame, so a refined capture inherits it too.
  landscape: LandscapeResult | null
  // Free-text notes the user typed at share time (BIDIR follow-up). Shown on the frozen-frame
  // surface so the user sees what context Claude received; preserved on re-annotate so a refined
  // capture doesn't lose the "here's what I meant" line.
  notes: string
}
const captureView = ref<CaptureView | null>(null)
function closeCaptureView() { captureView.value = null }

// Landscape overlay (BIDIR PR #6, Decision 14): a categorical heatmap over the same tiles as
// GridOverlay. Recompute on toggle / density / frame changes; the categorical output is a small
// prior for Claude AND a pass at "where is the interesting stuff" for the eye. The overlay is for
// the eye; what Claude reads (Share, MCP `get_landscape`) is `snapshotLandscape()` below.
const landscape = ref<LandscapeResult | null>(null)
// One category pass over the current canvas at the grid density. Shared by the overlay's
// recompute AND by Share, which snapshots a landscape whether or not the overlay is on.
async function readViewLandscape(): Promise<LandscapeResult | null> {
  const frame = await readViewerFrame()
  if (!frame) return null
  const data = await readCanvasImageData(frame)
  if (!data) return null
  return computeLandscape(data, {
    cols: spec.gridDensity, rows: spec.gridDensity,
  })
}
// Landscape recompute goes through the canonical `debouncedLatest` scheduler — the density
// slider and the t/z scrubs both fire in bursts, and `readCanvasImageData` synchronously runs
// `canvas.toDataURL('image/png')` on the full-size frame (hundreds of ms on a 4K canvas),
// which BLOCKS the main thread. Firing per event froze the slider on the second drag tick —
// the input queue backed up behind the previous compute. `wait: 200` collapses a slider drag
// into one run after release; `maxWait: 400` gives a scrub cadence while dragging so the
// heatmap moves with you rather than only landing on release. Same shape as the viewer's
// other continuous controls (see `frontend/CLAUDE.md` → *A continuous control's effect is
// coalesced*).
const recomputeLandscapeSched = debouncedLatest<void>(
  async (_arg, isCurrent) => {
    if (!spec.landscape || !meta.value || shownT.value < 0) { landscape.value = null; return }
    if (!canvas.value) return
    const result = await readViewLandscape()
    if (!isCurrent()) return
    landscape.value = result
    if (!result) return
    if (projectUid) {
      // Fire-and-forget publish for Kiwi's landscape refs (`kiwi_refs.jl`). MCP `get_landscape`
      // does not read this — it asks for `snapshotLandscape()`. A failed publish is harmless.
      postJson('/api/viewer/landscape', {
        projectUid, imageUid, valueName: valueName.value,
        t: shownT.value, z: zPlane.value, landscape: result,
      }, { quiet: true }).catch(() => { /* silent — non-blocking */ })
    }
  },
  { wait: 200, maxWait: 400 },
)
const recomputeLandscape = () => recomputeLandscapeSched.schedule()
watch(() => spec.landscape, on => {
  if (on) recomputeLandscape()
  else { recomputeLandscapeSched.cancel(); landscape.value = null }
})
watch(() => spec.gridDensity, () => { if (spec.landscape) recomputeLandscape() })
watch([shownT, zPlane], () => { if (spec.landscape) recomputeLandscape() })
// Recompute on pan / zoom too — the landscape is in VIEWPORT coords (same rule as GridOverlay:
// "B3 is a quarter of what's currently visible"), so a camera move changes what the tiles cover.
// Without this the tile fills sit over the OLD viewport region while the underlying image scrolls
// past — the "funky" symptom the maintainer flagged 2026-09-20. Debounced by the shared sink so a scroll
// gesture emits one recompute at the release cadence rather than per-wheel-tick.
watch(() => [cam.value.panX, cam.value.panY, cam.value.dist, cam.value.yaw, cam.value.pitch, cam.value.roll],
      () => { if (spec.landscape) recomputeLandscape() })
function onReannotate(payload: {
  captureId: string; frameDataUrl: string; overlay: OverlayMark[]; notes: string
}) {
  // Preserve the same address + viewStateSnapshot on a refined capture (server also links via
  // `previousCaptureId`). The snapshot rides through the spread from the existing captureView.
  // Notes come pre-merged from CaptureViewSurface (original + new joined with `---`), so the
  // frozen surface shows the accumulated context of every refine pass.
  if (!captureView.value) return
  captureView.value = {
    ...captureView.value,
    captureId: payload.captureId,
    frameDataUrl: payload.frameDataUrl,
    overlay: payload.overlay,
    notes: payload.notes,
  }
}

// The landscape as the viewer shows it NOW — what Share attaches and what an MCP `get_landscape`
// request gets back (`viewer:landscape-request`). Overlay on or off: the toggle only decides whether
// the user SEES it. Always a fresh category pass — the overlay's copy trails a pan by its debounce,
// and the backend half below is registered to the camera at this instant.
async function snapshotLandscape(): Promise<LandscapeResult | null> {
  // `view` = the image rectangle on screen; the backend tiles exactly that, so "C4" is one region
  // in both halves. No flat rectangle (rotated / perspective 3D) ⇒ category only.
  // Augment the frontend-computed category landscape with backend-only fields
  // (LANDSCAPE_COMPLEMENTARY_PLAN.md Phase 1 + 2a + 2b): per-channel mean/SNR untangled
  // from the colour-blend, per-tile segCount from label_props centroids, and per-tile
  // pops from the current pop manager's visible populations. Visibility rule (Decision 3):
  // only channels currently ticked on, the currently-shown labels vn, and the pop
  // manager's active (vn, popType) travel — the response only carries what the user is
  // looking at, matching the RGB composite. Every field optional; failure is soft
  // (category-only stays a valid v1).
  let landscapeSnapshot: LandscapeResult | null = null
  const el = canvas.value
  if (!el) return null
  const canvasW = Math.max(1, el.clientWidth)
  const canvasH = Math.max(1, el.clientHeight)
  const baseLandscape = meta.value && shownT.value >= 0 ? await readViewLandscape() : null
  const landscapeView = meta.value ? landscapeViewL0({
    mode: mode.value, cam: cam.value, meta: meta.value, canvasW, canvasH,
    perspective: settings.viewerVolumeProjection === 'persp',
  }) : null
  if (baseLandscape && meta.value) {
    const visibleChannels = meta.value.channels
      .map((ch, i) => ({ index: i, name: ch.name, visible: ch.visible }))
      .filter(ch => ch.visible)
      .map(({ index, name }) => ({ index, name }))
    // '' when no durable mask is drawn (eye off, or a preview / live store covering it — those have
    // no label_props) — backend skips segCount
    const labelsVn = landscapeLabelsVn(maskName.value, maskHidden.value, previewVn.value, liveVn.value)
    // Pops snapshot: every population layer the viewer draws — each (segmentation, pop type)
    // and the pops in it whose eye is on — so the tile counts are the dots on screen.
    const popLayersSnap = popLayers.value.map(l => ({
      valueName: l.vn, popType: l.popType,
      paths: l.payload.pops.filter(p => popDrawn(l, p.path)).map(p => p.path),
    })).filter(l => l.paths.length > 0)
    // Tracks snapshot: first vn the panel has ticked visible under the tracks eye. Same
    // "one at a time" discipline `labelName` uses for the labels layer — the backend
    // computes ONE tracks summary per tile, not per-vn. Untracked vn ⇒ backend drops.
    const trackVn = (() => {
      const names = cellTableNames()
      if (!imageUid || !names.length) return ''
      const vis = spec.trackVisible
      return names.find(n => vis[n]) ?? ''
    })()
    // At least one augmentable dimension has to be on before we ask; if the frontend has
    // nothing to snapshot, an empty POST would just round-trip an empty tile bag.
    const anyAugment = visibleChannels.length > 0 || !!labelsVn ||
                       popLayersSnap.length > 0 || !!trackVn
    if (anyAugment && projectUid && landscapeView) {
      // Z-awareness (LANDSCAPE_COMPLEMENTARY_PLAN.md Phase 6, Decision 5 successor): match
      // the viewer's mode + Z scope so tile counts / channel MIP mean what the user is
      // looking at.
      //   plane  → z ± 1 tolerance (a centroid at z=8.6 belongs to slice 9; ± 1 catches
      //            neighbouring-plane cells the same way the gating page's pick-rect scope
      //            defaults to). Channels still read the single plane at `z`.
      //   volume → the loaded planes (Depth range or ±n window) — channels MIP over them and
      //            counts filter to them, so both match what the volume view actually paints.
      //            A 2D ±n window is a MIP too, so it asks as `volume` over the same planes.
      // A 2D image has `meta.nZ == 1` and `mode.value === 'plane'` at all times, so
      // zLo == zHi == 0 and the backend's z-filter is a no-op — zero behaviour change.
      const nZ = Math.max(1, meta.value?.nZ ?? 1)
      const maxZ = nZ - 1
      const rm: 'plane' | 'volume' = singlePlane.value ? 'plane' : 'volume'
      const [zLo, zHi] = rm === 'volume'
        ? zLoaded.value
        : [Math.max(0, zPlane.value - 1), Math.min(maxZ, zPlane.value + 1)]
      try {
        const cRes = await tryApi(postJson<{
          tiles?: AugmentTile[],
          sourceRun?: LandscapeResult['sourceRun'],
          viewport?: { renderMode: string; zLo?: number; zHi?: number; view?: L0Rect },
        } | null>('/api/viewer/landscape/compute', {
          projectUid, imageUid, valueName: valueName.value,
          t: shownT.value, z: zPlane.value,
          renderMode: rm, zLo, zHi, view: landscapeView,
          // turned: the backend tiles the IMAGE rect, so on its side its grid is the screen's swapped
          ...imageTileGrid(baseLandscape.grid.rows, baseLandscape.grid.cols, quarterTurns(cam.value)),
          channels: visibleChannels,
          ...(labelsVn ? { labelsValueName: labelsVn } : {}),
          ...(popLayersSnap.length ? { popLayers: popLayersSnap } : {}),
          ...(trackVn ? { tracksValueName: trackVn } : {}),
        }))
        if (cRes.ok && cRes.data) {
          const cJson = cRes.data
          if (Array.isArray(cJson.tiles)) {
            // image-grid tile ids → the screen tiles showing them (identity unturned)
            const toScreen = screenTileIds(baseLandscape.grid.rows, baseLandscape.grid.cols,
                                           Math.round(quarterTurns(cam.value)))
            const tiles = cJson.tiles.map(a => ({ ...a, tileId: toScreen.get(a.tileId) ?? a.tileId }))
            landscapeSnapshot = augmentLandscape(baseLandscape, tiles,
                                                 cJson.sourceRun, cJson.viewport)
          }
        }
      } catch { /* soft fail — fall through to category-only */ }
    }
    landscapeSnapshot ??= baseLandscape
  }
  return landscapeSnapshot
}

async function onDrawSave(payload: { overlay: OverlayMark[]; notes: string }) {
  const el = canvas.value
  if (!el || !projectUid) { drawMode.value = false; return }
  drawBusy.value = true
  try {
    // Composite the drawn marks INTO the frame PNG so `get_capture(id)` returns pixels-with-marks,
    // not a bare frame + colourless vector overlay Claude can't tie back to what the user meant.
    // See utils/overlayCompose.ts for the palette + rationale (2026-09-19 fix — the shipped share
    // flow stored marks as a separate colourless overlay).
    const png = await composeFrameWithOverlay((await readViewerFrame()) ?? el, payload.overlay)
    const ext = overlayExtent.value
    const address = buildCaptureAddress({
      projectUid, imageUid, valueName: valueName.value,
      t: shownT.value >= 0 ? shownT.value : undefined,
      z: zPlane.value >= 0 ? zPlane.value : undefined,
      extentUm: ext && ext.x > 0 && ext.y > 0 ? { x: ext.x, y: ext.y, unit: ext.unit ?? 'µm' } : undefined,
      timeS: captureTimeS(shownT.value, meta.value?.frameIntervalMin),
    })
    // Full viewState snapshot so a later Refocus / Blackboard-attachment click can restore the
    // exact camera + channels the user saw when they shared — same shape ImageStripView's
    // zoom-to-source uses. Blackboard + Kiwi push this into the pending-viewState channel; the
    // popup applies it through the SAME apply path a keyframe restore uses. Backend accepts the
    // field via `envelope.viewStateSnapshot` (captures_api.jl) and returns it on read.
    const viewStateSnapshot = liveViewState(shownT.value)
    // Snapshot the CURRENT landscape into the capture envelope, so `get_capture(id)` returns
    // pixels + marks + view state + landscape in one call. The live in-memory landscape bag is
    // ephemeral (1 h TTL, gone on restart); the capture-attached copy is durable.
    const landscapeSnapshot = await snapshotLandscape()
    // KIWI_CAPTURE_AND_BLACKBOARD_PLAN P1: read the toggle values ONCE here so a toggle flip while
    // the POST is in flight doesn't split the request/response semantics — the flags decide both
    // what we ask the backend to do and what we do locally afterwards.
    const sendToPaired = captureDest.sendToPaired.value
    const attachToKiwi = captureDest.attachToKiwi.value
    // A refusal throws with the server's error text, which the catch below toasts.
    const respJson = await postJson<Record<string, unknown> | null>('/api/viewer/capture', {
      projectUid, surface: 'viewer_frame', address,
      frames: [{ png }], overlay: payload.overlay,
      ...(viewStateSnapshot ? { viewStateSnapshot } : {}),
      ...(landscapeSnapshot ? { landscape: landscapeSnapshot } : {}),
      // Session-wide notes the user typed on DrawSurface — the free-text
      // context that travels alongside the pixels + marks. Only sent when
      // non-empty; a Save with no notes stays lean.
      ...(payload.notes ? { notes: payload.notes } : {}),
      ...(sendToPaired ? {} : { noPush: true }) })
    const captureId = String(respJson?.captureId ?? '')
    // BIDIR PR #2: backend reports `push: "sent" | "fallback" | "not_paired"`. "sent" means the
    // Julia writer landed the plain-text notification on the paired Claude Code session's inbox
    // socket — the user doesn't need the clipboard round-trip. Anything else falls back to the
    // existing `#1040` clipboard/toast flow so a broken push never blocks a share.
    const pushOutcome = String(respJson?.push ?? 'not_paired')
    // Frozen frame stays visible regardless of push outcome: user can discuss it with Claude
    // while seeing exactly what was shared, and Claude's marks land where they were drawn.
    captureView.value = {
      captureId, frameDataUrl: png, overlay: payload.overlay,
      address, addressLine: drawAddressLine.value,
      viewStateSnapshot, landscape: landscapeSnapshot,
      notes: payload.notes,
    }
    // Attach-to-Kiwi (KIWI_CAPTURE_AND_BLACKBOARD_PLAN P1): drop the freshly-created captureId
    // into the Kiwi prompt as a ref chip, same shape `AddToKiwiButton` uses on capture rows.
    let attachedToKiwi = false
    if (attachToKiwi && captureId) {
      try {
        attachedToKiwi = kiwiStore.addRef({ kind: 'capture', captureId }, projectUid)   // false with AI off
      } catch { /* attach failure is silent — the capture itself succeeded */ }
    }
    // Announce the outcome — push landed OR fall back to the clipboard prompt. Shared with the
    // plot canvas's Save via `utils/shareOutcome.ts` so both surfaces stay in lockstep.
    const outcome = await announceShareOutcome(pushOutcome, payload.notes,
                                                { sendRequested: sendToPaired, attachedToKiwi })
    showShareToast(outcome.kind, outcome.message)
  } catch (e) {
    // eslint-disable-next-line no-console
    console.warn('[share-in] capture POST failed', e)
    showShareToast('fail', shareFailMessage(e))
  } finally {
    drawBusy.value = false
    drawMode.value = false
  }
}
function onDrawCancel() { drawMode.value = false }

// MCP `get_landscape` (api/src/landscape_api.jl `api_viewer_landscape_request`): the server asks
// every window; the one showing this image answers with the landscape it shows now, tagged with the
// request id the server is waiting on. Overlay toggle irrelevant — same snapshot Share attaches.
const ws = useWsStore()
// a running segmentation's store, watched while it writes (⚡ rows in "On the image")
useLivePreview(imageUid)
async function onLandscapeRequest(data: Record<string, unknown>) {
  if (String(data.imageUid ?? '') !== imageUid || String(data.projectUid ?? '') !== projectUid) return
  const requestId = String(data.requestId ?? '')
  if (!requestId || !meta.value || shownT.value < 0) return
  const snap = await snapshotLandscape()
  if (!snap) return
  postJson('/api/viewer/landscape', {
    projectUid, imageUid, valueName: valueName.value,
    t: shownT.value, z: zPlane.value, landscape: snap, requestId,
  }, { quiet: true }).catch(() => { /* the server's wait times out into "no_viewer" */ })
}

// MCP `get_viewer_screenshot` / `set_viewer_view` (api/src/viewer_request.jl): the window showing this
// image answers. A screenshot is Save image's composite; a view is merged onto the live one and
// applied through the keyframe restore (`pendingViewState`), then answered with the view it landed on.
/** Resolves once a frame is on the canvas (`shownT`), no timepoint is loading (`busy`) and two frames
 *  have drawn, or after `ms`. */
async function renderIdle(ms = 20000) {
  await awaitIdle(() => busy.value || shownT.value < 0, { timeoutMs: ms })
  for (let i = 0; i < 2; i++) await new Promise(r => requestAnimationFrame(() => r(null)))
}
async function onViewerRequest(data: Record<string, unknown>) {
  if (String(data.imageUid ?? '') !== imageUid || String(data.projectUid ?? '') !== projectUid) return
  const requestId = String(data.requestId ?? '')
  if (!requestId || !meta.value || !canvas.value) return
  const args = (data.args ?? {}) as Record<string, unknown>
  let result: Record<string, unknown>
  try {
    if (data.kind === 'screenshot') {
      await renderIdle()
      // never a silent black picture: no frame on the canvas is an answer of its own
      if (shownT.value < 0) throw new Error(`no frame drawn at t ${t.value} (${mode.value === 'volume' ? '3D' : '2D'}) — still loading, or stuck`)
      const shot = await viewerScreenshot()
      const fit = await fitPngLongSide(shot.png, Number(args.maxSide) || undefined)
      const lens = lensReport()
      result = { ...fit, view: liveViewState(shownT.value), ...(lens ? { lens } : {}) }
    } else if (data.kind === 'view') {
      const live = liveViewState()
      if (!live) throw new Error('viewer not ready')
      const { view, unknown } = mergeViewState(live, args.view)
      viewerStore.setPendingViewState({ viewState: view, imageUid })
      const id = viewerStore.pendingViewState?.updateId
      // applied = the restore watcher consumed it; then let the frame it asked for land
      await awaitIdle(() => viewerStore.pendingViewState?.updateId === id, { timeoutMs: 20000, settleMs: 0 })
      placeLens((args.view as Record<string, unknown> | undefined)?.lens, live)
      await renderIdle()
      const lens = lensReport()
      result = { view: liveViewState(), ...(lens ? { lens } : {}), ...(unknown.length ? { unknownLayers: unknown } : {}) }
    } else {
      result = { error: `unknown request ${String(data.kind)}` }
    }
  } catch (e) {
    result = { error: e instanceof Error ? e.message : String(e) }
  }
  replyToRequest(requestId, result)
}

onMounted(() => {
  ws.on('viewer:landscape-request', onLandscapeRequest)
  ws.on('viewer:request', onViewerRequest)
  // Channel renamed elsewhere (image table, metadata panel), or a version added / removed / made
  // active (a cleanup task, a delete, a reclaim) while we're open: refetch meta and take only the
  // names and the version list — contrast / LUT / visibility are the user's live view and stay.
  stopImageMetaWatch = onViewerImageMeta(async (ev) => {
    if (ev.imageUid !== imageUid || !meta.value) return
    try {
      const m = await getJson<ViewerMeta>(metaUrl({ projectUid, imageUid, valueName: valueName.value }), { quiet: true })   // quiet: logged below
      const chs = meta.value?.channels ?? []
      for (let i = 0; i < Math.min(chs.length, m.channels.length); i++) chs[i].name = m.channels[i].name
      if (meta.value) { meta.value.valueNames = m.valueNames; meta.value.activeValueName = m.activeValueName }
    } catch (e) {
      vlog('warn', 'Image-meta refresh failed: ' + (e instanceof Error ? e.message : String(e)))
    }
  })
  window.addEventListener('storage', onOverlaysTick)
  window.addEventListener('storage', onSelectModeTick)
  window.addEventListener('focus', publishViewerFocus)
  publishViewerFocus()
  stopCacheClearWatch = onViewerCacheClear((ev) => {
    if (ev.rev === cacheClearRev.value || ev.rev === maskRev.value || ev.rev === seenClearRev) return   // double-fire
    // Scope filter: an event named for a different image, or for a vn we don't render, isn't for
    // us. Was the whole reason the labels-only `cc.viewerSlabsTick` existed alongside the rev —
    // that channel filtered, this one didn't. Same rule now, one channel.
    if (!viewerCacheClearMatches(ev, {
      imageUid, valueName: valueName.value, labelValueName: labelName.value,
      knownLabelNames: meta.value?.labelNames ?? [],
    })) return
    seenClearRev = ev.rev
    // Queued, not handled per event: a finishing task sends a burst, and each handled alone compared
    // the server's meta against a copy the one before had not replaced yet, so the image reloaded
    // once per event.
    clearJob = mergeCacheClearJobs(clearJob, {
      rev: ev.rev,
      namedImage: ev.force === true || (ev.valueName !== undefined && ev.valueName === valueName.value),
      namedMask: ev.force === true || (ev.labelValueName !== undefined && ev.labelValueName === labelName.value),
    })
    cacheClears.schedule()
  })
})

onUnmounted(() => {
  window.removeEventListener('keydown', onKey)
  window.removeEventListener('storage', onOverlaysTick)
  window.removeEventListener('storage', onSelectModeTick)
  window.removeEventListener('focus', publishViewerFocus)
  delete (window as unknown as { __cceceliaViewerCapture?: unknown }).__cceceliaViewerCapture
  delete (window as unknown as { __cceceliaViewerScreenshot?: unknown }).__cceceliaViewerScreenshot
  delete (window as unknown as { __cceceliaViewerBeginDraw?: unknown }).__cceceliaViewerBeginDraw
  stopCacheClearWatch?.(); stopCacheClearWatch = null
  cacheClears.cancel()
  stopImageMetaWatch?.(); stopImageMetaWatch = null
  ws.off('viewer:landscape-request', onLandscapeRequest)
  ws.off('viewer:request', onViewerRequest)
  stopPlay()
  pump.cancel()
  zPump.cancel()
  tilePump.cancel()
  for (const ac of aborts.values()) ac.abort()
  for (const ac of tileAborts.values()) ac.abort()
  renderer.value?.destroy()
  tileRenderer.value?.destroy()
})
</script>

<template>
  <div class="vw-page">
  <!-- The window's header: way back, what is on screen, Help, Ask Kiwi (GUI_LAYOUT_PLAN V1) -->
  <VwHeader ref="vwHeader" :image-name="imageName || imageUid" :value-name="valueName" :labels="maskName"
            :labels-state="previewVn ? 'preview' : liveVn ? 'live' : ''" :project-uid="projectUid" :image-uid="imageUid ?? ''" :set-uid="setUid"
            :kiwi-ref="() => kiwiViewRef.ref" :kiwi-tip="kiwiViewRef.tip" @shortcuts="openKeys('header')"
            :versions="meta?.valueNames ?? []" :active-version="meta?.activeValueName ?? ''"
            @version="vn => { if (imageUid) settings.setImageVersion(imageUid, vn) }"
            @save-image="saveViewImage" @draw="beginDraw" />
  <!-- Edit slot (GUI_LAYOUT_PLAN V5, mock frame 5): says the mode is on and that it writes nothing. -->
  <div v-if="editMode" class="vw-edit-banner cc-row cc-row-tight" role="status">
    <b>Edit</b> <ComingSoonBadge />
    <span class="cc-muted">Nothing here edits yet. Correct labels and tracks from the Segment and Track pages.</span>
    <span class="vw-grow" />
    <button class="cc-btn cc-btn-ghost cc-btn-dense" @click="setInteractMode('view')">Back to View</button>
  </div>
  <div class="vw">
    <div class="vw-canvas-wrap">
      <canvas
        ref="canvas" class="vw-canvas" :class="{ 'vw-canvas-select': selectModeActive || measureMode }"
        @pointerdown="onDown" @pointermove="onMove" @pointerup="onUp" @pointercancel="onUp"
        @pointerleave="onCanvasLeave" @wheel="onWheel"
      />
      <!-- Measure mode's ruler: the line, its two ends and its length at the middle. Anchored to the
           image (`rulerScreen`); the ends are hit-tested in `rulerDown`, so nothing here takes clicks. -->
      <div v-if="rulerScreen" class="vw-pbox-clip">
        <svg class="vw-ruler">
          <line :x1="rulerScreen.a.x" :y1="rulerScreen.a.y" :x2="rulerScreen.b.x" :y2="rulerScreen.b.y" />
          <circle :cx="rulerScreen.a.x" :cy="rulerScreen.a.y" r="3.5" />
          <circle :cx="rulerScreen.b.x" :cy="rulerScreen.b.y" r="3.5" />
        </svg>
        <span class="cc-hud-chip vw-ruler-label"
              :style="{ left: (rulerScreen.a.x + rulerScreen.b.x) / 2 + 'px',
                        top: (rulerScreen.a.y + rulerScreen.b.y) / 2 + 'px' }">{{ rulerScreen.label }}</span>
      </div>
      <div v-if="measureMode && !ruler && mode === 'plane'" class="cc-hud-chip vw-status-chip vw-pbox-hint">Drag to measure</div>
      <!-- Cursor readout (Annotations → Readout): beside the pointer, never over it -->
      <VwLensChip v-if="lensChip" :chip="lensChip" :at="lensAt" :radius-px="lensRadiusPx"
                  :canvas-w="canvasSize.w" :canvas-h="canvasSize.h" :kiwi-ref="() => kiwiViewRef.ref"
                  :project-uid="projectUid" :query="lensQueryChip" @unpin="lensPin = null" @draw="beginDraw"
                  @find="lensQuery.find" @pick-run="k => (lensQuery.picked.value = k)" @ready="onLensReady" @all-frames="v => (lensAllFrames = v)" />
      <div v-if="readout" :ref="measureReadout" class="cc-card vw-readout" :style="readoutStyle">
        <span v-if="readout.cell" class="cc-row cc-row-tight vw-readout-head">
          <span class="vw-readout-cell">{{ readout.cell }}</span>
          <span v-for="p in readout.pops" :key="p.name" class="vw-readout-pop"><span class="cc-dot" :style="{ background: p.colour }" />{{ p.name }}</span>
        </span>
        <span v-if="readout.channels?.length" class="vw-readout-grid"
              :style="{ gridTemplateRows: `repeat(${readout.rows}, auto)` }">
          <span v-for="ch in readout.channels" :key="ch.name" class="vw-readout-row">
            <span class="cc-dot" :style="{ background: ch.colour }" />
            <span class="vw-readout-name">{{ ch.name }}</span><span class="vw-readout-val">{{ ch.value }}</span>
          </span>
        </span>
        <span v-if="readout.hidden" class="vw-readout-dim">+{{ readout.hidden }} hidden</span>
        <span class="vw-readout-dim">{{ readout.position }}</span>
      </div>
      <!-- Rubber-band selection rectangle in select mode. Absolute-positioned inside the canvas
           wrap so its coordinates are in the same space as the pointer events. Non-interactive so
           it doesn't intercept the pointerup that ends the drag. -->
      <div v-if="dragRect" class="vw-select-rect"
           :style="{ left: dragRect.x + 'px', top: dragRect.y + 'px',
                     width: dragRect.w + 'px', height: dragRect.h + 'px' }" />
      <!-- The task preview's box (see `ownPreviewBox`): edges/corners resize, the bar moves / redraws /
           resets it. The interior passes pointer events through, so panning inside it still works.
           Clipped to the canvas so it never paints over the side panel. -->
      <!-- ROI in 3D: the box's own edges, turning with the volume; dashed outside its time window -->
      <div v-if="roiBoxLines && roiSpot" class="vw-pbox-clip">
        <svg class="vw-roi-box3d" :class="{ 'vw-roi-box3d-off': shownT < roiSpot.t0 || shownT > roiSpot.t1 }">
          <line v-for="(l, i) in roiBoxLines.lines" :key="i" :x1="l.x1" :y1="l.y1" :x2="l.x2" :y2="l.y2" />
        </svg>
        <span class="vw-roi-spot-label vw-roi-box3d-label cc-fs-2xs"
              :style="{ left: roiBoxLines.top.x + 'px', top: roiBoxLines.top.y + 'px' }">ROI {{ roiSpot.rank }} · t {{ roiSpot.t0 }}–{{ roiSpot.t1 }}</span>
      </div>
      <!-- ROI spotlight (2D): everything outside the ROI under review dimmed, its time window named -->
      <div v-if="roiSpotScreen && roiSpot" class="vw-pbox-clip">
        <div class="vw-roi-spot" :class="{ 'vw-roi-spot-off': shownT < roiSpot.t0 || shownT > roiSpot.t1 }"
             :style="{ left: roiSpotScreen.x + 'px', top: roiSpotScreen.y + 'px',
                       width: roiSpotScreen.w + 'px', height: roiSpotScreen.h + 'px' }">
          <span class="vw-roi-spot-label cc-fs-2xs">ROI {{ roiSpot.rank }} · t {{ roiSpot.t0 }}–{{ roiSpot.t1 }}</span>
        </div>
      </div>
      <div v-if="previewBoxScreen" class="vw-pbox-clip">
        <div class="vw-preview-box"
             :style="{ left: previewBoxScreen.x + 'px', top: previewBoxScreen.y + 'px',
                       width: previewBoxScreen.w + 'px', height: previewBoxScreen.h + 'px' }">
          <template v-if="!boxDrawing">
            <!-- crop mode: the interior drags the box (the preview box keeps it pan-through) -->
            <div v-if="cropPickHere" class="vw-pbox-body"
                 @pointerdown.stop="onBoxDown($event, 'move')" @pointermove="onBoxMove"
                 @pointerup="onBoxUp" @pointercancel="onBoxUp" />
            <div v-for="h in BOX_HANDLES" :key="h" :class="['vw-pbox-h', `vw-pbox-h-${h}`]"
                 @pointerdown.stop="onBoxDown($event, h)" @pointermove="onBoxMove"
                 @pointerup="onBoxUp" @pointercancel="onBoxUp" />
          </template>
        </div>
        <div v-if="!boxDrawing" :ref="measurePboxBar" class="vw-pbox-bar" :style="previewBarStyle">
          <button class="cc-btn cc-btn-bare cc-btn-icon cc-btn-micro vw-pbox-grip"
                  v-tooltip.top="`Move ${boxNoun}`" :aria-label="`Move ${boxNoun}`"
                  @pointerdown.stop="onBoxDown($event, 'move')" @pointermove="onBoxMove"
                  @pointerup="onBoxUp" @pointercancel="onBoxUp"><i class="pi pi-arrows-alt" /></button>
          <button class="cc-btn cc-btn-bare cc-btn-icon cc-btn-micro"
                  v-tooltip.top="`Draw a new ${boxNoun}`" :aria-label="`Draw a new ${boxNoun}`"
                  @click="boxDrawing = true"><i class="pi pi-pencil" /></button>
          <button class="cc-btn cc-btn-bare cc-btn-icon cc-btn-micro"
                  v-tooltip.top="cropPickHere ? 'Crop the current view' : 'Preview the current view'"
                  :aria-label="cropPickHere ? 'Crop the current view' : 'Preview the current view'"
                  @click="previewBoxToView"><i class="pi pi-refresh" /></button>
        </div>
      </div>
      <div v-if="boxDrawing && !boxDraft" class="cc-hud-chip vw-status-chip vw-pbox-hint">Drag to draw the {{ boxNoun }}</div>
      <ViewerCropBar v-if="cropPickHere && meta" :pick="cropPickHere" :n-z="meta.nZ" :n-t="meta.nT"
                     :blocked="cropBlocked" @update="patchCropPick" @use="useCropPick"
                     @cancel="viewerStore.setCropPick(null)" />
      <!-- `chrome="fixed"`: on a full-bleed interactive canvas the still's proportional sizing renders a
           35 px label that also changes size as you zoom. The bar's LENGTH is physical either way. -->
      <StillOverlay
        data-screenshot-keep
        v-if="meta && shownT >= 0" :extent-um="overlayExtent" :time-label="timeLabel" chrome="fixed"
        :show-scale-bar="spec.scaleBar" :show-timestamp="spec.timestamp && meta.nT > 1"
        :bar-font-px="spec.scaleBarPx" :time-font-px="spec.timestampPx"
      />
      <!-- Set-of-Mark grid — user-facing region names ("look at C4"). PR #2 of BIDIR_CONTEXT_PLAN.md.
           Viewport coords: at zoom-in "C4" is a quarter of the current view, not a quarter of the
           image scrolled off screen. Toggled from VwAnnotationsSection. -->
      <!-- Landscape overlay — cheap categorical heatmap under the grid so the grid's letters stay
           legible over the fills. BIDIR PR #6 (Decision 14 reframe). Density is shared with the
           grid so the "cell B3" both overlays name is the same tile. -->
      <LandscapeOverlay v-if="spec.landscape && landscape && meta && shownT >= 0"
                        :landscape="landscape" :show-labels="spec.landscapeLabels" />
      <GridOverlay v-if="spec.grid && meta && shownT >= 0" :cols="spec.gridDensity"
                   :hide-labels="spec.landscape && spec.landscapeLabels" />
      <!-- Claude's `mark_tile` pointers — same tiles as the grid, shown with the grid on or off -->
      <TileMarkOverlay v-if="meta && shownT >= 0" :cols="spec.gridDensity"
                       :marks="viewerStore.tileMarks.filter(m => m.imageUid === imageUid)" />
      <!-- Share-in draw overlay (BIDIR PR #3): mounts DIRECTLY on the viewer so users draw on
           what they're looking at. Triggered from Share ▾ → Draw and note, or from Kiwi's
           Share via `__cceceliaViewerBeginDraw()` exposed above. -->
      <DrawSurface :visible="drawMode" :address-line="drawAddressLine" :busy="drawBusy"
                   v-model:attach-to-kiwi="captureDest.attachToKiwi.value"
                   v-model:send-to-paired="captureDest.sendToPaired.value"
                   @save="onDrawSave" @cancel="onDrawCancel" />
      <!-- Frozen-frame view after Save: keep the shared frame visible on the viewer so the user
           can discuss it with Claude, and Claude's `mark_freeform` marks land ON the frame they
           address (rather than a modal that hides the context). Close chip returns to live. -->
      <CaptureViewSurface v-if="captureView && projectUid"
                          :project-uid="projectUid"
                          :capture-id="captureView.captureId"
                          :frame-data-url="captureView.frameDataUrl"
                          :overlay="captureView.overlay"
                          :address="captureView.address"
                          :address-line="captureView.addressLine"
                          :view-state-snapshot="captureView.viewStateSnapshot"
                          :extra-post-fields="captureView.landscape ? { landscape: captureView.landscape } : undefined"
                          :notes="captureView.notes"
                          @close="closeCaptureView" @reannotate="onReannotate" />
      <!-- Held after a crash — centred, needs attention. Offered rather than refused: the breadcrumb
           cannot tell a driver crash from a force-quit, so the honest statement is what it saw. -->
      <!-- GPU lent to a movie render (`useGpuLend`): the canvas is empty on purpose. -->
      <div v-if="gpuLentTo" class="cc-empty cc-empty-overlay">
        GPU lent to a movie render
        <span class="cc-muted cc-fs-2xs">{{ gpuLentTo }}</span>
        <button class="cc-btn cc-btn-ghost" @click="takeBackGpu"
                v-tooltip.top="'Use the GPU now — the render may run out of memory'">Take back</button>
      </div>
      <div v-else-if="heldAfterCrash" class="cc-empty cc-empty-overlay cc-muted-warn">
        The last attempt to show this image did not finish
        <span v-if="heldProbe" class="cc-muted cc-fs-2xs">{{ heldProbe }}</span>
        <button class="cc-btn cc-btn-primary" @click="start"
                v-tooltip.top="'Open this image again'">Try again</button>
      </div>
      <!-- Rendered, not displayed. Above `starting`/`error` because it outlives both: the load
           succeeded, nothing threw, and the canvas is still blank. -->
      <div v-else-if="displayFault" class="cc-empty cc-empty-overlay cc-muted-warn">
        This browser is drawing the image but not displaying it
        <span class="cc-muted cc-fs-2xs">A browser or graphics-driver fault, not this image.</span>
        <span class="cc-muted cc-fs-2xs">Try another browser, or route this one to the discrete GPU.</span>
      </div>
      <!-- The playback bar (GUI_LAYOUT_PLAN V2): a time row and a z row on one grid —
           buttons · buttons · slider · readout · chip · fold (`VwPlaybackBar`). Depth, ± and Level
           commit on release / change (each reallocates the textures). -->
      <VwPlaybackBar v-if="meta && (nT > 1 || meta.nZ > 1 || (meta.levels?.length ?? 0) > 1)"
                     :rows="(nT > 1 ? 1 : 0) + (meta.nZ > 1 || (meta.levels?.length ?? 0) > 1 ? 1 : 0)"
                     :foldable="nT > 1 || meta.nZ > 1" :line="pillLine">
        <!-- Folded: play and t, then z — steps on a plane or a window, a readout for a 3D depth range. -->
        <template #collapsed>
          <VwTimeControls v-if="nT > 1" pill :t="t" :n-t="nT" :playing="playing"
                          :throttled="false" :busy="busy" :cells="[]" @toggle-play="togglePlay" />
          <template v-if="meta.nZ > 1">
            <span v-if="nT > 1" class="cc-toolbar-sep" aria-hidden="true" />
            <template v-if="zDepthMode">
              <span class="cc-readout cc-fs-2xs vw-bar-ro" :style="{ minWidth: zPillWidth }">z {{ zRange[0] }}–{{ zRange[1] }} / {{ meta.nZ - 1 }}</span>
            </template>
            <template v-else>
              <button class="cc-btn cc-btn-ghost cc-btn-icon cc-btn-dense" :disabled="zPlane <= 0"
                      v-tooltip.top="'Previous z plane'" aria-label="Previous z plane"
                      @click="stepZ(zPlane - 1)"><i class="pi pi-chevron-left" /></button>
              <span class="cc-readout cc-fs-2xs vw-bar-ro" :style="{ minWidth: zPillWidth }">z {{ zWindowActive ? `${zLoaded[0]}–${zLoaded[1]}` : zPlane }} / {{ meta.nZ - 1 }}</span>
              <button class="cc-btn cc-btn-ghost cc-btn-icon cc-btn-dense" :disabled="zPlane >= meta.nZ - 1"
                      v-tooltip.top="'Next z plane'" aria-label="Next z plane"
                      @click="stepZ(zPlane + 1)"><i class="pi pi-chevron-right" /></button>
            </template>
          </template>
        </template>
        <VwTimeControls v-if="nT > 1" :t="t" :n-t="nT" :playing="playing"
                        :throttled="playing && waitingFor >= 0" :busy="busy" :cells="cells"
                        @toggle-play="togglePlay" @stop="stopPlay()" @goto="gotoT" />
        <template v-if="meta.nZ > 1">
          <span class="cc-muted cc-fs-2xs vw-bar-lead" style="grid-column: 1">z</span>
          <!-- ± : the planes either side of the current one; its width is in the popover, so turning it
               on never widens the bar -->
          <button ref="zWindowAnchor" style="grid-column: 2"
                  :class="['cc-btn cc-btn-ghost cc-btn-dense vw-bar-pm', { 'cc-btn-on cc-btn-on-tint': zWindowOn }]"
                  :disabled="zWindowBlocked" aria-haspopup="dialog"
                  v-tooltip.top="zWindowBlocked
                    ? 'Not available on a whole-slide plane'
                    : 'Planes either side of the current one'"
                  aria-label="Planes either side"
                  @click="zWindowPopOpen = !zWindowPopOpen">{{ zWindowOn ? `±${zWindowHalf}` : '±' }}</button>
          <TeleportPopover v-model="zWindowPopOpen" :anchor="zWindowAnchor" placement="bottom-start">
            <div class="cc-row cc-row-tight">
              <CcToggle :model-value="zWindowOn" @update:model-value="v => setZWindow(!!v)"
                        aria-label="Show the planes either side" />
              <span class="cc-muted cc-fs-2xs">Either side</span>
              <input
                type="range" class="vw-bar-zw" :min="1" :max="zWindowMax" :step="1" :disabled="!zWindowOn"
                :value="zWindowDraft" @input="zWindowDraft = Number(($event.target as HTMLInputElement).value)"
                @change="commitZWindow(() => { zWindowHalf = zWindowDraft })"
                v-tooltip.top="'Planes either side — more is slower, in proportion'"
              >
              <span class="cc-readout cc-fs-2xs vw-bar-pmro">±{{ zWindowDraft }}</span>
            </div>
          </TeleportPopover>
          <RangeSlider v-if="zDepthMode" class="vw-bar-slider" style="grid-column: 3"
            v-tooltip.top="'Planes to project — fewer is faster, in proportion'"
            :lo="zRange[0]" :hi="zRange[1]" :min="0" :max="Math.max(meta.nZ - 1, 0)" :step="1"
            @update:lo="v => (zRange = [v, zRange[1]])"
            @update:hi="v => (zRange = [zRange[0], v])"
            @change="reallocate()"
          />
          <input v-else
            type="range" class="vw-bar-slider" style="grid-column: 3" :min="0" :max="meta.nZ - 1" :step="1"
            :value="zPlane" @input="stepZ(Number(($event.target as HTMLInputElement).value))"
            v-tooltip.top="zWindowActive
              ? 'Centre plane of the window — changing it reloads the timecourse'
              : 'Which z plane to show — changing it reloads the timecourse'"
            aria-label="z plane"
          >
          <span class="cc-readout cc-fs-2xs vw-bar-ro" style="grid-column: 4" :style="{ minWidth: zRowWidth }">
            <template v-if="zDepthMode">
              <button v-if="!zRangeFull" class="cc-btn cc-btn-bare cc-btn-icon cc-btn-micro"
                      v-tooltip.top="'Back to the whole stack'" aria-label="Reset depth"
                      @click="resetZRange"><i class="pi pi-undo" /></button>
              {{ zRange[0] }}–{{ zRange[1] }} / {{ meta.nZ - 1 }}
            </template>
            <template v-else-if="zWindowActive">{{ zLoaded[0] }}–{{ zLoaded[1] }} / {{ meta.nZ - 1 }}</template>
            <template v-else>{{ zPlane }} / {{ meta.nZ - 1 }}</template>
          </span>
        </template>
        <!-- Pyramid level. 3D Auto = the finest that fits (flat) or an SSE floor (brick); 2D Auto is
             zoom-driven. The dropdown pins a level. -->
        <template v-if="(meta.levels?.length ?? 0) > 1">
          <select v-if="mode === 'volume'" v-model.number="settings.viewerVolumeLevel"
                  class="vw-bar-level cc-input-2xs" style="grid-column: 5"
                  v-tooltip.top="'Pyramid resolution — lower = finer, but bigger'"
                  @change="reallocate()">
            <option :value="-1">L auto{{ bricksEnabled
              ? (brickCurrentLevel !== undefined ? ` (L${brickCurrentLevel})` : '')
              : ` (L${slabLevel})` }}</option>
            <option v-for="lv in meta.levels" :key="lv.level" :value="lv.level">
              L{{ lv.level }} — {{ lv.nX }}×{{ lv.nY }}
            </option>
          </select>
          <select v-else v-model.number="settings.viewerPlaneLevel"
                  class="vw-bar-level cc-input-2xs" style="grid-column: 5"
                  v-tooltip.top="'Pyramid resolution — auto picks by camera zoom'"
                  @change="reallocate()">
            <option :value="-1">L auto (L{{ slabLevel }})</option>
            <option v-for="lv in meta.levels" :key="lv.level" :value="lv.level">
              L{{ lv.level }} — {{ lv.nX }}×{{ lv.nY }}
            </option>
          </select>
        </template>
      </VwPlaybackBar>
      <!-- Startup, mid-load, and errors ALL go in a bottom-left chip: white-on-black stays legible
           against any tile content, and out of the way of the pointer. The error variant carries the
           canonical severity icon and colour (`lib/severity.ts`) — grey-on-image was unreadable
           against a bright whole-slide render, and a centred error left the app looking dead when it
           was still holding the previous frame. -->
      <div v-else-if="error" class="cc-hud-chip cc-hud-chip-error vw-status-chip vw-status-chip-error">
        <i class="pi pi-exclamation-triangle" />
        <span>{{ error }}</span>
        <button v-if="lostDevice" class="cc-btn cc-btn-ghost cc-btn-micro vw-status-chip-btn"
                @click="reload" v-tooltip.top="'Reopen the viewer'">Reload</button>
        <!-- Dismiss X — the chip lingers after the underlying condition clears (e.g. a brick-atlas
             OOM message stays after the user toggles bricks mode and the canvas renders anyway).
             `error` is cleared unconditionally; nothing else depends on it. -->
        <button class="cc-btn cc-btn-bare cc-btn-icon cc-btn-micro cc-hud-chip-dismiss"
                @click="error = ''" v-tooltip.top="'Dismiss'"
                aria-label="Dismiss error"><i class="pi pi-times" /></button>
      </div>
      <!-- Share-in: post-Save toast. Same `.vw-status-chip` visual family as errors/loading so it
           reads as "the viewer is telling you something", but INDEPENDENT of that v-if/v-else-if
           cascade — a settled viewer is the only state in which Save fires, and a load happening
           concurrently must not swallow it. Auto-dismisses after ~7s (see showShareToast). -->
      <div v-if="shareToast" class="cc-hud-chip vw-status-chip vw-share-chip"
           :class="{ 'cc-hud-chip-error vw-status-chip-error': shareToast.kind === 'fail' }">
        <i :class="['pi', shareToast.kind === 'ok' ? 'pi-clipboard' : 'pi-exclamation-triangle']" />
        <span>{{ shareToast.message }}</span>
        <button class="cc-btn cc-btn-bare cc-btn-icon cc-btn-micro cc-hud-chip-dismiss"
                @click="dismissShareToast" v-tooltip.top="'Dismiss'"
                aria-label="Dismiss share notice"><i class="pi pi-times" /></button>
      </div>
      <!-- One-at-a-time stepper, on the canvas: the user is looking at the image while flipping
           markers, and the chip names the channel on screen (the sidebar may be folded away).
           ↑/↓ match the keys (see `onKey`); ←/→ are already time. Top-centre: the other three
           corners and bottom-left are taken (timestamp, overview, scale bar, status chip). -->
      <div v-if="soloChannel && soloIndex >= 0" class="cc-hud-chip vw-status-chip vw-solo-chip">
        <button class="cc-btn cc-btn-bare cc-btn-icon cc-btn-dense vw-solo-step"
                @click="stepSolo(-1)" v-tooltip.bottom="'Previous channel (↑)'" aria-label="Show previous channel">
          <i class="pi pi-chevron-up" />
        </button>
        <!-- Every name in one grid cell, only the current one visible: the chip sizes to the LONGEST
             name, so it keeps one width and the arrows stay put while stepping. -->
        <span class="vw-solo-names">
          <span v-for="(ch, c) in meta!.channels.slice(0, MAX_CHANNELS)" :key="c"
                :class="['vw-solo-name', { 'vw-solo-name-on': c === soloIndex }]"
                :aria-hidden="c !== soloIndex">{{ ch.name }}</span>
        </span>
        <button class="cc-btn cc-btn-bare cc-btn-icon cc-btn-dense vw-solo-step"
                @click="stepSolo(1)" v-tooltip.bottom="'Next channel (↓)'" aria-label="Show next channel">
          <i class="pi pi-chevron-down" />
        </button>
      </div>
      <VwOnImageOverlay v-if="meta" :set-uid="setUid" :clear-top="overlayClearTop"
                        :image-uid="imageUid ?? ''" :label-names="meta.labelNames ?? []" :track-names="cellTableNames()"
                        :branch-names="meta.branchNames ?? []"
                        :graph-names="meta.spatialGraphNames ?? []"
                        :edge-names="meta.regionEdgeNames ?? []"
                        :label-files="meta.labelFiles ?? {}" :dims="viewerStore.labelsDimMismatch?.imageUid === imageUid ? viewerStore.labelsDimMismatch : null"
                        :project-uid="projectUid ?? ''" :version="meta.valueName ?? valueName ?? ''" :timecourse="nT > 1" :present="presentPopTypes"
                        :columns-tick="lensQuery.columnsTick.value" />
      <!-- The navigation widget (overview in 2D, axes in 3D), top right on its own; its height is
           measured (`navH`) so both floating boxes start under it, level with each other. -->
      <div ref="navEl" class="vw-corner-nav">
        <!-- Overview minimap. Offered for any 2D plane view — not just whole-slide tile mode — because
             a small image still benefits from a corner reference while zoomed in.
             Canvas holds the tissue thumbnail (fetched once); SVG on top holds the viewport rect and
             takes all the pointer events (click/drag to reposition). -->
        <div v-if="overviewShown && mode === 'plane' && meta && overviewRect" class="vw-overview-wrap"
             :style="{width: overviewSize.w + 'px', height: overviewSize.h + 'px'}">
          <canvas ref="overviewCanvas" class="vw-overview-tissue" />
          <svg class="vw-overview-svg"
               :viewBox="`0 0 ${overviewSize.w} ${overviewSize.h}`"
               preserveAspectRatio="none"
               @pointerdown="onOverviewDown" @pointermove="onOverviewMove"
               @pointerup="onOverviewUp" @pointercancel="onOverviewUp">
            <rect x="0" y="0" :width="overviewSize.w" :height="overviewSize.h" class="vw-overview-bg" />
            <rect :x="overviewRect.x * overviewSize.w" :y="overviewRect.y * overviewSize.h"
                  :width="Math.max(2, overviewRect.w * overviewSize.w)"
                  :height="Math.max(2, overviewRect.h * overviewSize.h)"
                  class="vw-overview-vp" />
          </svg>
        </div>
        <!-- 3D orientation gizmo — volume mode only. Same top-right slot as the plane-mode overview
             (they never both mount, so no positional overlap). Yaw/pitch straight off `cam`; the
             projection lives in `utils/axesGizmo.ts` and is derived from the same basis as the
             mip shader, so it cannot drift off the volume behind it. -->
        <AxesGizmo v-if="gizmoShown && mode === 'volume'"
                   :yaw="cam.yaw" :pitch="cam.pitch" :roll="cam.roll ?? 0" :zoom="volumeZoom" />
      </div>
      <!-- Right column: How it looks, level with On the image (`overlayTop`); it grows to its content
           and scrolls only when the column runs out. -->
      <div class="vw-corner-tr" :style="{ top: overlayTop }">
      <!-- How it looks (VwLookBox): the controls that were the docked sidebar, floating so the image
           keeps the whole window (GUI_LAYOUT_PLAN → Narrow windows). -->
      <VwLookBox v-if="meta">
        <template #controls>
        <!-- The panel's top row (GUI_LAYOUT_PLAN V3, mock frame 4): what a click does, 2D / 3D, reset
             view and the advanced settings. -->
        <!-- Two fixed rows, edges aligned, so a narrow panel never wraps them raggedly: the view (2D / 3D,
             reset, settings), then the pointer (what a click does) and the overlays on the image. -->
        <div class="vw-top">
        <div class="cc-row cc-row-tight">
          <ChipSelect
            :options="MODES" :model-value="mode" variant="segmented" aria-label="View mode"
            @update:model-value="v => onModeChange(v as 'plane' | 'volume')"
          />
          <div class="cc-row-group vw-top-end">
          <!-- Leftmost: the group is right-aligned, so showing it must not shift the turn buttons. -->
          <button v-if="turnDeg" class="cc-btn cc-btn-ghost cc-btn-icon cc-btn-on cc-btn-on-tint vw-turn-deg"
                  @click="straightenView"
                  v-tooltip.top="'Straighten'" :aria-label="`Turned ${turnDeg}° — straighten`">
            {{ turnDeg }}
          </button>
          <button class="cc-btn cc-btn-ghost cc-btn-icon" @click="resetView"
                  v-tooltip.top="'Reset view — fit the image and face it square'" aria-label="Reset view">
            <i class="pi pi-reset-view" />
          </button>
          <button class="cc-btn cc-btn-ghost cc-btn-icon" @click="rotateView(-1)"
                  v-tooltip.top="'Turn 90° anticlockwise'" aria-label="Turn 90° anticlockwise">
            <i class="pi pi-rotate-view-ccw" />
          </button>
          <button class="cc-btn cc-btn-ghost cc-btn-icon" @click="rotateView(1)"
                  v-tooltip.top="'Turn 90° clockwise'" aria-label="Turn 90° clockwise">
            <i class="pi pi-rotate-view-cw" />
          </button>
          <button ref="advancedTrigger" class="cc-btn cc-btn-ghost cc-btn-icon"
                  :class="{ 'cc-btn-on cc-btn-on-tint': advancedOpen }"
                  aria-label="Advanced viewer settings"
                  v-tooltip.top="'Renderer, cache, projection, corner overlay, Debug'"
                  @click="advancedOpen = !advancedOpen">
            <i class="pi pi-cog" />
          </button>
          </div>
        </div>
        <div class="cc-row cc-row-tight">
          <button ref="interactBtn" class="cc-btn cc-btn-ghost cc-btn-dense" aria-haspopup="menu"
                  :aria-label="`What a click does: ${interactShown.name}`" @click="interactOpen = !interactOpen"
                  v-tooltip.bottom="`${interactShown.name} — ${interactShown.tip}`">
            <i :class="interactShown.icon" /> <i class="pi pi-chevron-down cc-fs-3xs" />
          </button>
          <TeleportPopover v-model="interactOpen" :anchor="interactBtn" placement="bottom-start" flush>
            <div class="cc-actions-menu" role="menu">
              <button v-for="m in INTERACT_MODES" :key="m.value" class="cc-actions-item" role="menuitem"
                      :class="{ 'cc-btn-on': m.value === interactMode }"
                      @click="interactOpen = false; setInteractMode(m.value)">
                <i :class="m.icon" /> {{ m.name }} <span class="cc-muted cc-fs-xs">{{ m.tip }}</span>
              </button>
            </div>
          </TeleportPopover>
          <div class="vw-top-end"><VwOverlayToggles :plane="mode === 'plane'" :timed="meta.nT > 1" /></div>
        </div>
        </div>
        </template>
        <div class="vw-side">
        <div v-if="editMode" class="cc-empty vw-edit-slot">
          Correction tools go here
          <span class="cc-muted cc-fs-xs">They are being redesigned; the cockpit still opens from Correct labels.</span>
        </div>
        <template v-else>
        <!-- Annotations sits with the viewport controls above rather than beside the layer sections
             below: scale bar, timestamp, grid and landscape are overlays on the view (never baked
             into the frame or a Share capture), they are not a layer whose
             visibility/colour/opacity you tune. Layer-list order (Channels / Segmentation / Overlays)
             is what changes while you look; Annotations is set once. See
             docs/todo/VIEWER_CONTROLS_SPLIT_PLAN.md (P1: sort what exists). -->
        <VwAnnotationsSection :landscape="landscape" :timed="(meta?.nT ?? 0) > 1" :lens-range="lensRange" />

        <VwLensesSection v-if="lensQuery.lensFigures.value.length" :lenses="lensQuery.lensFigures.value"
                         :shown-column="lensQuery.shownScores.value" :image-uid="imageUid" :error="lensQuery.error.value"
                         @show-scores="lensQuery.setShowScores" @go-to="lensQuery.goToLens" @rename="lensQuery.renameLens" @remove="lensQuery.deleteLens" />

        <VwChannelsSection :channels="meta!.channels.slice(0, MAX_CHANNELS)" :n-c="meta!.nC" :clipped="clipped" :lens-on="lensOn"
                           :all-visible="allChannelsVisible" :turns-on="channelsTurnOn" v-model:distinct="distinctChannelColours" v-model:solo="soloChannel"
                           :compact="channelsCompact" :flips="channelFlips" :all-compact="allCardsCompact"
                           :af-badge="c => hasAfPreview(c) ? previewBadge(c) : ''" :af-suspended="afSuspended"
                           :ch-max="chMax" :hi-ceiling="hiCeiling" :samples="channelSamples"
                           @set-all="setAllChannels" @auto-all="autoAllContrast" @reset-all="resetAllContrast"
                           @toggle-all-cards="toggleAllCards" @flip="c => (channelFlips = toggleFlip(channelFlips, c))"
                           @af-toggle="toggleAfSuspended" @colour="setChannelColour" @visible="setChannelVisible" @lens="setChannelLens" @lens-all="setAllChannelsLens"
                           @auto="autoContrast" @reset="resetContrast" @range="setChannelRange" />

        <VwSegmentationSection :mask-name="maskName" :mask-state="previewVn ? 'preview' : liveVn ? 'live' : ''"
                               v-model:hidden="maskHidden" :shown-label-count="shownLabelCount"
                               :label-name="labelName" :colour-note="maskColourNote"
                               :truncated-past="maskTable?.truncated ? maskTable.width * maskTable.rows - 1 : null"
                               :single-plane="singlePlane" :mode="mode"
                               :graph-shown="graphSuffixes.length > 0" :edge-shown="edgeNames.length > 0" @redraw="frame.redraw()" />

        <VwPopulationsSection :panel-on="popsPanelOn" :summary="summary" :error="overlaysErr"
                              :layers="listedPopLayers" :runs="popLayerRuns" :segs="popLayerSegs" :types="popLayerTypes" :is-drawn="popDrawn"
                              :all-visible="allPopsVisible" :turns-on="popsTurnOn" v-model:solo="soloPop" :colour-by="colourBy"
                              :legend="colourLegend" :legend-groups="colourLegendGroups" :ramp-style="rampStyle" :single-plane="singlePlane"
                              :has-z="meta!.nZ > 1" v-model:point-size="pointSize" v-model:point-border="pointBorder"
                              :point-count="pointCount" :mode="mode" :z-loaded="zLoaded"
                              @set-all="setAllPops" @pop-eye="setPopEye" @set-runs="setPopLayerRuns" @redraw="frame.redraw()" />

        <!-- a still image has no tracks -->
        <VwTracksSection v-if="nT > 1" :seg-count="segCount" :pops="trackRibbonRows" :orphans="presentPopTypes?.orphanTracks ?? []" v-model:color-mode="trackColorMode"
                         v-model:untracked="untrackedDots"
                         :colour-by="colourBy" :classes="trackClassInfo" @track-class="setTrackClass"
                         :speed-range="trackSpeedRange" :ramp-style="rampStyle" :sources="trackSources"
                         :single-plane="singlePlane" :has-z="meta!.nZ > 1"
                         @toggle-pop="toggleTrackPop" @source-colour="setTrackSourceColour" @redraw="frame.redraw()" />

        <CollapsibleSection label="ROIs" tip="Regions found by Find ROIs, for review"
                            accordion="cc.vw.section" section="rois"
                            fill="content">
          <RoiSection v-if="openSection === 'rois'" ref="roiSection" :project-uid="projectUid" :image-uid="imageUid"
                      @focus="roiSpot = $event" />
        </CollapsibleSection>
        <CollapsibleSection v-if="debugShown" label="Debug" tip="Render knobs, live perf and diagnostics"
                            accordion="cc.vw.section" section="debug"
                            fill="content">
          <!-- ── Controls (throttles first): the knobs that shape everything the readouts below
               measure. Steps + Keep for volume mode, then three toggles. Eyebrow matches the
               readouts below so the whole panel reads as one column of labelled sub-blocks. -->
          <div class="cc-eyebrow cc-fs-2xs vw-debug-head">Render</div>
          <div class="cc-row cc-row-tight" v-if="mode === 'volume'">
            <span class="cc-muted cc-fs-2xs cc-lbl-col">Steps</span>
            <input
              type="range" class="vw-grow" :min="64" :max="512" :step="64"
              v-model.number="settings.viewerSteps" @input="frame.redraw()"
              v-tooltip.bottom="'Ray steps per pixel — higher is sharper and slower'"
            >
            <span class="cc-readout cc-fs-2xs vw-num">{{ settings.viewerSteps }}</span>
          </div>
          <div class="cc-row cc-row-tight">
            <span class="cc-muted cc-fs-2xs cc-lbl-col">Keep</span>
            <input
              type="range" class="vw-grow" :min="0" :max="Math.max(nT, 1)" :step="1"
              v-model.number="settings.viewerCacheFrames" @change="reallocate()"
              v-tooltip.bottom="'How many timepoints stay instant — 0 keeps as many as fit'"
            >
            <span class="cc-readout cc-fs-2xs vw-num">
              {{ settings.viewerCacheFrames || 'all' }}
            </span>
          </div>
          <div class="cc-row cc-row-tight">
            <span class="cc-muted cc-fs-2xs cc-lbl-col"
                  v-tooltip.right="'Compress slabs on the wire — a win remotely, a cost locally'">Compress</span>
            <CcToggle v-model="settings.viewerCompress" aria-label="Compress slabs on the wire" />
          </div>
          <div class="cc-row cc-row-tight">
            <span class="cc-muted cc-fs-2xs cc-lbl-col"
                  v-tooltip.right="'Composite the canvas as opaque — same pixels, different browser path'">Opaque</span>
            <CcToggle :model-value="opaqueCanvas" aria-label="Composite the canvas as opaque"
                      @update:modelValue="v => { opaqueCanvas = v; frame.redraw(); void checkFill() }" />
          </div>
          <div class="cc-row cc-row-tight">
            <span class="cc-muted cc-fs-2xs cc-lbl-col"
                  v-tooltip.right="'Fill the canvas with one colour and draw nothing — is the canvas shown at all?'">Test fill</span>
            <CcToggle :model-value="testPattern" aria-label="Fill the canvas with a test colour"
                      @update:modelValue="v => { testPattern = v; frame.redraw(); void checkFill() }" />
          </div>
          <div class="cc-row cc-row-tight">
            <span class="cc-muted cc-fs-2xs cc-lbl-col"
                  v-tooltip.right="'Uncap perf arrays for a full-session Save (default is a 200-frame rolling snapshot)'">Bench</span>
            <CcToggle v-model="benchEnabled" aria-label="Bench harness — uncap perf arrays" />
          </div>

          <!-- ── Perf — always-on p50/p95 for CPU draw + GPU render pass (brick only for GPU).
               Under `?bench=1` the arrays grow unbounded (Save covers the full session); otherwise
               they roll over a fixed window. -->
          <div class="cc-eyebrow cc-fs-2xs vw-debug-head">
            Perf <span class="cc-muted cc-fs-3xs">· {{ bricksEnabled ? 'brick' : 'flat' }}</span>
            <span v-if="benchEnabled" class="vw-rec-pill cc-fs-3xs"
                  v-tooltip.top="'Bench on: uncapped arrays, Save covers the whole session'">● REC</span>
          </div>
          <div class="vw-bench-grid cc-fs-3xs">
            <span class="cc-muted">First frame</span>
            <span>{{ benchFirstFrameMs !== null ? benchFirstFrameMs.toFixed(0) + ' ms' : '—' }}</span>
            <span class="cc-muted">Frames</span>
            <span>{{ benchLive.nFrames }}
              <span v-if="benchEnabled" class="vw-rec cc-fs-3xs">(session)</span>
              <span v-else class="cc-muted cc-fs-3xs">(rolling {{ PERF_RING }})</span>
            </span>
            <span class="cc-muted" v-tooltip.left="'CPU-side draw() submission — GPU still runs after we return'">Draw p50/p95</span>
            <span>
              <template v-if="benchLive.drawMedianMs !== null">
                {{ benchLive.drawMedianMs.toFixed(2) }} / {{ benchLive.drawP95Ms!.toFixed(2) }} ms
              </template>
              <template v-else>—</template>
            </span>
            <template v-if="bricksEnabled">
              <span class="cc-muted" v-tooltip.left="'GPU render pass p50/p95 (raycast + overlays)'">GPU p50/p95</span>
              <span :class="benchLive.gpuSummary?.gpuFrameMs95 != null
                  ? (benchLive.gpuSummary.gpuFrameMs95 > 33 ? 'vw-gpu-fail'
                    : benchLive.gpuSummary.gpuFrameMs95 > 16 ? 'vw-gpu-warn' : '')
                  : ''">{{ benchLive.gpuSummary?.gpuFrameMs50 != null ? benchLive.gpuSummary.gpuFrameMs50.toFixed(2) + ' / ' + benchLive.gpuSummary.gpuFrameMs95!.toFixed(2) + ' ms' : (benchLive.gpuSummary ? 'n/a' : '—') }}</span>
              <span class="cc-muted" v-tooltip.left="'CPU split p50·p95: scheduler tick / page-table upload / encoder+submit'">CPU tick/pt/es</span>
              <span>
                <template v-if="benchLive.gpuSummary">
                  {{ benchLive.gpuSummary.tickSchedulerCpuMs50.toFixed(2) }}·{{ benchLive.gpuSummary.tickSchedulerCpuMs95.toFixed(2) }}
                  / {{ benchLive.gpuSummary.writePageTableCpuMs50.toFixed(2) }}·{{ benchLive.gpuSummary.writePageTableCpuMs95.toFixed(2) }}
                  / {{ benchLive.gpuSummary.encoderSubmitCpuMs50.toFixed(2) }}·{{ benchLive.gpuSummary.encoderSubmitCpuMs95.toFixed(2) }} ms
                </template>
                <template v-else>—</template>
              </span>
            </template>
            <span class="cc-muted">Bytes</span>
            <span>{{ (benchBytes / 1e6).toFixed(1) }} MB</span>
          </div>

          <!-- ── GPU — what the viewer classified this adapter as, and the raw readout behind it. -->
          <div class="cc-eyebrow cc-fs-2xs vw-debug-head">GPU</div>
          <div class="vw-bench-grid cc-fs-3xs">
            <template v-if="stableAdapterReport">
              <span class="cc-muted" v-tooltip.left="'Name first; subgroup size, then the 3D texture limit, when the name is blank'">Classified</span>
              <span>{{ stableAdapterReport.looksDiscrete ? 'discrete' : 'integrated' }} ({{ classifiedByLabel }})</span>
            </template>
            <template v-for="row in adapterRows" :key="row.prefs.join()">
              <span class="cc-muted" v-tooltip.left="row.prefs.join(' · ')">{{ adapterRows.length === 1 ? 'Adapter' : row.prefs.join(' · ') }}</span>
              <span>{{ row.text }}</span>
            </template>
            <template v-if="gpuDiag">
              <span class="cc-muted">Page</span>
              <span>{{ gpuDiag.page.origin }} · {{ gpuDiag.page.isSecureContext ? 'secure' : 'insecure' }}{{ gpuDiag.page.hasOpener ? ' · popup' : '' }}</span>
            </template>
          </div>

          <!-- ── Play health — shown when the rolling window has samples, whether or not playback
               is still running. Left visible after stop so the numbers can be read before Save;
               a fresh play START clears the samples (watch on `playing`). See `utils/playHealth.ts`. -->
          <template v-if="bricksEnabled && playHealth.count > 0">
            <div class="cc-eyebrow cc-fs-2xs vw-debug-head">Play{{ playing ? '' : ' (last)' }}</div>
            <div class="vw-bench-grid cc-fs-3xs">
              <span class="cc-muted" v-tooltip.left="'missing bricks at displayT — avg · p95 over the 2 s window'">Hole-fill</span>
              <span>{{ playHealth.avgMissingAtDisplay.toFixed(1) }} avg · {{ playHealth.p95MissingAtDisplay }} p95</span>
              <span class="cc-muted" v-tooltip.left="'boundT − displayT p95 — frames the scheduler is chasing that the shader has not drawn'">Lag p95</span>
              <span>{{ playHealth.p95BoundTLag }} frames</span>
              <span class="cc-muted" v-tooltip.left="'displayT advances per second vs the requested fps'">Fps</span>
              <span>{{ Number.isFinite(playHealth.achievedFps) ? playHealth.achievedFps.toFixed(1) : '—' }} / {{ settings.viewerFps }}</span>
              <span class="cc-muted" v-tooltip.left="'effective LOD bias applied by the scheduler for this session'">Knobs</span>
              <span>bias {{ effectiveSchedulerBias }}</span>
            </div>
          </template>

          <!-- ── Cache / bricks — mode-conditional state. -->
          <template v-if="bricksEnabled">
            <div class="cc-eyebrow cc-fs-2xs vw-debug-head">Bricks</div>
            <div class="vw-bench-grid cc-fs-3xs">
              <span class="cc-muted">Level</span>
              <span>{{ brickCurrentLevel !== undefined ? 'L' + brickCurrentLevel : '—' }}</span>
              <span class="cc-muted">Cam</span>
              <span>d {{ cam.dist.toFixed(0) }} / p {{ cam.panX.toFixed(0) }},{{ cam.panY.toFixed(0) }}</span>
              <span class="cc-muted" v-tooltip.left="'missing@dis: bricks the shader wants at displayT · missing@bnd: bricks needed at boundT'">Bricks</span>
              <span>{{ brickResidentsAtLevel }} res / {{ brickInflightAtLevel }} inflight / {{ brickMissing }}@dis / {{ brickMissingAtBoundT }}@bnd</span>
              <span class="cc-muted" v-tooltip.left="'displayT (drawn) → boundT (scheduler target); divergence = hold-on-cold'">t</span>
              <span>{{ brickDisplayT }} → {{ brickBoundT }}</span>
              <span class="cc-muted" v-tooltip.left="'?brickThr=N · ?brickBias=N · ?brickHold=0|1'">Knobs</span>
              <span>thr {{ effectiveMaxIntersect }}{{ brickKnobThrFromUrl ? '' : ` (${settings.viewerBrickTier})` }} · bias {{ brickKnobBias }} · hold {{ brickKnobHold ? 'on' : 'off' }}</span>
              <span class="cc-muted"
                    v-tooltip.left="'N × slots per atlas · VRAM allocated · ?maxAtlases=N pins the picker'">Atlas</span>
              <span>{{ brickAtlasSummary }}</span>
            </div>
          </template>
          <template v-else>
            <div class="cc-eyebrow cc-fs-2xs vw-debug-head">Cache</div>
            <div class="vw-bench-grid cc-fs-3xs">
              <span class="cc-muted">Timepoints</span>
              <span>{{ resident.length }} / {{ gpu.capacity }}{{ gpu.capped ? ' (GPU limit)' : '' }}</span>
              <span class="cc-muted">Per-t</span>
              <span>{{ (gpu.bytesPerTimepoint / 1e6).toFixed(1) }} MB</span>
              <span class="cc-muted" v-tooltip.left="'Cache hits / misses / last miss cost'">Hits</span>
              <span>{{ hits }} / {{ misses }}<template v-if="lastMissMs"> · miss {{ lastMissMs }} ms</template></span>
              <template v-if="timing">
                <span class="cc-muted">Last fetch</span>
                <span>{{ timing.fetchMs }} ms (server {{ timing.serverMs }}) · upload {{ timing.uploadMs }} ms</span>
              </template>
            </div>
          </template>

          <!-- ── Image — dims, level, MB/channel, contrast. -->
          <div class="cc-eyebrow cc-fs-2xs vw-debug-head">Image</div>
          <div class="vw-bench-grid cc-fs-3xs">
            <span class="cc-muted">Dims</span>
            <span>{{ meta!.nX }} × {{ meta!.nY }} × {{ meta!.nZ }} · {{ meta!.nT }} t · {{ meta!.nC }} ch</span>
            <span class="cc-muted">Level</span>
            <span>
              <template v-if="slabLevel > 0">L{{ slabLevel }} @ {{ renderNX }}×{{ renderNY }}</template>
              <template v-else>L0</template>
              · {{ (renderNX * renderNY * gpu.zDepth * meta!.bytesPerVoxel / 1e6).toFixed(1) }} MB/ch
            </span>
            <span class="cc-muted">Contrast</span>
            <span>{{ meta!.contrastSource }}</span>
          </div>

          <!-- ── Shader — what the WGSL saw on the last frame. -->
          <div v-if="shader" class="cc-eyebrow cc-fs-2xs vw-debug-head">Shader</div>
          <div v-if="shader" class="vw-bench-grid cc-fs-3xs">
            <span class="cc-muted">Box</span>
            <span>{{ shader.ext[0].toFixed(0) }} × {{ shader.ext[1].toFixed(0) }} × {{ shader.ext[2].toFixed(1) }} µm · {{ shader.nch }} ch</span>
            <span class="cc-muted">Camera</span>
            <span>{{ shader.dist.toFixed(0) }} µm · pan {{ shader.pan[0].toFixed(0) }},{{ shader.pan[1].toFixed(0) }} · {{ shader.steps }} step{{ shader.steps === 1 ? '' : 's' }} · {{ shader.ortho ? 'ortho' : 'perspective' }}</span>
            <span class="cc-muted">Canvas</span>
            <span>{{ shader.canvas[0] }} × {{ shader.canvas[1] }}</span>
            <template v-if="probe">
              <span class="cc-muted">Shader probe</span>
              <span>{{ (probe.lit * 100).toFixed(1) }}% lit · {{ (probe.max * 100).toFixed(1) }}% max</span>
            </template>
            <template v-if="canvasProbe">
              <span class="cc-muted">Canvas probe</span>
              <span>{{ (canvasProbe.lit * 100).toFixed(1) }}% lit · {{ (canvasProbe.max * 100).toFixed(1) }}% max</span>
            </template>
          </div>

          <!-- ── Cache maps: which tiles / bricks the renderer holds (blue) or is fetching (amber). A
               renderer diagnostic, so it lives here, off by default, not on the image. -->
          <template v-if="tileMapGrid || brickMapGrid">
            <div class="cc-eyebrow cc-fs-2xs vw-debug-head">Cache map</div>
            <div v-if="tileMapGrid || brickMapGrid" class="cc-row cc-row-tight">
              <span class="cc-muted cc-fs-2xs cc-lbl-col">Show</span>
              <button v-if="tileMapGrid" :class="['cc-btn cc-btn-ghost cc-btn-icon', { 'cc-btn-on cc-btn-on-tint': tilesMapShown }]"
                      @click="tilesMapShown = !tilesMapShown" :aria-pressed="tilesMapShown"
                      v-tooltip.top="'Tile cache map — blue is loaded, amber is fetching'" aria-label="Show the tile cache map">
                <i class="pi pi-tiles" />
              </button>
              <button v-if="brickMapGrid" :class="['cc-btn cc-btn-ghost cc-btn-icon', { 'cc-btn-on cc-btn-on-tint': bricksMapShown }]"
                      @click="bricksMapShown = !bricksMapShown" :aria-pressed="bricksMapShown"
                      v-tooltip.top="'Brick cache map — blue is loaded, amber is fetching'" aria-label="Show the brick cache map">
                <i class="pi pi-bricks" />
              </button>
            </div>
            <div v-if="tileMapGrid && tilesMapShown" class="vw-tilemap vw-cachemap"
             
                 :style="{ gridTemplateColumns: `repeat(${tileMapGrid.nTx}, 1fr)`,
                           gridTemplateRows: `repeat(${tileMapGrid.nTy}, 1fr)`,
                           width: overviewSize.w + 'px', height: overviewSize.h + 'px' }">
              <span v-for="c in tileMapCellsView" :key="c.key"
                    class="vw-tilemap-cell" :class="'is-' + c.state" />
            </div>
            <div v-if="brickMapGrid && bricksMapShown" class="vw-brickmapgrid vw-cachemap"
             
                 :style="{ gridTemplateColumns: `repeat(${brickMapSlices.gridCols}, 1fr)`,
                           width: Math.min(overviewSize.w, overviewSize.h * brickMapSlices.gridCols * brickMapSlices.displayNBx
                             / (Math.ceil(brickMapSlices.slices.length / brickMapSlices.gridCols) * brickMapSlices.displayNBy)) + 'px' }">
              <div v-for="s in brickMapSlices.slices" :key="s.z" class="vw-brickmap-col">
                <div class="vw-tilemap vw-brickmap-slice"
                     :style="{ gridTemplateColumns: `repeat(${brickMapSlices.displayNBx}, 1fr)`,
                               gridTemplateRows: `repeat(${brickMapSlices.displayNBy}, 1fr)`,
                               aspectRatio: `${brickMapSlices.displayNBx} / ${brickMapSlices.displayNBy}` }">
                  <span v-for="c in s.cells" :key="c.key"
                        class="vw-tilemap-cell" :class="'is-' + c.state" />
                </div>
                <!-- Only meaningful when there are MULTIPLE Z slices to disambiguate — in 2D
                     plane mode `nBz === 1` so a single "z0" label just added a row of vertical
                     space under the grid with nothing to compare it against. -->
                <span v-if="brickMapSlices.slices.length > 1"
                      class="cc-muted cc-fs-3xs vw-brickmap-zlabel">z{{ s.z }}</span>
              </div>
            </div>
          </template>

          <!-- ── Save / Reset — always visible. Save downloads the current perf arrays plus the
               shader/bricks/image/knobs snapshot; when Bench is off that's the 200-frame rolling
               window, when Bench is on it's the full session. Reset clears the arrays either way. -->
          <div class="cc-row cc-row-tight vw-bench-btns">
            <button class="cc-btn cc-btn-bare cc-btn-micro" @click="benchReset"
                    v-tooltip.top="benchEnabled ? 'Restart the session capture' : 'Clear the rolling window'">Reset</button>
            <button class="cc-btn cc-btn-primary cc-btn-micro" @click="benchSave"
                    v-tooltip.top="benchEnabled ? 'Download the full session as JSON' : 'Download the rolling snapshot as JSON'">Save</button>
          </div>
        </CollapsibleSection>
        </template>
      <!-- the panel's foot: the shortcuts reference (also in Help ▾ in the header) -->
      <div class="vw-side-foot">
        <button ref="keysBtn" class="cc-btn cc-btn-bare cc-btn-dense" @click="openKeys('foot')"
                v-tooltip.top="'Mouse and keyboard shortcuts'" aria-label="Shortcuts">
          Shortcuts <i class="pi pi-question-circle" />
        </button>
      </div>
        </div>
      </VwLookBox>
      </div>
    </div>

    <!-- teleported: their anchors are in How it looks and the header -->
      <TeleportPopover v-model="keysOpen" :anchor="keysAnchor" placement="bottom-end">
        <div class="cc-eyebrow cc-fs-2xs">Shortcuts</div>
        <!-- Table with a column per mode: same gesture does different things in pan vs select
. The current row's active-mode column is highlighted so a user
             can read "what does drag do RIGHT NOW" in one glance. -->
        <table class="vw-keys">
          <thead>
            <tr class="cc-muted cc-fs-3xs">
              <th></th>
              <th :class="{ 'vw-keys-active': !selectModeActive }">Pan</th>
              <th :class="{ 'vw-keys-active': selectModeActive }">Select</th>
            </tr>
          </thead>
          <tbody>
            <tr v-for="s in SHORTCUTS" :key="s.keys">
              <td><kbd class="cc-fs-3xs vw-kbd">{{ s.keys }}</kbd></td>
              <td class="cc-muted cc-fs-2xs" :class="{ 'vw-keys-active': !selectModeActive }">{{ s.pan }}</td>
              <td class="cc-muted cc-fs-2xs" :class="{ 'vw-keys-active': selectModeActive }">{{ s.select }}</td>
            </tr>
          </tbody>
        </table>
      </TeleportPopover>
      <!-- Advanced viewer popover — Renderer + brick Quality tier. Trigger is the sidebar's
           gear (`advancedTrigger` above). Renderer flip persists in `settings.viewerBricksMode`
           and forces a full reallocate via the existing watcher (short canvas flash). Quality
           tier writes `settings.viewerBrickTier` and rides through `effectiveMaxIntersect` +
           watcher — no reallocate, applies within a few scheduler ticks. Tier hidden when the
           effective renderer is Flat (`?brickThr=` overriding is still visible in the label).
           URL `?bricks=` / `?brickThr=` win over both controls; the tier chip shows disabled
           with the URL value in its tooltip in that case, so the user isn't quietly ignored. -->
      <TeleportPopover v-model="advancedOpen" :anchor="advancedTrigger" placement="bottom-end">
        <div class="cc-eyebrow cc-fs-2xs">Advanced viewer</div>
        <div class="vw-adv-body">
          <div class="cc-row cc-row-tight">
            <span class="cc-muted cc-fs-2xs cc-lbl-col" v-tooltip.right="'Save contrast, colours, T and Z as you change them'">Remember</span>
            <CcToggle v-model="settings.viewerAutoSaveLayerProps" aria-label="Save contrast, colours, T and Z as you change them" />
          </div>
          <div class="cc-row cc-row-tight">
            <span class="cc-muted cc-fs-2xs cc-lbl-col">Pixels</span>
            <button class="cc-btn cc-btn-ghost cc-btn-dense cc-fs-2xs" :disabled="!imageUid"
                    v-tooltip.right="'Use if the image looks stale after a task re-ran'"
                    @click="imageUid && publishViewerCacheClear({ imageUid, force: true })">
              <i class="pi pi-sync" /> Re-read from disk
            </button>
          </div>
          <div class="cc-row cc-row-tight">
            <span class="cc-muted cc-fs-2xs cc-lbl-col"
                  v-tooltip.right="'Auto picks based on image size vs cache'">Renderer</span>
            <ChipSelect
              :options="BRICKS_MODES" :model-value="settings.viewerBricksMode"
              variant="segmented" aria-label="Renderer"
              @update:model-value="v => (settings.viewerBricksMode = v as 'auto' | 'brick' | 'flat')"
            />
          </div>
          <div class="cc-fs-3xs vw-adv-using cc-sev-ok">{{ effectiveRendererLabel }}</div>
          <!-- Cache size — one budget for both renderers. Flat uses it as its timepoint-cache
               ceiling; brick uses it as its atlas ceiling. Auto = 1500 MB, the pre-setting default.
               `?cacheMB=N` in the URL disables the chip and shows the override in its tooltip.
               Placed BEFORE Quality so the popover height doesn't reflow when Flat hides Quality. -->
          <div class="cc-row cc-row-tight">
            <span class="cc-muted cc-fs-2xs cc-lbl-col"
                  v-tooltip.right="cacheMBFromUrl
                    ? `?cacheMB=${cacheMBUrl} overrides the setting`
                    : 'VRAM the viewer may hold — bigger = smoother scrub'">Cache</span>
            <!-- S4: 8 cache chips (Auto + 7 sizes) wrap into a 3-cell grid so the popover
                 stays narrow — 3 rows × 3 columns (last row has 2). Same segmented visual. -->
            <ChipSelect
              :options="CACHE_MB_OPTIONS" :model-value="cacheMBAsString"
              variant="grid" :columns="3" aria-label="Viewer cache size"
              :disabled="cacheMBFromUrl"
              @update:model-value="v => (settings.viewerCacheMB = v === 'auto' ? -1 : Number(v))"
            />
          </div>
          <div class="cc-fs-3xs vw-adv-using" :class="`cc-sev-${cacheSeverity}`">{{ effectiveCacheMBLabel }}</div>
          <div class="cc-row cc-row-tight" v-if="bricksEnabled">
            <span class="cc-muted cc-fs-2xs cc-lbl-col"
                  v-tooltip.right="brickKnobThrFromUrl
                    ? `?brickThr=${brickKnobThr} overrides the tier`
                    : 'Caps bricks per view — limits detail at wide zoom'">Quality</span>
            <ChipSelect
              :options="BRICK_TIERS" :model-value="settings.viewerBrickTier"
              variant="segmented" aria-label="Brick quality tier"
              :disabled="brickKnobThrFromUrl"
              @update:model-value="v => (settings.viewerBrickTier = v as 'quick' | 'balanced' | 'detailed')"
            />
          </div>
          <div v-if="bricksEnabled && tierHasNoEffect" class="cc-muted-warn cc-fs-2xs vw-adv-note">
            No effect on this image
          </div>
          <!-- 3D projection: Ortho (default) matches the offline movie renderer's parallel-ray MIP
               and reads head-on; Persp adds foreshortening. Hidden in 2D because the plane view is
               always orthographic (perspective would foreshorten a flat plane). Imaris analogue. -->
          <div v-if="mode === 'volume'" class="cc-row cc-row-tight">
            <span class="cc-muted cc-fs-2xs cc-lbl-col">Projection</span>
            <ChipSelect
              :options="PROJECTIONS" :model-value="settings.viewerVolumeProjection"
              variant="segmented" aria-label="3D projection"
              @update:model-value="v => (settings.viewerVolumeProjection = v as 'ortho' | 'persp')"
            />
          </div>
          <!-- The corner overlay (overview in 2D, XYZ axes in 3D) and the Debug section are set-once
               switches, so they live here and the panel's top row stays one line (GUI_LAYOUT_PLAN V3). -->
          <div class="cc-row cc-row-tight">
            <span class="cc-muted cc-fs-2xs cc-lbl-col">Corner</span>
            <button v-if="mode === 'plane'" :class="['cc-btn cc-btn-ghost cc-btn-icon', { 'cc-btn-on cc-btn-on-tint': overviewShown }]"
                    @click="overviewShown = !overviewShown" :aria-pressed="overviewShown"
                    v-tooltip.top="'Overview in the corner — click it to jump'" aria-label="Show the overview minimap">
              <i class="pi pi-overview" />
            </button>
            <button v-if="mode === 'volume'" :class="['cc-btn cc-btn-ghost cc-btn-icon', { 'cc-btn-on cc-btn-on-tint': gizmoShown }]"
                    @click="gizmoShown = !gizmoShown" :aria-pressed="gizmoShown"
                    v-tooltip.top="'XYZ axes in the corner'" aria-label="Show the orientation gizmo">
              <i class="pi pi-axes" />
            </button>
          </div>
          <div class="cc-row cc-row-tight">
            <span class="cc-muted cc-fs-2xs cc-lbl-col"
                  v-tooltip.right="'Render knobs, live perf and diagnostics, as a section in the panel'">Debug</span>
            <CcToggle v-model="debugShown" aria-label="Show the Debug section" />
          </div>
        </div>
      </TeleportPopover>
  </div>
  <!-- The console row (GUI_LAYOUT_PLAN V2): what the viewer is doing — loading, level, renderer, GPU —
       off the image. Errors that break the view stay on the image. -->
  <VwConsoleRow :loading="error || gpuLentTo ? '' : starting ? `${starting}…`
                  : shownT < 0 ? (nT > 1 ? `Loading timepoint ${t}…` : 'Loading image…')
                  : canvasPartial ? 'Loading bricks…' : ''"
                :level="meta && (meta.levels?.length ?? 0) > 1 ? `L${bricksEnabled && mode === 'volume' && brickCurrentLevel !== undefined ? brickCurrentLevel : slabLevel}` : ''"
                :renderer="meta ? effectiveRendererLabel : ''"
                :integrated-gpu="!!activeAdapter && !activeAdapter.looksDiscrete"
                :cache="meta ? effectiveCacheMBLabel : ''" />
  </div>
</template>

<style scoped src="../components/viewerWindow/vwReadout.css"></style>
<style scoped>
.vw-page { display: flex; flex-direction: column; height: 100vh; }
.vw { display: flex; flex: 1; min-height: 0; background: var(--cc-surface-1); overflow: auto; }
/* The size slider shares its row with a toggle and a readout, so it needs a floor it cannot be
   squeezed below — `flex: 1` alone collapses it to nothing in a narrow panel. */
/* A population row: swatch, name that can shrink, count, toggle. The name is the only flexible part —
   letting the count or the toggle shrink is what made the channel rows overlap. */
.vw-swatch { flex: none; width: 0.7rem; height: 0.7rem; border-radius: var(--cc-radius-xs);
  border: 1px solid var(--cc-border); }
.vw-pop-name { flex: 1; min-width: 0; overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
.vw-key { white-space: nowrap; }
/* Shortcuts table — gesture rows × mode columns. Highlight the active mode's column so a user
   reads the CURRENT effect first; the other column stays legible as a reference for the swap. */
/* Caption row above a full-width slider — label on left, readout on right. Compact so it
   reads as a slider title, not another row of controls. */
/* Resolved-value caption under a control in the Advanced popover: sits just under the chip, one
   line, "Using: X" — : an Auto option must show what was picked. */
.vw-adv-using { margin: -0.15rem 0 0.15rem calc(var(--cc-lbl-col) + 0.4rem); }
.vw-adv-using.cc-sev-ok { color: var(--cc-sev-ok); }
.vw-adv-using.cc-sev-warn { color: var(--cc-sev-warn); }
.vw-adv-body { display: flex; flex-direction: column; gap: 0.4rem; margin-top: 4px; min-width: 16rem; }
.vw-adv-note { padding: 0.2rem 0 0.1rem; margin-left: calc(var(--cc-lbl-col) + 0.4rem); }
.vw-keys { border-collapse: collapse; margin-top: 4px; }
.vw-keys th, .vw-keys td { padding: 3px 8px 3px 0; text-align: left; vertical-align: middle; white-space: nowrap; }
.vw-keys th { font-weight: normal; }
.vw-keys .vw-keys-active { color: var(--cc-text); font-weight: 500; }
.vw-keys th.vw-keys-active { color: var(--cc-accent-strong); }
.vw-kbd { flex: none; min-width: 6.5rem; padding: 0.1rem 0.3rem; border: 1px solid var(--cc-border);
  border-radius: var(--cc-radius-xs); background: var(--cc-surface-2); font-family: inherit; }
.vw-ramp { flex: 1; min-width: 2rem; height: 0.5rem; border-radius: var(--cc-radius-xs); }
/* Minimum viewer size (napari keeps one too): below it the window scrolls rather than squeezing the
   canvas to a sliver under the Share toolbar. `.vw` scrolls because `#app` clips its overflow. */
.vw-canvas-wrap {
  position: relative; flex: 1; min-width: 320px; min-height: 320px;
  container-type: inline-size;   /* the corner column's bottom bound reads the image's width */
}
/* Bottom-left status chip: white-on-black so it stays legible against a bright tile composite. Same
   role as the centred `cc-empty-overlay` but out of the way of what the user is trying to look at.
   Error variant uses the canonical severity colour + icon (`lib/severity.ts` → `fail`), and re-enables
   `pointer-events` so the Reload button (device-lost case) is clickable. */
.vw-status-chip {
  position: absolute; left: 0.75rem; bottom: 0.75rem;
  pointer-events: none; max-width: calc(100% - 1.5rem);
}
/* the error and warning chips carry a button, so they take clicks */
.vw-status-chip-error { pointer-events: auto; }
.vw-status-chip-warn { color: var(--cc-hud-warn); pointer-events: auto; }
.vw-status-chip-btn { margin-left: 0.35rem; color: var(--cc-hud-text); }
/* The one-at-a-time stepper borrows the chip's look, top-centre. The light border keeps it visible on a
   black frame, where the chip's dark fill alone disappears. */
.vw-solo-chip {
  top: 0.75rem; bottom: auto; left: 50%; transform: translateX(-50%);
  pointer-events: auto; gap: 0.15rem; padding: 0.15rem 0.25rem;
  border: 1px solid color-mix(in srgb, var(--cc-hud-text) 35%, transparent); font-size: var(--cc-fs-sm);
}
.vw-solo-step { color: var(--cc-hud-text); }
.vw-solo-names { display: grid; min-width: 0; text-align: center; }
.vw-solo-name {
  grid-area: 1 / 1; visibility: hidden; padding: 0 0.15rem;
  white-space: nowrap; overflow: hidden; text-overflow: ellipsis;
}
.vw-solo-name-on { visibility: visible; }
/* Overview minimap — top-right of the canvas. Same visual language as the status chip (dark
   translucent panel) so it reads as a peer overlay. Cursor is `crosshair` because a click is a
   navigation, not a select. */
.vw-corner-nav {
  position: absolute; top: 0.75rem; right: 0.75rem;
  display: flex; pointer-events: none;
}
.vw-corner-tr {
  /* `top` is bound (`overlayTop`), level with On the image. How it looks may grow down to here and
     then scrolls. Narrow image: clear the centred playback bar it would sit beside; wide enough
     that the bar ends left of the column: only the scale bar. */
  position: absolute; top: 0.75rem; right: 0.75rem; bottom: 9.5rem;
  display: flex; flex-direction: column; align-items: flex-end;
  pointer-events: none;
}
@container (min-width: 1200px) { .vw-corner-tr { bottom: 4rem; } }
/* only the widgets take clicks; the empty space passes them to the image */
.vw-corner-nav > *, .vw-corner-tr > * { pointer-events: auto; }
.vw-overview-wrap {
  position: relative;
  background: var(--cc-hud-bg); border: 1px solid var(--cc-border);
  border-radius: var(--cc-radius-xs); overflow: hidden;
  cursor: crosshair; touch-action: none;
}
.vw-overview-tissue {
  position: absolute; inset: 0; width: 100%; height: 100%;
  /* Downscaled from the deepest pyramid level; smoothing looks fine at tissue scale. */
  image-rendering: auto;
  pointer-events: none;
}
.vw-overview-svg { position: absolute; inset: 0; width: 100%; height: 100%; }
/* Faint tint over the (possibly empty) canvas so the frame stays visible before the thumbnail
   arrives. Once tissue is drawn behind, it shows through. */
.vw-overview-bg { fill: color-mix(in srgb, var(--cc-hud-text) 4%, transparent); }
.vw-overview-vp { fill: color-mix(in srgb, var(--cc-hud-text) 10%, transparent); stroke: var(--cc-accent); stroke-width: 1.5; }
/* No background: the renderer clears to black, and the overlay covers the pre-first-frame gap. */
.vw-canvas { display: block; width: 100%; height: 100%; cursor: grab; touch-action: none; }
.vw-canvas:active { cursor: grabbing; }
/* Crosshair when the viewer is in selection mode — the cursor is the honest indicator that a click
   will pick a cell rather than pan. Same intent as the mode icon in the sidebar, right at the
   pointer where the user is looking. */
.vw-canvas-select { cursor: crosshair; }
.vw-canvas-select:active { cursor: crosshair; }
/* Measure mode's ruler — the select rectangle's accent, a HUD chip for its length at the midpoint */
.vw-ruler { position: absolute; inset: 0; width: 100%; height: 100%; overflow: visible; }
.vw-ruler line { stroke: var(--cc-accent-strong); stroke-width: 2; }
.vw-ruler circle { fill: var(--cc-accent-strong); }
.vw-ruler-label { position: absolute; transform: translate(-50%, calc(-100% - 6px)); white-space: nowrap; }
/* Cursor readout: a HUD chip stacked in lines, placed beside the pointer (`readoutStyle`) */
.vw-readout-pop { display: inline-flex; align-items: center; gap: 0.3rem; }
/* channels fill a column to READOUT_CHANNEL_ROWS, then start the next */
.vw-readout-grid { display: grid; grid-auto-flow: column; column-gap: 1rem; row-gap: 0.05rem; }
/* Rubber-band rectangle overlay for a select-mode drag. Bright enough to see over any content,
   but semi-transparent so the cells underneath stay readable. Non-interactive so it never eats
   the pointerup that ends the gesture (that would strand the drag). */
.vw-pbox-clip { position: absolute; inset: 0; overflow: hidden; pointer-events: none; }
/* ROI spotlight: the box's own shadow, spread past any canvas, dims the rest; the clip above stops it
   at the canvas edge. Dashed while the shown frame is outside the ROI's time window. */
.vw-roi-spot {
  position: absolute; pointer-events: none;
  border: 1px solid var(--cc-accent-strong); border-radius: var(--cc-radius-sm);
  box-shadow: 0 0 0 100vmax color-mix(in srgb, var(--cc-bg) 65%, transparent);
}
.vw-roi-spot-off { border-style: dashed; }
.vw-roi-box3d { position: absolute; inset: 0; width: 100%; height: 100%; overflow: visible; }
.vw-roi-box3d line { stroke: var(--cc-accent-strong); stroke-width: 1.5; }
/* its own off-state: the 2D one sets a border style, which on this canvas-sized layer draws a border */
.vw-roi-box3d-off line { stroke-dasharray: 4 3; }
.vw-roi-box3d-label { transform: translate(-50%, -100%); bottom: auto; }
.vw-roi-spot-label { position: absolute; bottom: 100%; left: 0; margin-bottom: 2px; white-space: nowrap;
  color: var(--cc-text); }
.vw-preview-box {
  position: absolute; pointer-events: none;
  border: 1px dashed var(--cc-accent-strong);
}
/* Resize strips along the edges and squares at the corners — the only parts of the box that take the
   pointer, so the interior stays pannable. */
.vw-pbox-h { position: absolute; pointer-events: auto; }
.vw-pbox-body { position: absolute; inset: 0; pointer-events: auto; cursor: move; }
.vw-pbox-h-n, .vw-pbox-h-s { left: 6px; right: 6px; height: 8px; cursor: ns-resize; }
.vw-pbox-h-e, .vw-pbox-h-w { top: 6px; bottom: 6px; width: 8px; cursor: ew-resize; }
.vw-pbox-h-n { top: -4px; }
.vw-pbox-h-s { bottom: -4px; }
.vw-pbox-h-e { right: -4px; }
.vw-pbox-h-w { left: -4px; }
.vw-pbox-h-ne, .vw-pbox-h-nw, .vw-pbox-h-se, .vw-pbox-h-sw {
  width: 10px; height: 10px;
  background: var(--cc-accent-strong);
}
.vw-pbox-h-nw { top: -5px; left: -5px; cursor: nwse-resize; }
.vw-pbox-h-se { bottom: -5px; right: -5px; cursor: nwse-resize; }
.vw-pbox-h-ne { top: -5px; right: -5px; cursor: nesw-resize; }
.vw-pbox-h-sw { bottom: -5px; left: -5px; cursor: nesw-resize; }
.vw-pbox-bar {
  position: absolute;
  display: flex; gap: 2px; pointer-events: auto;
  background: var(--cc-hud-bg); border-radius: var(--cc-radius-xs); color: var(--cc-hud-text);
}
.vw-pbox-grip { cursor: move; }
.vw-pbox-hint { pointer-events: none; }
.vw-select-rect {
  position: absolute; pointer-events: none;
  border: 1px solid var(--cc-accent-strong);
  background: color-mix(in srgb, var(--cc-accent-strong) 15%, transparent);
}

.vw-bar-lead { justify-self: center; }
.vw-bar-pm { width: 100%; justify-content: center; padding-inline: 0; font-variant-numeric: tabular-nums; }
.vw-bar-slider { width: 100%; min-width: 0; }
.vw-bar-ro { display: inline-flex; align-items: center; justify-content: flex-end; gap: 0.2rem;
  white-space: nowrap; }
.vw-bar-zw { width: 6rem; }
.vw-bar-pmro { display: inline-block; min-width: 3ch; text-align: right; }
.vw-bar-level { width: 5.4rem; }
.vw-top { display: flex; flex-direction: column; gap: 0.35rem; }
.vw-top-end { margin-left: auto; }
/* The turn's angle, in an icon button's square so the top row does not wrap (degrees in the tooltip). */
.vw-turn-deg { font-size: var(--cc-fs-2xs); font-variant-numeric: tabular-nums; letter-spacing: -0.02em; }
.vw-edit-banner {
  flex-shrink: 0; gap: 0.5rem; padding: 0.35rem 0.75rem;
  background: var(--cc-tint-amber); border-bottom: 1px solid var(--cc-border);
}
.vw-edit-slot {
  flex: 1; display: flex; flex-direction: column; align-items: center; justify-content: center; gap: 0.25rem;
  border: 1px dashed var(--cc-border); border-radius: var(--cc-radius-sm); text-align: center;
}
.vw-side-foot {
  margin-top: auto; padding-top: 0.35rem; border-top: 1px solid var(--cc-border);
  display: flex; justify-content: flex-end;
}
.vw-side {
  /* The sections' column inside How it looks (VwLookBox), which pads and bounds it. */
  flex: 1 1 auto; min-width: 0; min-height: 0;
  /* x:hidden, y:auto — leaving x at the default `visible` lets the RangeSlider's thumb overhang
     and any tight row visually escape past the sidebar's right edge. Only
     the vertical axis needs to scroll. */
  overflow: hidden auto;
  display: flex; flex-direction: column; gap: 0.35rem;
}
/* Every row is its own height — no vertical shrinking. In a tall column with more content than
   fits, the default `flex-shrink: 1` was compressing every row (the 2D/3D segmented toggle,
   Reset view button, brick-map grid) instead of letting `.vw-side` scroll.
   `CollapsibleSection` already sets `flex-shrink: 0` on its own root; this covers everything else.
   `flex-grow: 0` for the mirror case: the Depth range slider (`.rs` has `flex: 1` so it grows in
   its intended horizontal `.cc-row` parent) and the Plane / Fps `<input type=range>` (`.vw-grow`
   is `flex: 1` for the same horizontal fill) are direct children of `.vw-side` in the current
   template. In a column flex parent, `flex-grow: 1` stretches them along the VERTICAL axis,
   leaving huge gaps between the caption and the slider, and the slider and the next control
. The `.vw-side > .vw-grow`/`.rs` overrides carry a third simple selector
   so they beat `.vw-grow { flex: 1 }` on specificity — under Vue scoped compilation only the LAST
   simple selector gets the `[data-v-…]` suffix, so `.vw-side > *` and `.vw-grow` tied at (0,2,0)
   and declaration order let `.vw-grow` win, which is why the earlier `.vw-side > * { flex-grow: 0 }`
   didn't actually take. */
.vw-side > * { flex-shrink: 0; flex-grow: 0; }
.vw-side > .vw-grow, .vw-side > .rs { flex-grow: 0; }
/* The sections are `fill="content"`: the open one is as tall as its content and shrinks (scrolling
   inside) only when How it looks reaches its bound — no floor, so a short section never pads out. */

.vw-ch { padding: 0.35rem 0.4rem; display: flex; flex-direction: column; gap: 0.2rem;
  /* RangeSlider now self-contains its thumbs, but keep the belt on: any content that outgrows the
     card (a stray-wide readout, a wrapping row) is clipped rather than poking past the card border
. */
  min-width: 0; overflow: clip; }
.vw-ch :deep(.rs) { min-width: 0; }
.vw-ch-compact { padding-top: 0.15rem; padding-bottom: 0.15rem; }
/* The fold chevron sits in the card's left padding so names line up compact or not. */
.vw-ch-fold { margin-left: -0.45rem; }
.vw-ch-name { flex: 1; min-width: 0; overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
.vw-ch-af-badge { flex: none; padding: 0 0.35rem; border-radius: var(--cc-radius-pill);
  border: 1px solid var(--cc-accent); background: transparent; color: var(--cc-accent);
  font-weight: 600; letter-spacing: 0.02em; cursor: pointer; line-height: 1.2; }
.vw-ch-af-badge:hover { background: color-mix(in srgb, var(--cc-accent) 15%, transparent); }
.vw-ch-af-badge-off { border-color: var(--cc-border); color: var(--cc-text-dim); text-decoration: line-through; }
.vw-ch-af-badge-off:hover { background: color-mix(in srgb, var(--cc-text-dim) 12%, transparent); }
/* The thumbs are centred on their value, so half of one overhangs at either end of the rail. Room for
   that, or they sit on the card's border. */
.vw-ch { padding-left: 0.7rem; padding-right: 0.7rem; }
.vw-ch-master { margin-bottom: 0.35rem; }
.vw-ch-master-end { margin-left: auto; }
.vw-grow { flex: 1; min-width: 0; }
/* The numbers beside a slider change width as they count up (9 → 10 → 100), and the slider is `flex: 1`
   next to them — so without a fixed box the track resized on every frame of playback. That is the other
   half of what read as the panel jiggling. */
.vw-num { flex: none; min-width: 4.5rem; text-align: right; }
/* Tile residency mini map — spatial analog of the timecourse strip. Same visual language: cells on
   `--cc-surface-2`, filled `--cc-accent` when resident. Loading is amber (`--cc-sev-warn`) rather
   than the strip's `--cc-accent-tint`, per "just blue dots and amber for loading"
   (2026-08-26) — a loading tile in flight has a different meaning from a queued next timepoint. */
.vw-tilemaprow { display: flex; align-items: flex-start; gap: 0.3rem; }
.vw-tilemap {
  display: grid; gap: 1px; flex: 1; min-width: 0;
  background: var(--cc-surface-2);
  padding: 1px; border-radius: var(--cc-radius-xs);
}
.vw-tilemap-cell { background: var(--cc-surface-2); border-radius: var(--cc-radius-xs); }
.vw-tilemap-cell.is-resident { background: var(--cc-accent); }
.vw-tilemap-cell.is-loading { background: var(--cc-sev-warn); }
/* Bench-chip GPU-cost budget hints — color only, no font-size change (the chip uses `cc-fs-3xs`,
   and `cc-muted-warn`/`cc-muted-error` also bump size). Thresholds: p95 > 16 ms = 60 Hz budget
   slipped; p95 > 33 ms = 30 Hz too. Standard fps split. */
.vw-gpu-warn { color: var(--cc-sev-warn); }
.vw-gpu-fail { color: var(--cc-sev-fail); }
/* Brick residency map: `gridCols` per row so multi-Z stacks look square-ish rather than a long
   horizontal strip. Each cell wraps one Z slice with a small z label below. Same cell language as
   the tile map (blue = resident, amber = fetching). */
.vw-brickmapgrid { display: grid; gap: 0.25rem; }
.vw-brickmap-col { display: flex; flex-direction: column; align-items: center; gap: 2px; min-width: 0; }
.vw-brickmap-slice { min-width: 0; width: 100%; }
.vw-brickmap-zlabel { line-height: 1; }
/* Cache map in the Debug section: the tile map takes the overview's size (same image extent); the
   brick grid fits that box by its own aspect. `flex: none` so `.vw-tilemap`'s `flex: 1` cannot stretch it. */
.vw-cachemap {
  flex: none;
  background: var(--cc-hud-bg); border: 1px solid var(--cc-border);
  border-radius: var(--cc-radius-xs); padding: 2px;
}
.vw-icon-spacer { display: inline-block; flex: none; }
/* Debug panel readout — two-column grid so labels and values line up without a table. Flush
   with the controls above (no horizontal inset), consistent vertical rhythm. `align-items:
   center` keeps the value baselines centered against the taller label text — grid's default
   `start` alignment left values crowded to the top of each row. */
.vw-bench-grid {
  display: grid; grid-template-columns: auto 1fr;
  align-items: center;
  column-gap: 0.5rem; row-gap: 0.15rem;
  padding: 0.1rem 0 0.2rem;
}
/* Every eyebrow inside the Debug section gets the same top rhythm. Scoped via `.vw-debug-head`
   so it doesn't reach the other sidebar sections. The first eyebrow inside CollapsibleSection
   drops its top gap so the section header isn't followed by dead space. */
.vw-debug-head { margin-top: 0.55rem; }
.vw-debug-head:first-child { margin-top: 0.2rem; }
.vw-bench-btns { justify-content: flex-end; gap: 0.3rem; margin-top: 0.55rem; }
/* Bench-recording state visibility. `.vw-rec-pill` sits inline in the Perf eyebrow — a small
   amber dot + "REC" that's hard to miss without stealing space. `.vw-rec` tints the "(session)"
   suffix on the Frames row so the mode is legible from the number itself. */
.vw-rec-pill {
  color: var(--cc-sev-warn); font-weight: 700; letter-spacing: 0.04em;
  margin-left: 0.4rem;
}
.vw-rec { color: var(--cc-sev-warn); }
</style>
