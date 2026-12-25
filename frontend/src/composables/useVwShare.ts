/**
 * The viewer window's share surface: the frame read off the GPU (`readViewerFrame`), the opener's
 * capture / screenshot / draw hooks (`window.__ccecelia*`, read off this popup by
 * `stores/shareTarget.ts`), Save image, draw-and-note → `/api/viewer/capture` with its frozen
 * capture view, the landscape overlay and snapshot, and the MCP requests
 * (`viewer:landscape-request`, `viewer:request`). Moved out of `ViewerWindow.vue`
 * (docs/todo/VIEWER_SPLIT_PLAN.md S6). It changes the view only through the pending view state the
 * window's keyframe restore applies. The post-Save chip is `useShareToast`, shared with the plot
 * canvases' `useCanvasShare`.
 */
import { ref, computed, watch, onMounted, onUnmounted, nextTick, type Ref } from 'vue'
import { useSettingsStore } from '../stores/settings'
import { useViewerStore } from '../stores/viewer'
import { useKiwiStore } from '../stores/kiwi'
import { useWsStore } from '../stores/ws'
import { useShareToast } from './useShareToast'
import type { useCaptureDestination } from './useCaptureDestination'
import { mergeViewState, planOverlays, planPopTypes, replyToRequest, type OverlayReport } from '../utils/viewer/viewerRequest'
import { awaitIdle } from '../utils/awaitIdle'
import { debouncedLatest } from '../utils/debouncedLatest'
import type { L0Rect } from '../utils/viewerPick'
import { captureOverlayLayers, type CapturedLayer } from '../utils/overlayLayers'
import { drawnMaskVn, landscapeLabelsVn } from '../utils/viewerLabels'
import { computeLandscape, readCanvasImageData, augmentLandscape, landscapeViewL0, imageTileGrid, screenTileIds,
         type LandscapeResult, type AugmentTile } from '../utils/landscape'
import { plotHostToImageURL, loadImg, downloadDataUrl, fitPngLongSide } from '../plots/export'
import { screenshotFilename, isScreenshotChrome } from '../utils/viewerScreenshot'
import { buildCaptureAddress, captureTimeS, type OverlayMark, type CaptureAddress } from '../utils/captureAddress'
import { composeFrameWithOverlay } from '../utils/overlayCompose'
import { announceShareOutcome, shareFailMessage } from '../utils/shareOutcome'
import { MEDIA_BG } from '../plots/fixedColours'
import { postJson, tryApi } from '../utils/api'
import type { VolumeRenderer } from '../lib/webgpu/volumeRenderer'
import type { TileRenderer } from '../lib/webgpu/tileRenderer'
import { quarterTurns, type OrbitCamera, type ViewerMeta } from '../utils/volumeViewer'
import type { ViewerViewState } from '../utils/viewer/viewState'
import type { OverlayPayload, MultiTrackResult } from '../utils/viewerOverlays'
import type { VwPopLayer } from '../components/viewerWindow/VwPopulationsSection.vue'
import { stillChannelKey } from '../utils/viewLegend'
import { tileDrawList } from '../utils/tileViewer'

export interface VwShareDeps {
  projectUid: string
  imageUid: string
  meta: Ref<ViewerMeta | null>
  cam: Ref<OrbitCamera>
  /** the timepoint on the canvas (-1 while loading) and the 2D plane — refs, the landscape watches them */
  shownT: Ref<number>
  zPlane: Ref<number>
  /** the window's reactive draw spec (landscape, grid density, track eyes) */
  spec: { landscape: boolean; gridDensity: number; trackVisible: Record<string, boolean> }
  captureDest: ReturnType<typeof useCaptureDestination>
  canvas: () => HTMLCanvasElement | null
  renderer: () => VolumeRenderer | null
  tileRenderer: () => TileRenderer | null
  useTiles: () => boolean
  overlayExtent: () => { x: number; y: number; unit?: string | null } | null
  popLayers: () => VwPopLayer[]
  popDrawn: (l: VwPopLayer, path: string) => boolean
  trackPayloads: () => Map<string, OverlayPayload>
  trackclustPayloads: () => Map<string, OverlayPayload>
  trackSources: () => MultiTrackResult['sources']
  maskName: () => string
  maskHidden: () => boolean
  previewVn: () => string
  /** the mask on screen is an agent's scratch layer, not a segmentation */
  maskIsScratch: () => boolean
  liveVn: () => string
  cellTableNames: () => string[]
  valueName: () => string
  imageName: () => string | undefined
  mode: () => 'plane' | 'volume'
  singlePlane: () => boolean
  zLoaded: () => [number, number]
  busy: () => boolean
  t: () => number
  liveViewState: (atT?: number) => ViewerViewState | null
  lensReport: () => Record<string, unknown> | null
  placeLens: (l: unknown, live: ViewerViewState | null) => void
  /** what the viewer draws over the channels: the segmentation and the population rows' eyes */
  overlayReport: () => OverlayReport
  /** switch overlays as `planOverlays` laid them out, through the sections' own setters */
  applyOverlays: (plan: ReturnType<typeof planOverlays>) => void
  /** the set whose panel switches (`settings.getPopVisible`) this viewer draws by */
  setUid: () => string
  /** refetch the population layers and track ribbons, resolving once they are drawn */
  reloadOverlays: () => Promise<unknown>
  /** open the ROI list on set `suffix` and select ROI `id` as a row click does */
  gotoRoi: (suffix: string, id: string) => Promise<{ roi?: Record<string, unknown>; error?: string }>
}

export function useVwShare(d: VwShareDeps) {
  const { projectUid, imageUid } = d
  const settings = useSettingsStore()
  const viewerStore = useViewerStore()
  const kiwiStore = useKiwiStore()
  // The frame on screen as a 2D canvas — the ONE reader of the viewer's pixels (Save PNG, the board
  // strip, Share, the landscape). Rendered off the GPU by the active renderer (`readFrame`,
  // `lib/webgpu/frameReadback.ts`) rather than snapshotted from the canvas: the browser's snapshot of
  // a WebGPU canvas is the browser's business and can read back black while the screen shows the
  // image. The snapshot stays as the fallback for a frame the GPU read cannot give (past the
  // device's texture limit).
  async function readViewerFrame(): Promise<HTMLCanvasElement | null> {
    const el = d.canvas()
    if (!el) return null
    const tr = d.tileRenderer(), m = d.meta.value
    const data = d.useTiles()
      ? (tr && m ? await tr.readFrame(tileDrawList(tr.residentTiles(), m, d.t(), d.zPlane.value)) : null)
      : (await d.renderer()?.readFrame()) ?? null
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
    const ext = d.overlayExtent()
    const layers = captureOverlayLayers({
      popLayers: d.popLayers().map(l => ({ layer: l, pops: l.payload.pops })),
      pointDrawn: (l, p) => d.popDrawn(l, p.path),
      trackVns: d.trackPayloads().keys(),
      trackclust: d.trackclustPayloads().entries(),
      drawn: new Map(d.trackSources().map(s => [s.vn, s.drawn])),   // source key → tails' colour
      // a scratch layer's name is not a segmentation's: the capture records no mask for it
      labelName: d.maskIsScratch() ? '' : drawnMaskVn(d.maskName(), d.maskHidden()),
    })
    return {
      png: frame.toDataURL('image/png'),
      extentUm: ext && ext.x > 0 && ext.y > 0 ? { x: ext.x, y: ext.y, unit: ext.unit ?? 'µm' } : null,
      imageUid, valueName: d.valueName(), overlayLayers: layers,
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
  // While Save image composites, the still overlay (a kept element) draws the channel key, so the PNG
  // names its channels; the live view stays uncluttered. Null otherwise.
  const capturing = ref(false)
  const stillKey = computed(() => capturing.value && d.meta.value ? stillChannelKey(d.meta.value.channels) : null)
  async function viewerScreenshot(): Promise<{ png: string; imageName: string }> {
    capturing.value = true
    try {
      await nextTick()
      return await composeViewerScreenshot()
    } finally {
      capturing.value = false
    }
  }
  async function composeViewerScreenshot(): Promise<{ png: string; imageName: string }> {
    const el = d.canvas()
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
    return { png, imageName: d.imageName() ?? '' }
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
  const { shareToast, showShareToast, dismissShareToast } = useShareToast()
  const drawAddressLine = computed(() => {
    const bits: string[] = []
    if (imageUid) bits.push(imageUid)
    if (d.valueName()) bits.push(d.valueName())
    if (d.shownT.value >= 0) bits.push(`t=${d.shownT.value}`)
    if (d.zPlane.value >= 0) bits.push(`z=${d.zPlane.value}`)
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
      cols: d.spec.gridDensity, rows: d.spec.gridDensity,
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
      if (!d.spec.landscape || !d.meta.value || d.shownT.value < 0) { landscape.value = null; return }
      if (!d.canvas()) return
      const result = await readViewLandscape()
      if (!isCurrent()) return
      landscape.value = result
      if (!result) return
      if (projectUid) {
        // Fire-and-forget publish for Kiwi's landscape refs (`kiwi_refs.jl`). MCP `get_landscape`
        // does not read this — it asks for `snapshotLandscape()`. A failed publish is harmless.
        postJson('/api/viewer/landscape', {
          projectUid, imageUid, valueName: d.valueName(),
          t: d.shownT.value, z: d.zPlane.value, landscape: result,
        }, { quiet: true }).catch(() => { /* silent — non-blocking */ })
      }
    },
    { wait: 200, maxWait: 400 },
  )
  const recomputeLandscape = () => recomputeLandscapeSched.schedule()
  watch(() => d.spec.landscape, on => {
    if (on) recomputeLandscape()
    else { recomputeLandscapeSched.cancel(); landscape.value = null }
  })
  watch(() => d.spec.gridDensity, () => { if (d.spec.landscape) recomputeLandscape() })
  watch([d.shownT, d.zPlane], () => { if (d.spec.landscape) recomputeLandscape() })
  // Recompute on pan / zoom too — the landscape is in VIEWPORT coords (same rule as GridOverlay:
  // "B3 is a quarter of what's currently visible"), so a camera move changes what the tiles cover.
  // Without this the tile fills sit over the OLD viewport region while the underlying image scrolls
  // past — the "funky" symptom the maintainer flagged 2026-09-20. Debounced by the shared sink so a scroll
  // gesture emits one recompute at the release cadence rather than per-wheel-tick.
  watch(() => [d.cam.value.panX, d.cam.value.panY, d.cam.value.dist, d.cam.value.yaw, d.cam.value.pitch, d.cam.value.roll],
        () => { if (d.spec.landscape) recomputeLandscape() })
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
    const el = d.canvas()
    if (!el) return null
    const canvasW = Math.max(1, el.clientWidth)
    const canvasH = Math.max(1, el.clientHeight)
    const baseLandscape = d.meta.value && d.shownT.value >= 0 ? await readViewLandscape() : null
    const landscapeView = d.meta.value ? landscapeViewL0({
      mode: d.mode(), cam: d.cam.value, meta: d.meta.value, canvasW, canvasH,
      perspective: settings.viewerVolumeProjection === 'persp',
    }) : null
    if (baseLandscape && d.meta.value) {
      const visibleChannels = d.meta.value.channels
        .map((ch, i) => ({ index: i, name: ch.name, visible: ch.visible }))
        .filter(ch => ch.visible)
        .map(({ index, name }) => ({ index, name }))
      // '' when no durable mask is drawn (eye off, or a preview / live store covering it — those have
      // no label_props) — backend skips segCount
      const labelsVn = landscapeLabelsVn(d.maskName(), d.maskHidden(), d.previewVn(), d.liveVn())
      // Pops snapshot: every population layer the viewer draws — each (segmentation, pop type)
      // and the pops in it whose eye is on — so the tile counts are the dots on screen.
      const popLayersSnap = d.popLayers().map(l => ({
        valueName: l.vn, popType: l.popType,
        paths: l.payload.pops.filter(p => d.popDrawn(l, p.path)).map(p => p.path),
      })).filter(l => l.paths.length > 0)
      // Tracks snapshot: first vn the panel has ticked visible under the tracks eye. Same
      // "one at a time" discipline `labelName` uses for the labels layer — the backend
      // computes ONE tracks summary per tile, not per-vn. Untracked vn ⇒ backend drops.
      const trackVn = (() => {
        const names = d.cellTableNames()
        if (!imageUid || !names.length) return ''
        const vis = d.spec.trackVisible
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
        // A 2D image has `meta.nZ == 1` and `d.mode() === 'plane'` at all times, so
        // zLo == zHi == 0 and the backend's z-filter is a no-op — zero behaviour change.
        const nZ = Math.max(1, d.meta.value?.nZ ?? 1)
        const maxZ = nZ - 1
        const rm: 'plane' | 'volume' = d.singlePlane() ? 'plane' : 'volume'
        const [zLo, zHi] = rm === 'volume'
          ? d.zLoaded()
          : [Math.max(0, d.zPlane.value - 1), Math.min(maxZ, d.zPlane.value + 1)]
        try {
          const cRes = await tryApi(postJson<{
            tiles?: AugmentTile[],
            sourceRun?: LandscapeResult['sourceRun'],
            viewport?: { renderMode: string; zLo?: number; zHi?: number; view?: L0Rect },
          } | null>('/api/viewer/landscape/compute', {
            projectUid, imageUid, valueName: d.valueName(),
            t: d.shownT.value, z: d.zPlane.value,
            renderMode: rm, zLo, zHi, view: landscapeView,
            // turned: the backend tiles the IMAGE rect, so on its side its grid is the screen's swapped
            ...imageTileGrid(baseLandscape.grid.rows, baseLandscape.grid.cols, quarterTurns(d.cam.value)),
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
                                             Math.round(quarterTurns(d.cam.value)))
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
    const el = d.canvas()
    if (!el || !projectUid) { drawMode.value = false; return }
    drawBusy.value = true
    try {
      // Composite the drawn marks INTO the frame PNG so `get_capture(id)` returns pixels-with-marks,
      // not a bare frame + colourless vector overlay Claude can't tie back to what the user meant.
      // See utils/overlayCompose.ts for the palette + rationale (2026-09-19 fix — the shipped share
      // flow stored marks as a separate colourless overlay).
      const png = await composeFrameWithOverlay((await readViewerFrame()) ?? el, payload.overlay)
      const ext = d.overlayExtent()
      const address = buildCaptureAddress({
        projectUid, imageUid, valueName: d.valueName(),
        t: d.shownT.value >= 0 ? d.shownT.value : undefined,
        z: d.zPlane.value >= 0 ? d.zPlane.value : undefined,
        extentUm: ext && ext.x > 0 && ext.y > 0 ? { x: ext.x, y: ext.y, unit: ext.unit ?? 'µm' } : undefined,
        timeS: captureTimeS(d.shownT.value, d.meta.value?.frameIntervalMin),
      })
      // Full viewState snapshot so a later Refocus / Blackboard-attachment click can restore the
      // exact camera + channels the user saw when they shared — same shape ImageStripView's
      // zoom-to-source uses. Blackboard + Kiwi push this into the pending-viewState channel; the
      // popup applies it through the SAME apply path a keyframe restore uses. Backend accepts the
      // field via `envelope.viewStateSnapshot` (captures_api.jl) and returns it on read.
      const viewStateSnapshot = d.liveViewState(d.shownT.value)
      // Snapshot the CURRENT landscape into the capture envelope, so `get_capture(id)` returns
      // pixels + marks + view state + landscape in one call. The live in-memory landscape bag is
      // ephemeral (1 h TTL, gone on restart); the capture-attached copy is durable.
      const landscapeSnapshot = await snapshotLandscape()
      // KIWI_CAPTURE_AND_BLACKBOARD_PLAN P1: read the toggle values ONCE here so a toggle flip while
      // the POST is in flight doesn't split the request/response semantics — the flags decide both
      // what we ask the backend to do and what we do locally afterwards.
      const sendToPaired = d.captureDest.sendToPaired.value
      const attachToKiwi = d.captureDest.attachToKiwi.value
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
  async function onLandscapeRequest(data: Record<string, unknown>) {
    if (String(data.imageUid ?? '') !== imageUid || String(data.projectUid ?? '') !== projectUid) return
    const requestId = String(data.requestId ?? '')
    if (!requestId || !d.meta.value || d.shownT.value < 0) return
    const snap = await snapshotLandscape()
    if (!snap) return
    postJson('/api/viewer/landscape', {
      projectUid, imageUid, valueName: d.valueName(),
      t: d.shownT.value, z: d.zPlane.value, landscape: snap, requestId,
    }, { quiet: true }).catch(() => { /* the server's wait times out into "no_viewer" */ })
  }

  // MCP `get_viewer_screenshot` / `set_viewer_view` (api/src/viewer_request.jl): the window showing this
  // image answers. A screenshot is Save image's composite; a view is merged onto the live one and
  // applied through the keyframe restore (`pendingViewState`), then answered with the view it landed on.
  /** Resolves once a frame is on the canvas (`shownT`), no timepoint is loading (`busy`) and two frames
   *  have drawn, or after `ms`. */
  async function renderIdle(ms = 20000) {
    await awaitIdle(() => d.busy() || d.shownT.value < 0, { timeoutMs: ms })
    for (let i = 0; i < 2; i++) await new Promise(r => requestAnimationFrame(() => r(null)))
  }
  /** Resolves once the restore watcher has consumed the pending view state (or after 20 s). */
  async function viewApplied() {
    const id = viewerStore.pendingViewState?.updateId
    if (id === undefined) return
    await awaitIdle(() => viewerStore.pendingViewState?.updateId === id, { timeoutMs: 20000, settleMs: 0 })
  }
  /** MCP `set_viewer_view` `overlays.popTypes`: flip the panel's pop-type switches (the setter
   *  "On the image" calls), then wait for the overlays they fetch, so their rows are listed. */
  async function setPopTypes(changes: { popType: string; on: boolean }[]) {
    const su = d.setUid()
    if (!su) throw new Error('this viewer has no set, so no population type switches')
    for (const { popType, on } of changes) settings.setPopVisible(su, popType, on)
    await d.reloadOverlays()
  }
  async function onViewerRequest(data: Record<string, unknown>) {
    if (String(data.imageUid ?? '') !== imageUid || String(data.projectUid ?? '') !== projectUid) return
    const requestId = String(data.requestId ?? '')
    if (!requestId || !d.meta.value || !d.canvas()) return
    const args = (data.args ?? {}) as Record<string, unknown>
    let result: Record<string, unknown>
    try {
      if (data.kind === 'screenshot') {
        await renderIdle()
        // never a silent black picture: no frame on the canvas is an answer of its own
        if (d.shownT.value < 0) throw new Error(`no frame drawn at t ${d.t()} (${d.mode() === 'volume' ? '3D' : '2D'}) — still loading, or stuck`)
        const shot = await viewerScreenshot()
        const fit = await fitPngLongSide(shot.png, Number(args.maxSide) || undefined)
        const lens = d.lensReport()
        // the level-0 region on screen, the one the task preview reads — what a scratch layer's
        // `show_layer(…, bounds=region)` takes (docs/todo/SCRATCH_VIEWS_PLAN.md → S3)
        const region = viewerStore.openImage?.imageUid === imageUid ? viewerStore.visibleRegion : null
        result = { ...fit, view: d.liveViewState(d.shownT.value), overlays: d.overlayReport(),
                   ...(lens ? { lens } : {}), ...(region ? { region } : {}) }
      } else if (data.kind === 'view') {
        const live = d.liveViewState()
        if (!live) throw new Error('viewer not ready')
        const { view, unknown, errors } = mergeViewState(live, args.view)
        const overlays = (args.view as Record<string, unknown> | undefined)?.overlays
        // pop types first: a type switched on lists its rows only once its overlays land, so the
        // populations are planned against the report after that (and the switch undone on an error)
        const types = planPopTypes(overlays, d.overlayReport())
        errors.push(...types.errors)
        let plan = planOverlays(overlays, d.overlayReport())
        if (!types.popTypes.length) errors.push(...plan.errors)
        if (errors.length) throw new Error(`nothing changed — ${errors.join('; ')}`)
        if (types.popTypes.length) {
          await setPopTypes(types.popTypes)
          plan = planOverlays(overlays, d.overlayReport())
          if (plan.errors.length) {
            await setPopTypes(types.popTypes.map(x => ({ popType: x.popType, on: !x.on })))
            throw new Error(`nothing changed — ${plan.errors.join('; ')}`)
          }
        }
        viewerStore.setPendingViewState({ viewState: view, imageUid })
        await viewApplied()
        d.placeLens((args.view as Record<string, unknown> | undefined)?.lens, live)
        d.applyOverlays(plan)
        await renderIdle()
        const lens = d.lensReport()
        result = { view: d.liveViewState(), overlays: d.overlayReport(),
                   ...(lens ? { lens } : {}), ...(unknown.length ? { unknownLayers: unknown } : {}) }
      } else if (data.kind === 'roi') {
        const r = await d.gotoRoi(String(args.suffix ?? ''), String(args.roiId ?? ''))
        if (r.error) throw new Error(r.error)
        await viewApplied()
        await renderIdle()
        result = { roi: r.roi, view: d.liveViewState() }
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
  })
  onUnmounted(() => {
    delete (window as unknown as { __cceceliaViewerCapture?: unknown }).__cceceliaViewerCapture
    delete (window as unknown as { __cceceliaViewerScreenshot?: unknown }).__cceceliaViewerScreenshot
    delete (window as unknown as { __cceceliaViewerBeginDraw?: unknown }).__cceceliaViewerBeginDraw
    ws.off('viewer:landscape-request', onLandscapeRequest)
    ws.off('viewer:request', onViewerRequest)
  })

  return {
    viewerScreenshot,
    saveViewImage,
    stillKey,
    drawMode,
    drawBusy,
    shareToast,
    dismissShareToast,
    drawAddressLine,
    beginDraw,
    captureView,
    closeCaptureView,
    landscape,
    onReannotate,
    onDrawSave,
    onDrawCancel,
  }
}
