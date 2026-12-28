// The viewer window's overlay LOOK: which populations, tracks and mask colours are on and how they
// are drawn — the pop layers' eyes, run filter, colour-by and legend, point size, track colour mode and
// classes, the mask's population / track-cluster / colour-by table, which segmentation's mask is drawn,
// and the draw spec (`specSource` → `drawSpecOf`) a recording reads the same way
// (docs/todo/VIEWER_SPLIT_PLAN.md, S3).
//
// Loading the payloads and building the GPU buffers stays in the window (`loadOverlays`,
// `rebuildOverlays`, `loadTracks`): this hands them in as functions and owns the state they fill, so
// nothing here holds a second copy — the `useVwPlayback` pattern.
import { ref, computed, watch, shallowRef, toRaw } from 'vue'
import { usePopRunFilter, popRuns, runListed, shownRuns, runGroupKey, runEyeFlips } from '../utils/popRuns'
import { useSettingsStore } from '../stores/settings'
import { useViewerStore } from '../stores/viewer'
import { useLogStore } from '../stores/log'
import { useViewerPickSelection } from './useViewerPickSelection'
import { isStepMode, trackClassesUrl, type TrackClassInfo } from '../utils/viewer/trackClass'
import {
  samePopEyes, popEyeOn, eyeKey, offPaths, reconcileTrackclustEyes, trackclustRibbonRows, type PopEyes, type TrackclustEyePop,
} from '../utils/viewer/popEyes'
import { readGatingCurrent as readGatingCurrentFor } from '../utils/viewer/viewerLook'
import { drawSpecOf, type DrawSpecSource, type ViewerDrawSpec } from '../utils/viewer/drawSpec'
import { type ViewerMeta } from '../utils/volumeViewer'
import {
  overlaysUrl, popTypesUrl, type PresentPopTypes, drawnColourScale, drawnValueGroups, overlayLayersSummary, trackedLabelCount, type OverlayPayload, type OverlayPop, type MultiTrackResult,
} from '../utils/viewerOverlays'
import { tracksReplaced, withTrackChanges, type TrackChanges } from '../utils/viewer/trackEdit'
import { patchPopsLook, type PopLook } from '../utils/viewer/overlayTick'
import {
  heatUnit, type OverlayStyle, isTrackDrawable, type TrackColorMode, type UntrackedDots,
} from '../utils/viewerOverlays'
import { CELL_POP_TYPES } from '../utils/overlayAutoShow'
import { maskStoreFor, maskSlotVn, drawnMaskVn, shownLabelFiles, type MaskStore } from '../utils/viewerLabels'
import { scratchLayerOf, scratchLayerForVersion, scratchLayerOnView, type ScratchView } from '../utils/viewer/scratchLayers'
import {
  maskPopTable, popsMaskLayer, trackclustMaskLayer, colourByMaskLayer, type MaskPopLayer,
} from '../utils/maskPopTable'
import { toHex as rgbHex } from '../utils/colour'
import { POPULATION_PALETTE } from '../plots/plot'
import { errorMessage, getJson, postJson, tryApi } from '../utils/api'
import type { Ref, ComputedRef } from 'vue'
import type { VwPopLayer } from '../components/viewerWindow/VwPopulationsSection.vue'

export interface VwOverlayLookDeps {
  projectUid: string
  imageUid: string
  meta: Ref<ViewerMeta | null>
  /** the version asked for (`meta.valueName` is the one loaded) */
  valueName: Ref<string>
  setUid: ComputedRef<string>
  redraw: () => void
  /** rebuild the GPU point / track buffers from the payloads already loaded */
  rebuildOverlays: () => void
  loadOverlays: () => Promise<void>
  loadTracks: () => Promise<void>
  applyPopEyes: (next: Map<string, PopEyes>) => void
  /** the colour-by column the window's ribbon payloads were fetched with */
  trackclustPayloadsCb: () => string
  /** the timepoint and planes on screen: a scratch layer is drawn only where it was written */
  scratchView: Ref<ScratchView | null>
  /** what the waiting edits do to each segmentation's tracks (`useVwTrackChanges`) */
  trackChanges: Ref<ReadonlyMap<string, TrackChanges>>
}

export function useVwOverlayLook(d: VwOverlayLookDeps) {
  const { projectUid, imageUid, meta, valueName, setUid } = d
  const settings = useSettingsStore()
  const viewerStore = useViewerStore()
  const logStore = useLogStore()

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
  /** The payloads as fetched, for loading and patching them. Everything that draws or counts reads the ones of the
   *  same name below, which have the waiting track edits on them, as the mask shows its own edits. */
  const storedLayers = {
    popLayers: ref<PopLayer[]>([]),
    trackPayloads: ref<Map<string, OverlayPayload>>(new Map()),
    trackclustPayloads: ref<Map<string, OverlayPayload>>(new Map()),
    maskTrackclust: ref<{ vn: string; payload: OverlayPayload } | null>(null),
    maskColourBy: ref<{ vn: string; colourBy: string; payload: OverlayPayload } | null>(null),
  }
  /** `added`: with the cells drawn since. A population's cells are its own, so its layers go without. */
  function edited(vn: string, payload: OverlayPayload, added = false): OverlayPayload {
    const raw = toRaw(payload), out = withTrackChanges(raw, d.trackChanges.value.get(vn), meta.value?.voxelUm, added)
    return out === raw ? payload : out
  }
  function editedOne<T extends { vn: string; payload: OverlayPayload }>(l: T, added = false): T {
    const payload = edited(l.vn, l.payload, added)
    return payload === l.payload ? l : { ...l, payload }
  }
  const popLayers = computed(() => storedLayers.popLayers.value.map(l => editedOne(l)))
  /** Some payload held is of tracks replaced since: true, and `loadOverlays` + `loadTracks` read them anew. `all`: any
   *  held counts, for a run that ended may have moved cells of the same tracks, which no stamp tells. */
  function dropReplacedTracks(all = false): boolean {
    const old = (vn: string, p: OverlayPayload) => all || tracksReplaced(p, d.trackChanges.value.get(vn))
    const { popLayers: pops, trackPayloads: own, trackclustPayloads: tc, maskTrackclust: mt, maskColourBy: mc } = storedLayers
    const drop = [...own.value].filter(([vn, p]) => old(vn, p))
    for (const [vn] of drop) own.value.delete(vn)          // the only ones `loadTracks` keeps
    return drop.length > 0 || [...tc.value].some(([vn, p]) => old(vn, p))
      || [...pops.value, mt.value, mc.value].some(l => !!l && old(l.vn, l.payload))
  }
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
  const trackPayloads = computed(() => new Map([...storedLayers.trackPayloads.value].map(([vn, p]) => [vn, edited(vn, p, true)])))
  /** Trackclust pops payload per ticked vn — a SECOND cache, keyed on the same vns but fetched with
   *  `popType=trackclust` so `pops` carries the track-cluster populations for that vn. Populated on
   *  loadTracks when the panel's Trackclust master toggle is on; used by rebuildOverlays to add one
   *  filtered-by-pop-labels source per trackclust pop with `pop.colour`. See
   *  VIEWER_CONTROLS_SPLIT_PLAN.md → P7 tail. */
  const trackclustPayloads = computed(() => new Map([...storedLayers.trackclustPayloads.value].map(([vn, p]) => [vn, edited(vn, p)])))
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
    set: (v) => { if (setUid.value) settings.setTrackColorMode(setUid.value, v); d.rebuildOverlays() },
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
    d.rebuildOverlays()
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
  watch(() => shownPopTypes.value.join(','), () => { void d.loadOverlays() })
  watch(() => [spec.showGatedTracks, !!spec.popVisible.trackclust, ...Object.entries(spec.trackVisible).filter(([, v]) => v).map(([k]) => k)].join(','),
        () => { void d.loadTracks() })
  // "Tracked only" dims untracked dots of the segmentations whose tracks are drawn — a recolour of the
  // points, so a rebuild, no fetch
  watch(() => [spec.dimUntracked.join(','), spec.hideUntracked.join(',')].join('|'), () => d.rebuildOverlays())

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
  watch(colourBy, () => { void d.loadOverlays(); if (spec.popVisible.trackclust) void d.loadTracks() })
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
  // The agent's scratch labels layer on THIS image (`show_layer`), '' when none: its own name, never a
  // segmentation's. Below a preview and a watched run, above the ticked mask; its ✦ chip closes it.
  // Not in `ViewerDrawSpec`, so a movie or still never records it (a draft, not a result).
  // Drawn only over the version it was written on (its geometry); over another its chip says so.
  // Off the timepoints / planes it was written on the slot falls back to the ticked mask.
  const scratchLayer = computed(() => {
    const l = scratchLayerForVersion(
      scratchLayerOf(viewerStore.scratchLayers, imageUid, 'labels'), meta.value?.valueName ?? valueName.value)
    return scratchLayerOnView(l, d.scratchView.value) ? l : null
  })
  const scratchVn = computed(() => scratchLayer.value?.name ?? '')
  const maskName = computed(() => maskSlotVn(previewVn.value, liveVn.value, scratchVn.value, labelName.value))
  /** Which store a mask's bytes come from (`maskStoreFor`) plus that store's rewrite stamp — the
   *  cache-buster every mask fetch path sends. */
  function maskStoreOf(vn: string): {
    store: MaskStore | undefined; storeId: number | undefined; liveSince: string | undefined
    scratchSession: string | undefined
  } {
    const store = maskStoreFor(vn, previewVn.value, liveVn.value, scratchVn.value)
    return { store, storeId: store === 'preview' ? viewerStore.previewLabels?.updateId
      : store === 'live' ? viewerStore.liveLabels?.updateId
      : store === 'scratch' ? scratchLayer.value?.updateId : undefined,
      // when the run started — lets the server serve the store a composite's segment step already
      // promoted (see `live_labels_store_path`)
      liveSince: store === 'live' ? viewerStore.liveLabels?.startedAt : undefined,
      scratchSession: store === 'scratch' ? scratchLayer.value?.session : undefined }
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
  // Session-only on/off for the mask on screen, so it can be compared against the signal it was drawn
  // from. Display state only — the mask stays loaded, so flipping it is a redraw, not a refetch.
  const maskHidden = ref(false)
  // The shown mask's track-cluster pops, for *Colour: Track clusters* — fetched for the mask's
  // segmentation whatever the trackclust ribbon chip says (the ribbons' `trackclustPayloads` is only
  // filled while it is on). Kept with an empty `pops`, so a segmentation without track clusters draws
  // its cells grey, as a movie's mask does (`mask_pop_colours`).
  const maskTrackclust = computed(() => storedLayers.maskTrackclust.value && editedOne(storedLayers.maskTrackclust.value))
  // The shown mask's colour-by payload, for a mask coloured by every cell's value (`maskColourFor` → `colourBy`) (`loadMaskColourBy`).
  const maskColourBy = computed(() => storedLayers.maskColourBy.value && editedOne(storedLayers.maskColourBy.value, true))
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
    let tc = storedLayers.trackclustPayloads.value.get(vn)
    if (tc) {
      const pops = patchPopsLook(tc.pops, look)
      if (pops !== tc.pops) {
        tc = { ...tc, pops }
        storedLayers.trackclustPayloads.value = new Map(storedLayers.trackclustPayloads.value).set(vn, tc)
      }
    }
    const m = storedLayers.maskTrackclust.value
    if (m?.vn === vn) {
      const pops = patchPopsLook(m.payload.pops, look)
      if (pops !== m.payload.pops) storedLayers.maskTrackclust.value = { vn, payload: { ...m.payload, pops } }
    }
    const held = tc ?? (storedLayers.maskTrackclust.value?.vn === vn ? storedLayers.maskTrackclust.value.payload : null)
    if (held) reconcileTrackclustEyesFor(vn, held)
    d.rebuildOverlays()
  }
  const maskTable = computed(() => maskPopLayers.value.length ? maskPopTable(maskPopLayers.value) : null)
  watch(maskTable, () => d.redraw())
  /** One segmentation's track-cluster pops (`popType=trackclust`) — the ribbons' and the mask's one
   *  fetch. Only segmentations with a cell table are asked for, so a failed fetch (the row cap, a 404,
   *  a 500) THROWS: each caller puts the reason in the panel (`overlaysErr`) rather than drawing
   *  nothing with no word why. A segmentation without track clusters has `pops: []`.
   *  Carries the colour-by column's values, so the ribbons ('colour by' mode) and the mask shade by it as
   *  the dots do; `trackclustPayloadsCb` is the column the cached ribbons' payloads were fetched with. */
  async function fetchTrackclustPayload(vn: string, cb: string): Promise<OverlayPayload | null> {
    if (!projectUid || !imageUid) return null
    return await getJson<OverlayPayload>(overlaysUrl({ projectUid, imageUid, valueName: vn, popType: 'trackclust',
                                                       colourBy: cb || undefined }), { cache: 'no-store' })
  }
  async function loadMaskTrackclust() {
    const vn = spec.maskColour === 'trackclust' ? maskName.value : ''
    const cb = colourBy.value
    if (!vn || !projectUid || !imageUid) { storedLayers.maskTrackclust.value = null; return }
    // The ribbons' payload only when fetched with this column.
    const cached = d.trackclustPayloadsCb() === cb ? storedLayers.trackclustPayloads.value.get(vn) : undefined
    let payload: OverlayPayload | null = cached ?? null
    let err = ''
    if (!cached) {
      try { payload = await fetchTrackclustPayload(vn, cb) } catch (e) { err = errorMessage(e) }
    }
    if (payload && !cached) reconcileTrackclustEyesFor(vn, payload)
    // a later mask / mode / column change has overtaken this fetch
    if (spec.maskColour !== 'trackclust' || maskName.value !== vn || colourBy.value !== cb) return
    // a failure falls back to the per-id palette, as for pops — and says why
    if (err) overlaysErr.value = `Mask track clusters ${vn}: ${err}`
    storedLayers.maskTrackclust.value = payload ? { vn, payload } : null
  }
  watch([() => spec.maskColour, maskName, colourBy], () => { void loadMaskTrackclust() })
  // The shown mask's colour-by values, for a mask coloured by every cell's value (`maskColourFor` → `colourBy`) — every cell of its segmentation with its
  // value of the column (a pop layer of it already carries them; else one fetch). No column, or no cell
  // table: the per-id palette, as the movie's (`movie_mask`). `maskColourBy` is declared beside
  // `maskTrackclust`.
  async function loadMaskColourBy() {
    const vn = spec.maskColour === 'colourBy' ? maskName.value : ''
    const cb = colourBy.value
    if (!vn || !cb || !projectUid || !imageUid) { storedLayers.maskColourBy.value = null; return }
    const have = storedLayers.popLayers.value.find(l => l.vn === vn && l.payload.colourBy === cb)?.payload
    let payload: OverlayPayload | null = have ?? null
    let err = ''
    if (!payload) {
      try {
        payload = await getJson<OverlayPayload>(overlaysUrl({ projectUid, imageUid, valueName: vn, popType: 'flow', colourBy: cb }),
                                                { cache: 'no-store' })
      } catch (e) { err = errorMessage(e) }
    }
    // a later mask / mode / column change has overtaken this fetch
    if (spec.maskColour !== 'colourBy' || maskName.value !== vn || colourBy.value !== cb) return
    // the shown segmentation has a cell table, so a failure is the row cap or a server error: the
    // per-id palette, with the reason in the panel — never a palette passing for this column's colours
    if (err) overlaysErr.value = `Mask colour ${vn}: ${err}`
    storedLayers.maskColourBy.value = payload ? { vn, colourBy: cb, payload } : null
  }
  watch([() => spec.maskColour, maskName, colourBy], () => { void loadMaskColourBy() })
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
    d.rebuildOverlays()
  }
  watch(() => [trackColorMode.value, storedLayers.popLayers.value,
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
    d.rebuildOverlays()
  }
  // A pop of a hidden run gets its eye turned OFF, however the run came to be hidden — by default (not the
  // newest), here, from the canvas picker (the picks are shared), or a new pop of a hidden run arriving on
  // a refetch. The eyes are what a recording draws (`drawSpec.popEyes`), so a run hidden on screen must
  // not appear in a movie. The eyes the filter turned off come back on when their run is listed again
  // (`runEyeFlips`); one the user turned off stays off. Kept per image so a reload can give them back.
  watch(() => [popRunFilter.picks.value, storedLayers.popLayers.value] as const, ([picks, layers]) => {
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
    d.applyPopEyes(next)
  })
  const popLayerSegs = computed(() => new Set(listedPopLayers.value.map(l => l.vn)).size)
  const popLayerTypes = computed(() => new Set(listedPopLayers.value.map(l => l.popType)).size)
  /** The colour-by legend: the one scale every layer's points are shaded with (`drawnColourScale`,
   *  as `buildPointBufferLayers`) — levels and range over the layers with a pop drawn. */
  const drawnLayers = computed(() => popLayers.value.map(l => ({ payload: l.payload, hidden: layerHidden(l) })))
  const colourLegend = computed(() => drawnColourScale(drawnLayers.value))
  /** The legend's rows when the *Colour* column has cluster populations — over the same drawn layers. */
  const colourLegendGroups = computed(() => drawnValueGroups(drawnLayers.value))
  /** The ramp as a CSS gradient, from the same 256-entry lookup the points are shaded with — a legend
   *  built from a different set of stops would be a second answer about the same scale. */
  const rampStyle = computed(() => {
    const stops = Array.from({ length: 12 }, (_, i) =>
      rgbHex(heatUnit(i / 11).map(v => v * 255)))
    return { background: `linear-gradient(to right, ${stops.join(', ')})` }
  })

  return {
    storedLayers,
    dropReplacedTracks,
    popLayers,
    presentPopTypes,
    loadPresentPopTypes,
    popKey,
    popDrawn,
    layerHidden,
    popRibbonDrawn,
    overlaysErr,
    trackPayloads,
    trackclustPayloads,
    trackSources,
    trackSpeedRange,
    shownPopTypes,
    popsPanelOn,
    trackColorMode,
    untrackedDots,
    setTrackSourceColour,
    readGatingCurrent,
    cellTableNames,
    gatingCurrent,
    specSource,
    spec,
    selectModeActive,
    readSelectMode,
    toggleSelectMode,
    popEyes,
    popLayerRuns,
    hiddenPops,
    ribbonEyes,
    storeRibbonEyes,
    pointSize,
    pointBorder,
    colourBy,
    labelName,
    pickSelection,
    pickLabelName,
    previewVn,
    liveVn,
    scratchVn,
    maskName,
    maskStoreOf,
    maskFilesOf,
    maskHidden,
    maskTrackclust,
    maskPopLayers,
    reconcileTrackclustEyesFor,
    applyTrackclustLook,
    maskTable,
    fetchTrackclustPayload,
    loadMaskTrackclust,
    loadMaskColourBy,
    overlayStyle,
    summary,
    trackDrawablePops,
    trackRibbonRows,
    trackClassInfo,
    setTrackClass,
    listedPopLayers,
    setPopLayerRuns,
    popLayerSegs,
    popLayerTypes,
    colourLegend, colourLegendGroups,
    rampStyle,
  }
}
