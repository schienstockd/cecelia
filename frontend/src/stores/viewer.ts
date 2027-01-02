// The browser viewer's shared state — what image it has open and where it is looking — for callers
// that must chase it (task preview, linked-brushing, movie recording later).
//
// **Cross-window** by design. The volume viewer runs in a POPUP with its own Pinia store, so a plain
// `defineStore` here would not reach the task-preview toggle sitting on the main window's module page.
// Bridged through `localStorage` + the `storage` event — same idiom as `stores/settings.ts` for the
// per-image bags (VIEWER_CONTROLS_SPLIT_PLAN P2). Two keys:
//   * `cc.viewer.openImage`     — JSON, changes on route load / version picker (rare)
//   * `cc.viewer.visibleRegion` — JSON, changes on pan/zoom/z/t (debounced 100 ms at the writer)
//
// SESSION-ONLY, and that is deliberate. A reload opens the viewer window fresh from its route seed,
// so restoring these would show a stale region on the module page's toggle. The keys are wiped on
// window unload; a stale write from a crashed session is harmless — the writer overwrites on first
// emit and the region shape is `null` until then.

import type { TrackJump } from '../utils/viewerOverlays'
import { defineStore, acceptHMRUpdate } from 'pinia'
import { ref, watch, type Ref } from 'vue'
import type { VisibleRegion } from '../utils/viewer/visibleRegion'
import type { L0Rect } from '../utils/viewerPick'
import type { ViewerViewState } from '../utils/viewer/viewState'
import type { CompareAction, ModelCompare } from '../utils/modelCompare'
import type { CropPick } from '../utils/viewer/cropPick'
import { expiresAtFrom, msUntil, liveOrNull } from '../utils/viewer/markLifetime'
import { freshSeed, nextUpdateStamp } from '../utils/updateStamp'
import type { ViewerRefLens } from '../utils/kiwiRef'
import { withScratchLayer, type ScratchLayers, type ScratchLayer, type ScratchLayerKind } from '../utils/viewer/scratchLayers'
import { useCanvasPanelsStore } from './canvasPanels'

/** What image is open in the browser viewer, in the same shape the preview worker's request needs. */
export interface OpenImage {
  projectUid: string
  imageUid: string
  /** the version currently on screen — used to detect a version-mismatch before hitting the API */
  valueName: string
  /** absolute path to the store the viewer opened. Body-carried into `/api/preview/run`. */
  zarrPath: string
  /** the image's meta dir on disk (`project/0/<uid>/`). Body-carried too. */
  taskDir: string
  /** how many multiscale levels the OPEN IMAGE has — the range the 3D detail control offers on
   *  movie surfaces. 0 or 1 = no choice to make, so the control hides. */
  nLevels?: number
  /** the segmentations the viewer draws its mask from (`meta.labelNames`) — a recording reads these, not
   *  the registry's, so it picks the mask on screen (`readDrawSpec`) */
  labelNames?: string[]
  /** the segmentations with a cell table — the track eyes' keys (`meta.cellTableNames`) */
  trackNames?: string[]
  /** the skeletons it draws as lines (`meta.branchNames`) */
  branchNames?: string[]
  /** the neighbour graphs it can draw as lines (`meta.spatialGraphNames`) */
  spatialGraphNames?: string[]
  /** the region boundaries it can draw as lines (`meta.regionEdgeNames`) */
  regionEdgeNames?: string[]
}

const K_OPEN_IMAGE       = 'cc.viewer.openImage'
const K_VISIBLE_REGION   = 'cc.viewer.visibleRegion'
const K_VIEW_STATE       = 'cc.viewer.viewState'
const K_PENDING_VIEW     = 'cc.viewer.pendingViewState'
const K_PREVIEW_LABELS   = 'cc.viewer.previewLabels'
const K_MODEL_COMPARE    = 'cc.viewer.modelCompare'
const K_COMPARE_ACTION   = 'cc.viewer.compareAction'
const K_PREVIEW_IMAGES   = 'cc.viewer.previewImages'
const K_LIVE_LABELS      = 'cc.viewer.liveLabels'
const K_SCRATCH_LAYERS   = 'cc.viewer.scratchLayers'
const K_TRACK_HIGHLIGHT  = 'cc.viewer.trackHighlight'
const K_LABELS_DIM_MISMATCH = 'cc.viewer.labelsDimMismatch'
const K_PICK_HIGHLIGHT   = 'cc.viewer.pickHighlight'
const K_PREVIEW_BOX      = 'cc.viewer.previewBox'
const K_CROP_PICK        = 'cc.viewer.cropPick'

/** The task preview's region as a box the user owns (`utils/viewer/previewBox.ts`), in L0 px of
 *  `imageUid`. The viewer seeds it from the first preview and publishes it as the region from then on;
 *  the task-preview store clears it when the preview is switched off or the image changes. Bridged
 *  like `visibleRegion`, since the clear happens in the module page's window. */
export interface PreviewBox extends L0Rect {
  imageUid: string
}

/** What the `<vn>__preview.ome.zarr` scratch store contains — set by taskPreview after a run, read
 *  by ViewerWindow to flip its labels slab request onto the preview path. Lives HERE (not in
 *  taskPreview) so the viewer's popup Pinia can see it through the same cross-window bridge as
 *  `openImage` — the run completes in the module page's window and the labels render in the popup.
 *
 *  `updateId` is a stamp per run, unique across page loads (`nextUpdateStamp`). Two runs on the same image/vn produce identical
 *  {valueName, imageUid, projectUid} — and per the DOM spec, `localStorage.setItem` with the exact
 *  same string value does NOT emit a `storage` event. Without a per-run stamp, the popup viewer
 *  never wakes up on a plane change or a param edit, and the mask on screen stays from the FIRST
 *  run. Set by `setPreviewLabels`; callers pass just the identity. */
export interface PreviewLabels {
  valueName: string
  imageUid: string
  projectUid: string
  updateId: number
  /** the region this run previewed — the viewer outlines it when it is smaller than the view */
  region?: VisibleRegion
  /** the preview covers the whole image whatever the region (split into tissues): no preview box */
  wholeImage?: boolean
}

/** ONE cross-window handoff for "jump the browser viewer somewhere and, optionally, show these
 *  annotations." Three shapes ride on this same channel — the writer picks what to fill:
 *
 *   1. **Full restore** (`viewState` set): the analysis-board's Zoom-to-source uses this. The
 *      popup restores camera + per-channel LUT/lo/hi/visibility + mode + t + z, everything the
 *      snapshot names. This is how the AnimationPanel's keyframe restore works too.
 *   2. **Seek only** (`focus` set, no `viewState`): Kiwi's Refocus + Blackboard's attachment
 *      click on a capture that was written BEFORE `viewStateSnapshot` started being captured. The
 *      popup nudges t / z and leaves the camera / channels / mode alone.
 *   3. **Overlay sidecar** (`overlay` set, with either 1 or 2): a capture's stored marks are
 *      restored as a read-only overlay on the live canvas — the "Annotations from cap-XXX" chip
 *      dismisses them.
 *
 *  `imageUid` (optional) filters the pending: a popup showing a different image drops the message.
 *  Analysis-board zoom-to-source omits it (the target popup is guaranteed by `openViewerWindow`);
 *  Kiwi + Blackboard set it so a re-focus for image A doesn't move a popup on image B.
 *
 *  Persisted to localStorage — same rationale as before, and now serves the fresh-popup case too
 *  (the caller writes the pending then `openViewerWindow(...)`, and the freshly-mounted popup
 *  seeds from localStorage before its first render).
 *
 *  Stamped with `updateId` so identical repeat writes still fire the `storage` event (a re-click
 *  of the same keyframe or capture must still wake the popup). */
export interface PendingViewState {
  /** Set for the full-restore case (Zoom-to-source, keyframe apply). */
  viewState?: unknown
  /** Set for the seek-only case (legacy captures without `viewStateSnapshot`). */
  focus?: { t?: number; z?: number }
  /** A Kiwi `viewer` ref's pinned lens: the viewer centres on it and pins it again (2D only). */
  lens?: ViewerRefLens
  /** Set when a capture's marks should paint over the live view. */
  overlay?: { captureId: string; marks: unknown[] }     // marks: OverlayMark[], opaque here
  /** Optional filter — apply only when the popup is on this image. */
  imageUid?: string
  updateId: number
}

/** The label store a RUNNING segmentation is writing, which the user asked to watch (the ⚡ row
 *  in "On the image"). Set by `useLivePreview` in the viewer window, read by ViewerWindow to read that vn's labels slab from the staging store.
 *  Re-stamped on throttled progress ticks — a new `updateId` is what makes the viewer refetch the
 *  frames written since. */
export interface LiveLabels {
  imageUid: string
  valueName: string
  /** The run's `started_at` — the slab route's `liveSince` (see `SlabQuery.liveSince`). */
  startedAt?: string
  updateId: number
}

/** One corrected channel from an AF preview run — set by taskPreview after an AF run, read by
 *  ViewerWindow to swap that channel's slab request onto the scratch AF store. Same cross-window
 *  bridge as `previewLabels`, and the same `updateId` idiom: identical identity across re-runs
 *  would produce no `storage` event and the popup would keep showing the first run's pixels.
 *
 *  The set is per-image and per-run. When a new AF preview run lands, every corrected channel's
 *  entry is written at once with a shared `updateId`, and the ViewerWindow watch fires ONCE per
 *  run (not per channel), even though the swap runs across every entry. */
export interface PreviewImage {
  sourceChannel: number
  /** The per-channel compare badge the viewer shows ("AF", "Smooth") — which preview this channel reads. */
  badge?: string
  valueName: string
  imageUid: string
  projectUid: string
  updateId: number
  /** the region this run previewed (see `PreviewLabels.region`) */
  region?: VisibleRegion
}

/**
 * "Highlight ONLY these track ids on the viewer" — the browser-viewer replacement for
 * `showTracksInNapari` (removed with napari, without a browser-viewer equivalent). Written by
 * TrackSchemeView's **Show** button; the popup viewer subscribes and
 * narrows the per-vn track source to just these ids for the named (imageUid, valueName).
 *
 * When `trackIds` is empty (or the whole record is null), highlight mode is OFF and ribbons render
 * as usual. Scope is deliberately per (imageUid, valueName) — a highlight for image A's tracks
 * must NOT survive an image swap in the viewer, and a highlight authored for vn `memTom` must not
 * accidentally narrow vn `default` (different track_id namespaces).
 *
 * `updateId` is monotonic like the other viewer bag entries: two Show presses on the same track
 * set produce identical `trackIds` and would otherwise emit no storage event.
 */
export interface TrackHighlight {
  imageUid: string
  valueName: string
  trackIds: number[]
  updateId: number
  /** The steps of these tracks drawn in red (`trackJumps`). */
  jumps?: TrackJump[]
  /** Optional caption for the pointer — set by Claude's `mark_tracks` MCP tool (BIDIR PR #4). A
   *  visible label overlay is a follow-up; today the field just rides along in the bag so a
   *  future consumer (correction cockpit, plot balloon) can name what the highlight is FOR. */
  label?: string
  /** Who authored this highlight. Absent (or 'user') = a panel's Show / cockpit selection; 'claude' =
   *  Claude's `mark_tracks` (BIDIR PR #4b). Plot consumers subscribed to this bag (Decision 19) render
   *  a distinct Claude visual + "C" glyph when origin='claude', so user selection and Claude marks
   *  are never confused. The bag itself remains "last writer wins" — a Claude mark can be overwritten
   *  by a user Show and vice-versa, matching the ephemeral shared-selection contract. */
  origin?: 'user' | 'claude'
  /** ms epoch the highlight lapses at. Set for an assistant mark (its `ttlSeconds`), absent for a
   *  user's own highlight — see `utils/viewer/markLifetime.ts`. */
  expiresAt?: number
}

/**
 * Which mask stores' spatial dims no longer match the open image version, per (imageUid,
 * valueName). ViewerWindow computes this from its meta payload on load / on version pick and
 * publishes here; "On the image" (VwOnImageOverlay) reads it to flag the offending rows, so a
 * user can see WHY the eye toggle silently refused to overlay. Bridged across the popup ⇄ main
 * window through the same `storage`-event pattern as the other viewer bags.
 *
 * `byVn` names each mismatched mask's L0 dims — the flag's tooltip can quote them ("mask is
 * 441×420, image is 434×418"). Empty `mismatched` means "checked, all clear" (a distinct signal
 * from `null`: "no viewer open, nothing to say").
 */
export interface LabelsDimMismatch {
  imageUid: string
  valueName: string          // the IMAGE version the check was done against
  imageNX: number
  imageNY: number
  mismatched: string[]
  byVn: Record<string, { nX: number; nY: number }>
  /** Masks with fewer zoom levels than the image — drawn only where they have one. */
  shortLevels?: Record<string, { nLevels: number; imageLevels: number }>
  /** Each segmentation's derived files (`ViewerMeta.labelFiles`) — the panel's halo / nuc chips. */
  labelFiles?: Record<string, string[]>
}

/**
 * "Outline these picked labels on the viewer, with ONE of them (`focusId`) distinct" — the
 * correction cockpit's answer to "what am I editing right now", painted on the mask by the
 * WebGPU renderer's pick-set uniform. Written by the cockpit whenever the pick membership or the
 * Review-mode focus changes; ViewerWindow watches and calls `renderer.setPickSet(...)`.
 *
 * When `labels` is empty AND `focusId` is 0 (or the whole record is null), the highlight is off
 * and the shader's `labPickContourPx()` returns 0 (short-circuits the composite). Scope is per
 * (imageUid, valueName) for the same reason as `TrackHighlight` — label ids are per-vn, a stale
 * highlight for image A must not survive an image swap.
 *
 * `updateId` follows the other viewer-bag entries: identical repeat writes across localStorage
 * would emit no `storage` event, so the stamp guarantees a wake-up on every set.
 */
export interface PickHighlight {
  imageUid: string
  valueName: string
  labels: number[]
  focusId: number
  updateId: number
  /** Optional caption — same role as TrackHighlight.label. Set by Claude's `mark_cells` (BIDIR PR #4). */
  label?: string
  /** Origin of this highlight — see `TrackHighlight.origin`. */
  origin?: 'user' | 'claude'
  /** See `TrackHighlight.expiresAt`. */
  expiresAt?: number
}

/** BIDIR PR #5 UI-anchor pointer — "click here". Ephemeral (5-min default TTL); rendered by
 *  `components/PointerBubble.vue` which resolves `anchor` via `utils/guideAnchor.ts::resolveAnchor`
 *  and paints a small point indicator beside the element. Session-only; lives in Pinia not
 *  localStorage — the ephemeral contract is broken if a mark survives a reload. */
export interface UiMark {
  markerId: string
  anchor: string
  label: string
  expiresAt: number       // ms epoch; the store expires the mark on the tick past it
}

/** BIDIR PR #5 freeform overlay pointer — "look right HERE". Ephemeral. `target` is
 *  `"live_viewer"` (viewport-px coords) or a captureId (0..1 frame-relative). `overlay` is the
 *  same shape captures_api.jl accepts (rect | poly | stroke | circle | arrow). */
export interface FreeformMark {
  markerId: string
  target: string
  overlay: Array<{ kind: string; geom: unknown; label?: string }>
  imageUid?: string
  valueName?: string
  label: string
  expiresAt: number
}

/** `mark_tile` pointer — "look at THIS region" by Set-of-Mark tile id ("B3"). Ephemeral. Viewport
 *  coords like the grid it names: drawn over the tile of the CURRENT view, at the grid density on
 *  screen. Scoped to `imageUid` so a mark for another image doesn't paint on this one. */
export interface TileMark {
  markerId: string
  imageUid: string
  cellId: string
  label: string
  expiresAt: number
}

/** BIDIR PR #4b plot point-out — "look at THIS spot on that panel". Ephemeral.
 *  `family` names the plot family (`gate-scatter`, `cluster-map`, `heatmap`, `image-strip`, `cell-cards`,
 *  `pairs-matrix`, `hmm-states`, `hmm-transitions`). `plotId` addresses ONE panel — the panel's
 *  stable `persistKey`. `u`/`v` are 0..1 in that family's own frame (see `plots/frame.ts` —
 *  `rectFrame` / `letterboxFrame` normalise per family). `cell` (optional) addresses a sub-frame
 *  for multi-cell families (facet label, strip cell index, pairs-matrix (row,col), a card path). */
export interface PlotMark {
  markerId: string
  family: string
  plotId: string
  u: number
  v: number
  cell?: string
  label: string
  expiresAt: number
}

function _readJson<T>(key: string): T | null {
  if (typeof window === 'undefined') return null
  try {
    const raw = window.localStorage.getItem(key)
    return raw ? JSON.parse(raw) as T : null
  } catch { return null }
}

function _writeJson(key: string, value: unknown) {
  if (typeof window === 'undefined') return
  try {
    if (value === null) window.localStorage.removeItem(key)
    else                window.localStorage.setItem(key, JSON.stringify(value))
  } catch { /* quota / privacy mode — drop silently, same as settings.ts */ }
}

/** What a highlight setter takes: the bag without its stamps, plus a TTL when it is an assistant mark. */
type HighlightInput<T> = Omit<T, 'updateId' | 'expiresAt'> & { ttlSeconds?: number }

/** Turn a setter's `ttlSeconds` into the stored `expiresAt`; no TTL = a user highlight that never lapses. */
function _withExpiry<T>(next: HighlightInput<T>): Omit<T, 'updateId'> {
  const { ttlSeconds, ...rest } = next
  return (ttlSeconds === undefined ? rest : { ...rest, expiresAt: expiresAtFrom(ttlSeconds, Date.now()) }) as unknown as Omit<T, 'updateId'>
}

/** THE mark-expiry scheduler: every ephemeral bag (the pointer marks AND the assistant's track/pick
 *  highlights) prunes through this one-shot. Never cleared or re-armed — the prune itself checks that
 *  the entry it was armed for is still the one showing. */
function _expireAt(expiresAt: number, prune: () => void) {
  window.setTimeout(prune, msUntil(expiresAt, Date.now()))
}

export const useViewerStore = defineStore('viewer', () => {
  // Seed from localStorage so a module page opened AFTER the viewer window already has the current
  // state, not `null` until the next pan.
  const openImage     = ref<OpenImage | null>(_readJson<OpenImage>(K_OPEN_IMAGE))
  const visibleRegion = ref<VisibleRegion | null>(_readJson<VisibleRegion>(K_VISIBLE_REGION))
  const previewBox    = ref<PreviewBox | null>(_readJson<PreviewBox>(K_PREVIEW_BOX))
  /** The crop area being drawn on the viewer for a task form (`utils/viewer/cropPick.ts`). */
  const cropPick      = ref<CropPick | null>(_readJson<CropPick>(K_CROP_PICK))
  const viewState        = ref<ViewerViewState | null>(_readJson<ViewerViewState>(K_VIEW_STATE))
  // Seeded from localStorage: `openViewerWindow` handoffs (analysis-strip zoom-to-source) may write
  // the pending BEFORE the popup mounts, and a popup that started null would never see it.
  // The popup viewer's watcher clears the entry after applying (`consumePendingViewState`), so a
  // reload doesn't silently re-move the camera. The FRESHNESS guard is the seed's own `updateId` +
  // consumption pattern — the setter writes, whoever applies calls `consumePendingViewState()`, and
  // a straggler entry from a crashed apply expires when the next explicit call overwrites it.
  // A seed older than a handoff takes (`freshSeed`) is a straggler — dropped, so it cannot re-pin a lens.
  const pendingViewState = ref<PendingViewState | null>(freshSeed(_readJson<PendingViewState>(K_PENDING_VIEW)))
  const previewLabels    = ref<PreviewLabels | null>(_readJson<PreviewLabels>(K_PREVIEW_LABELS))
  const previewImages    = ref<PreviewImage[] | null>(_readJson<PreviewImage[]>(K_PREVIEW_IMAGES))
  /** The task preview's model comparison (`utils/modelCompare.ts`): written by the preview store, drawn
   *  by the viewer window. */
  const modelCompare     = ref<ModelCompare | null>(_readJson<ModelCompare>(K_MODEL_COMPARE))
  /** The viewer's answer to it (use this model / close), read by the window with the form. Not seeded:
   *  a click from an earlier session must not change a form. */
  const compareAction    = ref<CompareAction | null>(null)
  const liveLabels       = ref<LiveLabels | null>(_readJson<LiveLabels>(K_LIVE_LABELS))
  /** The agent's scratch layers, per image and kind (`utils/viewer/scratchLayers.ts`). Set by the
   *  `viewer:scratchLayer` frame in whichever window hears it, cleared only by the user (the ✦ chip in
   *  "On the image"); bridged like `previewLabels`, so the popup viewer sees a push the main window got. */
  const scratchLayers    = ref<ScratchLayers>(_readJson<ScratchLayers>(K_SCRATCH_LAYERS) ?? {})
  // The two highlight bags seed only if still live: an assistant mark must not come back after its TTL.
  const trackHighlight   = ref<TrackHighlight | null>(liveOrNull(_readJson<TrackHighlight>(K_TRACK_HIGHLIGHT), Date.now()))
  const labelsDimMismatch = ref<LabelsDimMismatch | null>(_readJson<LabelsDimMismatch>(K_LABELS_DIM_MISMATCH))
  const pickHighlight    = ref<PickHighlight | null>(liveOrNull(_readJson<PickHighlight>(K_PICK_HIGHLIGHT), Date.now()))
  // BIDIR PR #5 — ephemeral pointer bags. Session-only (see UiMark / FreeformMark docs above).
  const uiMarks       = ref<UiMark[]>([])
  const freeformMarks = ref<FreeformMark[]>([])
  // BIDIR PR #4b — ephemeral plot point-outs (see PlotMark). Session-only. Consumers filter by
  // `(family, plotId, cell?)` and render a marker at their `getFrame().fromNorm(u, v)`.
  const plotMarks     = ref<PlotMark[]>([])
  // `mark_tile` pointers (see TileMark). Session-only, TTL-pruned like the bags above.
  const tileMarks     = ref<TileMark[]>([])
  /** Monotonic tick bumped whenever the SERVER's `/Pick selection` pop membership changes — the
   *  correction cockpit watches this to know when to re-fetch membership. Same-window signal (a
   *  storage event does NOT fire in the writer's own window); the cross-window channel is
   *  `cc.pickSelectionTick` in localStorage, bumped by the same setter. */
  const pickSelectionTick = ref(0)

  /** ViewerWindow calls this when the image changes (route load, valueName picker). */
  function setOpenImage(next: OpenImage | null) {
    openImage.value = next
    _writeJson(K_OPEN_IMAGE, next)
  }

  /** ViewerWindow calls this on every pan/zoom/z/t/ndisplay change — DEBOUNCED at the sink to avoid
   *  overwhelming subscribers with per-frame updates. */
  function setVisibleRegion(next: VisibleRegion | null) {
    visibleRegion.value = next
    _writeJson(K_VISIBLE_REGION, next)
  }

  /** ViewerWindow sets it (seed, move, resize, draw); taskPreview clears it (preview off, image change). */
  function setPreviewBox(next: PreviewBox | null) {
    if (!next && !previewBox.value) return
    previewBox.value = next
    _writeJson(K_PREVIEW_BOX, next)
  }

  /** The form asks (`status: 'drawing'`), the viewer answers (`'done'`), the form clears it. */
  function setCropPick(next: CropPick | null) {
    if (!next && !cropPick.value) return
    cropPick.value = next
    _writeJson(K_CROP_PICK, next)
  }

  /** ViewerWindow calls this on every pan/zoom/z/t/ndisplay/channel change — same debounced sink as
   *  `visibleRegion`, but the payload is a viewer-shaped viewState snapshot the AnimationPanel and
   *  movie recorder can consume. Same JSON round-trip as the region, so a popup writer reaches the
   *  main-window animation page through the storage bridge. Deliberately the viewer's schema so the
   *  offline renderer's `viewstate_to_render_args` reads them identically. */
  function setViewState(next: ViewerViewState | null) {
    viewState.value = next
    _writeJson(K_VIEW_STATE, next)
  }

  /** ONE setter for every writer of `pendingViewState`. Three shapes ride here:
   *
   *   - AnimationPanel keyframe / ImageStripView.zoomToSource → `{ viewState }` (full restore)
   *   - Kiwi Refocus / Blackboard attachment (with a fresh capture) → `{ viewState, overlay }`
   *   - Kiwi Refocus / Blackboard attachment (legacy capture, no `viewStateSnapshot`) →
   *     `{ focus, overlay?, imageUid }` (seek only, camera + channels preserved)
   *
   *  Same monotonic `updateId` disambiguates identical repeat writes so the `storage` event
   *  fires even when the payload matches (a re-click of the same capture / keyframe wakes the
   *  popup). Backwards-compatible with the old shape: `setPendingViewState(vs)` still works. */
  function setPendingViewState(
    payload: ViewerViewState | Omit<PendingViewState, 'updateId'> | null,
  ) {
    let stamped: PendingViewState | null
    if (payload === null) {
      stamped = null
    } else if (payload && typeof payload === 'object' && ('camera' in payload || 'dims' in payload)) {
      // Bare ViewerViewState — legacy setter shape kept working.
      stamped = { viewState: payload as ViewerViewState, updateId: (_updateIdSeq = nextUpdateStamp(_updateIdSeq)) }
    } else {
      stamped = { ...(payload as Omit<PendingViewState, 'updateId'>), updateId: (_updateIdSeq = nextUpdateStamp(_updateIdSeq)) }
    }
    pendingViewState.value = stamped
    _writeJson(K_PENDING_VIEW, stamped)
  }
  /** ViewerWindow calls this AFTER applying a pending, so the seed doesn't survive to the next
   *  popup reload. Only clears when the caller reports the id it just applied — a concurrent
   *  setPendingViewState (a follow-up jump arriving mid-apply) is preserved. */
  function consumePendingViewState(appliedUpdateId: number) {
    if (pendingViewState.value?.updateId !== appliedUpdateId) return
    pendingViewState.value = null
    _writeJson(K_PENDING_VIEW, null)
  }

  /** taskPreview calls this after a run: `next` non-null flips the viewer window's labels slab
   *  request onto the preview scratch store; `null` (on stop / error / mismatch) flips it back.
   *  A monotonic `updateId` is added here (never taken from the caller) so two runs that return
   *  identical identity still produce a distinct localStorage value — see PreviewLabels doc. */
  // Unique across page loads, not just within one — it is also the slab URL's cache-buster.
  let _updateIdSeq = 0
  function setPreviewLabels(next: Omit<PreviewLabels, 'updateId'> | null) {
    const stamped: PreviewLabels | null = next ? { ...next, updateId: (_updateIdSeq = nextUpdateStamp(_updateIdSeq)) } : null
    previewLabels.value = stamped
    _writeJson(K_PREVIEW_LABELS, stamped)
  }

  /** `next` non-null points the viewer at a running task's staging labels store; `null` when no
   *  live preview is shown. Stamped on every call so a refresh with the same identity still wakes the
   *  popup (same reason as `setPreviewLabels`). */
  function setLiveLabels(next: Omit<LiveLabels, 'updateId'> | null) {
    if (!next && !liveLabels.value) return
    const stamped: LiveLabels | null = next ? { ...next, updateId: (_updateIdSeq = nextUpdateStamp(_updateIdSeq)) } : null
    liveLabels.value = stamped
    _writeJson(K_LIVE_LABELS, stamped)
  }

  /** A scratch layer for `imageUid` (`next`, stamped here so a replacement under the same name
   *  refetches), or `null` to close it. Only that image's `kind` changes. */
  function setScratchLayer(imageUid: string, kind: ScratchLayerKind, next: Omit<ScratchLayer, 'updateId'> | null) {
    const stamped = next ? { ...next, updateId: (_updateIdSeq = nextUpdateStamp(_updateIdSeq)) } : null
    if (!stamped && !scratchLayers.value[imageUid]?.[kind]) return
    scratchLayers.value = withScratchLayer(scratchLayers.value, imageUid, kind, stamped)
    _writeJson(K_SCRATCH_LAYERS, Object.keys(scratchLayers.value).length ? scratchLayers.value : null)
  }

  /** The preview store publishes each step of a comparison; null = none. */
  function setModelCompare(next: ModelCompare | null) {
    if (!next && !modelCompare.value) return
    modelCompare.value = next
    _writeJson(K_MODEL_COMPARE, next)
  }

  /** The viewer window asks the form to use a model, or to stop comparing. */
  function sendCompareAction(kind: CompareAction['kind'], model?: string) {
    compareAction.value = { kind, model, updateId: (_updateIdSeq = nextUpdateStamp(_updateIdSeq)) }
    _writeJson(K_COMPARE_ACTION, compareAction.value)
  }

  /** taskPreview calls this after an AF run: `next` non-null flips each corrected channel's slab
   *  onto the scratch AF store; `null` (on stop / error / mismatch) flips them all back. A single
   *  `updateId` stamps the whole array — every entry shares it — so the watch on the popup viewer
   *  fires ONCE per run, not once per channel. */
  function setPreviewImages(next: Omit<PreviewImage, 'updateId'>[] | null) {
    if (!next || next.length === 0) {
      previewImages.value = null
      _writeJson(K_PREVIEW_IMAGES, null)
      return
    }
    const stamp = (_updateIdSeq = nextUpdateStamp(_updateIdSeq))
    const stamped = next.map(m => ({ ...m, updateId: stamp }))
    previewImages.value = stamped
    _writeJson(K_PREVIEW_IMAGES, stamped)
  }

  /** TrackSchemeView calls this on **Show** to narrow the viewer's per-vn track source to just
   *  these ids. `null` (or an empty `trackIds`) clears the highlight. Stamped monotonically for
   *  the same reason as previewLabels — two identical Show presses would otherwise not wake the
   *  popup's storage listener. */
  function setTrackHighlight(next: HighlightInput<TrackHighlight> | null) {
    const stamped: TrackHighlight | null = next && next.trackIds.length
      ? { ..._withExpiry(next), updateId: (_updateIdSeq = nextUpdateStamp(_updateIdSeq)) } : null
    trackHighlight.value = stamped
    _writeJson(K_TRACK_HIGHLIGHT, stamped)
  }

  /** The highlighted tracks' jumps on this segmentation: red where the track still makes that step (`jumpTest`). */
  function jumpsOn(imageUid: string, valueName: string): TrackJump[] | undefined {
    const hl = trackHighlight.value
    return hl?.imageUid === imageUid && hl.valueName === valueName ? hl.jumps : undefined
  }

  /** ViewerWindow calls this whenever meta lands (image open / valueName pick), so the sidebar
   *  panel can flag mask rows whose stored spatial dims no longer match the current image
   *  version. `null` clears (no viewer open). */
  function setLabelsDimMismatch(next: LabelsDimMismatch | null) {
    labelsDimMismatch.value = next
    _writeJson(K_LABELS_DIM_MISMATCH, next)
  }

  /** ViewerWindow calls this after every successful pick-cell / pick-rect / pick-clear / pick-set —
   *  the server-side membership just changed, everything downstream (cockpit, plots) must re-read.
   *  Bumps BOTH channels: the in-window ref (a Pinia store update, seen by same-window watchers)
   *  and the cross-window `cc.pickSelectionTick` localStorage key (seen by OTHER windows' storage
   *  listeners). Neither alone suffices — a same-window write does not fire `storage` in its own
   *  window, and a Pinia ref update does not cross windows. */
  function bumpPickSelectionTick() {
    pickSelectionTick.value += 1
    if (typeof window !== 'undefined') {
      try { window.localStorage.setItem('cc.pickSelectionTick', String(Date.now()) + ':' + pickSelectionTick.value) }
      catch { /* quota / privacy mode — the in-window channel still fires */ }
    }
  }

  /** BIDIR PR #5. Append a UI-anchor pointer (from Claude's `point_at_ui` MCP tool). The bag is
   *  session-only; a `setTimeout` prunes the mark past its TTL. Multiple concurrent marks are
   *  allowed — Claude might point at "the version chip AND the play button" in one turn — but
   *  a mark for the SAME anchor supersedes rather than stacking. */
  function pushUiMark(m: Omit<UiMark, 'expiresAt'> & { ttlSeconds: number }) {
    const expiresAt = expiresAtFrom(m.ttlSeconds, Date.now())
    const entry: UiMark = { markerId: m.markerId, anchor: m.anchor, label: m.label, expiresAt }
    uiMarks.value = [...uiMarks.value.filter(x => x.anchor !== m.anchor), entry]
    _expireAt(entry.expiresAt, () => {
      uiMarks.value = uiMarks.value.filter(x => x.markerId !== entry.markerId)
    })
  }
  function dismissUiMark(markerId: string) {
    uiMarks.value = uiMarks.value.filter(x => x.markerId !== markerId)
  }
  /** BIDIR PR #5. Append a freeform overlay pointer. Same TTL discipline as `pushUiMark`. Unlike
   *  UI marks, freeform marks with the same `target` DO stack — Claude may want to circle two
   *  regions on the same capture, and de-duping by target would drop one of them. */
  function pushFreeformMark(m: Omit<FreeformMark, 'expiresAt'> & { ttlSeconds: number }) {
    const expiresAt = expiresAtFrom(m.ttlSeconds, Date.now())
    const entry: FreeformMark = { markerId: m.markerId, target: m.target, overlay: m.overlay,
                                   imageUid: m.imageUid, valueName: m.valueName,
                                   label: m.label, expiresAt }
    freeformMarks.value = [...freeformMarks.value, entry]
    _expireAt(entry.expiresAt, () => {
      freeformMarks.value = freeformMarks.value.filter(x => x.markerId !== entry.markerId)
    })
  }
  function dismissFreeformMark(markerId: string) {
    freeformMarks.value = freeformMarks.value.filter(x => x.markerId !== markerId)
  }

  /** BIDIR PR #4b. Append a plot point-out. Session-only bag with a TTL prune. A same
   *  `(family, plotId, cell)` supersedes (like `pushUiMark`) — Claude retargeting the same panel
   *  is normal; stacking would leave a stale mark on top of the new one. */
  function pushPlotMark(m: Omit<PlotMark, 'expiresAt'> & { ttlSeconds: number }) {
    // a mark drawn ON a plot needs that plot on screen — out of its canvas's minimise tray. Here, at the
    // sink, so every caller (Kiwi, the MCP `mark_plot` frame) gets it.
    useCanvasPanelsStore().showPanel(m.plotId)
    const expiresAt = expiresAtFrom(m.ttlSeconds, Date.now())
    const entry: PlotMark = { markerId: m.markerId, family: m.family, plotId: m.plotId,
                              u: m.u, v: m.v, ...(m.cell ? { cell: m.cell } : {}),
                              label: m.label, expiresAt }
    const same = (x: PlotMark) =>
      x.family === entry.family && x.plotId === entry.plotId && (x.cell ?? '') === (entry.cell ?? '')
    plotMarks.value = [...plotMarks.value.filter(x => !same(x)), entry]
    _expireAt(entry.expiresAt, () => {
      plotMarks.value = plotMarks.value.filter(x => x.markerId !== entry.markerId)
    })
  }
  function dismissPlotMark(markerId: string) {
    plotMarks.value = plotMarks.value.filter(x => x.markerId !== markerId)
  }

  /** A tile pointer. A second mark on the same (image, tile) supersedes — same rule as `pushPlotMark`. */
  function pushTileMark(m: Omit<TileMark, 'expiresAt'> & { ttlSeconds: number }) {
    const entry: TileMark = { markerId: m.markerId, imageUid: m.imageUid, cellId: m.cellId,
                              label: m.label, expiresAt: expiresAtFrom(m.ttlSeconds, Date.now()) }
    tileMarks.value = [...tileMarks.value.filter(x => !(x.imageUid === entry.imageUid && x.cellId === entry.cellId)), entry]
    _expireAt(entry.expiresAt, () => {
      tileMarks.value = tileMarks.value.filter(x => x.markerId !== entry.markerId)
    })
  }

  /** Correction cockpit calls this whenever pick membership or Review focus changes. `null` (or an
   *  empty labels + zero focus) clears the pick outline. Stamped like `setTrackHighlight` so a
   *  repeat write with the same labels still wakes the popup viewer. */
  function setPickHighlight(next: HighlightInput<PickHighlight> | null) {
    const empty = !next || (!next.labels.length && !next.focusId)
    const stamped: PickHighlight | null = empty ? null : { ..._withExpiry(next!), updateId: (_updateIdSeq = nextUpdateStamp(_updateIdSeq)) }
    pickHighlight.value = stamped
    _writeJson(K_PICK_HIGHLIGHT, stamped)
  }

  /** Lapse a bridged highlight at its `expiresAt` — whoever wrote it (this window's setter, another
   *  window via `storage`, or the localStorage seed). Every window arms its own prune, so the mark
   *  goes even if the window that received it closed first. A newer highlight (different stamp, or a
   *  user's with no `expiresAt`) is left alone. */
  function _armHighlightExpiry<T extends { updateId: number; expiresAt?: number }>(bag: Ref<T | null>, key: string) {
    watch(bag, v => {
      if (!v || v.expiresAt === undefined) return
      const { updateId, expiresAt } = v
      _expireAt(expiresAt, () => {
        if (bag.value?.updateId !== updateId || bag.value?.expiresAt !== expiresAt) return
        bag.value = null
        _writeJson(key, null)
      })
    }, { immediate: true })
  }
  _armHighlightExpiry(trackHighlight, K_TRACK_HIGHLIGHT)
  _armHighlightExpiry(pickHighlight, K_PICK_HIGHLIGHT)

  // Cross-window sync: `storage` events fire only in OTHER same-origin windows on a write, so the
  // pattern is symmetric — every window listens, every window writes on its own change.
  if (typeof window !== 'undefined') {
    window.addEventListener('storage', e => {
      if (e.key === K_OPEN_IMAGE) {
        openImage.value = e.newValue ? JSON.parse(e.newValue) : null
      } else if (e.key === K_VISIBLE_REGION) {
        visibleRegion.value = e.newValue ? JSON.parse(e.newValue) : null
      } else if (e.key === K_VIEW_STATE) {
        viewState.value = e.newValue ? JSON.parse(e.newValue) : null
      } else if (e.key === K_PENDING_VIEW) {
        pendingViewState.value = e.newValue ? JSON.parse(e.newValue) : null
      } else if (e.key === K_PREVIEW_LABELS) {
        previewLabels.value = e.newValue ? JSON.parse(e.newValue) : null
      } else if (e.key === K_MODEL_COMPARE) {
        modelCompare.value = e.newValue ? JSON.parse(e.newValue) : null
      } else if (e.key === K_COMPARE_ACTION) {
        compareAction.value = e.newValue ? JSON.parse(e.newValue) : null
      } else if (e.key === K_PREVIEW_IMAGES) {
        previewImages.value = e.newValue ? JSON.parse(e.newValue) : null
      } else if (e.key === K_LIVE_LABELS) {
        liveLabels.value = e.newValue ? JSON.parse(e.newValue) : null
      } else if (e.key === K_SCRATCH_LAYERS) {
        scratchLayers.value = e.newValue ? JSON.parse(e.newValue) : {}
      } else if (e.key === K_TRACK_HIGHLIGHT) {
        trackHighlight.value = e.newValue ? JSON.parse(e.newValue) : null
      } else if (e.key === K_LABELS_DIM_MISMATCH) {
        labelsDimMismatch.value = e.newValue ? JSON.parse(e.newValue) : null
      } else if (e.key === K_PICK_HIGHLIGHT) {
        pickHighlight.value = e.newValue ? JSON.parse(e.newValue) : null
      } else if (e.key === K_PREVIEW_BOX) {
        previewBox.value = e.newValue ? JSON.parse(e.newValue) : null
      } else if (e.key === K_CROP_PICK) {
        cropPick.value = e.newValue ? JSON.parse(e.newValue) : null
      }
    })
  }

  return { openImage, visibleRegion, previewBox, setPreviewBox, cropPick, setCropPick, viewState, pendingViewState, previewLabels, previewImages, liveLabels, scratchLayers,
           modelCompare, setModelCompare, compareAction, sendCompareAction,
           trackHighlight, jumpsOn, labelsDimMismatch, pickHighlight, pickSelectionTick,
           uiMarks, freeformMarks, plotMarks, tileMarks,
           setOpenImage, setVisibleRegion, setViewState, setPendingViewState,
           consumePendingViewState, setPreviewLabels, setPreviewImages, setLiveLabels, setScratchLayer, setTrackHighlight,
           setLabelsDimMismatch, setPickHighlight, bumpPickSelectionTick,
           pushUiMark, dismissUiMark, pushFreeformMark, dismissFreeformMark,
           pushPlotMark, dismissPlotMark, pushTileMark }
})

if (import.meta.hot) import.meta.hot.accept(acceptHMRUpdate(useViewerStore, import.meta.hot))
