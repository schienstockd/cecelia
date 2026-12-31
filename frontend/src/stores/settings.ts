import { RECORD_WHAT_DEFAULT, ROI_MAX_DEFAULT, ROI_OUTPUT_DEFAULT, ROI_PAD_FRAMES, roiCheckedKey, type RecordWhat, type RoiOutput } from '../utils/roiMovie'
import { defineStore, acceptHMRUpdate } from 'pinia'
import { ref, watch, type Ref } from 'vue'
import { TITLE_CARD_DEFAULT, RENDER_QUALITY_DEFAULT, type TitleCardCfg, type BatchMovieCfg, type RenderQuality } from '../utils/batchMovie'
import { MOVIE_RESOLUTION_DEFAULT, type MovieResolution } from '../utils/movieSize'
import { COMPARE_LAYOUT_DEFAULT, COMPARE_CONTRAST_DEFAULT,
         type CompareLayout, type CompareContrast } from '../utils/movieCompare'
import { parseMovieEndMode, type MovieChannelMode, type MovieEndMode } from '../utils/movies'
import { decodeViewerBagEvent, decodeScalarPrefEvent, createEchoGuard } from '../utils/viewerBagChannel'
import { LABEL_OPACITY, OVERLAY_Z_TOL } from '../utils/viewerLabels'
import { SPATIAL_GRAPH_COLOUR, SPATIAL_GRAPH_WIDTH, REGION_EDGE_COLOUR, REGION_EDGE_WIDTH, type TrackColorMode } from '../utils/viewerOverlays'
import { debouncedSave } from '../utils/debouncedSave'
import { fetchProfileSettings, patchProfileSettings,
         type ProfileSettingsValue } from '../utils/profileSettingsApi'
import { profileStorage, adoptLiveProfileBag } from '../utils/profileStorage'
import { useAppControlStore } from './appControl'
import { POP_EYES_KEYS, type EyeLayer } from '../utils/viewer/popEyes'
import { BRUSH, clampBrush, EDIT_TOOLS, type EditTool } from '../utils/viewer/labelEdit'
import { isMaskColour, type MaskColour } from '../utils/maskPopTable'
import { applyColourScheme, parseColourScheme, COLOUR_SCHEME_KEY, type ColourScheme } from '../utils/colourScheme'

// ── USER_PROFILE_PLAN Phase 4: per-profile setting manifest ────────────────────────
// Keys in this list are hydrated from `<config_dir>/user-profiles/<name>/settings.toml` on
// launch and PATCHed back when the user flips a switch. Every other key stays localStorage-only:
// per-machine renderer knobs (viewerCacheMB, viewerBricksMode, …) depend on THIS GPU, and
// per-image/per-set bags (setPrefs, labelVis, …) belong with the project data.
// Source of truth for the classification: `docs/audit/user-profile-field-audit.md`.
const PROFILE_KEYS = [
  // Working preferences
  'taskListAutoFollow', 'tasksThisProjectOnly', 'tasksShowHistory', 'recordHandChecks',
  'vaultOtherUsers', 'vaultOtherProjects',
  'autoRefreshOnTask', 'viewerAutoUpdate', 'preferDevChannel', 'csvIncludeAttrs',
  'importPyramidAdvisor', 'animationSyncViewer', 'viewerAutoSaveLayerProps', 'plotPickerPreviews',
  'gestureLines', 'bulkToggleClearsFirst',
  // Overlay preferences
  'viewerScaleBar', 'viewerTimestamp', 'viewerGrid', 'viewerGridDensity', 'viewerCursorReadout',
  'viewerLandscape', 'viewerLandscapeLabels', 'viewerCompareLayout', 'viewerCompareDiff',
  'viewerScaleBarPx', 'viewerTimestampPx',
  'viewerPointSize', 'viewerPointBorder', 'viewerTailLength', 'viewerTailWidth',
  'viewerLabelOpacity', 'viewerLabelContour', 'viewerMaskColour', 'viewerDistinctColours', 'viewerPointZTol', 'viewerTrackZTol',
  'viewerGraphColour', 'viewerGraphWidth', 'viewerEdgeColour', 'viewerEdgeWidth',
  // Movies + animation
  'moviesPlaybackRate', 'moviesZoom', 'moviesAutoplay', 'moviesEndMode',
  'moviesShowDetails', 'moviesChannelMode',
  // Panel / layout
  'sidebarCollapsed', 'rightPanelCollapsed', 'viewerWindowSideCollapsed', 'chainPaletteCollapsed',
  'plotsMaximised',
  'labLogPanelOpen', 'correctionCockpitOpen',
  'correctionCockpitMode', 'correctionCockpitValueName',
  'kiwiOpen', 'viewerSelectMode',
  // Kiwi capture-destination toggles (KIWI_CAPTURE_AND_BLACKBOARD_PLAN Decisions 2–4)
  'captureAttachToKiwi', 'captureSendToPaired',
  // Kiwi / lab log / tips / view profile
  'kiwiReasoning', 'kiwiModel', 'purgeClaudeConversations', 'labLogAutoContext', 'labLogShowNames',
  'showImageNames', 'guidesShowClaude', 'kiwiHidden',
  'tipsOnLaunch', 'tipsLastShown', 'viewProfile', 'colourScheme',
] as const
type ProfileKey = typeof PROFILE_KEYS[number]

// Debounce for the coalesced PATCH — one round-trip per burst, not per keystroke. Continuous
// controls (sliders) already go through their own scheduler in `utils/*`; this is the last
// line of defence for the fast-clicked toggle case. Matches the shared write-behind window
// (`utils/debouncedSave` is the canonical scheduler).
const _PROFILE_PATCH_WAIT_MS = 400

// The Task Manager's three VIEW preferences, as their defaults. Exported because the manager lights its
// View button while any is off its default — reading them from here is what keeps the two from drifting.
export const TASK_VIEW_DEFAULTS = {
  taskListAutoFollow: true, tasksThisProjectOnly: true, tasksShowHistory: false,
} as const

// The model vault's two scope widenings, as their defaults — off: the vault is per install, so the
// default list is your models from the open project (`utils/vaultScope.ts`). Exported for the same
// reason as TASK_VIEW_DEFAULTS: the vault lights its View button while either is off its default.
export const VAULT_VIEW_DEFAULTS = { vaultOtherUsers: false, vaultOtherProjects: false } as const

/** A stored boolean, or `dflt` when absent/unparseable — the one reading of a `'true'`/`'false'` key. */
const _storedBool = (key: string, dflt: boolean) => {
  const v = localStorage.getItem(key)
  return v === 'true' ? true : v === 'false' ? false : dflt
}

export const useSettingsStore = defineStore('settings', () => {
  const taskListAutoFollow = ref(_storedBool('cc.taskListAutoFollow', TASK_VIEW_DEFAULTS.taskListAutoFollow))

  // Whether the Task Manager lists only the open project's tasks. ON by default: the store is not
  // cleared when a project is opened (a run keeps reporting into the tab that launched it), so after
  // a switch the manager was showing the previous project's rows with nothing to distinguish them —
  // every other view of the same store already scopes itself (`forModule(module, projectUid)`).
  // A setting rather than a bare ref because the cross-project view is a real one — a project
  // export/import runs against a project that is NOT the open one — so it stays one click away.
  const tasksThisProjectOnly = ref(_storedBool('cc.tasksThisProjectOnly', TASK_VIEW_DEFAULTS.tasksThisProjectOnly))

  // Whether the Task Manager also lists the project's DURABLE run history (each image's run log), not
  // just the runs this browser session watched. The two are different questions — "what is happening"
  // vs "what has been done" — and the session view is the one you want while you are running things,
  // so this is OFF by default and the manager keeps the meaning it has always had. Turn it on when the
  // list looks empty for a reason it shouldn't: a window opened after the work finished (a reload, or
  // the pop-out task window) has no session to show for a project with hundreds of runs in it.
  const tasksShowHistory = ref(_storedBool('cc.tasksShowHistory', TASK_VIEW_DEFAULTS.tasksShowHistory))
  // The "Looks right" on a module page's result line, which records a hand check of the run
  // (`set_hand_check!`) — evidence for a feature's maturity tier (docs/todo/FEATURE_MATURITY_PLAN.md →
  // *Hand checks*). For whoever promotes features; off for everyone else, who never see the button.
  const recordHandChecks = ref(_storedBool('cc.recordHandChecks', false))

  // Model vault: also list other users' / other projects' models (see VAULT_VIEW_DEFAULTS).
  const vaultOtherUsers    = ref(_storedBool('cc.vaultOtherUsers',    VAULT_VIEW_DEFAULTS.vaultOtherUsers))
  const vaultOtherProjects = ref(_storedBool('cc.vaultOtherProjects', VAULT_VIEW_DEFAULTS.vaultOtherProjects))

  // Whether a plot's CSV export carries each image's name + attributes (Treatment, Mouse, …) next to
  // its uID. ON by default: a uID alone doesn't say which condition a row belongs to. Off gives the
  // lean identity-only table. One switch for every summary-plot CSV (panel export, board zip, PDF attachment).
  const csvIncludeAttrs = ref(
    localStorage.getItem('cc.csvIncludeAttrs') !== 'false'  // default true
  )

  // Whether the "+ Plot…" picker shows a schematic card per plot (components/canvas/PlotPicker.vue) or
  // a plain grouped list. On by default — the sketch is what tells a new user which plot is which; a
  // user who knows the list turns it off here or with the picker's own button.
  const plotPickerPreviews = ref(_storedBool('cc.plotPickerPreviews', true))

  // Whether the inline gesture lines (`.cc-gesture-line` — "Ctrl-click adds · Shift-click a range",
  // a plot's "drag lassoes") show. On by default; a user who knows the gestures turns them off. Off
  // puts `cc-hide-gestures` on <html>, which style.css reads — no per-component wiring.
  const gestureLines = ref(_storedBool('cc.gestureLines', true))
  // Which way an "all" toggle goes from a partial state (`bulkTurnsOn`, utils/tableSelection):
  // true = everything off first (the default), false = everything on first.
  const bulkToggleClearsFirst = ref(_storedBool('cc.bulkToggleClearsFirst', true))

  // Auto-refresh plots + pop lists when a task finishes successfully (the per-image task-refresh; see
  // composables/useDataRefresh). On by default; users who find plots refetching under them distracting
  // can turn it off (they then refresh on the next navigation / input change).
  const autoRefreshOnTask = ref(
    localStorage.getItem('cc.autoRefreshOnTask') !== 'false'   // default true
  )

  // Cell-selection Z scope for the WebGPU viewer's rectangle picker: 'stack' = the whole z-stack,
  // 'slice' = ±`pickZWindow` planes around the viewer's live z. A preference on the workflow, not part
  // of any one population document — so it lives here, not in the (per-canvas) gating store. Stored
  // as the ONE key the popup viewer reads (`ViewerWindow.vue` → `pickRectAt`): `cc.pickZScope`.
  const _pickZ = (() => {
    try { return JSON.parse(profileStorage.getItem('cc.pickZScope') ?? '{}') as { mode?: string; window?: number } }
    catch { return {} }
  })()
  const pickZMode = ref<'stack' | 'slice'>(_pickZ.mode === 'slice' ? 'slice' : 'stack')
  const pickZWindow = ref<number>(Math.max(0, Math.floor(Number(_pickZ.window) || 0)))

  // Auto-refresh the viewer when a task finishes for the open image (labels + overlays re-read
  // from disk). Off by default — heavy on large images (we have 20k+ frame timelapses).
  const viewerAutoUpdate = ref(
    localStorage.getItem('cc.viewerAutoUpdate') === 'true'    // default false
  )

  // Software updates: opt in to the dev channel (track main HEAD instead of the newest tagged
  // release). Off by default. The toggle drives what /api/update/check compares against and what
  // apply downloads; the running install is not itself dev/stable-branded — the same server serves
  // either. See docs/SHIPPING.md → install channels + updates.
  const preferDevChannel = ref(localStorage.getItem('cc.preferDevChannel') === 'true')

  // Import: peek the source file to advise a pyramid level count under the `pyramidLevels` field.
  // ON by default — the advice is cheap for the fast-path readers (h5py/tifffile/readlif) and the
  // default of 2 is otherwise a guess. Opt-out for users who don't want a network trip per opened
  // form (matched pattern: `feedback_dont_over_ask_commit` — advice, not a required interaction).
  const importPyramidAdvisor = ref(localStorage.getItem('cc.importPyramidAdvisor') !== 'false')

  // Animation page: selecting a keyframe pushes its saved view into the viewer, so you SEE the snapshot
  // (and can tweak it there and Update). Off by default — it drives the shared viewer, which is not
  // what someone only reordering a timeline wants.
  const animationSyncViewer = ref(
    localStorage.getItem('cc.animationSyncViewer') === 'true'  // default false
  )

  // Contrast/colormap/T-Z, autosaved per image the moment they change and reloaded on open. Default ON
  // (docs/todo/MOVIE_MANAGEMENT_PLAN.md Decision 8): contrast is deliberately image state rather than a
  // copy inside every movie config, and the movie path force-loads it (`autoLoadProps = true` in
  // `_apply_movie_config!`). With this off nothing was ever written, so that load found no file and
  // the viewer auto-contrasted per image — a recorded look was not reproducible.
  //
  // Autosave the browser viewer's per-image layer props (contrast, colormap, T/Z, ndisplay) as the
  // user changes them, so the animation page — which banks per-keyframe view state on top of these —
  // has a durable reference. Writes go through `/api/viewer/props` (PY).
  const viewerAutoSaveLayerProps = ref(localStorage.getItem('cc.viewerAutoSaveLayerProps') !== 'false')  // default true

  // Browser volume viewer (/viewer-window) — the two options that are the WINDOW's, not the image's.
  // Per-channel contrast deliberately is not here: the server answers it (the viewer's saved props, or a
  // percentile sample), so a local copy would be a second source of truth. See ViewerWindow.vue.
  // `viewerSteps` is ray steps per pixel — 256 measured 5.3 ms/frame on real data at 1566x1003.
  // `viewerCompress` asks the slab route for zstd: ~28x smaller on real data for ~60 ms of server CPU,
  // so it is a clear win over a network and a small loss on this machine (docs/todo/WEB_VIEWER_PLAN.md).
  const viewerSteps = ref(Number(localStorage.getItem('cc.viewerSteps') ?? '256') || 256)
  const viewerCompress = ref(localStorage.getItem('cc.viewerCompress') === 'true')   // default false
  const viewerFps = ref(Number(localStorage.getItem('cc.viewerFps') ?? '10') || 10)
  const viewerLoop = ref(localStorage.getItem('cc.viewerLoop') !== 'false')          // default true
  // How many timepoints to keep instant — NOT a byte budget. It used to be megabytes of VRAM, which is
  // a question nobody can answer: WebGPU exposes no free-VRAM figure, so neither the user nor the app
  // can compute a safe number, and setting it too high LOST THE GPU DEVICE (unrecoverable — the viewer
  // can only offer a reload). Timepoints is the outcome the user actually wants ("how much of my movie
  // is instant"), and it is a request rather than a promise: the viewer clamps it to `SAFE_CACHE_BYTES`,
  // which is the safety net, since a timepoint is 8.8 MB as a plane and 326 MB as a volume and no count
  // can be safe in both. 0 = as much of the movie as fits.
  // On-image overlays — default ON for both (the scale bar and, for a timecourse, elapsed time). Same
  // two things the movie compositor draws, and
  // the same helpers draw them here (`StillOverlay`), so all three surfaces agree.
  const viewerScaleBar = ref(localStorage.getItem('cc.viewerScaleBar') !== 'false')    // default true
  const viewerTimestamp = ref(localStorage.getItem('cc.viewerTimestamp') !== 'false')  // default true
  // Cursor readout (what is under the pointer — `utils/viewer/cursorReadout.ts`). Opt-in: default OFF,
  // and off it sends nothing.
  // Edit mode's tool, brush width and whether drawing leaves other cells alone (`composables/useVwLabelEdit.ts`).
  const viewerEditTool = ref<EditTool>(
    EDIT_TOOLS.find(x => x.value === localStorage.getItem('cc.viewerEditTool'))?.value ?? 'draw')
  const viewerEditBrush = ref(clampBrush(Number(localStorage.getItem('cc.viewerEditBrush') ?? BRUSH.start)))
  const viewerEditKeepNeighbours = ref(localStorage.getItem('cc.viewerEditKeepNeighbours') !== 'false')  // default true
  /** Edit draws the mask filled; off = outlines, so the image under a cell shows */
  const viewerEditFill = ref(localStorage.getItem('cc.viewerEditFill') === 'true')
  const viewerCursorReadout = ref(localStorage.getItem('cc.viewerCursorReadout') === 'true')
  // Channel lens (a circle on the pointer that draws its own channel set — `utils/viewer/channelLens.ts`).
  // The pointer tool beside the readout: the two are exclusive (`pointerToolChips`). PER IMAGE, not a
  // preference: this window's copy, saved with the image's view (`viewerProps.ts` → `lens`) — a lens
  // switched on in one image must not follow the pointer, at its radius, into the next.
  const viewerLens = ref(false)
  // Viewer "Distinct colours" — a separate golden-angle hue per channel (ViewerWindow.vue). Default ON
  // (2026-12-07): an image opens with every channel told apart rather than on the server's per-channel
  // defaults. A preference, not image state: the toggle sets it for the next image too.
  const viewerDistinctColours = ref(localStorage.getItem('cc.viewerDistinctColours') !== 'false')  // default true
  // The lens radius on the tissue, µm — 0 = unset, the image's own default (`lensRadiusRangeUm`).
  const viewerLensRadiusUm = ref(0)
  // Set-of-Mark grid overlay (`components/GridOverlay.vue`, `utils/gridOverlay.ts`). Default OFF —
  // it is an active tool for referring to viewport regions by cell name ("look at C4"), not
  // default chrome like the scale bar. Density persists so the user's chosen mesh survives a reload.
  const viewerGrid = ref(localStorage.getItem('cc.viewerGrid') === 'true')
  const viewerGridDensity = ref(Number(localStorage.getItem('cc.viewerGridDensity') ?? '8') || 8)
  // Landscape overlay (BIDIR PR #6, Decision 14): cheap tile-level semantic heatmap over the same
  // grid — hands Claude a rough prior BEFORE it reads raw RGB. NOT a segmentation; the same tile
  // resolution as the grid. Off by default (a first-launch user should see the frame, not a
  // colour wash). Density is shared with `viewerGridDensity` — one control, two overlays.
  const viewerLandscape = ref(localStorage.getItem('cc.viewerLandscape') === 'true')
  // Debug: print the k-means category on each tile so the user can eyeball "is this cluster
  // actually reading as `bright-textured`?" Same pattern as `viewerGrid` labels. Persisted so the
  // debug view survives a reload — the user turns it on to answer a specific question, then off.
  /** Comparing models: a pane each, or every outline on one image; and whether differences stand out */
  const viewerCompareLayout = ref<'side' | 'overlay'>(
    localStorage.getItem('cc.viewerCompareLayout') === 'overlay' ? 'overlay' : 'side')
  const viewerCompareDiff = ref(localStorage.getItem('cc.viewerCompareDiff') !== 'false')
  const viewerLandscapeLabels = ref(localStorage.getItem('cc.viewerLandscapeLabels') === 'true')
  // Overlay text size, in screen px. Two numbers rather than one because they annotate different
  // things — and a setting rather than a constant because "readable" depends on the window size and on
  // whether the shot is going into a talk.
  // Overlay point size, in IMAGE px — the marker scales with zoom, so it keeps its size relative to the
  // cells (screen px read as dots on big cells zoomed in, blobs on small ones zoomed out). Default 6
  // (inherited from the R-Shiny era). A movie recorded from the viewer draws it in image px too
  // (`viewerLook` → `overlaySizeUnit: 'image'`).
  const viewerPointSize = ref(Number(localStorage.getItem('cc.viewerPointSize') ?? '6') || 6)
  // Optional black outline around every population point, in SCREEN px (capped at half the marker). 0 = no border (the old
  // rendering), > 0 grows the quad by `border` px and paints the outer ring black — a crowded
  // multi-population view separates the categories more clearly against a busy MIP.
  const viewerPointBorder = ref(Number(localStorage.getItem('cc.viewerPointBorder') ?? '3'))
  // Track tails. `viewerTailLength` is in FRAMES (default 30) and `viewerTailWidth` in image px
  // (default 4). 0 length hides them.
  const viewerTailLength = ref(Number(localStorage.getItem('cc.viewerTailLength') ?? '30') || 30)
  const viewerTailWidth = ref(Number(localStorage.getItem('cc.viewerTailWidth') ?? '4') || 4)
  // The viewer's ROI list (docs/todo/ROI_TRIAGE_PLAN.md): which ROI set and which status it shows.
  // '' = the image's default set; 'all' = every status.
  const viewerRoiSuffix = ref(localStorage.getItem('cc.viewerRoiSuffix') ?? '')
  const viewerRoiStatus = ref(localStorage.getItem('cc.viewerRoiStatus') ?? 'all')
  // dim everything outside the active ROI's box, so the eye lands on it (RoiSection's spotlight toggle)
  const viewerRoiSpotlight = ref(localStorage.getItem('cc.viewerRoiSpotlight') !== 'false')
  // the ROIs ticked in the list, per image + set — what Record → ROIs takes (utils/roiMovie.ts)
  const _roiChecked = ref<Record<string, string[]>>(
    JSON.parse(localStorage.getItem('cc.viewerRoiChecked') ?? '{}'))
  const getRoiChecked = (imageUid: string, suffix: string): string[] =>
    _roiChecked.value[roiCheckedKey(imageUid, suffix)] ?? []
  function setRoiChecked(imageUid: string, suffix: string, ids: string[]) {
    const next = { ..._roiChecked.value }
    if (ids.length) next[roiCheckedKey(imageUid, suffix)] = [...ids]
    else delete next[roiCheckedKey(imageUid, suffix)]
    _roiChecked.value = next
    localStorage.setItem('cc.viewerRoiChecked', JSON.stringify(next))
  }
  // after accept / reject / flag, move to the next ROI (RoiSection)
  const viewerRoiAutoNext = ref(localStorage.getItem('cc.viewerRoiAutoNext') === 'true')
  // Segmentation mask overlay (P4). `viewerLabelOpacity` is the fill opacity (default 0.7) and
  // `viewerLabelContour` is the outline width in voxels — an outline that many voxels thick instead of
  // a filled region, which is what lets the channel signal under the mask stay readable. 0 = filled.
  // Not `|| LABEL_OPACITY`: a deliberate 0 is a valid opacity and would otherwise spring back. The
  // default is the shared one a 3D movie also reads (`shaders/constants.json`).
  const viewerLabelOpacity = ref(Number(localStorage.getItem('cc.viewerLabelOpacity') ?? String(LABEL_OPACITY)))
  const viewerLabelContour = ref(Number(localStorage.getItem('cc.viewerLabelContour') ?? '0') || 0)
  // The neighbour-graph lines' colour (`SPATIAL_GRAPH_COLOUR` until picked) — one for every graph shown.
  const viewerGraphColour = ref(localStorage.getItem('cc.viewerGraphColour') || SPATIAL_GRAPH_COLOUR)
  // and their width, in the tail width's units (image px) — `SPATIAL_GRAPH_WIDTH` until moved
  const viewerGraphWidth = ref(Number(localStorage.getItem('cc.viewerGraphWidth')) || SPATIAL_GRAPH_WIDTH)
  // Region boundary lines (`spatialAnalysis.regionEdge`): one colour and width for every region shown
  const viewerEdgeColour = ref(localStorage.getItem('cc.viewerEdgeColour') || REGION_EDGE_COLOUR)
  const viewerEdgeWidth = ref(Number(localStorage.getItem('cc.viewerEdgeWidth')) || REGION_EDGE_WIDTH)
  // Where the shown mask's colours come from (`MaskColour`, `utils/maskPopTable.ts`): the per-id
  // palette, or each cell's deepest visible population — cell pops or track clusters. Seeded once from
  // the boolean *Pop colour* toggle it replaced (`cc.viewerMaskByPop`).
  const storedMaskColour = localStorage.getItem('cc.viewerMaskColour')
  const viewerMaskColour = ref<MaskColour>(isMaskColour(storedMaskColour) ? storedMaskColour
    : localStorage.getItem('cc.viewerMaskByPop') === 'true' ? 'pops' : 'id')
  // How many z planes either side of the one on screen still draw their cell's marker.
  //
  // 0 is the strict reading — a marker appears only on the plane its centroid falls on. On real data
  // that reads as RANDOM: the mask layer draws every cell
  // that INTERSECTS the plane, while the points draw only the few centred on it, so the two look
  // unrelated. A cell spans several planes, so a small tolerance is the honest default; it is a setting
  // rather than a constant because the right number is the cell diameter, which is per experiment.
  const viewerPointZTol = ref(Number(localStorage.getItem('cc.viewerPointZTol') ?? String(OVERLAY_Z_TOL)))
  // Track ribbon Z reach — same idea as viewerPointZTol but for the tail path. A track spans several
  // planes and often reads best with more slack than a centroid dot, so the two are decoupled.
  const viewerTrackZTol = ref(Number(localStorage.getItem('cc.viewerTrackZTol') ?? String(OVERLAY_Z_TOL)))
  const viewerScaleBarPx = ref(Number(localStorage.getItem('cc.viewerScaleBarPx') ?? '20') || 20)
  const viewerTimestampPx = ref(Number(localStorage.getItem('cc.viewerTimestampPx') ?? '20') || 20)
  const viewerCacheFrames = ref(Number(localStorage.getItem('cc.viewerCacheFrames') ?? '0') || 0)
  // 3D pyramid LEVEL for the volume view. -1 = auto, 0..N-1 = force that level. What auto means
  // per renderer (brick: deepest as the SSE floor; flat: finest level that fits the adapter) lives
  // on `pickVolumeLevel`.
  const viewerVolumeLevel = ref(Number(localStorage.getItem('cc.viewerVolumeLevel') ?? '-1'))
  // 3D projection: 'ortho' (default) = Imaris-style head-on, easier on the eye for intravital movies
  // and matches the offline movie renderer's parallel-ray MIP. 'persp' = perspective with
  // foreshortening. Both are already implemented in the shaders (`shaders/brick*.wgsl`,
  // `shaders/mip*.wgsl`); this only picks which one the renderer's `ortho` uniform ships. Live-toggled — no reallocate.
  const viewerVolumeProjection = ref<'ortho' | 'persp'>(
    (localStorage.getItem('cc.viewerVolumeProjection') as 'ortho' | 'persp') || 'ortho')
  // Auto-contrast top percentile — the knob the Auto button uses when picking `hi`. Default
  // 99.99 (Wide — the widest window preserves rare bright cells; tuned for sparse microscopy
  // signal, ). 99–99.8 trim a brighter tail and let dense tissue read at a
  // wider mid-tone range.
  const viewerAutoContrastPercent = ref(
    Number(localStorage.getItem('cc.viewerAutoContrastPercent') ?? '99.99') || 99.99)
  // 2D plane pyramid LEVEL. -1 = auto (zoom-driven — the coarsest level whose native pixel is still
  // ≤ one device pixel, so we never ship pixels the screen cannot show; recomputes as the user zooms,
  // debounced). 0..N-1 = pin that level. Different policy from 3D (which defaults to the coarsest and
  // stays there): the plane view is what you pan/zoom, so the pyramid does what pyramids are for.
  // Phase B of `docs/todo/VIEWER_TILES_PLAN.md`.
  const viewerPlaneLevel = ref(Number(localStorage.getItem('cc.viewerPlaneLevel') ?? '-1'))
  // 3D renderer selection. `auto` (default) delegates to `shouldUseBricks(meta)` — the movie-fits-
  // cache predicate that routes small movies to flat (fXgbTl) and large ones to brick (Dml3RG, f8gzA2,
  // …). `brick` and `flat` are per-user overrides for images the auto-select gets wrong. The URL
  // `?bricks=0|1` still wins over this — dev-only, ephemeral. Changing this triggers a full renderer
  // reallocate, so the flip is visible (~1-2 s canvas flash) but reliable.
  const viewerBricksMode = ref<'auto' | 'brick' | 'flat'>(
    (localStorage.getItem('cc.viewerBricksMode') as 'auto' | 'brick' | 'flat') || 'auto')
  // Brick-scheduler quality tier — caps `maxIntersect` (the core-brick ceiling in the over-fetch
  // guard). Balanced = the shipped default (256, `MAX_INTERSECT_BRICKS`). Quick trades detail for
  // wide-viewport headroom; Detailed pushes toward the pinhole SSE at the cost of more resident
  // bricks. `?brickThr=N` still wins over this — dev override for A/B measurement. Applies live via
  // `setSchedulerKnobs`; no reallocate. Hidden when the effective renderer is Flat.
  const viewerBrickTier = ref<'quick' | 'balanced' | 'detailed'>(
    (localStorage.getItem('cc.viewerBrickTier') as 'quick' | 'balanced' | 'detailed') || 'balanced')
  // Viewer VRAM budget in MB. `-1` = Auto (currently 1500 MB — the shipped `SAFE_CACHE_BYTES`
  // default from before this setting existed). Applies to both renderers: flat's timepoint cache
  // and brick's atlas both read this via `setImage`'s `budgetBytes`. Changing it triggers a
  // reallocate — the atlas texture has to be rebuilt at the new size. `?cacheMB=N` in the URL
  // still wins over this (dev override).
  const viewerCacheMB = ref(Number(localStorage.getItem('cc.viewerCacheMB') ?? '-1'))

  // Movie player (/movies) viewing prefs — playback speed, zoom, autoplay-on-select, end mode. Persisted
  // globally (not per-set): they're a viewing preference, not a project attribute, and the player is a
  // project-agnostic page.
  const moviesPlaybackRate = ref(Number(localStorage.getItem('cc.moviesPlaybackRate') ?? '1') || 1)
  const moviesZoom = ref(Number(localStorage.getItem('cc.moviesZoom') ?? '1') || 1)
  const moviesAutoplay = ref(localStorage.getItem('cc.moviesAutoplay') !== 'false')   // default true
  // What happens when a movie ENDS: stop (default), repeat it, or play the next one in the shown
  // list. ONE setting rather than a Loop toggle plus an Advance toggle — the outcomes are mutually
  // exclusive, so two booleans could ask for both. Migrates the `cc.moviesLoop` boolean it replaced.
  const moviesEndMode = ref<MovieEndMode>(
    parseMovieEndMode(localStorage.getItem('cc.moviesEndMode'), localStorage.getItem('cc.moviesLoop')))
  // The movie list's Details columns — the source image's channels and attributes beside each movie.
  // Off by default: they only mean something once a project has attributes, and the list lives in a
  // side panel where every extra column costs width. `moviesChannelMode` picks which channels fill
  // them ('image' = the image's own, 'movie' = only the ones that movie shows).
  const moviesShowDetails = ref(localStorage.getItem('cc.moviesShowDetails') === 'true')
  const moviesChannelMode = ref<MovieChannelMode>(
    localStorage.getItem('cc.moviesChannelMode') === 'movie' ? 'movie' : 'image')

  // ── Layout: collapse the main nav sidebar (left) and the module function/tasks panel (right)
  // to free up working space. Both default expanded, both persist across sessions.
  const sidebarCollapsed = ref(localStorage.getItem('cc.sidebarCollapsed') === 'true')
  const rightPanelCollapsed = ref(localStorage.getItem('cc.rightPanelCollapsed') === 'true')
  // The WebGPU viewer's controls sidebar (`ViewerWindow.vue`) uses the same CollapsiblePanel but its
  // collapse is INDEPENDENT — the module-page right panel and the viewer-window sidebar hold
  // different things, and a shared flag folded the viewer's own controls away whenever the module
  // page's task list was collapsed. CollapsiblePanel accepts a `collapsedRef`
  // override; ViewerWindow points it here.
  const viewerWindowSideCollapsed = ref(localStorage.getItem('cc.viewerWindowSideCollapsed') === 'true')
  // The Chains page's LEFT pane (the step palette, a CollapsiblePanel side="left") folds on its own:
  // it sits opposite the shared right panel, so one flag for both would fold the wrong side.
  const chainPaletteCollapsed = ref(localStorage.getItem('cc.chainPaletteCollapsed') === 'true')
  // Every module page's plot canvas (ModuleLayout's #plots CollapsibleSection) fills the whole browser
  // window when this is on. One flag app-wide so a laptop workflow doesn't have to re-maximise on every
  // page switch — Esc or the header button restores. Bound to `composables/usePlotFullscreen.ts`.
  const plotsMaximised = ref(localStorage.getItem('cc.plotsMaximised') === 'true')
  // WebGPU viewer's SELECT MODE. Off by default so a click never picks accidentally while a user is
  // panning around; the gating toolbar's pointer toggles it on. When 'select', a click sends a
  // /api/viewer/pick-cell request; drag will draw a rectangle (follow-up). Shift/alt still route to
  // the multi-select modes. Cross-window via the same localStorage event bridge the other viewer
  // bags use (the popup viewer is a separate Pinia instance — see decodeViewerBagEvent).
  // See docs/todo/VIEWER_CONTROLS_SPLIT_PLAN.md → P8.
  const viewerSelectMode = ref<'off' | 'select'>(
    (localStorage.getItem('cc.viewerSelectMode') === 'select') ? 'select' : 'off')
  // the lab log is a floating dockable panel too (open/closed state, toggled from the sidebar).
  // Off by default (opt-in). See components/LabLogPanel.vue, docs/ai-assist/LAB-LOG.md.
  const labLogPanelOpen = ref(localStorage.getItem('cc.labLogPanelOpen') === 'true')
  // the correction cockpit is a floating dockable panel too: mode radio (tracks/review),
  // always-visible selection + fixed queue footer.
  // Off by default (opt-in). See components/correction/CorrectionCockpit.vue.
  const correctionCockpitOpen = ref(localStorage.getItem('cc.correctionCockpitOpen') === 'true')
  // Kiwi (assist cockpit) — floating dockable panel for AI-assistant-adjacent controls
  // (pairing chip, chat handoff; more rows in v2). Off by default. See
  // components/kiwi/KiwiCockpit.vue, docs/todo/KIWI_PLAN.md.
  const kiwiOpen = ref(localStorage.getItem('cc.kiwiOpen') === 'true')
  // DrawSurface's two capture-destination toggles (KIWI_CAPTURE_AND_BLACKBOARD_PLAN Decisions 2–4).
  // `null` = never set — DrawSurface derives a first-use default from live state (attach: cockpit
  // open? send: paired?) then writes the resolved boolean back. Once a user has toggled, their
  // choice wins for subsequent captures. **Per-profile** (USER_PROFILE_PLAN Phase 4): a shared box
  // with two profiles keeps two independent capture preferences. The `null`-default + autosave
  // hydration means a v0.2.7 user's browser-scoped setting does not migrate — they see the
  // state-derived default once and their next toggle seeds the profile bag.
  const captureAttachToKiwi = ref<boolean | null>(null)
  const captureSendToPaired = ref<boolean | null>(null)
  // Kiwi's "Think first" switch: ask the engine to write its reasoning before the claims (a free-text
  // field ordered first in the reply schema). Off by default — on the 18-turn comparison it cost ~40%
  // more time and tokens with no gain the automatic checks could see (KIWI_ASSISTANT_PLAN Open decision 8).
  const kiwiReasoning = ref(localStorage.getItem('cc.kiwiReasoning') === 'true')
  // the model Kiwi turns run — the allow-list is `observer.models` (OBSERVER_MODELS on the backend)
  const kiwiModel = ref(localStorage.getItem('cc.kiwiModel') || 'sonnet')
  // Delete this profile's Claude conversations when its session ends. Profile bag ONLY (no
  // localStorage): the backend reads it from settings.toml at log out / quit / the next pick, and a
  // browser-wide copy would leak one person's choice to the next. `app/src/ai/claude_conversations.jl`.
  const purgeClaudeConversations = ref(false)
  // Which mode the cockpit is on. Persisted so the user's last mode is what they see on reopen.
  const correctionCockpitMode = ref<'tracks' | 'review'>(
    localStorage.getItem('cc.correctionCockpitMode') === 'review' ? 'review' : 'tracks')
  // Cockpit's wanted valueName — empty = "use the resolver's fallback". Persisted so a user picking
  // a specific segmentation doesn't get bumped back to the default on remount.
  const correctionCockpitValueName = ref<string>(localStorage.getItem('cc.correctionCockpitValueName') ?? '')
  // Account-managed MCP connectors the user hid in Settings → MCP connections (by name). Per profile
  // and permanent, not per project: these are claude.ai account connectors we cannot detect, and
  // plenty of institutes have none of them (LabArchives is site-hosted), so an undismissable row
  // would nag forever with nothing to act on. Generic by name — more connectors are coming.
  const hiddenMcpAccounts = ref<string[]>(
    JSON.parse(profileStorage.getItem('cc.hiddenMcpAccounts') || '[]') as string[])
  // auto-capture app activity digests ([Cecelia] entries) — on project open AND after tasks/chains
  // finish (stores/labCapture.ts). One toggle for all automatic capture; off ⇒ only the manual
  // "Capture" button fires. Default ON — Cecelia is the always-on activity reporter (local-only, no
  // tokens; routine ✅ digests append silently, only ⚠️/❌ badge). Turn off to silence auto-capture.
  const labLogAutoContext = ref(localStorage.getItem('cc.labLogAutoContext') !== 'false')
  // lab-log: show image NAMES instead of the stored UIDs. The log stores stable image UIDs (names
  // change; UIDs don't), so this is a display-only swap resolved against live project data. Default
  // false (show the compact, stable UIDs). See components/LabLogPanel.vue.
  const labLogShowNames = ref(localStorage.getItem('cc.labLogShowNames') === 'true')
  // Image references in the acquisition check's movie lists and on Blackboard entries: names, or the
  // short image uids. Default false — a set's long names read as a wall. The lab log keeps its own
  // (labLogShowNames). See utils/labLog.ts → showImageRefs.
  const showImageNames = ref(localStorage.getItem('cc.showImageNames') === 'true')
  // The Guides dialog's AI help toggle (GuideNextStep's footer): shows what Kiwi or Claude Code adds at
  // each recipe step. Off by default — everything in Cecelia works without Claude.
  const guidesShowClaude = ref(localStorage.getItem('cc.guidesShowClaude') === 'true')
  // "Hide this button" on Kiwi's AI-off panel: with AI off, the sidebar's Kiwi launcher goes away for
  // this profile. Ignored while AI is on (utils/aiSwitch.ts `showKiwiLauncher`); undone in
  // Preferences → Kiwi. The AI switch itself is NOT here — the server owns it (stores/observer.ts).
  const kiwiHidden = ref(localStorage.getItem('cc.kiwiHidden') === 'true')
  // Tip of the day (WHATS_NEW_PLAN.md → W4). On app launch, if these say "show + last shown was
  // not today", the What's New modal opens with today's tip prepended. Opt-out from a checkbox on
  // the tip card. Default ON — biologists opening the app benefit from a nudge; power users can
  // switch it off from the card and never see one again.
  // Which view profile curates the sidebar — the id of a <config_dir>/view-profiles/<id>.json, or '' for
  // the implicit "All" (the full menu, today's behaviour and always the fallback). PER USER, not per
  // project: a profile is about who is driving, so it must not travel with a shared project. The
  // definitions live in files (stores/viewProfiles.ts); only the choice lives here.
  // See docs/todo/VIEW_PROFILES_PLAN.md.
  const viewProfile = ref(localStorage.getItem('cc.viewProfile') ?? '')
  // The colour scheme (utils/colourScheme.ts) — per user, like the sidebar layout: it is about who is
  // looking. main.ts applies the stored one before mount; this watcher applies every change after,
  // including one made in another window (the cross-window `storage` sync below sets this ref).
  const colourScheme = ref<ColourScheme>(parseColourScheme(localStorage.getItem(COLOUR_SCHEME_KEY)))
  const tipsOnLaunch = ref(localStorage.getItem('cc.tipsOnLaunch') !== 'false')  // default true
  const tipsLastShown = ref(localStorage.getItem('cc.tipsLastShown') ?? '')      // YYYY-MM-DD
  // Machine-scoped "the orientation tour has fired once on this box" — kept OUT of PROFILE_KEYS
  // deliberately (see App.vue's firstEverTips watcher). Under per-profile settings, `tipsLastShown`
  // hydrates to '' whenever a new profile is picked, which would re-fire the tour for every second
  // person on a shared workstation. The tour is chrome-only; one run per install is the right shape.
  // Always reachable from Help ▾ → Guides afterward.
  const tipsEverShown = ref(localStorage.getItem('cc.tipsEverShown') === 'true')

  // transient (not persisted): a one-line preview of an unseen lab-log addition — set when Claude
  // (observer) or Cecelia (auto-digest) appends while the panel is closed; drives the sidebar badge,
  // cleared when opened. `kind` picks the badge icon (Claude sparkles vs Cecelia bell); `level` its
  // colour (Cecelia digests badge only on ⚠️/❌). See docs/todo/QC_OBSERVER_PLAN.md.
  const labLogUnseen = ref('')
  const labLogUnseenKind = ref<'' | 'claude' | 'cecelia'>('')
  const labLogUnseenLevel = ref<'' | 'warn' | 'fail'>('')

  // per-image label-layer visibility: { [imageUid]: { [valueName]: boolean } }
  // The WebGPU viewer renders ONE segmentation at a time (single-slot bind group), so the panel
  // is radio-like: exactly one label ticked. The default therefore picks the FIRST name, not
  // "everything true" — the R-Shiny-era default made every fresh image read as all-ticked while
  // only the first one actually drew, and adding a segmentation later reintroduced the same lie
  // because `?? true` treated every unknown name as visible.
  // Persisted across sessions.
  const _labelVisStore = ref<Record<string, Record<string, boolean>>>(
    JSON.parse(localStorage.getItem('cc.viewerLabelVisibility') ?? '{}')
  )
  function getLabelVisibility(imageUid: string, labelNames: string[]): Record<string, boolean> {
    const stored = _labelVisStore.value[imageUid]
    const out: Record<string, boolean> = {}
    if (stored) {
      // Existing selection: honour every stored flag; new names arriving after a persist stay off
      // rather than silently flipping the visible one (radio-like invariant).
      for (const vn of labelNames) out[vn] = stored[vn] ?? false
      // Legacy bags from the R-Shiny era carry every name true; on the WebGPU viewer that would
      // read as "all ticked but only one draws". Collapse to the FIRST true one.
      const firstTrue = labelNames.find(n => out[n])
      if (firstTrue) for (const vn of labelNames) if (vn !== firstTrue) out[vn] = false
      // If the stored bag has no true entries, HONOUR IT — the user explicitly unticked the last
      // segmentation to hide the mask ("when i turn off the segmentation
      // toggle. the last segmentation is still showing on the image. it never disappears"). An
      // earlier revision re-ticked the first here on the theory that "nothing rendering reads
      // worse than a default", but it makes the untick a no-op — the mask stays on because the
      // read still returns true for the same first name.
    } else {
      // First open on this image: pick the first name, not "everything true".
      for (const vn of labelNames) out[vn] = false
      if (labelNames.length) out[labelNames[0]] = true
    }
    return out
  }
  function setLabelVisibility(imageUid: string, vis: Record<string, boolean>) {
    _labelVisStore.value = { ..._labelVisStore.value, [imageUid]: { ...vis } }
    localStorage.setItem('cc.viewerLabelVisibility', JSON.stringify(_labelVisStore.value))
  }

  // per-image track-overlay visibility: { [imageUid]: { [valueName]: boolean } } — which
  // segmentations have their tracks shown in the viewer. Default OFF (tracks are a heavier overlay).
  const _trackVisStore = ref<Record<string, Record<string, boolean>>>(
    JSON.parse(localStorage.getItem('cc.viewerTrackVisibility') ?? '{}')
  )
  function getTrackVisibility(imageUid: string, valueNames: string[]): Record<string, boolean> {
    const stored = _trackVisStore.value[imageUid] ?? {}
    const out: Record<string, boolean> = {}
    for (const vn of valueNames) out[vn] = stored[vn] ?? false   // default hidden
    return out
  }
  function setTrackVisibility(imageUid: string, vis: Record<string, boolean>) {
    // a segmentation not named keeps its state
    _trackVisStore.value = { ..._trackVisStore.value, [imageUid]: { ..._trackVisStore.value[imageUid], ...vis } }
    localStorage.setItem('cc.viewerTrackVisibility', JSON.stringify(_trackVisStore.value))
  }

  // Per-image × vn set of pop paths whose RIBBONS the viewer hides — a PROJECTION of the ribbon eyes
  // (`getPopEyes(…, 'ribbons')`, `popEyes.ts::offPaths`) the pop-out writes on every eye change, in the
  // per-path shape the Julia renderer falls back to for a pop with no ribbon eye; it crosses windows
  // through the bag channel. Before #1766 it was the ribbon state itself, so it also seeds the eyes
  // once (`reconcileRibbonEyes`). Stored as an array in JSON; consumed as a Set.
  const _trackPopHiddenStore = ref<Record<string, Record<string, string[]>>>(
    JSON.parse(localStorage.getItem('cc.viewerTrackPopHidden') ?? '{}')
  )
  function getTrackPopHidden(imageUid: string, vn: string): Set<string> {
    return new Set(_trackPopHiddenStore.value[imageUid]?.[vn] ?? [])
  }
  function setTrackPopHidden(imageUid: string, vn: string, hidden: Set<string>) {
    const perImage = { ..._trackPopHiddenStore.value[imageUid] ?? {}, [vn]: [...hidden] }
    _trackPopHiddenStore.value = { ..._trackPopHiddenStore.value, [imageUid]: perImage }
    localStorage.setItem('cc.viewerTrackPopHidden', JSON.stringify(_trackPopHiddenStore.value))
  }

  // Per-image ids (`vn::popType::path`) of the point eyes the clustering-run filter turned off — a pop of
  // a run the Populations list hides (`utils/popRuns.ts::runEyeFlips`) — so they, and only they, come
  // back on when the run is listed again, across a reload. Stored as an array in JSON; consumed as a Set.
  const _runEyesOffStore = ref<Record<string, string[]>>(
    JSON.parse(localStorage.getItem('cc.viewerRunEyesOff') ?? '{}')
  )
  function getRunEyesOff(imageUid: string): Set<string> {
    return new Set(_runEyesOffStore.value[imageUid] ?? [])
  }
  function setRunEyesOff(imageUid: string, ids: ReadonlySet<string>) {
    const next = { ..._runEyesOffStore.value }
    if (ids.size) next[imageUid] = [...ids].sort()
    else delete next[imageUid]
    _runEyesOffStore.value = next
    localStorage.setItem('cc.viewerRunEyesOff', JSON.stringify(next))
  }

  // Per-image × vn derived label files (`halo`, `nuc` — `ViewerMeta.labelFiles`) the viewer does NOT
  // pack into the mask. Stored as what is hidden, so a file is shown until turned off — the old R
  // viewer's default — and one a later run adds appears on (docs/todo/MASK_FILE_LAYERS_PLAN.md D4).
  const _labelFilesHiddenStore = ref<Record<string, Record<string, string[]>>>(
    JSON.parse(localStorage.getItem('cc.viewerLabelFilesHidden') ?? '{}')
  )
  function getLabelFilesHidden(imageUid: string, vn: string): Set<string> {
    return new Set(_labelFilesHiddenStore.value[imageUid]?.[vn] ?? [])
  }
  function setLabelFilesHidden(imageUid: string, vn: string, hidden: Set<string>) {
    const perImage = { ..._labelFilesHiddenStore.value[imageUid] ?? {}, [vn]: [...hidden] }
    _labelFilesHiddenStore.value = { ..._labelFilesHiddenStore.value, [imageUid]: perImage }
    localStorage.setItem('cc.viewerLabelFilesHidden', JSON.stringify(_labelFilesHiddenStore.value))
  }

  // Per-image × vn eyes of the viewer's population rows: `{ "<popType>::<path>": visible }`, one bag
  // per layer — `points` (the Populations rows, `cc.viewerPopEyes`) and `ribbons` (the Tracks rows,
  // `cc.viewerRibbonEyes`; #1766). Separate from the Population Manager's `show`, which only seeds a
  // pop with no entry here; kept across the refetch every gate write triggers
  // (`utils/viewer/popEyes.ts::reconcilePopEyes`). The pop-out writes them, and so does the
  // Population Manager's per-pop viewer toggle; they cross windows through
  // the bag channel, so a movie recorded from the main window draws the viewer's eyes (`viewerLook`).
  const _popEyesStores = {
    points: ref<Record<string, Record<string, Record<string, boolean>>>>(
      JSON.parse(localStorage.getItem(POP_EYES_KEYS.points) ?? '{}')),
    ribbons: ref<Record<string, Record<string, Record<string, boolean>>>>(
      JSON.parse(localStorage.getItem(POP_EYES_KEYS.ribbons) ?? '{}')),
  }
  function getPopEyes(imageUid: string, vn: string, layer: EyeLayer = 'points'): Record<string, boolean> {
    return { ...(_popEyesStores[layer].value[imageUid]?.[vn] ?? {}) }
  }
  /** Every segmentation's eyes of one image, `{ vn: { "<popType>::<path>": visible } }` — a copy. */
  function getImagePopEyes(imageUid: string, layer: EyeLayer = 'points'): Record<string, Record<string, boolean>> {
    return Object.fromEntries(Object.entries(_popEyesStores[layer].value[imageUid] ?? {}).map(([vn, e]) => [vn, { ...e }]))
  }
  function setPopEyes(imageUid: string, vn: string, eyes: Record<string, boolean>,
                      layer: EyeLayer = 'points') {
    const store = _popEyesStores[layer]
    const perImage = { ...store.value[imageUid] ?? {}, [vn]: { ...eyes } }
    store.value = { ...store.value, [imageUid]: perImage }
    localStorage.setItem(POP_EYES_KEYS[layer], JSON.stringify(store.value))
  }

  // per-image branch-overlay visibility (skeleton labels from segment.branching). Default ON —
  // if a user has branch labels registered, they almost always want to see them (running the
  // task is the opt-in; hiding the layer is the exception, not the rule — mirrors cell labels).
  const _branchVisStore = ref<Record<string, Record<string, boolean>>>(
    JSON.parse(localStorage.getItem('cc.viewerBranchVisibility') ?? '{}')
  )
  function getBranchVisibility(imageUid: string, valueNames: string[]): Record<string, boolean> {
    const stored = _branchVisStore.value[imageUid] ?? {}
    const out: Record<string, boolean> = {}
    for (const vn of valueNames) out[vn] = stored[vn] ?? true    // default visible
    return out
  }
  function setBranchVisibility(imageUid: string, vis: Record<string, boolean>) {
    _branchVisStore.value = { ..._branchVisStore.value, [imageUid]: { ...vis } }
    localStorage.setItem('cc.viewerBranchVisibility', JSON.stringify(_branchVisStore.value))
  }

  // per-image neighbour-graph visibility (`spatialAnalysis.cellNeighbours`, by run suffix). Default OFF —
  // unlike a skeleton, a graph is an analysis input, and its ~3 lines per cell bury the image.
  const _graphVisStore = ref<Record<string, Record<string, boolean>>>(
    JSON.parse(localStorage.getItem('cc.viewerGraphVisibility') ?? '{}')
  )
  function getGraphVisibility(imageUid: string, suffixes: string[]): Record<string, boolean> {
    const stored = _graphVisStore.value[imageUid] ?? {}
    return Object.fromEntries(suffixes.map(s => [s, stored[s] ?? false]))
  }
  function setGraphVisibility(imageUid: string, vis: Record<string, boolean>) {
    _graphVisStore.value = { ..._graphVisStore.value, [imageUid]: { ...vis } }
    localStorage.setItem('cc.viewerGraphVisibility', JSON.stringify(_graphVisStore.value))
  }
  // per-image region-boundary visibility (`spatialAnalysis.regionEdge`, by run name). Default ON —
  // one outline per region, and running the task is the opt-in (as for a skeleton).
  const _edgeVisStore = ref<Record<string, Record<string, boolean>>>(
    JSON.parse(localStorage.getItem('cc.viewerEdgeVisibility') ?? '{}')
  )
  function getEdgeVisibility(imageUid: string, names: string[]): Record<string, boolean> {
    const stored = _edgeVisStore.value[imageUid] ?? {}
    return Object.fromEntries(names.map(s => [s, stored[s] ?? true]))
  }
  function setEdgeVisibility(imageUid: string, vis: Record<string, boolean>) {
    _edgeVisStore.value = { ..._edgeVisStore.value, [imageUid]: { ...vis } }
    localStorage.setItem('cc.viewerEdgeVisibility', JSON.stringify(_edgeVisStore.value))
  }
  // per image: draw only the edges between cells of the populations shown (default off: every edge)
  const _graphPopsOnlyStore = ref<Record<string, boolean>>(
    JSON.parse(localStorage.getItem('cc.viewerGraphPopsOnly') ?? '{}')
  )
  const getGraphPopsOnly = (imageUid: string): boolean => !!_graphPopsOnlyStore.value[imageUid]
  function setGraphPopsOnly(imageUid: string, on: boolean) {
    _graphPopsOnlyStore.value = { ..._graphPopsOnlyStore.value, [imageUid]: on }
    localStorage.setItem('cc.viewerGraphPopsOnly', JSON.stringify(_graphPopsOnlyStore.value))
  }

  // Per-image active version: { [imageUid]: valueName }. Written by the viewer's provenance
  // chip (VwHeader) and by useViewerAutoUpdate, and bridged across windows via the storage event, so
  // they never disagree about which version is on screen. Empty entry = no user pick, fall back to
  // the URL query / active-in-project default; DO NOT default to the first name here — that would
  // decide the version silently before the user has expressed one.
  const _imageVersionStore = ref<Record<string, string>>(
    JSON.parse(localStorage.getItem('cc.viewerImageVersion') ?? '{}')
  )
  function getImageVersion(imageUid: string): string {
    return _imageVersionStore.value[imageUid] ?? ''
  }
  function setImageVersion(imageUid: string, valueName: string) {
    _imageVersionStore.value = { ..._imageVersionStore.value, [imageUid]: valueName }
    localStorage.setItem('cc.viewerImageVersion', JSON.stringify(_imageVersionStore.value))
  }

  // ── Per-SET viewer preferences, keyed by set uid: { [setUid]: {...} } ─────────────────────────
  // These are the viewer-level DISPLAY toggles (colour-by, show-3D, point size, per-popType overlay
  // visibility, show-gated-tracks). They were always MEANT to be per-set (one experiment = consistent
  // viewing); the old R app made them global only because Shiny bookmarks made that easy. Per-set (not
  // global) so a choice made in one experiment never bleeds onto another's images (e.g. a colour-by
  // column that a different set's segmentation doesn't have), and not per-image so you set it ONCE and
  // it holds as you click through the set's images. Per-image state (which segmentations/tracks are
  // shown — the per-segmentation rows) stays keyed by image uid above.
  interface ViewerSetPrefs {
    colourBy?: string                       // the viewer's one *Colour* pick: a column for points, mask, ribbons ('' = populations)
    colourByTrack?: boolean                 // that column is a track clustering (`ColourByColumns.trackClusters`) — the mask keeps its cluster eyes
    show3D?: boolean                        // open images volumetric (only applied where a z-axis exists)
    showGatedTracks?: boolean               // master for cell-track ribbons (label: "Show cell-track ribbons"); key kept for continuity
    dimUntracked?: boolean                  // "Tracked only": dim untracked cells' dots while their segmentation's tracks are drawn
    hideUntracked?: boolean                 // with "Tracked only" on, drop those dots instead of dimming them
    pointSize?: number                      // population centroid point size in the viewer
    pointBorder?: number                    // black outline width (screen px) around every point, 0 = none
    popVis?: Record<string, boolean>        // per-popType point-overlay visibility (flow/clust/track/trackclust)
    // How the viewer colours track ribbons — 'track' (palette by track id), 'speed' (heat ramp by
    // per-hop distance), 'solid' (one palette colour per source vn, so multiple track sources are
    // visually separable), 'pop' (the parent gated population's own swatch — ignores the Solid
    // legend override). Per-set: mirrors `colourBy` above.
    trackColorMode?: TrackColorMode
    // Per-source hex overrides for the SOLID track colour mode: {[vn]: '#rrggbb'}. Absent = the
    // default from the palette. "can we make that the source color can be
    // changed. same color picker as for the channels just with the cecelia palette".
    trackSourceColour?: Record<string, string>
    // user recolouring of a categorical colour-by, keyed by column then category value → hex. For
    // categories with no population (HMM states, raw clusters) there's no colour defined anywhere, so
    // the user can override the default palette; these win over pop/default when colouring. Per-column
    // so different colour-by columns keep independent schemes.
    colourByOverrides?: Record<string, Record<string, string>>
    // timelapse-recording params (extensible — F1.2 adds channels/pops/T-range here). fps = frame rate;
    // sizeX/sizeY = output pixels, absent/null = the viewer canvas size. Per-set like the other viewer
    // prefs. A `scale` supersample lived here and was removed (see MovieOutputControls.vue); an older
    // prefs file may still carry the key, it is simply unread, and the name is deliberately NOT reused —
    // a stale 1-3 multiplier must never be read as a pixel width.
    // `suffix` is a filename addition (a movie is named after the IMAGE, so the corrected version and
    // the raw import would collide). null = never set, so the UI's version-derived default applies;
    // '' = deliberately cleared, which must survive a reload.
    // `compareVersions` are the image versions the recorder shows side by side, in COLUMN order (2+;
    // [] or one = an ordinary single-version movie), with the layout + contrast mode that go with them.
    // `showTimestamp`/`showScaleBar` are the viewer's BAKED overlays — burnt into every recorded frame, so
    // leaving them out is a record-time decision, not something the movie can be edited to undo.
    // `compareSegmentations` is the same idea for the segmentation masks. The two together give the
    // layout with nothing to store: versions across, masks down (see `compareShape`).
    movie?: { fps?: number; sizeX?: number | null; sizeY?: number | null; suffix?: string | null
              // what blank sizes record at: the canvas, or native pixels (`utils/movieSize.ts`)
              resolution?: MovieResolution
              titleCard?: TitleCardCfg; compareVersions?: string[]; compareSegmentations?: string[]
              labelContour?: number; zSlice?: number | null
              // Which stretch of the timelapse to record, as FRAME INDICES — `tEnd` null/absent = the
              // last frame, which is what every recording did before the control existed. Deliberately
              // NOT the `cropT` pair above: that one is a 0-100 % crop range for making a new image.
              tStart?: number; tEnd?: number | null; figureEvery?: number | null; figureSplit?: boolean; figureGrid?: boolean
              numberIfTaken?: boolean
              // Record / Save as figure: the view, or each ROI of the viewer's ROI set (`utils/roiMovie.ts`)
              recordWhat?: RecordWhat; roiMax?: number; roiSheet?: boolean; roiOutput?: RoiOutput; roiPad?: number
              // 3D ray-cast quality (draft / standard / high). Per set, like the other viewer prefs.
              renderQuality?: RenderQuality
              compareLayout?: CompareLayout; compareContrast?: CompareContrast
              showTimestamp?: boolean; showScaleBar?: boolean
              // Record what the viewer shows (version, mask, overlays, 3D camera) instead of the
              // version/segmentation picks and the z / 3D options
              matchViewer?: boolean }
    // 3D-crop z-range and t-range as 0–100 % (per set — the XY crop box itself is per-session, drawn in
    // the viewer each time since a region is image-specific). Only the ranges persist, like other prefs.
    cropZ?: { lo?: number; hi?: number }
    cropT?: { lo?: number; hi?: number }
    // batch-movie authoring config (F1.3 "make a movie for all images"): one config applied across the
    // selected images. `channels` = {channelName → colormap} for channels to SHOW (rest hidden). Per-set.
    //
    // THE type, imported — not a copy of it. This used to restate all twenty fields, in a file that
    // already imports from `utils/batchMovie`; the two then drifted, and the copy grew three fields
    // nothing read. What a movie config IS belongs beside the builder that consumes it.
    batchMovie?: BatchMovieCfg
  }
  const _setPrefs = ref<Record<string, ViewerSetPrefs>>(
    JSON.parse(localStorage.getItem('cc.viewerSetPrefs') ?? '{}')
  )
  function _patchSet(setUid: string, patch: Partial<ViewerSetPrefs>) {
    _setPrefs.value = { ..._setPrefs.value, [setUid]: { ...(_setPrefs.value[setUid] ?? {}), ...patch } }
    localStorage.setItem('cc.viewerSetPrefs', JSON.stringify(_setPrefs.value))
  }
  const getColourBy = (setUid: string): string => _setPrefs.value[setUid]?.colourBy ?? ''
  const getColourByTrack = (setUid: string): boolean => _setPrefs.value[setUid]?.colourByTrack ?? false
  /** `track`: the column is a track clustering — always written with the column, so it never goes stale */
  const setColourBy = (setUid: string, column: string, track = false) =>
    _patchSet(setUid, { colourBy: column, colourByTrack: !!column && track })
  const getShow3D = (setUid: string): boolean => _setPrefs.value[setUid]?.show3D ?? false
  const setShow3D = (setUid: string, v: boolean) => _patchSet(setUid, { show3D: v })
  const getShowGatedTracks = (setUid: string): boolean => _setPrefs.value[setUid]?.showGatedTracks ?? false
  const setShowGatedTracks = (setUid: string, v: boolean) => _patchSet(setUid, { showGatedTracks: v })
  // on by default: with tracks drawn, a gated cell the tracker never followed is dimmed, not hidden
  const getDimUntracked = (setUid: string): boolean => _setPrefs.value[setUid]?.dimUntracked ?? true
  const setDimUntracked = (setUid: string, v: boolean) => _patchSet(setUid, { dimUntracked: v })
  // off by default: hiding drops the gated cells the tracker missed, so it is the user's ask
  const getHideUntracked = (setUid: string): boolean => _setPrefs.value[setUid]?.hideUntracked ?? false
  const setHideUntracked = (setUid: string, v: boolean) => _patchSet(setUid, { hideUntracked: v })
  const getPointSize = (setUid: string): number => _setPrefs.value[setUid]?.pointSize ?? 6   // old GUI default 6
  const setPointSize = (setUid: string, v: number) => _patchSet(setUid, { pointSize: v })
  const getPointBorder = (setUid: string): number => _setPrefs.value[setUid]?.pointBorder ?? 3   // 3 px reads best on a busy MIP; 0 disables the outline
  const setPointBorder = (setUid: string, v: number) => _patchSet(setUid, { pointBorder: v })
  // default: cycle palette by track id. A stored 'subpop' reads as 'cell' (*as cells*), which draws it
  // whenever no column is picked (`ribbonColourMode`)
  const getTrackColorMode = (setUid: string): TrackColorMode => {
    const m = _setPrefs.value[setUid]?.trackColorMode ?? 'track'
    return m === 'subpop' ? 'cell' : m
  }
  const setTrackColorMode = (setUid: string, mode: TrackColorMode) =>
    _patchSet(setUid, { trackColorMode: mode })
  const getTrackSourceColours = (setUid: string): Record<string, string> =>
    _setPrefs.value[setUid]?.trackSourceColour ?? {}
  function setTrackSourceColour(setUid: string, vn: string, hex: string) {
    const cur = _setPrefs.value[setUid]?.trackSourceColour ?? {}
    _patchSet(setUid, { trackSourceColour: { ...cur, [vn]: hex } })
  }
  const getPopVisible = (setUid: string, popType: string): boolean =>
    _setPrefs.value[setUid]?.popVis?.[popType] ?? false                                       // default hidden
  function setPopVisible(setUid: string, popType: string, v: boolean) {
    _patchSet(setUid, { popVis: { ...(_setPrefs.value[setUid]?.popVis ?? {}), [popType]: v } })
  }
  // user colour-by recolouring, per column: {value → hex}
  const getColourOverrides = (setUid: string, column: string): Record<string, string> =>
    _setPrefs.value[setUid]?.colourByOverrides?.[column] ?? {}
  function setColourOverride(setUid: string, column: string, value: string, hex: string) {
    const all = _setPrefs.value[setUid]?.colourByOverrides ?? {}
    _patchSet(setUid, { colourByOverrides: { ...all, [column]: { ...(all[column] ?? {}), [value]: hex } } })
  }
  function clearColourOverrides(setUid: string, column: string) {
    const all = { ...(_setPrefs.value[setUid]?.colourByOverrides ?? {}) }
    delete all[column]
    _patchSet(setUid, { colourByOverrides: all })
  }
  // timelapse-recording params (per set); defaults match the backend (fps 15, size = canvas)
  const getMovieConfig = (setUid: string): {
    fps: number; sizeX: number | null; sizeY: number | null; suffix: string | null; titleCard: TitleCardCfg
    resolution: MovieResolution
    compareVersions: string[]; compareSegmentations: string[]; labelContour: number
    zSlice: number | null
    renderQuality: RenderQuality
    compareLayout: CompareLayout; compareContrast: CompareContrast
    showTimestamp: boolean; showScaleBar: boolean
    tStart: number; tEnd: number | null
    figureEvery: number | null
    figureSplit: boolean
    figureGrid: boolean
    numberIfTaken: boolean
    matchViewer: boolean
    recordWhat: RecordWhat
    roiMax: number
    roiOutput: RoiOutput
    roiPad: number
  } => ({
    fps: _setPrefs.value[setUid]?.movie?.fps ?? 15,
    sizeX: _setPrefs.value[setUid]?.movie?.sizeX ?? null,
    sizeY: _setPrefs.value[setUid]?.movie?.sizeY ?? null,
    suffix: _setPrefs.value[setUid]?.movie?.suffix ?? null,
    // the canvas size, what every movie recorded at before the control existed
    resolution: _setPrefs.value[setUid]?.movie?.resolution ?? MOVIE_RESOLUTION_DEFAULT,
    titleCard: _setPrefs.value[setUid]?.movie?.titleCard ?? { ...TITLE_CARD_DEFAULT },
    // side-by-side version comparison (docs/todo/MOVIE_COMPARE_PLAN.md); [] = record the active version
    compareVersions: _setPrefs.value[setUid]?.movie?.compareVersions ?? [],
    // …and the masks; [] = draw whatever the viewer already shows
    compareSegmentations: _setPrefs.value[setUid]?.movie?.compareSegmentations ?? [],
    // 0 = filled masks, which is what every movie drew before the control existed
    labelContour: _setPrefs.value[setUid]?.movie?.labelContour ?? 0,
    // null = record whatever slice is showing (what every recording did before the setting existed).
    // The 3D half is the EXISTING per-set `show3D` pref — one stored value, so the viewer's 3D button
    // and the movie's z control cannot disagree.
    zSlice: _setPrefs.value[setUid]?.movie?.zSlice ?? null,
    renderQuality: _setPrefs.value[setUid]?.movie?.renderQuality ?? RENDER_QUALITY_DEFAULT,
    compareLayout: _setPrefs.value[setUid]?.movie?.compareLayout ?? COMPARE_LAYOUT_DEFAULT,
    compareContrast: _setPrefs.value[setUid]?.movie?.compareContrast ?? COMPARE_CONTRAST_DEFAULT,
    // default ON — what every movie was before the toggles existed
    showTimestamp: _setPrefs.value[setUid]?.movie?.showTimestamp ?? true,
    showScaleBar: _setPrefs.value[setUid]?.movie?.showScaleBar ?? true,
    // the whole timelapse — 0 to the last frame, `null` meaning "however long this image is"
    tStart: _setPrefs.value[setUid]?.movie?.tStart ?? 0,
    tEnd: _setPrefs.value[setUid]?.movie?.tEnd ?? null,
    // Save as figure takes every Nth frame of that range; null = auto (`figureFrames`, ~9 frames)
    figureEvery: _setPrefs.value[setUid]?.movie?.figureEvery ?? null,
    // …and whether it adds one grey row per channel under the merge (`splitRows`)
    figureSplit: _setPrefs.value[setUid]?.movie?.figureSplit ?? false,
    // …and whether it wraps a long series into a near-square matrix (`layout: 'grid'`)
    figureGrid: _setPrefs.value[setUid]?.movie?.figureGrid ?? false,
    // a movie / figure whose file name is taken: off = overwrite it (what recording always did),
    // on = add _001, _002, … (`_numbered_if_taken`, movie_helpers.jl)
    numberIfTaken: _setPrefs.value[setUid]?.movie?.numberIfTaken ?? false,
    // default ON — "record" means record what is on screen
    matchViewer: _setPrefs.value[setUid]?.movie?.matchViewer ?? true,
    // the view, as every recording was before ROIs could be recorded
    recordWhat: _setPrefs.value[setUid]?.movie?.recordWhat ?? RECORD_WHAT_DEFAULT,
    roiMax: _setPrefs.value[setUid]?.movie?.roiMax ?? ROI_MAX_DEFAULT,
    // `roiSheet` (a bool) came first: on meant movies + sheet
    roiOutput: _setPrefs.value[setUid]?.movie?.roiOutput
      ?? (_setPrefs.value[setUid]?.movie?.roiSheet ? 'both' : ROI_OUTPUT_DEFAULT),
    roiPad: _setPrefs.value[setUid]?.movie?.roiPad ?? ROI_PAD_FRAMES,
  })
  function setMovieConfig(setUid: string,
                          patch: { fps?: number; sizeX?: number | null; sizeY?: number | null;
                                   resolution?: MovieResolution
                                   suffix?: string | null; titleCard?: TitleCardCfg
                                   compareVersions?: string[]; compareSegmentations?: string[]
                                   labelContour?: number; zSlice?: number | null
                                   renderQuality?: RenderQuality
                                   compareLayout?: CompareLayout
                                   compareContrast?: CompareContrast
                                   showTimestamp?: boolean; showScaleBar?: boolean
                                   tStart?: number; tEnd?: number | null; figureEvery?: number | null; figureSplit?: boolean; figureGrid?: boolean
                                   numberIfTaken?: boolean
                                   matchViewer?: boolean
                                   recordWhat?: RecordWhat; roiMax?: number; roiSheet?: boolean; roiOutput?: RoiOutput; roiPad?: number }) {
    _patchSet(setUid, { movie: { ...(_setPrefs.value[setUid]?.movie ?? {}), ...patch } })
  }
  // 3D-crop z-range (per set) as 0–100 %; default full depth (0–100)
  const getCropZ = (setUid: string): { lo: number; hi: number } => ({
    lo: _setPrefs.value[setUid]?.cropZ?.lo ?? 0,
    hi: _setPrefs.value[setUid]?.cropZ?.hi ?? 100,
  })
  function setCropZ(setUid: string, patch: { lo?: number; hi?: number }) {
    _patchSet(setUid, { cropZ: { ...(_setPrefs.value[setUid]?.cropZ ?? {}), ...patch } })
  }
  const getCropT = (setUid: string): { lo: number; hi: number } => ({
    lo: _setPrefs.value[setUid]?.cropT?.lo ?? 0,
    hi: _setPrefs.value[setUid]?.cropT?.hi ?? 100,
  })
  function setCropT(setUid: string, patch: { lo?: number; hi?: number }) {
    _patchSet(setUid, { cropT: { ...(_setPrefs.value[setUid]?.cropT ?? {}), ...patch } })
  }
  // batch-movie authoring config (per set); the reactive bag the BatchMovies page drives via useViewState
  const getBatchMovieConfig = (setUid: string): BatchMovieCfg => _setPrefs.value[setUid]?.batchMovie ?? {}
  function setBatchMovieConfig(setUid: string, patch: Partial<BatchMovieCfg>) {
    _patchSet(setUid, { batchMovie: { ...(_setPrefs.value[setUid]?.batchMovie ?? {}), ...patch } })
  }
  // REPLACE the whole bag, for the two operations that are about the config as a WHOLE rather than one
  // of its fields: loading a movie's saved config into the page, and undoing that. A merge cannot do
  // either — it has no way to remove a key, so undoing a restore would leave behind every option the
  // restored config set and the previous one did not (docs/todo/MOVIE_MANAGEMENT_PLAN.md Phase 6).
  function replaceBatchMovieConfig(setUid: string, cfg: BatchMovieCfg) {
    _patchSet(setUid, { batchMovie: { ...cfg } })
  }

  // Every synced preference is written through here, never by `localStorage.setItem` in a watcher:
  // a value just applied from another window is not written back (`createEchoGuard`, the race that
  // made a dragged slider jump). Enforced by `utils/viewerBagChannel.test.ts`.
  const _echo = createEchoGuard()
  const persistPref = (name: string, raw: string) => {
    if (!_echo.isEcho(`cc.${name}`, raw)) localStorage.setItem(`cc.${name}`, raw)
  }
  watch(taskListAutoFollow,       v => persistPref('taskListAutoFollow',       String(v)))
  watch(tasksThisProjectOnly,     v => persistPref('tasksThisProjectOnly',     String(v)))
  watch(tasksShowHistory,         v => persistPref('tasksShowHistory',         String(v)))
  watch(recordHandChecks,         v => persistPref('recordHandChecks',         String(v)))
  watch(vaultOtherUsers,          v => persistPref('vaultOtherUsers',          String(v)))
  watch(vaultOtherProjects,       v => persistPref('vaultOtherProjects',       String(v)))
  watch(csvIncludeAttrs,          v => persistPref('csvIncludeAttrs',          String(v)))
  watch(plotPickerPreviews,       v => persistPref('plotPickerPreviews',       String(v)))
  watch(autoRefreshOnTask,        v => persistPref('autoRefreshOnTask',        String(v)))
  watch([pickZMode, pickZWindow], ([mode, w]) => profileStorage.setItem('cc.pickZScope',
    JSON.stringify({ mode, window: Math.max(0, Math.floor(Number(w) || 0)) })))
  watch(viewerAutoUpdate,         v => persistPref('viewerAutoUpdate',         String(v)))
  watch(preferDevChannel,         v => persistPref('preferDevChannel',         String(v)))
  watch(importPyramidAdvisor,     v => persistPref('importPyramidAdvisor',     String(v)))
  watch(animationSyncViewer,      v => persistPref('animationSyncViewer',      String(v)))
  watch(viewerAutoSaveLayerProps, v => persistPref('viewerAutoSaveLayerProps', String(v)))
  watch(viewerEditTool,           v => persistPref('viewerEditTool',           v))
  watch(viewerEditBrush,          v => persistPref('viewerEditBrush',          String(v)))
  watch(viewerEditKeepNeighbours, v => persistPref('viewerEditKeepNeighbours', String(v)))
  watch(viewerEditFill,           v => persistPref('viewerEditFill',           String(v)))
  watch(viewerSteps,              v => persistPref('viewerSteps',              String(v)))
  watch(viewerCompress,           v => persistPref('viewerCompress',           String(v)))
  watch(viewerFps,                v => persistPref('viewerFps',                String(v)))
  watch(viewerLoop,               v => persistPref('viewerLoop',               String(v)))
  watch(viewerCacheFrames,        v => persistPref('viewerCacheFrames',        String(v)))
  watch(viewerVolumeLevel,        v => persistPref('viewerVolumeLevel',        String(v)))
  watch(viewerVolumeProjection,   v => persistPref('viewerVolumeProjection',   v))
  watch(viewerAutoContrastPercent, v => persistPref('viewerAutoContrastPercent', String(v)))
  watch(viewerPlaneLevel,         v => persistPref('viewerPlaneLevel',         String(v)))
  watch(viewerBricksMode,         v => persistPref('viewerBricksMode',         v))
  watch(viewerBrickTier,          v => persistPref('viewerBrickTier',          v))
  watch(viewerCacheMB,            v => persistPref('viewerCacheMB',            String(v)))
  watch(viewerScaleBar,           v => persistPref('viewerScaleBar',           String(v)))
  watch(viewerTimestamp,          v => persistPref('viewerTimestamp',          String(v)))
  watch(viewerCursorReadout,      v => persistPref('viewerCursorReadout',      String(v)))
  watch(viewerGrid,               v => persistPref('viewerGrid',               String(v)))
  watch(viewerGridDensity,        v => persistPref('viewerGridDensity',        String(v)))
  watch(viewerLandscape,          v => persistPref('viewerLandscape',          String(v)))
  watch(viewerCompareLayout,      v => persistPref('viewerCompareLayout',      v))
  watch(viewerCompareDiff,        v => persistPref('viewerCompareDiff',        String(v)))
  watch(viewerLandscapeLabels,    v => persistPref('viewerLandscapeLabels',    String(v)))
  watch(viewerPointSize,          v => persistPref('viewerPointSize',          String(v)))
  watch(viewerPointBorder,        v => persistPref('viewerPointBorder',        String(v)))
  watch(viewerTailLength,         v => persistPref('viewerTailLength',         String(v)))
  watch(viewerTailWidth,          v => persistPref('viewerTailWidth',          String(v)))
  watch(viewerRoiSuffix,          v => persistPref('viewerRoiSuffix',          String(v)))
  watch(viewerRoiStatus,          v => persistPref('viewerRoiStatus',          String(v)))
  watch(viewerRoiSpotlight,       v => persistPref('viewerRoiSpotlight',       String(v)))
  watch(viewerRoiAutoNext,        v => persistPref('viewerRoiAutoNext',        String(v)))
  watch(viewerLabelOpacity,       v => persistPref('viewerLabelOpacity',       String(v)))
  watch(viewerLabelContour,       v => persistPref('viewerLabelContour',       String(v)))
  watch(viewerGraphColour,        v => persistPref('viewerGraphColour',        v))
  watch(viewerGraphWidth,         v => persistPref('viewerGraphWidth',         String(v)))
  watch(viewerEdgeColour,         v => persistPref('viewerEdgeColour',         v))
  watch(viewerEdgeWidth,          v => persistPref('viewerEdgeWidth',          String(v)))
  watch(viewerMaskColour,         v => persistPref('viewerMaskColour',         v))
  watch(viewerDistinctColours,    v => persistPref('viewerDistinctColours',    String(v)))
  watch(viewerPointZTol,          v => persistPref('viewerPointZTol',          String(v)))
  watch(viewerTrackZTol,          v => persistPref('viewerTrackZTol',          String(v)))
  watch(viewerScaleBarPx,         v => persistPref('viewerScaleBarPx',         String(v)))
  watch(viewerTimestampPx,        v => persistPref('viewerTimestampPx',        String(v)))
  watch(moviesPlaybackRate,       v => persistPref('moviesPlaybackRate',       String(v)))
  watch(moviesZoom,               v => persistPref('moviesZoom',               String(v)))
  watch(moviesAutoplay,           v => persistPref('moviesAutoplay',           String(v)))
  watch(moviesEndMode,            v => persistPref('moviesEndMode',            v))
  watch(moviesShowDetails,        v => persistPref('moviesShowDetails',        String(v)))
  watch(moviesChannelMode,        v => persistPref('moviesChannelMode',        String(v)))
  watch(sidebarCollapsed,         v => persistPref('sidebarCollapsed',         String(v)))
  watch(rightPanelCollapsed,      v => persistPref('rightPanelCollapsed',      String(v)))
  watch(viewerWindowSideCollapsed, v => persistPref('viewerWindowSideCollapsed', String(v)))
  watch(chainPaletteCollapsed,    v => persistPref('chainPaletteCollapsed',    String(v)))
  watch(plotsMaximised,           v => persistPref('plotsMaximised',           String(v)))
  watch(viewerSelectMode,         v => persistPref('viewerSelectMode',         String(v)))
  watch(labLogPanelOpen,          v => persistPref('labLogPanelOpen',          String(v)))
  watch(correctionCockpitOpen,      v => persistPref('correctionCockpitOpen',      String(v)))
  watch(kiwiOpen,                   v => persistPref('kiwiOpen',                   String(v)))
  // captureAttachToKiwi / captureSendToPaired persist via the per-profile bag (see PROFILE_KEYS
  // + `_autosave`); no localStorage watcher.
  watch(kiwiReasoning,              v => persistPref('kiwiReasoning',              String(v)))
  watch(kiwiModel,                  v => persistPref('kiwiModel',                  v))
  watch(correctionCockpitMode, v => {   // a profile saved before the cockpit's Labels mode went still says so
    if (v !== 'tracks' && v !== 'review') correctionCockpitMode.value = 'tracks'
    else persistPref('correctionCockpitMode', v)
  })
  watch(correctionCockpitValueName, v => persistPref('correctionCockpitValueName', v))
  watch(labLogAutoContext,        v => persistPref('labLogAutoContext',        String(v)))
  watch(hiddenMcpAccounts, v => profileStorage.setItem('cc.hiddenMcpAccounts', JSON.stringify(v)), { deep: true })
  watch(labLogShowNames,          v => persistPref('labLogShowNames',          String(v)))
  watch(showImageNames,        v => persistPref('showImageNames',        String(v)))
  watch(guidesShowClaude,         v => persistPref('guidesShowClaude',         String(v)))
  watch(kiwiHidden,               v => persistPref('kiwiHidden',               String(v)))
  watch(viewProfile,              v => persistPref('viewProfile',              v))
  watch(colourScheme, v => {
    const s = parseColourScheme(v)   // a hand-edited settings.toml can hydrate anything
    localStorage.setItem(COLOUR_SCHEME_KEY, s)
    applyColourScheme(s, document.documentElement)
  })
  watch(tipsOnLaunch,             v => persistPref('tipsOnLaunch',             String(v)))
  watch(gestureLines,             v => persistPref('gestureLines',             String(v)))
  watch(bulkToggleClearsFirst,    v => persistPref('bulkToggleClearsFirst',    String(v)))
  watch(gestureLines, v => {   // immediate: the class is on before first paint; Node tests have no DOM
    if (typeof document !== 'undefined') document.documentElement.classList.toggle('cc-hide-gestures', !v)
  }, { immediate: true })
  watch(tipsLastShown,            v => persistPref('tipsLastShown',            v))
  watch(tipsEverShown,            v => persistPref('tipsEverShown',            String(v)))
  watch(labLogPanelOpen, open => { if (open) {          // opening clears the badge (all facets)
    labLogUnseen.value = ''; labLogUnseenKind.value = ''; labLogUnseenLevel.value = ''
  } })

  // Cross-window sync for the per-image / per-set viewer state bags. The volume viewer runs in a
  // popup with its OWN Pinia store; localStorage `storage` events are the bridge. Decoder + full
  // rationale in utils/viewerBagChannel.ts (pure, tested); this file's job is to dispatch. See
  // docs/todo/VIEWER_CONTROLS_SPLIT_PLAN.md P2.
  if (typeof window !== 'undefined') {
    window.addEventListener('storage', e => {
      const ev = decodeViewerBagEvent(e.key, e.newValue)
      if (!ev) return
      switch (ev.kind) {
        case 'labelVis':     _labelVisStore.value     = ev.value as Record<string, Record<string, boolean>>; break
        case 'trackVis':     _trackVisStore.value     = ev.value as Record<string, Record<string, boolean>>; break
        case 'branchVis':    _branchVisStore.value    = ev.value as Record<string, Record<string, boolean>>; break
        case 'graphVis':     _graphVisStore.value     = ev.value as Record<string, Record<string, boolean>>; break
        case 'graphPopsOnly': _graphPopsOnlyStore.value = ev.value as Record<string, boolean>; break
        case 'edgeVis':      _edgeVisStore.value      = ev.value as Record<string, Record<string, boolean>>; break
        case 'setPrefs':     _setPrefs.value          = ev.value as Record<string, ViewerSetPrefs>; break
        case 'imageVersion': _imageVersionStore.value = ev.value as Record<string, string>; break
        case 'trackPopHidden': _trackPopHiddenStore.value = ev.value as Record<string, Record<string, string[]>>; break
        case 'popEyes':      _popEyesStores.points.value  = ev.value as Record<string, Record<string, Record<string, boolean>>>; break
        case 'ribbonEyes':   _popEyesStores.ribbons.value = ev.value as Record<string, Record<string, Record<string, boolean>>>; break
        case 'roiChecked':   _roiChecked.value        = ev.value as Record<string, string[]>; break
        case 'labelFilesHidden': _labelFilesHiddenStore.value = ev.value as Record<string, Record<string, string[]>>; break
      }
    })
    // Direct string keys — not JSON, so they don't go through the bag decoder. `storage` events
    // only fire in OTHER windows, so this is the path the popup viewer's mode toggle takes to
    // reach the main window's settings store. Without this the pop-manager
    // pointer stayed in its old state when the viewer flipped the mode.
    window.addEventListener('storage', e => {
      if ((e.key === 'cc.viewerSelectMode' || e.key === 'cc.viewerRoiSuffix' || e.key === 'cc.viewerRoiStatus')
          && e.newValue !== null) _echo.received(e.key, e.newValue)
      if (e.key === 'cc.viewerSelectMode') {
        viewerSelectMode.value = e.newValue === 'select' ? 'select' : 'off'
      }
      // the ROI list lives in the viewer window, Record → ROIs in this one: its set and filter (the ticks go through the bag decoder above)
      if (e.key === 'cc.viewerRoiSuffix') viewerRoiSuffix.value = e.newValue ?? ''
      if (e.key === 'cc.viewerRoiStatus') viewerRoiStatus.value = e.newValue ?? 'all'
    })
  }

  // ── Per-profile hydration + write-back (USER_PROFILE_PLAN Phase 4) ──────────────
  // The store still initialises from localStorage as before (that path is unchanged and remains
  // the fallback if the backend is unreachable). AFTER launch, `hydrateFromProfile` fetches the
  // active profile's `settings.toml`: keys present there OVERRIDE localStorage; keys absent are
  // BOOTSTRAPPED (the current value is written up as the profile's starting preference). Every
  // subsequent write to a per-profile ref is coalesced into a PATCH through the canonical
  // write-behind scheduler.
  //
  // Called from `main.ts`'s boot guard once the setup and profile-picker gates have resolved (see
  // the guard for which routes skip the picker), so we hydrate the CORRECT profile.
  //
  // Idempotent: calling twice is a no-op after the first.
  const profileHydrated = ref(false)

  const _profileRefs: Record<ProfileKey, Ref<ProfileSettingsValue>> = {
    taskListAutoFollow, tasksThisProjectOnly, tasksShowHistory, recordHandChecks,
    vaultOtherUsers, vaultOtherProjects,
    autoRefreshOnTask, viewerAutoUpdate, preferDevChannel, csvIncludeAttrs,
    importPyramidAdvisor, animationSyncViewer, viewerAutoSaveLayerProps, plotPickerPreviews, gestureLines, bulkToggleClearsFirst,
    viewerScaleBar, viewerTimestamp, viewerGrid, viewerGridDensity, viewerCursorReadout,
    viewerLandscape, viewerLandscapeLabels, viewerCompareLayout, viewerCompareDiff,
    viewerScaleBarPx, viewerTimestampPx,
    viewerPointSize, viewerPointBorder, viewerTailLength, viewerTailWidth,
    viewerLabelOpacity, viewerLabelContour, viewerMaskColour, viewerDistinctColours, viewerPointZTol, viewerTrackZTol, viewerGraphColour, viewerGraphWidth,
    viewerEdgeColour, viewerEdgeWidth,
    moviesPlaybackRate, moviesZoom, moviesAutoplay, moviesEndMode,
    moviesShowDetails, moviesChannelMode,
    sidebarCollapsed, rightPanelCollapsed, viewerWindowSideCollapsed, chainPaletteCollapsed,
    plotsMaximised,
    labLogPanelOpen, correctionCockpitOpen,
    correctionCockpitMode, correctionCockpitValueName,
    kiwiOpen, viewerSelectMode,
    captureAttachToKiwi, captureSendToPaired,
    kiwiReasoning, kiwiModel, purgeClaudeConversations, labLogAutoContext, labLogShowNames, showImageNames, kiwiHidden,
    guidesShowClaude,
    tipsOnLaunch, tipsLastShown, viewProfile, colourScheme,
  } as unknown as Record<ProfileKey, Ref<ProfileSettingsValue>>

  // Canonical write-behind scheduler (`utils/debouncedSave`). Coalesces a burst of toggles into
  // ONE PATCH round-trip and — critically — suppresses echoes during hydration via
  // `_autosave.duringRestore(...)`, so the watchers installed below can be registered up front
  // without racing the initial TOML overrides.
  const _dirtyKeys = new Set<string>()
  const _autosave = debouncedSave(async () => {
    if (_dirtyKeys.size === 0) return
    const snapshot: Record<string, ProfileSettingsValue> = {}
    for (const key of _dirtyKeys) {
      const refX = _profileRefs[key as ProfileKey]
      if (refX) snapshot[key] = refX.value as ProfileSettingsValue
    }
    _dirtyKeys.clear()
    await patchProfileSettings(snapshot)
  }, { wait: _PROFILE_PATCH_WAIT_MS, onCancel: () => _dirtyKeys.clear() })

  for (const key of PROFILE_KEYS) {
    const refX = _profileRefs[key]
    if (!refX) continue
    watch(refX, () => { _dirtyKeys.add(key); _autosave.schedule() })
  }

  // Cross-window sync for the scalar preferences. The popup viewer's sliders (tail length / width,
  // z tolerances, mask opacity / outline, point size…) write `cc.<name>` in ITS store; this window's
  // copy stayed at the value it loaded with, so a movie recorded from here drew the old tails.
  // Applied with the autosave suppressed — the writing window already PATCHed the profile.
  if (typeof window !== 'undefined') {
    window.addEventListener('storage', e => {
      const ev = decodeScalarPrefEvent(e.key, e.newValue, PROFILE_KEYS,
                                       n => _profileRefs[n as ProfileKey]?.value)
      if (!ev) return
      const refX = _profileRefs[ev.name as ProfileKey]
      if (!refX || refX.value === ev.value) return
      _echo.received(e.key!, e.newValue!)
      _autosave.duringRestore(() => { refX.value = ev.value as ProfileSettingsValue })
    })
  }

  // Best-effort flush on tab close — a toggle flipped within the debounce window would otherwise
  // be lost when the page unloads (400ms is longer than the typical click-then-close). Fires
  // ONCE per browser window; the popout has its own store instance and its own listener.
  if (typeof window !== 'undefined') {
    window.addEventListener('beforeunload', () => { void _autosave.flush() })
  }
  /** Write any pending profile-setting change now — for a caller about to act on the stored value
   *  server-side (Log out reads `purgeClaudeConversations` from settings.toml). */
  const flushProfileSettings = () => _autosave.flush()

  async function hydrateFromProfile() {
    if (profileHydrated.value) return
    let reloading = false
    // `profileHydrated` MUST land true whether the round-trip succeeded or not — the store is
    // still fully usable on the localStorage values, and any UI keyed off this flag (e.g. a
    // "loading your profile" hint) would otherwise hang forever if the backend hasn't been
    // restarted to pick up the /api/profile/settings routes (api/src/ is NOT Revise-tracked).
    try {
      const r = await fetchProfileSettings()
      // The bag changed the localStorage mirror under readers that already read it — someone else
      // used this browser last (their mirror is replaced), or this origin is fresh / behind the bag.
      // The page reloads, so every ref and component starts from this profile's values — or the
      // defaults, never the previous person's (utils/profileStorage.ts). Skipped when the fetch
      // failed: the fallback's 'default' name is not a real answer to "who is this".
      if (r.ok && await adoptLiveProfileBag(r.profile, r.settings, PROFILE_KEYS.map(k => `cc.${k}`))) {
        useAppControlStore().markProfileJustPicked(r.profile)
        // Stays un-hydrated: the mirror was just cleared, so these refs are defaults, not this
        // profile's values — nothing keyed off the flag (App.vue's launch tip) may act on them.
        reloading = true
        window.location.reload()
        return
      }
      // Bootstrap payload: keys missing from TOML take the current (localStorage-derived) value.
      const bootstrap: Record<string, ProfileSettingsValue> = {}
      for (const key of PROFILE_KEYS) {
        const refX = _profileRefs[key]
        if (!refX) continue
        if (!(key in r.settings)) bootstrap[key] = refX.value as ProfileSettingsValue
      }
      // Apply the TOML overrides with the autosave suppressed — the watchers installed above
      // must not echo these initial writes back as PATCHes. The helper's `duringRestore` holds
      // the suppression through the debounce window PLUS a settle margin, exactly to survive
      // the asynchronous watcher fire (same trap `stores/animation` was written to avoid).
      _autosave.duringRestore(() => {
        for (const key of PROFILE_KEYS) {
          const refX = _profileRefs[key]
          if (!refX || !(key in r.settings)) continue
          const v = r.settings[key]
          if (v !== undefined && v !== null) refX.value = v as ProfileSettingsValue
        }
      })
      // Bootstrap: direct PATCH, not through the scheduler — schedule() inside the duringRestore
      // suppression window is a no-op. Fire-and-forget; a network failure is recoverable on the
      // next real setting change (the ref value stays put, next PATCH re-includes it).
      if (Object.keys(bootstrap).length) void patchProfileSettings(bootstrap)
    } finally {
      if (!reloading) profileHydrated.value = true
    }
  }

  return { viewProfile, colourScheme, taskListAutoFollow, tasksThisProjectOnly, tasksShowHistory, recordHandChecks, vaultOtherUsers, vaultOtherProjects, csvIncludeAttrs, plotPickerPreviews, gestureLines, bulkToggleClearsFirst, autoRefreshOnTask, pickZMode, pickZWindow, viewerAutoUpdate, preferDevChannel, importPyramidAdvisor, animationSyncViewer, viewerAutoSaveLayerProps, viewerSteps, viewerCompress, viewerFps, viewerLoop, viewerCacheFrames, viewerVolumeLevel, viewerVolumeProjection, viewerAutoContrastPercent, viewerPlaneLevel, viewerBricksMode, viewerBrickTier, viewerCacheMB, viewerScaleBar, viewerTimestamp, viewerGrid, viewerGridDensity, viewerCursorReadout, viewerCompareLayout, viewerCompareDiff, viewerEditTool, viewerEditBrush, viewerEditKeepNeighbours, viewerEditFill, viewerLens, viewerLensRadiusUm, viewerLandscape, viewerLandscapeLabels, viewerScaleBarPx, viewerTimestampPx, viewerPointSize, viewerPointBorder, viewerTailLength, viewerTailWidth, viewerRoiSuffix, viewerRoiStatus, viewerRoiSpotlight, viewerRoiAutoNext, getRoiChecked, setRoiChecked, viewerLabelOpacity, viewerLabelContour, viewerMaskColour, viewerDistinctColours, viewerPointZTol, viewerTrackZTol, viewerGraphColour, viewerGraphWidth, viewerEdgeColour, viewerEdgeWidth, moviesPlaybackRate, moviesZoom, moviesAutoplay, moviesEndMode, moviesShowDetails, moviesChannelMode, sidebarCollapsed, rightPanelCollapsed, viewerWindowSideCollapsed, chainPaletteCollapsed, plotsMaximised, viewerSelectMode, labLogPanelOpen, correctionCockpitOpen, correctionCockpitMode, correctionCockpitValueName, kiwiOpen, kiwiReasoning, kiwiModel, purgeClaudeConversations, captureAttachToKiwi, captureSendToPaired, hiddenMcpAccounts, labLogAutoContext, labLogShowNames, showImageNames, guidesShowClaude, kiwiHidden, labLogUnseen, labLogUnseenKind, labLogUnseenLevel, tipsOnLaunch, tipsLastShown, tipsEverShown, profileHydrated, hydrateFromProfile, flushProfileSettings, getLabelVisibility, setLabelVisibility, getLabelFilesHidden, setLabelFilesHidden, getTrackVisibility, setTrackVisibility, getTrackPopHidden, setTrackPopHidden, getRunEyesOff, setRunEyesOff, getPopEyes, getImagePopEyes, setPopEyes, getBranchVisibility, setBranchVisibility, getGraphVisibility, setGraphVisibility, getGraphPopsOnly, setGraphPopsOnly, getEdgeVisibility, setEdgeVisibility, getImageVersion, setImageVersion, getColourBy, getColourByTrack, setColourBy, getShow3D, setShow3D, getShowGatedTracks, setShowGatedTracks, getDimUntracked, setDimUntracked, getHideUntracked, setHideUntracked, getPointSize, setPointSize, getPointBorder, setPointBorder, getPopVisible, setPopVisible, getTrackColorMode, setTrackColorMode, getTrackSourceColours, setTrackSourceColour, getColourOverrides, setColourOverride, clearColourOverrides, getMovieConfig, setMovieConfig, getCropZ, setCropZ, getCropT, setCropT, getBatchMovieConfig, setBatchMovieConfig, replaceBatchMovieConfig }
})

// Replace the live instance on hot-reload — see the note in `stores/customModules.ts`.
if (import.meta.hot) import.meta.hot.accept(acceptHMRUpdate(useSettingsStore, import.meta.hot))
