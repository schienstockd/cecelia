<!--
  The track scheme — every track as a LANE over frames (docs/todo/TRACK_SCHEME_PLAN.md, Phase 1).

  **What it is for.** "Should these two tracks be joined, split, or dropped" is a question about TIME,
  and the surface that shipped in #590 asked it on a pair of spatial axes. The verdict on that,
  verbatim: "I selected two tracks that look almost identical. join and split are both greyed out. am
  I supposed to remove them? no clue what's happening. are they both from the same timepoints?" Here
  time is the x axis, so that last question is answered by looking.

  **A lane is one rect per contiguous run** (Decision 3). A gap is therefore the ABSENCE of a rect,
  not a marker drawn over one — which is what makes the picture load-bearing rather than decorative:
  two tracks that can be joined read as two bars that do not overlap in x, and two that cannot read as
  two bars side by side over the same frames. The overlap that will block a join in P2 is drawn in red
  the moment both tracks are selected.

  **One workspace, no modes** (Decision 2). "Work the ranked candidates" and "browse and spot it
  yourself" are this same screen with a different FILTER — there is no mode switch, and no branch in
  here that asks which one is on. That is the direct answer to "can't we let the user decide. I like
  the idea of working through the candidates. but some other might prefer to just look at the tracks
  and immediately see, aah, that's wrong."

  **An overview.** Tracks are corrected in the viewer's Edit mode (docs/UI.md → *Edit*), which *Correct* opens.
  Here a flag can be called fine and the scan's limits set.

  **Why hand-rolled SVG rather than Observable Plot.** docs/PLOTS.md already draws this line — the
  gating scatter is a 2D canvas rather than a Plot because "gate drawing is the only interaction". The
  same applies: every pixel has to map back to a (track, frame) the user points at, and that mapping lives in
  `plots/trackScheme.ts` where it is unit-tested. Rendering through Plot would mean a second coordinate system
  that hit-testing would have to agree with. SVG also gives the board's vector export for free.
-->
<script setup lang="ts">
import { ref, computed, toRef, watch, onMounted, onBeforeUnmount, nextTick, useTemplateRef } from 'vue'
import ChipSelect, { type ChipOption } from '../ChipSelect.vue'
import CollapsibleSection from '../CollapsibleSection.vue'
import PlotSpinner from './PlotSpinner.vue'
import TrackFlagList from './TrackFlagList.vue'
import InlineNote from '../InlineNote.vue'
import { useDataRefresh } from '../../composables/useDataRefresh'
import { useFieldDraft } from '../../composables/useFieldDraft'
import { useViewerStore } from '../../stores/viewer'
import { getJson, tryApi } from '../../utils/api'
import { debouncedLatest } from '../../utils/debouncedLatest'
import { useTrackValueNames } from '../../composables/useTrackValueNames'
import { usePlotResize } from '../../composables/usePlotResize'
import { rowsToCsv, downloadBlob, downloadDataUrl, elementToImageURL, imageUrlWithCaption, svgTextWithCaption, svgOf, svgDoc, svgEsc } from '../../plots/export'
import { stalePopsCaption } from '../../utils/statUnitState'
import { resolveTrackValueName } from '../../plots/trackDiagnostics'
import { cohortParams, type CompareMode } from '../../plots/trackGroups'
import type { PopTypeOption } from '../../plots/popTypes'
import { usePopFamily } from '../../composables/usePopFamily'
import PopFamilySelect from './PopFamilySelect.vue'
import type { SeriesTarget, StalePops } from '../../plots/types'
import type { CanvasTrackSelection } from '../../lib/trackSelection'
import {
  issueKey, KIND_LABEL, thresholdQuery, thresholdsChanged, THRESHOLD_FIELDS,
  type TrackIssue, type TrackThresholds,
} from '../../lib/trackCorrection'
import { answerTrackFlag } from '../../lib/trackFlagAnswer'
import { useWaitingEdits } from '../../composables/useWaitingEdits'
import { useCorrectionCockpitStore, trackSetKey } from '../../stores/correctionCockpit'
import { useSettingsStore } from '../../stores/settings'
import { trackKeysOf, type TrackPathMap, type TrackKeySource } from '../../plots/trackPaths'
import { escapeClearsSelection } from '../../utils/typingTarget'
import { openViewerWindow } from '../../utils/viewerWindow'

/** One entry of the grouped paths response — the timeline uses its own image's group. */
interface PathsGroup {
  key: string; label: string; imageUids?: string[]; valueName?: string
  tracked?: boolean; total?: number; shown?: number; timeStep?: number | null
  paths?: TrackPathMap; sources?: TrackKeySource[]
}
import { plotTheme } from '../../plots/overlays'
import { usePlotDark } from '../../composables/usePlotDark'
import { tokenColour } from '../../utils/colour'
import { TRACK_TONE, NEUTRAL, PAPER_INK_DIM, PAPER_BORDER, WHITE } from '../../plots/fixedColours'
import {
  buildLanes, frameDomain, orderLanes, filterLanes, laneWindow, windowNote,
  issueMarkers, laneSeverity, candidateTracks, trackOverlaps,
  joinPairs, orderLanesByPair, joinLinks, selectedLanes, storedSelection, oneLanePerTrack, selectedSegmentation,
  frameToX, laneY, runRects, hitTest, frameTicks, laneSummary, schemeCsvRows,
  buildDetectionsLane, detectionRects, detectionHit,
  ORDER_LABEL, DEFAULT_LANE_H, DEFAULT_BAR_H,
  type LaneOrder, type SchemeGeom, type DetectionsLane, type DetectionFrame,
} from '../../plots/trackScheme'

const props = defineProps<{
  projectUid: string; imageUids: string[]; setUid: string | null
  // LEGACY WIRING kept only so canvas hosts that still pass these props do not throw.
  // Selection is authoritative in `useCorrectionCockpitStore.state(trackSetKey).selectedTracks`,
  // not in a prop — see the note by `selected` / `setSelected` in the setup below. Both fields
  // are ignored here; GatingPlots' `trackLink` continues to write its own canvas view-state
  // fossil, harmless. Remove once the canvas wiring drops.
  trackSel?: CanvasTrackSelection
  setTrackSel?: (v: CanvasTrackSelection) => void
  // THE CANVAS'S POPULATION MANAGER drives which tracks this shows — the same `series` vocabulary the
  // Analysis board hands its cohort plots. A track POPULATION is what a user picks; the segmentation
  // is the storage detail underneath it, and a private picker for it was a second control for a job
  // this canvas already has a canonical one for.
  series?: SeriesTarget[]
  popTypes?: PopTypeOption[]
  compareMode?: CompareMode
  poolGroups?: boolean
  state: {
    imageUid?: string; valueName?: string; order?: string
    candidatesOnly?: boolean; gapsOnly?: boolean; offset?: number; sel?: string[]
    popType?: string
    thr?: TrackThresholds
    // show the untracked-detections strip at the top of the panel (on by default)
    showUntracked?: boolean
  }
}>()

const imageUid = computed(() => (props.state.imageUid && props.imageUids.includes(props.state.imageUid))
  ? props.state.imageUid : (props.imageUids[0] ?? ''))
// a TRACKED segmentation, never 'default' or merely the active one. The worklist shipped with
// `valueName ?? 'default'` hardcoded and reported "nothing to review" on an image with 31 candidates,
// because `default` was untracked and the tracks lived under `memTom` — see resolveTrackValueName.
// Which segmentations this image has — the shared loader (latest-wins on an image switch); this view
// awaits `reloadValueNames()` before its own load, so the composable's own watch is off.
const { valueNames, trackedNames, activeName, reload: reloadValueNames } = useTrackValueNames(
  toRef(props, 'projectUid'), imageUid, computed(() => valueName.value), { auto: false })
// `wanted` is the RESOLVED name (empty until the lists load): a saved name the image has untracked
// would make the server echo it instead of naming the image's active tracked segmentation
const valueName = computed({
  get: () => resolveTrackValueName(props.state.valueName, trackedNames.value, valueNames.value,
                                   activeName.value),
  set: v => (props.state.valueName = v),
})

// The population FAMILY, through the same helper the rail and its two sibling views use. WRITABLE, and
// that is the fix: it was a read-only computed, so this panel was pinned to whichever family the
// registry listed first (`live`) while the canvas offers `track` populations — `filterSeriesToPopType`
// then correctly dropped every population the user had ticked, and the timeline silently showed the
// whole segmentation. A picker the user cannot move is not a resolution, it is a hardcoded default.
const { options: familyOptions, popType } =
  usePopFamily(() => props.popTypes, () => props.state.popType, v => (props.state.popType = v))

const order = computed<LaneOrder>(() => (props.state.order as LaneOrder) ?? 'pair')
const candidatesOnly = computed(() => !!props.state.candidatesOnly)
const gapsOnly = computed(() => !!props.state.gapsOnly)
// TRACK-LANE SELECTION LIVES IN THE COCKPIT STORE, keyed by `trackSetKey(project, image, valueName)`. Both this
// timeline and the cockpit floating panel read AND write this one place, so `Cockpit.Read → lanes light up` and
// `lane click → cockpit summary updates` compose without a mirror-watcher.
//
// The `trackSel` / `setTrackSel` props are kept for backward compat with GatingPlots' wiring but
// no longer consulted by TSV — see the comment on the props' declaration. `state.sel` (the local
// per-panel fallback for unshared hosts) is likewise inert; the shared store is authoritative.
// Was: TSV owned `selected` off the canvas view-state and published to the cockpit via a watcher;
// a cockpit-authored Read would set the store, TSV would then re-mount and its `immediate: true`
// publisher would clobber the store with `[]` — "Read is a no-op in the cockpit". .
const cockpit = useCorrectionCockpitStore()
const setKey = computed(() => trackSetKey(props.projectUid, imageUid.value, valueName.value))
const sources = ref<TrackKeySource[]>([])
const pooled = computed(() => sources.value.length > 1)
/** The segmentations whose tracks are on the lanes. */
const shownNames = computed(() => pooled.value ? [...new Set(sources.value.map(s => s.valueName))]
  : valueName.value ? [valueName.value] : [])
const storeKey = (vn: string) => trackSetKey(props.projectUid, imageUid.value, vn)
const selected = computed(() => {
  const ids = (vn: string) => cockpit.state(storeKey(vn)).selectedTracks
  return new Set(pooled.value ? selectedLanes(Object.keys(paths.value), sources.value, imageUid.value, ids)
                              : ids(valueName.value))
})
const selectedOnce = computed(() => oneLanePerTrack(selected.value, sources.value))
function setSelected(keys: string[]) {
  const byVn = pooled.value ? storedSelection(keys, sources.value) : { [valueName.value]: keys }
  for (const [vn, ids] of Object.entries(byVn)) cockpit.setSelectedTracks(storeKey(vn), ids)
  // Clearing the LANE selection releases the viewer highlight too. A user's mental model here is
  // "these lanes ↔ what the viewer is showing" — leaving the highlight alone after Clear made the
  // viewer keep narrowing to tracks that were no longer selected, and the ribbons never came back.
  // The footer × still exists for the rare "keep highlight, clear lanes" case (users who want it
  // will pick a different lane first; Show then replaces the highlight).
  if (!keys.length && viewerStore.trackHighlight) viewerStore.setTrackHighlight(null)
}

const paths = ref<TrackPathMap>({})
const meta = ref<{ tracked: boolean; total: number; shown: number; timeStep?: number | null } | null>(null)
const issues = ref<TrackIssue[]>([])
// flags called fine (`corrections/fine_{vn}.jsonl`): off the list, shown under Flagging to take back
const fineFlags = ref<TrackIssue[]>([])
const selectedFlags = computed(() => issues.value.filter(i => i.trackIds.some(id => selected.value.has(String(id)))))
const answering = ref(false)
const answerError = ref('')
async function answerFlag(flag: TrackIssue, fine: boolean) {
  const key = setKey.value
  answering.value = true
  const r = await tryApi(answerTrackFlag({ projectUid: props.projectUid, imageUid: imageUid.value, valueName: valueName.value }, flag, fine))
  answering.value = false
  answerError.value = r.ok ? '' : r.error
  if (!r.ok || key !== setKey.value) return
  const [from, to] = fine ? [issues, fineFlags] : [fineFlags, issues]
  const moved = from.value.filter(i => i.key === flag.key)
  from.value = from.value.filter(i => i.key !== flag.key)
  to.value = [...to.value, ...moved]
  if (loading.value) load()     // a scan begun before the answer has the list as it was
}
// The untracked-detections strip (P3). Empty lane while loading — the render draws nothing then, so
// the strip only appears when there is something in it. Kept as its own ref because the wire is a
// separate route (`/api/tracking/detections`) and a failure there must not blank the tracks below.
const detFrames = ref<DetectionFrame[]>([])
const detLane = computed<DetectionsLane>(() => buildDetectionsLane(detFrames.value))
const showUntracked = computed(() => props.state.showUntracked !== false)
const untrackedVisible = computed(() => showUntracked.value && detLane.value.frames.length > 0)
const loading = ref(false)
const error = ref('')

// ── the lane set, in four steps: build → filter → order → window ───────────────
// Each step is a pure function from `plots/trackScheme.ts`; none of this arithmetic lives here.
const allLanes = computed(() => buildLanes(paths.value))
const severity = computed(() => laneSeverity(issues.value))
const candidates = computed(() => candidateTracks(issues.value))

const pairs = computed(() => joinPairs(issues.value, issueKey))
const kept = computed(() => filterLanes(allLanes.value, {
  tracks: candidatesOnly.value ? candidates.value : null,
  gapsOnly: gapsOnly.value,
}))
// 'Join candidates' is a GROUPING, not a comparator: it puts the two halves of each proposed join on
// neighbouring rows so the one comparison this panel exists for — clean hole, or overlapping bars? —
// is two rows apart instead of a scroll apart.
const filtered = computed(() => order.value === 'pair'
  ? orderLanesByPair(kept.value, pairs.value)
  : orderLanes(kept.value, order.value, severity.value))

// How many lanes FIT, rather than a fixed number — Open question 2 in the plan is "how many stay
// legible", and the honest answer is "as many as the panel is tall". A panel dragged taller shows
// more; nothing here caps it at a guess.
const perPage = ref(20)
const win = computed(() => laneWindow(filtered.value, props.state.offset ?? 0, perPage.value))
const note = computed(() => windowNote(win.value, order.value))
const markers = computed(() => issueMarkers(issues.value, win.value.lanes, issueKey))
const links = computed(() => joinLinks(win.value.lanes, pairs.value))

// The pairwise overlaps inside the selection — Decision 4 made visible. Named pairs, not a boolean:
// "these two of your four share frames" is useful and "your selection overlaps" is not.
// Over every lane, not the page: the selection isn't limited to it. The bands skip lanes off the page.
const overlaps = computed(() => trackOverlaps(allLanes.value, selected.value, sources.value))
const selSummary = computed(() => {
  const n = selectedOnce.value.size
  if (!n) return ''
  if (n === 1) return `Track ${[...selectedOnce.value][0]} selected`
  if (!overlaps.value.length) return `${n} tracks selected — no shared frames`
  const o = overlaps.value[0]
  const span = o.spans[0].t0 === o.spans[0].t1 ? `frame ${o.spans[0].t0}`
    : `frames ${o.spans[0].t0}–${o.spans[0].t1}`
  return `${n} tracks selected — ${o.a} and ${o.b} both exist at ${span}`
})

// The two counts in the header measure DIFFERENT things and a user will assume they are the same, so
// hovering says which is which. `summary` stays terse (docs/UI.md → UI copy); this is the long half,
// the same split `QC_TEXT` uses.
const summaryTip = computed(() => {
  const flagged = issues.value.length
  const gappy = allLanes.value.filter(l => l.nGaps > 0).length
  if (!flagged && !gappy) return ''
  return `Flagged = tracks an automatic scan thinks need a fix (${flagged}). `
       + `With gaps = tracks missing a detection in some frame (${gappy}) — most are not flagged.`
})

const orderOptions: ChipOption[] = (Object.keys(ORDER_LABEL) as LaneOrder[])
  .map(k => ({ value: k, label: ORDER_LABEL[k] }))

const summary = computed(() => {
  const m = meta.value
  if (!m?.tracked) return ''
  const parts = [`${m.total} tracks`]
  if (issues.value.length) parts.push(`${issues.value.length} flagged`)
  // COUNT OF TRACKS, not of holes, and shown beside the flagged count on purpose: the two are
  // different things and a user will assume they are the same, which is what `summaryTip` spells out. A
  // FLAGGED gap is two track ids the scan thinks are one cell; a gap in a LANE is a frame inside one
  // track where the cell was never detected. On the reference image (zolIMa/fXgbTl, memTom) that is 23 candidates against 306 of 396
  // tracks — so the majority of what a user might want to fix is invisible to the detector.
  const gappy = allLanes.value.filter(l => l.nGaps > 0).length
  if (gappy) parts.push(`${gappy} with gaps`)
  if (detLane.value.nDetections) parts.push(`${detLane.value.nDetections} untracked`)
  return parts.join(' · ')
})

// ── data ──────────────────────────────────────────────────────────────────────
// the shown population, when it was picked before its clustering was re-run (the panel's note, the export caption)
const stalePops = ref<StalePops>()

/**
 * Occupancy and candidates, in parallel.
 *
 * The scheme needs only the `t` arrays, and `GET /api/tracking/paths` already sends exactly the run
 * structure (Decision 9) — so there is no new route for Phase 1. The limit is raised well past the
 * plot default because a scheme is a LIST: 374 tracks is the reference image, and a windowed list of
 * 500 is not the hairball a 500-track XY plot would be. `total` still reports the truth if the cap bites.
 *
 * A candidates failure is NOT fatal. The scheme's own job — showing when each track existed — needs
 * no detector at all, and refusing to draw because the ranking is unavailable would make a
 * degraded-but-useful surface into a blank one.
 *
 * LAST REQUEST WINS (`debouncedLatest`, as in TrackPathsView): a newer image, segmentation or population
 * aborts the older load's requests (`signal`) and nothing it read lands after it (`isCurrent()` after
 * every await) — three requests in a row would otherwise let an old reply overwrite the lanes.
 */
const runLoad = debouncedLatest<void>(async (_a, isCurrent, signal) => {
  if (!props.projectUid || !imageUid.value) { paths.value = {}; sources.value = []; meta.value = null; stalePops.value = undefined; return }
  error.value = ''
  // the same request shape as the other two track views (`cohortParams`), so the population manager's
  // selection means the same thing on every panel of this canvas
  const cp = cohortParams({ imageUids: [imageUid.value], compareMode: props.compareMode ?? 'image',
                            poolGroups: props.poolGroups, series: props.series,
                            popType: popType.value })
  cp.set('projectUid', props.projectUid)
  if (valueName.value) cp.set('valueName', valueName.value)
  const q = cp.toString()
  try {
    // `occupancy=1` → timepoints only, ~a third the bytes, because this panel reads nothing but `t`.
    // The explicit high `limit` is sent as well so an API server that predates the flag still returns
    // every track (heavier, but complete) instead of falling back to its 500 default.
    //
    // WHY NO SENSIBLE CAP: a path plot caps because 5000 polylines are a hairball; a lane list caps
    // into a LIE. "Pick track 2001" has no answer if track 2001 was never sent, and the panel cannot
    // even tell you it exists.
    const d = await getJson<{ groups?: PathsGroup[]; stalePops?: StalePops }>(`/api/tracking/paths?${q}&occupancy=1&limit=20000`, { signal })
    if (!isCurrent()) return
    // THE RESPONSE IS GROUPED (one entry per images × population — see docs/TRACKING.md). The
    // timeline edits ONE image's tracks, so it takes the group that matches its own image and falls
    // back to the first: a track id is only unique within a segmentation, and merging groups here
    // would put two different cells on one lane. Reading the old flat `paths` would report "no
    // tracks" on an image full of them — the same bug the worklist had to be fixed for.
    const gs = d.groups ?? []
    stalePops.value = d.stalePops
    const g = gs.find(x => (x.imageUids ?? []).includes(imageUid.value)) ?? gs[0]
    paths.value = (g?.paths ?? {}) as TrackPathMap
    sources.value = g?.sources ?? []
    meta.value = { tracked: !!g?.tracked, total: g?.total ?? 0, shown: g?.shown ?? 0,
                   timeStep: g?.timeStep }
    // the server resolves which segmentation a group actually came from; follow it rather than
    // keeping a picker that names one the data did not come from
    if (g?.valueName && g.valueName !== valueName.value) props.state.valueName = g.valueName
  } catch (e) {
    if (!isCurrent()) return
    error.value = e instanceof Error ? e.message : String(e)
    paths.value = {}; sources.value = []; meta.value = null; stalePops.value = undefined
  }
  try {
    // THE SAME SCOPE AS THE LANES. The detector has no cohort shape — it reports track ids and an op
    // built from one — so it still takes ONE resolved image (`imageUid`), but it takes the POPULATION
    // too: with the lanes narrowed to a population and the ranking left on the whole segmentation, a
    // candidate could name a track that is not on screen, and the two counts this panel prints beside
    // each other would be tallied over two different track sets.
    const iq = new URLSearchParams(cp)
    iq.set('imageUid', imageUid.value)
    const d = await getJson<{ issues?: TrackIssue[]; fine?: TrackIssue[]; thresholds?: TrackThresholds }>(
      `/api/tracking/issues?${iq}${thresholdQuery(thr.value, serverThresholds.value)}`, { signal })
    if (!isCurrent()) return
    issues.value = d?.issues ?? []
    fineFlags.value = d?.fine ?? []
    // what the server ACTUALLY used — the panel seeds its knobs from this rather than from a copy of
    // the defaults, so the two can never drift apart
    if (d?.thresholds) serverThresholds.value = d.thresholds
  } catch { if (!isCurrent()) return; issues.value = []; fineFlags.value = [] }
  // ── untracked lane (P3) ──
  // Separate try: a detections failure MUST NOT blank the tracks below it (same discipline as the
  // issues fetch — a degraded panel is more useful than a hidden one). Same `pops` scoping as
  // issues, so the strip matches the lanes it sits above.
  try {
    const dq = new URLSearchParams(cp)
    dq.set('imageUid', imageUid.value)
    const dd = await getJson<{ frames?: DetectionFrame[] }>(`/api/tracking/detections?${dq}`, { signal })
    if (!isCurrent()) return
    detFrames.value = dd?.frames ?? []
  } catch { if (!isCurrent()) return; detFrames.value = [] }
  await nextTick(); plotBox.redraw()
}, {
  wait: 60,
  onState: st => (loading.value = st !== 'idle'),
  onError: e => (error.value = e instanceof Error ? e.message : String(e)),
})
// closing the panel stops its request — and a load reached after that (the mount's
// await on the track list resumes once that read is cancelled) schedules nothing
let closed = false
function load() { if (!closed) runLoad.schedule() }
onBeforeUnmount(() => { closed = true; runLoad.cancel() })

onMounted(async () => { await reloadValueNames(); await load() })
// tracking, correction and re-measuring all change what this draws — the ONE refresh chokepoint
useDataRefresh(() => (imageUid.value ? [imageUid.value] : []), () => { void reloadValueNames(); load() })
watch([() => props.projectUid, imageUid], async () => { await reloadValueNames(); await load() })
watch(valueName, load)
// the canvas's population manager IS the picker for this panel — a change there is a different
// request, not just a redraw
watch(() => [props.series, props.compareMode, props.poolGroups, popType.value], load, { deep: true })
// a narrower lane set can leave the window past the end; `laneWindow` clamps, and this writes the
// clamped value back so the pager and the note agree with what is drawn
watch(filtered, () => { if (win.value.offset !== (props.state.offset ?? 0)) props.state.offset = win.value.offset })

// ── the detector's thresholds ────────────────────────────────────────────────
//
// "Tracks that the user might want to correct and are not detected are real, and we have to expose
// the knob of that detector." The DEFAULTS are never copied into TypeScript — the server reports what
// it used and the panel seeds from that, so the measured numbers stay on the Julia constants where
// they belong. Only what the user moved is sent.
// read for the highlight-summary readout in the footer
const viewerStore = useViewerStore()
const serverThresholds = ref<TrackThresholds>({})
const thr = computed<TrackThresholds>({
  get: () => props.state.thr ?? {}, set: v => (props.state.thr = v),
})
const knobs = computed<TrackThresholds>(() => ({ ...serverThresholds.value, ...thr.value }))
const knobsChanged = computed(() => thresholdsChanged(thr.value, serverThresholds.value))
function setKnob(key: keyof TrackThresholds, raw: string) {
  const v = Number(raw)
  if (Number.isFinite(v)) thr.value = { ...thr.value, [key]: v }
}
function resetKnobs() { thr.value = {}; load() }
// One draft per knob: a `:value` + `@change` number field is uncontrolled while focused, and Vue
// force-patches `value` on every patch, so a re-render mid-typing discards the digits just typed
// (utils/continuousControls.test.ts pins this).
const knobDrafts = Object.fromEntries(
  THRESHOLD_FIELDS.map(f => [f.key, useFieldDraft(() => knobs.value[f.key])]),
) as Record<string, ReturnType<typeof useFieldDraft<number | undefined>>>

// ── from viewer ───────────────────────────────────────────────────────────────
//
// The READOUT the timeline draws in its footer: which tracks the viewer is currently narrowing to.
const viewerHighlightSummary = computed(() => {
  const hl = viewerStore.trackHighlight
  if (!hl || !hl.trackIds.length) return ''
  if (hl.imageUid !== imageUid.value || !shownNames.value.includes(hl.valueName)) return ''
  return `Viewer: ${hl.trackIds.length} highlighted`
})

// BIDIR PR #4b (Decision 19) — subscribe to `trackHighlight` and paint a distinct lane visual when
// Claude's `mark_tracks` populated the bag. The set is lane keys, matched through the source each lane
// comes from, since a mark is ids in one (image, segmentation). User-origin marks fall through — this panel already
// draws a local `selected` visual which normally mirrors user-origin bag entries.
const claudeHighlightTracks = computed<Set<string>>(() => {
  const hl = viewerStore.trackHighlight
  if (!hl || hl.origin !== 'claude') return new Set()
  return new Set(trackKeysOf(Object.keys(paths.value), sources.value,
                             { imageUid: hl.imageUid, valueName: hl.valueName, ids: hl.trackIds }))
})

// what this draws is the stored table; edits made in the viewer are not in it until *Update measures*
const waiting = useWaitingEdits(toRef(props, 'projectUid'), imageUid, shownNames)

const settings = useSettingsStore()
/** The viewer edits the mask it shows, so it has to show the selected lanes' one: track numbers exist in every segmentation. */
function correct() {
  const vn = selectedSegmentation(selected.value, pooled.value ? sources.value : [], valueName.value)
  if (vn) settings.setLabelVisibility(imageUid.value, { [vn]: true })
  // the lane picked first when there are several: the viewer edits one track at a time
  openViewerWindow({ projectUid: props.projectUid, imageUid: imageUid.value, edit: 'tracks',
                     track: Number(cockpit.state(storeKey(vn)).selectedTracks[0]) || undefined })
}

function onKey(e: KeyboardEvent) {
  if (!escapeClearsSelection(e, selected.value.size > 0)) return
  e.preventDefault(); setSelected([])
}

// ── drawing ───────────────────────────────────────────────────────────────────
const host = useTemplateRef<HTMLElement>('host')
const forceLight = ref(false)
const plotDark = usePlotDark()
watch(plotDark, () => render())

const GUTTER = 52          // track-id labels
// The frame ruler goes at the BOTTOM. `.cc-panel-controls` is `position: absolute; top: 0` — it
// OVERLAYS the plot box rather than sitting above it (that is what makes board panels fill their
// slot) — so an axis drawn at the top is hidden behind the control strip whenever it is shown or
// pinned. The first live look at this panel had no visible x axis at all for exactly that reason,
// which made the timeline unreadable. A time axis belongs at the bottom anyway.
const AXIS_H = 18
const PAD_R = 10
// The untracked strip (P3) is pinned above the scrolling lanes. Same pitch as a lane so the
// picture reads as "one extra row that doesn't scroll", but its own bar height so the rects can
// carry an intensity (untracked count normalised) without confusing the eye with the tracked ones.
const UNTRACKED_STRIP_H = DEFAULT_LANE_H
const UNTRACKED_BAR_H = DEFAULT_BAR_H

/** The geometry the render and the hit-test SHARE — one object, so a click cannot disagree with a bar. */
let geom: SchemeGeom | null = null

function render() {
  const el = host.value
  if (!el) return
  const dark = !forceLight.value && plotDark.value
  const { ink: fg, ground: bg } = plotTheme(dark)
  const muted = dark ? tokenColour('--cc-text-dim', NEUTRAL) : PAPER_INK_DIM
  const grid = dark ? tokenColour('--cc-border', NEUTRAL) : PAPER_BORDER
  const claudeMark = tokenColour('--cc-claude-mark', NEUTRAL)   // fixed token: same on every ground

  const w = Math.max(240, el.clientWidth || 360)
  const h = Math.max(80, el.clientHeight || 200)
  const stripH = untrackedVisible.value ? UNTRACKED_STRIP_H : 0
  // GUARDED: `render` runs inside the ResizeObserver's delivery, and an unconditional reactive write
  // here re-enters the whole chain (perPage → win → the watcher → redraw → render) on every single
  // delivery. The browser reports that as "ResizeObserver loop completed with undelivered
  // notifications" — the same warning `usePlotResize` was written for, arriving by a second route
  // that its size guard cannot see, because the state being changed is not the size.
  const fit = Math.max(1, Math.floor((h - AXIS_H - 4 - stripH) / DEFAULT_LANE_H))
  if (fit !== perPage.value) perPage.value = fit
  const laneBottom = h - AXIS_H

  const lanes = win.value.lanes
  const dom = untrackedVisible.value
    ? (frameDomain(allLanes.value) ?? [detLane.value.t0, detLane.value.t1])
    : frameDomain(allLanes.value)
  if (!dom || (!lanes.length && !untrackedVisible.value)) {
    el.innerHTML = ''; geom = null; return
  }

  // Track lanes start below the untracked strip. The strip itself is drawn at `y = 2` with height
  // UNTRACKED_STRIP_H; lanes start at `y = 2 + stripH` so a hit-test against `geom` never returns
  // an "untracked" lane (Decision 6: the untracked lane is not a `Lane`).
  const stripY = 2
  geom = { x0: GUTTER, x1: w - PAD_R, y0: 2 + stripH, laneH: DEFAULT_LANE_H, barH: DEFAULT_BAR_H,
           t0: dom[0], t1: dom[1] }
  const g = geom
  const parts: string[] = []

  // ── the untracked-detections strip, pinned above the lanes (P3) ──
  //
  // One rect per frame with any untracked cell, sized to that frame and shaded by count. Same frameToX as the
  // track bars, so an untracked frame lines up with the hole in a track it might fill.
  //
  // Colour: `--cc-sev-warn` orange to say "this is unlinked", never blue (that reads as a tracked
  // bar). Opacity carries the count so a lone stray reads as light and a burst reads as saturated.
  if (untrackedVisible.value) {
    parts.push(`<text x="${GUTTER - 6}" y="${stripY + UNTRACKED_BAR_H - 1}" text-anchor="end" ` +
               `font-size="10" fill="${muted}"><title>Cells with no track ID, per frame</title>Untracked</text>`)
    // baseline, so an empty span reads as "no untracked cells" rather than as nothing
    parts.push(`<line x1="${g.x0}" y1="${stripY + UNTRACKED_BAR_H / 2}" x2="${g.x1}" ` +
               `y2="${stripY + UNTRACKED_BAR_H / 2}" stroke="${grid}" stroke-width="1" ` +
               `stroke-dasharray="2,2"/>`)
    for (const r of detectionRects(detLane.value, g, stripY, UNTRACKED_BAR_H)) {
      // opacity floor of 0.35 so a single detection is still visible; ceiling implicit at 1
      const op = 0.35 + 0.6 * r.intensity
      parts.push(`<rect x="${r.x}" y="${r.y}" width="${r.w}" height="${r.h}" rx="1.5" ` +
                 `fill="${TRACK_TONE.expected}" fill-opacity="${op.toFixed(2)}"` +
                 `><title>${r.count} untracked at frame ${r.frame}</title></rect>`)
    }
    // a thin separator between the strip and the scrolling lanes, so the pinning is visible
    parts.push(`<line x1="0" y1="${stripY + UNTRACKED_STRIP_H - 1}" x2="${w}" ` +
               `y2="${stripY + UNTRACKED_STRIP_H - 1}" stroke="${grid}" stroke-width="0.5"/>`)
  }

  // ── frame ruler, along the bottom ──
  for (const t of frameTicks(g.t0, g.t1, Math.max(2, Math.round((g.x1 - g.x0) / 90)))) {
    const x = frameToX(g, t)
    parts.push(`<line x1="${x}" y1="0" x2="${x}" y2="${laneBottom}" stroke="${grid}" stroke-width="1"/>`)
    parts.push(`<text x="${x + 2}" y="${h - 5}" fill="${muted}" font-size="9">${t}</text>`)
  }
  parts.push(`<line x1="${g.x0}" y1="${laneBottom}" x2="${g.x1}" y2="${laneBottom}" stroke="${grid}"/>`)
  parts.push(`<text x="2" y="${h - 5}" fill="${muted}" font-size="9">frame</text>`)

  // ── the overlap bands, UNDER the bars: where two tracks cannot be one cell ──
  const laneIndex = new Map(lanes.map((l, i) => [l.track, i]))
  for (const o of overlaps.value) {
    for (const s of o.spans) {
      const x = frameToX(g, s.t0)
      const x2 = Math.max(x + 2, frameToX(g, s.t1 + 1))
      for (const track of [o.a, o.b]) {
        const i = laneIndex.get(track)
        if (i === undefined) continue
        parts.push(`<rect x="${x}" y="${laneY(g, i) - 1}" width="${x2 - x}" height="${g.barH + 2}" ` +
                   `fill="${TRACK_TONE.alert}" fill-opacity="0.28"/>`)
      }
    }
  }

  // ── Claude's mark_tracks backdrop (BIDIR PR #4b, Decision 19) ──
  // Painted BEFORE the runs so bars sit on top — a lane background band + magenta baseline. Palette
  // per Decision 8 amendment (`magenta | cyan | yellow | white`); magenta is CVD-safe and distinct
  // from the selection outline (user origin).
  const claude = claudeHighlightTracks.value
  if (claude.size) {
    for (let i = 0; i < lanes.length; i++) {
      if (!claude.has(lanes[i].track)) continue
      const y = laneY(g, i)
      parts.push(`<rect x="${g.x0}" y="${y - 2}" width="${g.x1 - g.x0}" height="${g.barH + 4}" ` +
                 `fill="${claudeMark}" fill-opacity="0.12"/>`)
    }
  }

  // ── lane labels + the runs ──
  lanes.forEach((lane, i) => {
    const y = laneY(g, i)
    const on = selected.value.has(lane.track)
    const byClaude = claude.has(lane.track)
    parts.push(`<text x="${GUTTER - 6}" y="${y + g.barH - 1}" text-anchor="end" font-size="10" ` +
               `fill="${on ? fg : muted}" font-weight="${on ? 600 : 400}">${esc(lane.track)}` +
               `<title>${esc(laneSummary(lane))}</title></text>`)
    // "C" glyph in the left edge of the gutter when Claude has pointed at this track. Placed at
    // x=6 (well clear of the right-anchored lane label at GUTTER-6=46, which extends leftward for
    // multi-digit ids). Small radius so a narrow lane row (`barH ≈ 8`) still contains it.
    if (byClaude) {
      parts.push(`<circle cx="6" cy="${y + g.barH / 2}" r="4" fill="${claudeMark}"/>` +
                 `<text x="6" y="${y + g.barH / 2 + 3}" text-anchor="middle" ` +
                 `font-size="7" font-weight="700" fill="${WHITE}">C<title>Claude pointed at this track` +
                 `</title></text>`)
    }
    // the lane's own baseline: shows the extent a track SPANS, so a hole reads as a hole rather than
    // as the end of the track
    const bx = frameToX(g, lane.t0)
    const bx2 = frameToX(g, lane.t1 + 1)
    parts.push(`<line x1="${bx}" y1="${y + g.barH / 2}" x2="${bx2}" y2="${y + g.barH / 2}" ` +
               `stroke="${grid}" stroke-width="1" stroke-dasharray="2,2"/>`)
  })

  for (const r of runRects(lanes, g)) {
    const on = selected.value.has(r.track)
    // SELECTED is the ink, like every selection in the app — amber means "needs attention"
    parts.push(`<rect x="${r.x}" y="${r.y}" width="${r.w}" height="${r.h}" rx="2" ` +
               `fill="${on ? fg : TRACK_TONE.measured}" fill-opacity="${on ? 0.95 : 0.75}"` +
               (on ? ` stroke="${fg}" stroke-width="1"` : '') + '/>')
  }

  // ── the PROPOSED JOIN, drawn as a link between the two lanes ──
  //
  // This is what makes the panel readable rather than merely informative. Two bars and an amber tick
  // say "something is odd here"; a line from the end of one bar to the start of the other says "these
  // two are one cell, and this is the hole". Solid amber where that is possible, red and dashed where the two
  // tracks share frames.
  for (const k of links.value) {
    const x1 = frameToX(g, k.fromT + 1)
    const x2 = frameToX(g, k.toT)
    const y1 = laneY(g, k.laneA) + g.barH / 2
    const y2 = laneY(g, k.laneB) + g.barH / 2
    const col = k.blocked ? TRACK_TONE.alert : TRACK_TONE.expected
    const mx = (x1 + x2) / 2
    parts.push(`<path d="M${x1} ${y1} L${mx} ${y1} L${mx} ${y2} L${x2} ${y2}" fill="none" ` +
               `stroke="${col}" stroke-width="1.2"${k.blocked ? ' stroke-dasharray="3,2"' : ''}>` +
               `<title>${esc(k.blocked
                 ? `Tracks ${k.a} and ${k.b} exist at the same frames, so they are not one cell`
                 : `One cell? Track ${k.b} starts after track ${k.a} ends`)}` +
               `</title></path>`)
    if (!k.blocked)
      parts.push(`<circle cx="${mx}" cy="${(y1 + y2) / 2}" r="2.4" fill="${col}"/>`)
  }

  // ── candidate marks: a tick UNDER the bar at the frame the detector is talking about ──
  for (const m of markers.value) {
    const i = laneIndex.get(m.track)
    if (i === undefined) continue
    const x = frameToX(g, m.t) + 1
    const y = laneY(g, i) + g.barH
    parts.push(`<path d="M${x - 3} ${y + 4} L${x + 3} ${y + 4} L${x} ${y} Z" fill="${TRACK_TONE.expected}">` +
               `<title>${esc(KIND_LABEL[m.kind] ?? m.kind)} — track ${esc(m.track)}` +
               `${m.partners.length ? ` with ${esc(m.partners.join(', '))}` : ''}` +
               `${m.advice ? `\n${esc(m.advice)}` : ''}</title></path>`)
  }

  // `svgDoc`, not a hand-rolled <svg> root: it declares the xlink namespace the export path needs, and
  // `export.test.ts` fails a second root on sight — one document builder, like every other primitive here
  el.innerHTML = svgDoc({ width: w, height: h, background: bg, body: parts.join('') })
}

const esc = svgEsc

// the observer's callback writes into the element it observes — see usePlotResize for why that
// loops and what stops it
const plotBox = usePlotResize(host, render)
onBeforeUnmount(() => { if (host.value) host.value.innerHTML = '' })
watch([win, markers, links, overlaps, selected, detLane, untrackedVisible,
       claudeHighlightTracks],
      () => nextTick(() => plotBox.redraw()))
// ── interaction ───────────────────────────────────────────────────────────────
/**
 * Click a lane to select it; shift-click to add.
 *
 * Two selected lanes draw their shared frames in red, which is the answer to "are they both from the same
 * timepoints?"; one lane lists its flags.
 */
function onClick(ev: MouseEvent) {
  if (!geom || !host.value) return
  const box = host.value.getBoundingClientRect()
  const px = ev.clientX - box.left, py = ev.clientY - box.top
  const hit = hitTest(win.value.lanes, geom, px, py)
  if (!hit) return
  const next = new Set(ev.shiftKey ? selected.value : [])
  if (selected.value.has(hit.track) && (!ev.shiftKey || selectedOnce.value.size === 1)) next.clear()
  else next.add(hit.track)
  setSelected([...next])
}

/** Hover readout — which track, which frame, and whether the cell is even there. */
const hover = ref('')
function onMove(ev: MouseEvent) {
  if (!geom || !host.value) { hover.value = ''; return }
  const box = host.value.getBoundingClientRect()
  const px = ev.clientX - box.left, py = ev.clientY - box.top
  // Try the untracked strip first — it is drawn above the track lanes and its Y band is disjoint
  // from `geom.y0`, so a hit there is unambiguous.
  if (untrackedVisible.value) {
    const dh = detectionHit(detLane.value, geom, 2, UNTRACKED_BAR_H, px, py)
    if (dh) {
      const n = dh.labels.length
      hover.value = `Untracked · frame ${dh.frame} · ${n} cell${n === 1 ? '' : 's'}`
      return
    }
  }
  const hit = hitTest(win.value.lanes, geom, px, py)
  hover.value = hit
    ? `Track ${hit.track} · frame ${hit.frame}${hit.occupied ? '' : ' · no detection'}`
    : ''
}

/** The wheel pages the lane window — the lanes are a list, and a list scrolls. */
function onWheel(ev: WheelEvent) {
  if (!win.value.total) return
  const step = ev.deltaY > 0 ? 3 : -3
  const next = Math.max(0, Math.min((props.state.offset ?? 0) + step,
                                    Math.max(0, win.value.total - perPage.value)))
  if (next === (props.state.offset ?? 0)) return      // at an end: let the page scroll instead
  ev.preventDefault()
  props.state.offset = next
}
const page = (dir: number) => {
  props.state.offset = Math.max(0, Math.min((props.state.offset ?? 0) + dir * perPage.value,
                                            Math.max(0, win.value.total - perPage.value)))
}
const atStart = computed(() => win.value.offset === 0)
const atEnd = computed(() => win.value.offset + win.value.lanes.length >= win.value.total)

// ── export (the generic panel contract — plots/export.ts) ──
const exportFormats = ['png', 'svg', 'csv']
const stem = computed(() => `track_scheme_${valueName.value || 'default'}`.replace(/[^\w.-]+/g, '_'))
function exportAs(kind: string) {
  if (kind === 'csv') {
    // the FILTERED, ORDERED set — not just the visible window. The window is a viewport; exporting
    // only what happens to be on screen would make the file depend on the panel's height.
    const rows = schemeCsvRows(filtered.value)
    if (rows.length) downloadBlob(`${stem.value}.csv`, new Blob([rowsToCsv(rows)], { type: 'text/csv' }))
  } else if (kind === 'png' || kind === 'svg') {
    return lightImage(kind).then(url => url && downloadDataUrl(`${stem.value}.${kind}`, url))
  }
}
// every export is light (a figure goes on paper); the on-screen plot follows the app scheme
async function lightImage(kind: 'png' | 'svg'): Promise<string | null> {
  forceLight.value = true
  await nextTick(); render()
  const ground = plotTheme(false).ground
  const url = await imageUrlWithCaption(await elementToImageURL(host.value, kind, ground),
                                        stalePopsCaption(stalePops.value), host.value?.clientWidth ?? 0, ground)
  forceLight.value = false; render()
  return url
}
const exportImage = () => lightImage('png')
async function exportSvg(): Promise<string | null> {
  forceLight.value = true
  await nextTick(); render()
  const svg = svgOf(host.value)?.outerHTML ?? null
  forceLight.value = false; render()
  return svg && svgTextWithCaption(svg, stalePopsCaption(stalePops.value))
}
defineExpose({ exportFormats, exportAs, exportImage, exportSvg, stalePops: () => stalePops.value })
</script>

<template>
  <!-- tabindex=0 so a click in the panel gives it focus and Escape reaches it -->
  <div class="tsv" tabindex="0" @keydown="onKey">
    <div class="tsv-ctrl cc-panel-controls">
      <div class="cc-row">
        <ChipSelect :options="orderOptions" :model-value="order" variant="segmented" aria-label="Lane order"
                    v-tooltip.top="'How the lanes are sorted'"
                    @update:model-value="v => (state.order = v as string)" />
        <span class="tsv-spacer" />
        <!-- the candidate queue is a FILTER, not a second screen (Decision 2) -->
        <button class="cc-btn cc-btn-bare cc-btn-dense" :class="{ 'cc-btn-on': candidatesOnly }"
                v-tooltip.top="'Only tracks flagged for a possible fix'"
                :disabled="!issues.length"
                @click="state.candidatesOnly = !candidatesOnly">Flagged</button>
        <button class="cc-btn cc-btn-bare cc-btn-dense" :class="{ 'cc-btn-on': gapsOnly }"
                v-tooltip.top="'Tracks missing a detection in some frame'"
                @click="state.gapsOnly = !gapsOnly">Gaps</button>
        <button class="cc-btn cc-btn-bare cc-btn-dense" :class="{ 'cc-btn-on': showUntracked }"
                v-tooltip.top="'Show the cells in no track, per frame, along the top'"
                :disabled="!detLane.frames.length"
                @click="state.showUntracked = !showUntracked">Untracked</button>
        <PopFamilySelect :options="familyOptions" v-model="popType" />
        <button class="cc-btn cc-btn-ghost cc-btn-dense" :disabled="!imageUid"
                v-tooltip.top="'Fix tracks by hand in the viewer'" @click="correct">
          <i class="pi pi-wrench" /> Correct
        </button>
        <button class="cc-btn cc-btn-bare cc-btn-icon"
                v-tooltip.top="'Select the tracks picked in the viewer'"
                @click="settings.correctionCockpitMode = 'tracks'; settings.correctionCockpitOpen = true">
          <i class="pi pi-pencil" />
        </button>
        <button class="cc-btn cc-btn-bare cc-btn-icon" v-tooltip.left="'Reload the tracks'"
                :disabled="loading" @click="load">
          <i class="pi pi-refresh" :class="{ 'pi-spin': loading }" />
        </button>
      </div>
      <span v-if="summary" class="cc-muted cc-fs-xs"
            v-tooltip.bottom="summaryTip || 'Tracks in this set'">{{ summary }}</span>
    </div>

    <p v-if="error" class="cc-muted-warn">{{ error }}</p>
    <p v-else-if="meta && !meta.tracked" class="cc-muted">Not tracked — run Track cells first.</p>
    <p v-else-if="meta && !filtered.length" class="cc-muted">No tracks match this filter.</p>

    <!-- The detector's own thresholds. Collapsed, because the defaults are measured — but a queue
         someone abandons is one whose sensitivity they could not change. -->
    <CollapsibleSection v-if="meta?.tracked" label="Flagging"
                        tip="How readily a track is flagged — re-scans when you apply"
                        storage-key="tsv:sensitivity" :default-open="false">
      <div class="cc-row tsv-knobs">
        <label v-for="f in THRESHOLD_FIELDS" :key="f.key" class="cc-row-group cc-fs-xs"
               v-tooltip.top="f.tip">
          <span class="cc-muted">{{ f.label }}</span>
          <input type="number" :step="f.step" v-model="knobDrafts[f.key].value"
                 @change="setKnob(f.key, knobDrafts[f.key].value)" />
        </label>
        <button v-if="knobsChanged" class="cc-btn cc-btn-ghost cc-btn-dense"
                v-tooltip="'Back to the measured defaults'" @click="resetKnobs">Reset</button>
        <button class="cc-btn cc-btn-primary cc-btn-dense" v-tooltip="'Re-scan with these'"
                :disabled="loading" @click="load">Re-scan</button>
      </div>
      <TrackFlagList v-if="fineFlags.length" class="tsv-flags" :flags="fineFlags" fine :busy="answering"
                     @answer="f => answerFlag(f, false)" />
    </CollapsibleSection>

    <div ref="host" class="tsv-host" @click="onClick" @mousemove="onMove"
         @mouseleave="hover = ''" @wheel="onWheel" />
    <PlotSpinner v-if="loading" label="Loading tracks" />
    <InlineNote v-if="waiting.note.value" severity="warn" :short="waiting.note.value" />
    <InlineNote v-if="answerError" severity="warn" short="Not saved" :detail="answerError" />
    <TrackFlagList v-if="selectedFlags.length" class="tsv-flags" :flags="selectedFlags" :busy="answering"
                   @answer="f => answerFlag(f, true)" />

    <div class="tsv-foot cc-row">
      <!-- hover has its own slot, so it never overwrites the selection's line -->
      <span class="cc-muted cc-fs-2xs tsv-foot-state">{{ selSummary }}</span>
      <span v-if="hover" class="cc-muted cc-fs-2xs tsv-foot-hover">{{ hover }}</span>
      <span v-if="viewerHighlightSummary" class="cc-muted cc-fs-2xs">{{ viewerHighlightSummary }}</span>
      <span class="tsv-spacer" />
      <span v-if="note" class="cc-muted cc-fs-2xs">{{ note }}</span>
      <button v-if="note" class="cc-btn cc-btn-bare cc-btn-icon cc-btn-dense" :disabled="atStart"
              v-tooltip.top="'Earlier lanes'" @click="page(-1)"><i class="pi pi-chevron-up" /></button>
      <button v-if="note" class="cc-btn cc-btn-bare cc-btn-icon cc-btn-dense" :disabled="atEnd"
              v-tooltip.top="'Later lanes'" @click="page(1)"><i class="pi pi-chevron-down" /></button>
    </div>
  </div>
</template>

<style scoped>
/* position: relative so the overlaid .tsv-ctrl (.cc-panel-controls) anchors to the plot box */
.tsv { position: relative; display: flex; flex-direction: column; height: 100%; min-height: 0; }
/* tabindex=0 makes the panel focusable so @keydown can fire; the default browser :focus outline
   would draw a permanent ring the moment the user clicked in — hide it for mouse users and only
   show a keyboard-nav ring. */
.tsv:focus { outline: none; }
.tsv:focus-visible { outline: 2px solid var(--cc-accent); outline-offset: -2px; }
.tsv-ctrl { display: flex; flex-direction: column; gap: 0.3rem; padding: 4px 6px; }
.tsv-spacer { flex: 1; }
/* overflow:hidden so an svg sized to its own floor cannot GROW this box and re-trigger the resize
   observer — see usePlotResize */
.tsv-host { flex: 1; min-height: 0; overflow: hidden; cursor: pointer; }
/* svgDoc emits no style attribute, and an inline <svg> is display:inline — which leaves a
   descender gap under it that the resize observer then reads as a size change */
.tsv-host :deep(svg) { display: block; }
/* fixed height + nowrap: the hover readout changes on every mousemove, and a footer that
   REWRAPS would resize the plot host under it — another ResizeObserver loop, driven by the
   pointer. `min-width: 0` lets the readout ellipsise instead of pushing the row wider. */
.tsv-foot { padding: 2px 6px 4px; align-items: center; gap: 0.25rem;
            flex-wrap: nowrap; height: 22px; overflow: hidden; }
/* both textual readouts ellipsise. State keeps its width (first slot); hover shrinks first when
   the row is tight — a transient readout losing chars is fine, the persistent state must not. */
.tsv-foot-state { min-width: 0; overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
.tsv-foot-hover { min-width: 0; overflow: hidden; text-overflow: ellipsis; white-space: nowrap;
                  flex-shrink: 2; font-style: italic; }
.tsv-knobs { padding: 0 6px 4px; flex-wrap: wrap; gap: 0.4rem; }
.tsv-knobs input { width: 4.5rem; }
/* a few rows, then it scrolls: the lanes keep the room */
.tsv-flags { flex: none; max-height: 7.5rem; overflow-y: auto; margin: 2px 6px; }
</style>
