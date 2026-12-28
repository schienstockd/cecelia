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
  the moment both tracks are selected, so a refusal is visible BEFORE any button is pressed
  (Decision 4).

  **One workspace, no modes** (Decision 2). "Work the ranked candidates" and "browse and spot it
  yourself" are this same screen with a different FILTER — there is no mode switch, and no branch in
  here that asks which one is on. That is the direct answer to "can't we let the user decide. I like
  the idea of working through the candidates. but some other might prefer to just look at the tracks
  and immediately see, aah, that's wrong."

  **Read-only, for now.** Phase 1 draws and selects; nothing here mutates. That also means it carries
  no `analysisBoard` flag: P2 makes it an editor, and the board is read-only (docs/ANALYSIS.md).

  **Why hand-rolled SVG rather than Observable Plot.** docs/PLOTS.md already draws this line — the
  gating scatter is a 2D canvas rather than a Plot because "gate drawing is the only interaction". The
  same applies: this is an authoring surface, not a chart. Every pixel has to map back to a (track,
  frame) the user will click to author an edit, and that mapping lives in `plots/trackScheme.ts` where
  it is unit-tested. Rendering through Plot would mean a second coordinate system — Plot's scales —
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
import { rowsToCsv, downloadBlob, downloadDataUrl, elementToImageURL, svgOf, svgDoc, svgEsc }
  from '../../plots/export'
import { resolveTrackValueName } from '../../plots/trackDiagnostics'
import { cohortParams, type CompareMode } from '../../plots/trackGroups'
import type { PopTypeOption } from '../../plots/popTypes'
import { usePopFamily } from '../../composables/usePopFamily'
import PopFamilySelect from './PopFamilySelect.vue'
import type { SeriesTarget } from '../../plots/types'
import type { CanvasTrackSelection } from '../../lib/trackSelection'
import {
  issueKey, KIND_LABEL, trackRows, manualActions, undoLast, opDescription,
  thresholdQuery, thresholdsChanged, THRESHOLD_FIELDS, withOp,
  type TrackIssue, type TrackOp, type TrackThresholds,
} from '../../lib/trackCorrection'
import { answerTrackFlag } from '../../lib/trackFlagAnswer'
import { submitTrackOps } from '../../lib/trackOpsRun'
import { useWaitingEdits } from '../../composables/useWaitingEdits'
import { useTrackOpsQueueStore, trackOpsKey } from '../../stores/trackOpsQueue'
import { useCorrectionCockpitStore } from '../../stores/correctionCockpit'
import type { TrackPathMap } from '../../plots/trackPaths'
import { keyToAction, type TrackSchemeAction } from '../../utils/trackSchemeKeymap'

/** One entry of the grouped paths response — the timeline uses its own image's group. */
interface PathsGroup {
  key: string; label: string; imageUids?: string[]; valueName?: string
  tracked?: boolean; total?: number; shown?: number; timeStep?: number | null
  paths?: TrackPathMap
}
import { plotTheme } from '../../plots/overlays'
import { usePlotDark } from '../../composables/usePlotDark'
import { tokenColour } from '../../utils/colour'
import { TRACK_TONE, NEUTRAL, PAPER_INK_DIM, PAPER_BORDER, WHITE } from '../../plots/fixedColours'
import {
  buildLanes, frameDomain, orderLanes, filterLanes, laneWindow, windowNote,
  issueMarkers, laneSeverity, candidateTracks, selectionOverlaps,
  joinPairs, orderLanesByPair, joinLinks, sharedFrames,
  frameToX, laneY, runRects, hitTest, frameTicks, laneSummary, schemeCsvRows,
  buildDetectionsLane, detectionRects, detectionHit,
  ORDER_LABEL, DEFAULT_LANE_H, DEFAULT_BAR_H,
  type LaneOrder, type SchemeGeom, type DetectionsLane, type DetectionFrame,
} from '../../plots/trackScheme'

const props = defineProps<{
  projectUid: string; imageUids: string[]; setUid: string | null
  // LEGACY WIRING kept only so canvas hosts that still pass these props do not throw.
  // Selection is authoritative in `useCorrectionCockpitStore.state(trackOpsKey).selectedTracks`,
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
    // `pending` is LEGACY ONLY — the uncommitted queue moved to `stores/trackOpsQueue.ts`, keyed by the
    // (image, segmentation) the ops edit rather than by the canvas the panel sits on. Read once, to
    // adopt what a canvas persisted mid-edit, then cleared. Do not write it.
    // `splitFor` names the image, segmentation and lanes `splitAt` was clicked on (`armedFor`)
    pending?: TrackOp[]; splitAt?: number | null; splitFor?: string
    thr?: TrackThresholds
    // P3: show the untracked-detections strip at the top of the panel. On by default because the
    // op it feeds (`points.add`) has no other UI — hiding it by default would hide the affordance.
    showUntracked?: boolean
    // P3: the untracked FRAME the user picked in the strip — the source of a queued `points.add`.
    // Persisted for the same reason as `sel`: a canvas rebind must not discard an authoring gesture.
    // `detFor` names the image and segmentation its labels belong to
    detSel?: { frame: number; labels: number[] } | null; detFor?: string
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
// TRACK-LANE SELECTION LIVES IN THE COCKPIT STORE, keyed by `trackOpsKey(project, image,
// valueName)` — the SAME key the ops queue uses. Both TSV (this timeline) and the cockpit floating
// panel read AND write this one place, so `Cockpit.Read → TSV lanes light up` and `TSV lane click
// → cockpit summary updates` compose without a mirror-watcher. Two-way by design; the timeline's
// action row is retired for correction verbs (Phase 1c), so the cockpit is the authoring surface.
//
// The `trackSel` / `setTrackSel` props are kept for backward compat with GatingPlots' wiring but
// no longer consulted by TSV — see the comment on the props' declaration. `state.sel` (the local
// per-panel fallback for unshared hosts) is likewise inert; the shared store is authoritative.
// Was: TSV owned `selected` off the canvas view-state and published to the cockpit via a watcher;
// a cockpit-authored Read would set the store, TSV would then re-mount and its `immediate: true`
// publisher would clobber the store with `[]` — "Read is a no-op in the cockpit". .
const cockpitSelKey = computed(() => trackOpsKey(props.projectUid, imageUid.value, valueName.value))
const selected = computed(() => {
  const k = cockpitSelKey.value
  if (!k) return new Set<string>()
  return new Set(cockpit.state(k).selectedTracks)
})
function setSelected(ids: string[]) {
  const k = cockpitSelKey.value
  if (k) cockpit.setSelectedTracks(k, ids)
  // Clearing the LANE selection releases the viewer highlight too. A user's mental model here is
  // "these lanes ↔ what the viewer is showing" — leaving the highlight alone after Clear made the
  // viewer keep narrowing to tracks that were no longer selected, and the ribbons never came back.
  // The footer × still exists for the rare "keep highlight, clear lanes" case (users who want it
  // will pick a different lane first; Show then replaces the highlight).
  if (!ids.length && viewerStore.trackHighlight) viewerStore.setTrackHighlight(null)
  splitAt.value = null   // `onClick` arms the new selection's frame after this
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
  const key = opsKey.value
  answering.value = true
  const r = await tryApi(answerTrackFlag({ projectUid: props.projectUid, imageUid: imageUid.value, valueName: valueName.value }, flag, fine))
  answering.value = false
  answerError.value = r.ok ? '' : r.error
  if (!r.ok || key !== opsKey.value) return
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
const detSel = computed<{ frame: number; labels: number[] } | null>({
  get: () => (props.state.detFor === cockpitSelKey.value ? props.state.detSel ?? null : null),
  set: v => { props.state.detSel = v; props.state.detFor = cockpitSelKey.value },
})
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
const overlaps = computed(() => selectionOverlaps(win.value.lanes, selected.value))
const selSummary = computed(() => {
  const n = selected.value.size
  if (!n) return ''
  if (n === 1) return `Track ${[...selected.value][0]} selected`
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
  // tracks — so the majority of what a user might want to fix is invisible to the detector, which is
  // the whole reason the untracked lane and `points.add` are Phase 3.
  const gappy = allLanes.value.filter(l => l.nGaps > 0).length
  if (gappy) parts.push(`${gappy} with gaps`)
  if (detLane.value.nDetections) parts.push(`${detLane.value.nDetections} untracked`)
  return parts.join(' · ')
})

// ── data ──────────────────────────────────────────────────────────────────────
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
  if (!props.projectUid || !imageUid.value) { paths.value = {}; meta.value = null; return }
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
    const d = await getJson<{ groups?: PathsGroup[] }>(`/api/tracking/paths?${q}&occupancy=1&limit=20000`, { signal })
    if (!isCurrent()) return
    // THE RESPONSE IS GROUPED (one entry per images × population — see docs/TRACKING.md). The
    // timeline edits ONE image's tracks, so it takes the group that matches its own image and falls
    // back to the first: a track id is only unique within a segmentation, and merging groups here
    // would put two different cells on one lane. Reading the old flat `paths` would report "no
    // tracks" on an image full of them — the same bug the worklist had to be fixed for.
    const gs = d.groups ?? []
    const g = gs.find(x => (x.imageUids ?? []).includes(imageUid.value)) ?? gs[0]
    paths.value = (g?.paths ?? {}) as TrackPathMap
    meta.value = { tracked: !!g?.tracked, total: g?.total ?? 0, shown: g?.shown ?? 0,
                   timeStep: g?.timeStep }
    // the server resolves which segmentation a group actually came from; follow it rather than
    // keeping a picker that names one the data did not come from
    if (g?.valueName && g.valueName !== valueName.value) props.state.valueName = g.valueName
  } catch (e) {
    if (!isCurrent()) return
    error.value = e instanceof Error ? e.message : String(e)
    paths.value = {}; meta.value = null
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
// Timeline no longer opens the viewer itself (all "act on viewer" verbs moved to the correction
// cockpit); the viewer store is only read here for the highlight-summary readout in the footer.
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
// Draw / Read (arm the viewer's rectangle mode, resolve the pick to tracks) now live in the
// Correction cockpit — the timeline is the diagnostic surface, the cockpit is the authoring one.
// This block keeps only the READOUT the timeline draws in its footer: which tracks the viewer is
// currently narrowing to, so the user sees the cross-panel link without having to look up at the
// cockpit while their eyes are on the lanes.
const viewerHighlightSummary = computed(() => {
  const hl = viewerStore.trackHighlight
  if (!hl || !hl.trackIds.length) return ''
  if (hl.imageUid !== imageUid.value || hl.valueName !== valueName.value) return ''
  return `Viewer: ${hl.trackIds.length} highlighted`
})

// BIDIR PR #4b (Decision 19) — subscribe to `trackHighlight` and paint a distinct lane visual when
// Claude's `mark_tracks` populated the bag. The set is track ids (as strings, matching lane keys)
// scoped to this panel's (imageUid, valueName). User-origin marks fall through — this panel already
// draws a local `selected` visual which normally mirrors user-origin bag entries.
const claudeHighlightTracks = computed<Set<string>>(() => {
  const hl = viewerStore.trackHighlight
  if (!hl || hl.origin !== 'claude') return new Set()
  if (hl.imageUid !== imageUid.value || hl.valueName !== valueName.value) return new Set()
  return new Set(hl.trackIds.map(String))
})

// ── editing (Phase 2) ─────────────────────────────────────────────────────────
//
// The ops and the queue are the SAME ones the worklist used (`lib/trackCorrection.ts`): nothing
// downstream knows this surface exists, and a hand-authored edit is indistinguishable from a
// suggested one — one queue, one `tracking.correct_measures` run, one journal (Decision 5).

// THE QUEUE LIVES IN A STORE, keyed by what the ops edit (project, image, segmentation) — not in this
// panel's state, which is keyed by the CANVAS. The Track canvas keys itself on the page-level
// segmentation select, so changing it rebound the canvas and took this panel and its queued edits out of
// view: an un-run task draft was being stored as a view option (`stores/trackOpsQueue.ts`).
const opsQueue = useTrackOpsQueueStore()
const cockpit = useCorrectionCockpitStore()
const opsKey = computed(() => trackOpsKey(props.projectUid, imageUid.value, valueName.value))
const pending = computed<TrackOp[]>({
  get: () => opsQueue.get(opsKey.value),
  set: v => opsQueue.set(opsKey.value, v),
})
// Ops queued against the OLD storage, so a canvas persisted mid-edit does not drop them on this upgrade.
// Waits for a REAL key rather than running on mount: `valueName` resolves through `resolveTrackValueName`,
// which needs the tracked-names fetch, so at mount the key can still be empty — and filing carried ops
// under the wrong segmentation would be worse than the bug being fixed. One-shot, then the panel state's
// copy is dropped so the store is the only one.
const carriedDone = ref(false)
watch(opsKey, k => {
  if (carriedDone.value || !k) return
  carriedDone.value = true
  const carried = props.state.pending
  if (carried?.length) opsQueue.set(k, [...opsQueue.get(k), ...carried])
  props.state.pending = undefined
}, { immediate: true })

// Publish this panel's split-frame / untracked-detection pick to the shared correction cockpit
// store, so the app-global cockpit floating panel can act on what the timeline sees. Selection
// itself is no longer PUBLISHED here — TSV reads AND writes it via `cockpit.state(cockpitSelKey)`
// directly (see the note by `selected` / `setSelected`), so a publisher watcher would be a mirror
// of a mirror. Split + detSelection stay TSV-local for now (Phase 1c did not migrate them; they
// are viewport concerns that only make sense while the timeline is visible), so publishing them
// TSV → cockpit is the one-way link the cockpit needs to read them.
watch([opsKey, detSel], ([k, d]) => {
  if (k) cockpit.setDetSelection(k, d as { frame: number; labels: number[] } | null)
}, { immediate: true })
// Actions + addAction are declared later in the file; wire their watchers there so the reference
// order stays clean. See "Cockpit action-publish" below.

const armedFor = computed(() => `${opsKey.value}|${[...selected.value].sort().join(',')}`)
/** The frame the user last clicked: where a Split (one lane) or a Swap (two) would cut. Only for the
 *  lanes it was clicked on: the cockpit changes the selection too, and a segmentation switch brings
 *  back another one, neither through this panel. */
const splitAt = computed<number | null>({
  get: () => (props.state.splitFor === armedFor.value ? props.state.splitAt ?? null : null),
  set: v => { props.state.splitAt = v; props.state.splitFor = armedFor.value },
})
watch([opsKey, () => splitAt.value], ([k, f]) => {
  if (k) cockpit.setSplitFrame(k, f)
}, { immediate: true })

const rows = computed(() => trackRows(paths.value))
const laneByTrack = computed(() => new Map(allLanes.value.map(l => [l.track, l])))

/**
 * Which edits the selection allows, and why the others do not.
 *
 * The fourth argument is the point: it hands `manualActions` the EXACT frames two tracks share, from
 * the runs this panel already drew. Without it the lib falls back to comparing t0/t1 ranges, which is
 * conservative — on the reference image that refuses 395 pairs the engine would happily join. The red
 * band on screen and the disabled Join button are now the same fact, computed once.
 */
const actions = computed(() => manualActions(
  [...selected.value].map(Number).filter(Number.isFinite),
  rows.value, splitAt.value,
  (a, b) => {
    const la = laneByTrack.value.get(String(a))
    const lb = laneByTrack.value.get(String(b))
    return la && lb ? sharedFrames(la, lb) : []
  },
))

/**
 * The queued edits, by track — so the PICTURE says an edit is pending.
 *
 * Clicking Join appeared to do nothing: the op went on the queue, the selection cleared, and the only
 * evidence was the words "1 queued" in the far corner. A correction is deliberately submitted as ONE
 * task run rather than one per click (CORRECTION_PLAN.md → Decision 3b), so the gap between "I said
 * join" and "the bars moved" is by design — which makes showing that intermediate state the surface's
 * job, not an extra.
 */
const pendingTracks = computed(() => {
  const m = new Map<string, string>()
  for (const op of pending.value) {
    for (const id of [...(op.trackIds ?? []), ...(op.trackId !== undefined ? [op.trackId] : [])])
      m.set(String(id), op.op)
  }
  return m
})

/** What was queued last, in the user's words — kept until the next action rather than timed out. */
const lastQueued = ref('')

function queue(op: TrackOp | null) {
  if (!op) return
  pending.value = withOp(pending.value, op)
  lastQueued.value = opDescription(op)
  setSelected([])
  splitAt.value = null
  detSel.value = null   // a queued points.add "uses up" the picked untracked cell — clear the strip
}

// Fix (queue the detector's suggested ops for all selected) moved out with the action row —
// re-add in the cockpit when Phase 2 introduces a "suggested fixes" verb; the underlying
// `suggestedOps` and `manualActions` helpers stay in lib/trackCorrection so the cockpit can
// import them without a second copy.

// what this draws is the stored table; edits made in the viewer are not in it until *Update measures*
const waiting = useWaitingEdits(toRef(props, 'projectUid'), imageUid, valueName)

function apply() {
  if (waiting.refusal.value) { lastQueued.value = waiting.refusal.value; return }
  if (submitTrackOps({
    projectUid: props.projectUid, setUid: props.setUid, imageUid: imageUid.value,
    valueName: valueName.value, ops: pending.value, source: 'tracks',
  })) { pending.value = []; lastQueued.value = 'Applying — the timeline refreshes when it finishes' }
}

// ── keybindings (P6, docs/todo/TRACK_SCHEME_PLAN.md; utils/trackSchemeKeymap.ts) ─────────────────
// Scoped to the panel — the listener sits on the .tsv root (tabindex=0), so a key only fires when
// the panel or one of its children has focus. Nothing at page scope: `l` also means Q in the
// animation timeline, and we do not want two panels racing for the same letter. `preventDefault`
// only where the browser has its own binding for the key (Backspace on a page = navigate back on
// old browsers, Enter = form submit if we ever land inside one) — plain letters we leave alone.
function dispatchAction(a: TrackSchemeAction) {
  const act = actions.value.find(x => x.key === a)
  if (act && act.op) queue(act.op)
  else if (a === 'add' && addAction.value.op) queue(addAction.value.op)
  else if (a === 'undo' && pending.value.length) pending.value = undoLast(pending.value)
  else if (a === 'apply' && pending.value.length) apply()
  else if (a === 'clearSel' && selected.value.size) { setSelected([]); detSel.value = null }
}

// ── the Add action (P3, points.add) ────────────────────────────────────────────
//
// Not part of `manualActions` in `lib/trackCorrection.ts` because it is driven by a DIFFERENT
// selection (an untracked frame, not two track lanes). Its own tiny state machine, mirrored on the
// Join/Split/Remove ones so the button behaves identically: `blocked` names why, `op` is the
// submittable op, `label` is the button text.
//
// Multi-cell frames: attaches ONLY the first label. The engine `_add_points!` refuses more than
// one cell at the target's existing time, but two untracked cells at the SAME frame going into a
// track that has a HOLE there would succeed — and give the target two cells at one timepoint,
// which makes `dt` in track_measures zero and its speeds infinite. So the safe rule is one-per-op,
// and the multi-cell picker is a follow-up (called out in the tooltip so the choice is honest).
const addAction = computed(() => {
  const d = detSel.value
  if (!d) return { blocked: 'Pick a frame in the Untracked strip first',
                   op: null as TrackOp | null, label: 'Add' }
  if (selected.value.size > 1)
    return { blocked: 'Select at most one track to attach to (or none to create a new track)',
             op: null as TrackOp | null, label: 'Add' }
  if (!d.labels.length) return { blocked: 'This frame has no untracked cell',
                                 op: null as TrackOp | null, label: 'Add' }
  const trackId = selected.value.size === 1 ? Number([...selected.value][0]) : undefined
  const op: TrackOp = trackId !== undefined && Number.isFinite(trackId)
    ? { op: 'points.add', labels: [d.labels[0]], trackId }
    : { op: 'points.add', labels: [d.labels[0]] }
  const suffix = d.labels.length > 1 ? ` (first of ${d.labels.length} at this frame)` : ''
  return { blocked: '', op,
           label: trackId !== undefined ? `Add${suffix}` : `Add as new track${suffix}` }
})

// Cockpit action-publish. Timeline computes the Join/Split/Remove/Add ops with their `blocked`
// reasons; the app-global correction cockpit renders the same set as buttons without refetching
// the paths. Behind opsKey so a partly-resolved (image, valueName) never publishes.
watch([opsKey, actions], ([k, as]) => {
  if (k) cockpit.setActions(k, [...as])
}, { immediate: true })
watch([opsKey, addAction], ([k, a]) => {
  if (!k) return
  cockpit.setAddAction(k, { label: a.label, blocked: a.blocked || null, op: a.op })
}, { immediate: true })
function onKey(e: KeyboardEvent) {
  const a = keyToAction(e)
  if (!a) return
  if (a === 'undo' || a === 'apply' || a === 'clearSel') e.preventDefault()
  dispatchAction(a)
}

// Hover-to-focus: the panel under the cursor gets keys. Mirrors napari-vizsla's mental model
// (`bind_key` on the layer that's active) and matches what the user already assumes when they
// wheel-zoom over a panel — the mouse position IS the focus. Skipped if a text field is focused
// (they're typing), so moving the mouse across a plot does not eat someone's typing in another
// panel. `pointerenter` rather than `mouseenter` so a stylus/touch also focuses.
function onPointerEnter() {
  const el = tsvRoot.value
  if (!el || el.contains(document.activeElement)) return
  const active = document.activeElement as { tagName?: string; isContentEditable?: boolean } | null
  const tag = active?.tagName?.toUpperCase()
  if (tag === 'INPUT' || tag === 'TEXTAREA' || active?.isContentEditable === true) return
  el.focus({ preventScroll: true })
}
const tsvRoot = useTemplateRef<HTMLElement>('tsvRoot')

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
  // One rect per frame with any untracked cell, sized to that frame and shaded by count. Same
  // frameToX as the track bars, so a busy untracked frame lines up EXACTLY with the tracks' hole
  // that might absorb it — that visual alignment IS the affordance for `points.add`.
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
    const pickedFrame = detSel.value?.frame ?? null
    for (const r of detectionRects(detLane.value, g, stripY, UNTRACKED_BAR_H)) {
      // opacity floor of 0.35 so a single detection is still visible; ceiling implicit at 1
      const op = 0.35 + 0.6 * r.intensity
      const s = r.count === 1 ? `1 untracked at frame ${r.frame} — pick a track and Add`
                              : `${r.count} untracked at frame ${r.frame} — Add attaches the first`
      const picked = pickedFrame === r.frame
      parts.push(`<rect x="${r.x}" y="${r.y}" width="${r.w}" height="${r.h}" rx="1.5" ` +
                 `fill="${TRACK_TONE.expected}" fill-opacity="${op.toFixed(2)}"` +
                 (picked ? ` stroke="${fg}" stroke-width="1.4"` : '') +
                 `><title>${esc(s)}</title></rect>`)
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

  // ── the overlap bands, UNDER the bars: the reason a join is refused, drawn before it is asked ──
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
  // from the amber selection outline (user origin) and green queued outline (edit pending).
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
    // a QUEUED lane is green and outlined: the edit is decided but not yet run, and that state has to
    // be visible or clicking Join reads as nothing having happened. SELECTED is the ink, like every
    // selection in the app — amber here meant "needs attention" (the untracked strip, candidate ticks).
    const q = pendingTracks.value.get(r.track)
    const fill = q ? TRACK_TONE.queued : on ? fg : TRACK_TONE.measured
    parts.push(`<rect x="${r.x}" y="${r.y}" width="${r.w}" height="${r.h}" rx="2" ` +
               `fill="${fill}" fill-opacity="${q ? 0.9 : on ? 0.95 : 0.75}"` +
               (q ? ` stroke="${TRACK_TONE.queuedEdge}" stroke-width="1" stroke-dasharray="3,2"`
                  : on ? ` stroke="${fg}" stroke-width="1"` : '') +
               (q ? `><title>Queued: ${esc(q)}</title></rect>` : '/>'))
  }

  // ── the PROPOSED JOIN, drawn as a link between the two lanes ──
  //
  // This is what makes the panel readable rather than merely informative. Two bars and an amber tick
  // say "something is odd here"; a line from the end of one bar to the start of the other says "these
  // two are one cell, and this is the hole". Solid amber when the join is possible, red and crossed
  // when the two tracks share frames — the engine's own refusal, drawn before there is a button.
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
                 ? `Tracks ${k.a} and ${k.b} exist at the same frames — cannot be joined`
                 : `Join track ${k.b} into ${k.a} across frames ${k.fromT + 1}\u2013${k.toT - 1}`)}` +
               `</title></path>`)
    if (!k.blocked)
      parts.push(`<circle cx="${mx}" cy="${(y1 + y2) / 2}" r="2.4" fill="${col}"/>`)
  }

  // ── the split cursor: WHERE the cut would land ──
  // The one thing a timeline can show that a worklist cannot. The worklist made you read the frame out
  // of a sentence and type it into a number box; here you click the bar and the cut is drawn on it.
  if (splitAt.value !== null && selected.value.size <= 2) {
    const verb = selected.value.size === 1 ? 'Split' : 'Swap'
    for (const track of selected.value) {
      const i = laneIndex.get(track)
      if (i === undefined) continue
      const x = frameToX(g, splitAt.value)
      const y = laneY(g, i)
      parts.push(`<line x1="${x}" y1="${y - 2}" x2="${x}" y2="${y + g.barH + 2}" ` +
                 `stroke="${bg}" stroke-width="1.5"><title>${verb} track ${esc(track)} at frame ` +
                 `${splitAt.value}</title></line>`)
    }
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
watch([win, markers, links, overlaps, selected, splitAt, pendingTracks, detLane, untrackedVisible, detSel,
       claudeHighlightTracks],
      () => nextTick(() => plotBox.redraw()))
// If a reload lost the frame the user had picked (a `points.add` was applied and that frame's
// only untracked cell became tracked, or a `pops` change shrank the scope), clear the selection.
// A ghost `detSel` naming a frame that no longer has an untracked cell would enable the Add
// button against nothing, and the queued op would fail server-side.
watch(detLane, l => {
  if (!detSel.value) return
  if (!l.frames.some(f => f.t === detSel.value!.frame)) detSel.value = null
})

// ── interaction ───────────────────────────────────────────────────────────────
/**
 * Click a lane to select it; shift-click to add.
 *
 * Selecting is the whole of Phase 1's interaction, and it is not idle: two selected lanes draw their
 * shared frames in red, which is the answer to "are they both from the same timepoints?" — asked and
 * unanswered by the surface this replaces. Phase 2 turns the same selection into Join / Split /
 * Remove.
 */
function onClick(ev: MouseEvent) {
  if (!geom || !host.value) return
  const box = host.value.getBoundingClientRect()
  const px = ev.clientX - box.left, py = ev.clientY - box.top
  // The untracked strip sits above `geom.y0`; test it first so a click there never falls through to
  // the lane hit-tester (which would return `null` for that Y band and quietly do nothing).
  if (untrackedVisible.value) {
    const dh = detectionHit(detLane.value, geom, 2, UNTRACKED_BAR_H, px, py)
    if (dh) {
      // Toggle: click the same frame to clear the selection. Multi-select is deliberately NOT
      // offered — one `points.add` op names one target track, so picking two source frames is
      // ambiguous. A user who wants both queues one Add, then picks the second.
      detSel.value = (detSel.value?.frame === dh.frame) ? null
                                                        : { frame: dh.frame, labels: [...dh.labels] }
      return
    }
  }
  const hit = hitTest(win.value.lanes, geom, px, py)
  if (!hit) return
  const next = new Set(ev.shiftKey ? selected.value : [])
  if (selected.value.has(hit.track) && (!ev.shiftKey || selected.value.size === 1)) next.delete(hit.track)
  else next.add(hit.track)
  setSelected([...next])
  // The clicked frame IS the split point — the worklist made you read it out of a sentence and type
  // it into a box, which is the single clearest thing a timeline removes. With two lanes it is the
  // Swap frame; Split needs exactly one lane, so it cannot fire against it.
  if (hit.occupied && next.size <= 2 && next.has(hit.track)) splitAt.value = hit.frame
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
  const url = await elementToImageURL(host.value, kind, plotTheme(false).ground)
  forceLight.value = false; render()
  return url
}
const exportImage = () => lightImage('png')
async function exportSvg(): Promise<string | null> {
  forceLight.value = true
  await nextTick(); render()
  const svg = svgOf(host.value)?.outerHTML ?? null
  forceLight.value = false; render()
  return svg
}
defineExpose({ exportFormats, exportAs, exportImage, exportSvg })
</script>

<template>
  <!-- tabindex=0 so the panel can receive focus and @keydown fires. Focus is only visible in
       the outline the browser draws for keyboard users (:focus-visible), never on mouse click,
       so the panel does not gain a permanent ring when clicked. `@pointerenter` claims focus so
       the panel under the cursor is the one that receives shortcuts — same mental model as
       napari-vizsla and matches how wheel-zoom already scopes to the panel under the mouse. -->
  <div ref="tsvRoot" class="tsv" tabindex="0" @keydown="onKey" @pointerenter="onPointerEnter">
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
        <!-- P3: the untracked-detections strip. On by default because its op (`points.add`) has
             no other authoring surface; hiding it is a display-only choice, so the button is
             `cc-btn-bare` and does not refetch. -->
        <button class="cc-btn cc-btn-bare cc-btn-dense" :class="{ 'cc-btn-on': showUntracked }"
                v-tooltip.top="'Show untracked detections along the top — the source for Add'"
                :disabled="!detLane.frames.length"
                @click="state.showUntracked = !showUntracked">Untracked</button>
        <PopFamilySelect :options="familyOptions" v-model="popType" />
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
    <InlineNote v-if="waiting.note.value" severity="warn" :short="waiting.note.value" :detail="waiting.refusal.value" />
    <InlineNote v-if="answerError" severity="warn" short="Not saved" :detail="answerError" />
    <TrackFlagList v-if="selectedFlags.length" class="tsv-flags" :flags="selectedFlags" :busy="answering"
                   @answer="f => answerFlag(f, true)" />

    <!-- Timeline is a DIAGNOSTIC surface (see the tracks, spot the issues); every AUTHORING verb
         — Draw / Read (viewer-brush), Show (highlight in viewer), Clear, and the corrections
         (Join / Split / Remove / Add) — lives in the Correction cockpit floating panel. One
         authoring surface for tracks and (Phase 2) labels, so the two cannot disagree about what
         is Joinable OR about which tracks are picked. Hotkeys (Join / Split / Remove / Add /
         Undo / Apply / Clear) still work from here — the keydown handler drives the same
         functions the cockpit does. the previous row put Draw/Read on both
         surfaces which forced the user to run Read TWICE (once here to light the lanes, once in
         the cockpit to feed Show), and then Show highlighted the wrong tracks because each
         surface had its own idea of the current selection. -->

    <div class="tsv-foot cc-row">
      <!-- Persistent state slot: the answer to "did my click do anything". Hover no longer
           overwrites this — the transient hover readout lives in its own slot to the right. -->
      <span class="cc-muted cc-fs-2xs tsv-foot-state">{{ lastQueued || selSummary }}</span>
      <span v-if="hover" class="cc-muted cc-fs-2xs tsv-foot-hover">{{ hover }}</span>
      <!-- When the viewer highlight is active, show it here — the release path is the Clear
           Selection X in the row above (which also clears the highlight). -->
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
.tsv-act { padding: 2px 6px; align-items: center; gap: 0.3rem; flex-wrap: wrap; }
.tsv-knobs { padding: 0 6px 4px; flex-wrap: wrap; gap: 0.4rem; }
.tsv-knobs input { width: 4.5rem; }
/* a few rows, then it scrolls: the lanes keep the room */
.tsv-flags { flex: none; max-height: 7.5rem; overflow-y: auto; margin: 2px 6px; }
</style>
