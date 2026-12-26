<!--
  Floating, collapsible population manager — shared across canvases (gating today; track-gating and
  the universal canvas next). Flat list (indented by depth): colour swatch, name (renamed inline,
  from the ⋯ menu), count + %parent, an EYE that toggles whether the pop is colour-highlighted on
  the plots, viewer visibility, and delete. The gate OUTLINE is a separate switch (⋯ → Hide gate,
  `hiddenGates`), so hiding a gate never changes the colour and showing it never turns colour on. Clicking a row sets it as the displayed parent on the active plot.

  Population SOURCE is its canvas's gating store (`useGatingStore()`), which is pop_type-agnostic
  (`g.popType` = flow / live / clust) — the manager renders whatever populations the store holds,
  so it is NOT flow-only. The
  plot-options (gate labels, line width, axis) are passed in as props by the host canvas, since
  they belong to the plot panels, not the manager.

  Multi-selection: ctrl/⌘-click and shift-click pick several rows, exactly as in every table
  (`fileManagerPick`, shared with SelectionTable); the ⋯ menu on a selected row then acts on all of
  them where the action allows it (`utils/popSelection.ts`). A plain click still picks ONE row.

  Highlight scope (footer): GLOBAL (globe) = highlights apply to every plot; LOCAL (pin) = only the
  active plot. The eye state reflects the current scope's highlight set. Draggable by its header
  (clamped on-screen via useFloatingPanel); collapsible body.
-->
<script setup lang="ts">
import { tooManyClustersToDraw, tooManyClustersText } from '../../utils/clusterLimit'
import { useObserverStore } from '../../stores/observer'
import { ref, computed, watch } from 'vue'
import { useGatingStore, type FlatPop } from '../../stores/gating'
import { useKiwiStore } from '../../stores/kiwi'
import { useLogStore } from '../../stores/log'
import { useProjectStore } from '../../stores/project'
import { useSettingsStore } from '../../stores/settings'
import CanvasSidePanel from './CanvasSidePanel.vue'
import CollapsibleSection from '../CollapsibleSection.vue'
import ConfirmButton from '../ConfirmButton.vue'
import TeleportPopover from '../TeleportPopover.vue'
import ColourPicker from '../ColourPicker.vue'
import { parseFilterValues, filterSummary } from '../../utils/filterPopForm'
import { termsToSpec, specToTerms, booleanSpecValid, booleanSummary,
         type BooleanTerm } from '../../utils/booleanPopForm'
import { popNameError, popPath, isInSubtree, nextClusterPopName, popDisplayLabels, rootLabel } from '../../utils/popName'
import { popPickGroups } from '../../utils/searchSelect'
import SearchSelect from '../SearchSelect.vue'
import { pooledNoteText } from '../../utils/popChanges'
import { claudeProposal } from '../../utils/authorStamp'
import { useInlineEdit } from '../../composables/useInlineEdit'
import { useWindowListener } from '../../composables/useKeepAlive'
// `PALETTES` is gone from here on purpose: the swatch is `ColourPicker` now, which owns the default
// palette. Only `DOT_R` is still needed, for the gate colour-by legend main added.
import { type VisProps, POPULATION_PALETTE } from '../../plots/plot'
import { emptyReadout, type PlotReadout } from '../../plots/plotReadout'
import { DOT_R } from '../../plots/density'
import { assignHistoryFor, recordStep, takeStep, toggleStep, writePlan, type Assign } from '../../utils/clusterAssignHistory'
import { clusterMeasure, clusterRunOf, isClusterPopType, isGatingPopType, clusterPopStale, clusterPopRunsMoved, claimsClusterIds, clusterPopIds } from '../../utils/clusterMeasure'
import { eyeKey, offPaths, popEyeOn, popTypeSwitch } from '../../utils/viewer/popEyes'
import { isTypingTarget } from '../../utils/typingTarget'
import { missingColumnsReason } from '../../utils/gatingCopyWarnings'
import { SEVERITY } from '../../lib/severity'
import { measureGroups, groupedCols, isTrackPopType } from '../../utils/measureGroups'
import { convertGateKind, otherGateKind } from '../../plots/gateGeometry'
import { allSelected, bulkTurnsOn, fileManagerPick } from '../../utils/tableSelection'
import { actionEnabled, actionTargets, deleteArmedTip, deleteCount, deletedTrackPops, moveTargetsFor, selectionRoots, sharedParent,
         SINGLE_ONLY_TIP, type PopAction } from '../../utils/popSelection'
import { contextAncestors, refinedBy, runLabel, type ClusterRun } from '../../utils/clusterRefine'
import ChipSelect, { type ChipOption } from '../ChipSelect.vue'
import { canAddTrackedChild, IS_TRACKED, TRACKED_CHILD_NAME, canAddMostlyPops } from '../../utils/trackedChild'

const AXIS_OPTIONS: ChipOption[] = [
  { value: 'zero', label: '', icon: 'pi pi-arrows-alt',     tip: 'Whole-dataset scale (origin at 0) — axis stays fixed across populations' },
  { value: 'auto', label: '', icon: 'pi pi-arrow-down-left', tip: 'Autoscale to the selected population' },
]

const props = withDefaults(defineProps<{
  selected: string
  highlighted: string[]            // pops highlighted in the current scope (global / active plot)
  scope: 'global' | 'local'
  lineWidth: number                // gate stroke width
  dotSize?: number                 // scatter dot radius (px) — the plot-side twin of "Viewer dots" below
  gateLabels: boolean              // show population names on gates
  axisFromZero: boolean            // axis origin at 0 vs autoscale
  popType?: string                 // 'flow' (default) | 'track' | 'clust' | 'trackclust'
  clusterIds?: number[]            // cluster mode: the tickable cluster IDs for the active suffix
  suffix?: string                  // cluster mode: which clusters.{suffix} new pops filter on
  runAt?: string                   // cluster mode: when that run ran — a pop picked on an older one is stale
  runsAt?: Record<string, string>  // cluster mode: when EVERY run ran — a compound pop reads more than one
  runs?: Record<string, ClusterRun> // cluster mode: every run's params + refine lineage (CLUSTER_REFINE_PLAN)
  // OPTIONAL plot-styling block: when a host canvas passes `vis`, the shared PlotOptions styling
  // controls render below the gate options (same knobs as the summary SeriesPicker). Omit → no block.
  vis?: VisProps
  readout?: PlotReadout            // the active plot's readout — which of those rows it reacts to
  docked?: boolean                 // fill a docked rail (Analysis board) instead of floating
  readonly?: boolean               // read-only surface (Analysis board): highlight only — no add / delete /
                                   // rename / recolour / cluster reassignment (project_analysis_canvas_readonly)
  // Manual-apply staging (opt-in). `null` (default) hides the toggle — same tri-state convention as
  // `CanvasSidePanel.manualApply`. Wired end-to-end via `usePopSelectionMode`; the host branches
  // its toggle handler on `manualApply` to write to `stagedSel` instead of the live selection.
  manualApply?: boolean | null
  hasStaged?: boolean
  stagedChangeCount?: number
  reloadable?: boolean | null      // forward to CanvasSidePanel — manual reload button (null = hide)
  // pops whose gate OUTLINE the host's plots don't draw (utils/hiddenGates.ts). Unset = the host has
  // no such choice, so the ⋯ menu offers no Hide gate. Independent of `highlighted` (the colour eye).
  hiddenGates?: string[]
}>(), { popType: 'flow', clusterIds: () => [], suffix: 'default', runs: () => ({}), vis: undefined, readout: emptyReadout, docked: false, readonly: false,
        manualApply: null, hasStaged: false, stagedChangeCount: 0, reloadable: null })
const emit = defineEmits<{
  'update:selected': [string]
  'update:scope': ['global' | 'local']
  'update:lineWidth': [number]
  'update:dotSize': [number]
  'update:gateLabels': [boolean]
  'update:axisFromZero': [boolean]
  'update:vis': [patch: Partial<VisProps>]
  'update:manualApply': [boolean]
  'apply:staged': []
  'discard:staged': []
  reload: []
  toggleHighlight: [string]
  setGatesHidden: [paths: string[], hidden: boolean]   // ⋯ → Hide gate / Show gate (display only)
  showDefiningPlot: [FlatPop]      // open the plot where this pop's gate was drawn
  refine: [FlatPop]                // cluster mode: sub-cluster this population (fills the task form)
  'update:suffix': [string]        // cluster mode: show another run (a refine run, or the one above)
}>()
const g = useGatingStore()
const kiwi = useKiwiStore()
const observer = useObserverStore()   // "Add to Kiwi" hides while AI is off (utils/aiSwitch.ts)
const log = useLogStore()
const projectStore = useProjectStore()
const settings = useSettingsStore()

// the gated image's set — keys the per-run assign history below
const viewerSetUid = computed(() => (g.imageUid ? projectStore.setUidOfImage(g.imageUid) : null) ?? '')

// edit-in-place, shared with the model vault and the tables (composables/useInlineEdit). Adopting it
// also fixed a real bug here: `@keyup.enter` and `@blur` both called `commitRename` straight through,
// so Enter renamed and the blur it caused ran the whole thing again.
const { draft: editName, isEditing, start: beginRenameAt, cancel: cancelRename, commit,
        focusInput } = useInlineEdit()
const beginRename = (p: FlatPop) => beginRenameAt(p.path, p.name)

// Pop colours use the shared `ColourPicker` (components/ColourPicker.vue), extracted from here when the
// browser volume viewer needed the same control. It owns the popover, the palette and the anchor, so the
// `colourPop`/`colourAnchor` bookkeeping this file used to carry is gone.

// cluster mode: clicking the selected row again deselects it, so the strip can be disarmed (gating keeps a selection)
function pick(p: FlatPop) {
  emit('update:selected', clusterMode.value && p.path === props.selected ? '' : p.path)
}

const commitRename = (p: FlatPop) => commit(p.path, p.name, async name => {
  // reserved-prefix + same-list duplicate are caught here for instant feedback; a cross-pop-type
  // collision is rejected by the server (pop_name_conflict) and surfaced via the store's error toast.
  const err = popNameError(name, g.flat.map(x => x.name), { currentName: p.name })
  if (err) { log.error(err, { source: 'gating' }); return }
  if (name) await g.renamePop(p.path, name)
})
const isLit = (p: FlatPop) => props.highlighted.includes(p.path)
const fmtPct = (v?: number) => v == null ? '' : `${v.toFixed(1)}%`
const missingReason = (path: string) => missingColumnsReason(g.missingColumns[path], g.colLabel)
// a cluster pop picked on an earlier run under this name — the ids may now be other groups
// …or any other run a compound pop reads (`runAts`): its second run, re-run, regroups its ids too
const runStale = (p: FlatPop) => clusterMode.value &&
  (clusterPopStale(p.runAt, props.runAt) || clusterPopRunsMoved(p.runAts, props.runsAt).length > 0)
const RUN_STALE_TIP = 'Clustering re-run since — check its clusters, then click'

// Per-pop visibility. The viewer draws by its own per-pop eyes (`utils/viewer/popEyes.ts`) — `show`
// only seeds a pop it has never seen — so the button reads the eye and writes it (points + ribbons,
// for every image the mutation is replayed to), then `show` to match. The eye crosses to the pop-out
// through the bag channel before the write's refetch ping, and holds with the pop-out closed.
const viewerEyeOn = (p: FlatPop) => !g.imageUid ? p.show : popEyeOn(
  new Map([[g.valueName, settings.getPopEyes(g.imageUid, g.valueName)]]), g.valueName, g.popType, p.path, p.show)
// one write path for a single eye and for the "all" toggle: every eye first (one settings pass per
// image), then the pops' `show` — not undoable server-side (looking, not editing) — then ONE refresh
async function setViewer(pops: FlatPop[], on: boolean) {
  if (!pops.length) return
  const keys = pops.map(p => eyeKey(g.popType, p.path))
  for (const uid of [g.imageUid, ...g.mirrorUids]) {
    if (!uid) continue
    for (const layer of ['points', 'ribbons'] as const) {
      const eyes = { ...settings.getPopEyes(uid, g.valueName, layer) }
      for (const k of keys) eyes[k] = on
      settings.setPopEyes(uid, g.valueName, eyes, layer)
    }
    // the ribbon eyes' per-path projection, as the pop-out's `storeRibbonEyes` keeps it
    settings.setTrackPopHidden(uid, g.valueName, new Set(offPaths(settings.getPopEyes(uid, g.valueName, 'ribbons'))))
    // an eye under a switched-off population type draws nothing: turning a pop on turns its type on
    const sw = on ? popTypeSwitch(g.popType) : null, su = sw ? projectStore.setUidOfImage(uid) : null
    if (sw && su) settings.setPopVisible(su, sw, true)
  }
  // one write for every pop (one reply, one broadcast, one viewer refetch)
  await g.setPopsShown(pops.map(p => p.path), on)
  g.refreshOverlays()
}
const toggleViewer = (p: FlatPop) => setViewer([p], !viewerEyeOn(p))

// Hide gate (⋯): the outline only — the colour eye, the cells and the counts are untouched. The menu's
// pop decides the direction; on a multi-selection every selected pop that has a gate follows it.
const gateHidden = (p: FlatPop) => !!p.gate && !!props.hiddenGates?.includes(p.path)

// "All" row: one click instead of ticking every row. Mixed → the user's preference (`bulkTurnsOn`):
// clear first by default, or complete the set.
const allLit = computed(() => allSelected(visiblePops.value.map(p => p.path), props.highlighted))
const highlightTurnsOn = computed(() => bulkTurnsOn(visiblePops.value.filter(isLit).length,
                                                    visiblePops.value.length, settings.bulkToggleClearsFirst))
function toggleAllHighlight() {
  const on = highlightTurnsOn.value
  for (const p of visiblePops.value) if (isLit(p) !== on) emit('toggleHighlight', p.path)
}
const viewerPops = computed(() => visiblePops.value.filter(p => !p.transient))
const allViewerOn = computed(() => viewerPops.value.length > 0 && viewerPops.value.every(viewerEyeOn))
const viewerTurnsOn = computed(() => bulkTurnsOn(viewerPops.value.filter(viewerEyeOn).length,
                                                 viewerPops.value.length, settings.bulkToggleClearsFirst))
const toggleAllViewer = () => {
  const on = viewerTurnsOn.value
  return setViewer(viewerPops.value.filter(p => viewerEyeOn(p) !== on), on)
}

// ── Undo / redo ───────────────────────────────────────────────────────────────
// Hand-drawn gating (flow = cells, track = tracks): a gate you dragged or a population you deleted
// with its children is work you cannot get back. That history lives on the server — see the gating
// store — so its two flags are the server's answer, not a local guess. Cluster pops: a strip click
// can MOVE a cluster off another population, so those clicks get a client-side history.
// Read-only surfaces (the Analysis board) get nothing: they cannot mutate in the first place.
// Cluster pops get their own client-side history of strip clicks (see stepAssign below).
const historyMode = computed(() => !props.readonly && (isGatingPopType(props.popType) || clusterMode.value))
const canUndo = computed(() => clusterMode.value ? assignHistory.value.undo.length > 0 && !assignBusy.value : g.canUndo)
const canRedo = computed(() => clusterMode.value ? assignHistory.value.redo.length > 0 && !assignBusy.value : g.canRedo)
const undo = () => clusterMode.value ? stepAssign('undo') : g.undo()
const redo = () => clusterMode.value ? stepAssign('redo') : g.redo()
// Ctrl/⌘+Z and Ctrl/⌘+Shift+Z, the bindings every user already has in their fingers. Bound to the
// WINDOW, so it works with focus on the plot canvas where the gate was just dragged — hence the
// typing guard, or "z" in a rename field would undo the rename you are in the middle of typing.
function onKey(e: KeyboardEvent) {
  if (e.key === 'Escape' && multiCount.value > 1 && !isTypingTarget(e)) { clearMulti(); return }
  if (!historyMode.value || isTypingTarget(e)) return
  if (!(e.ctrlKey || e.metaKey) || e.key.toLowerCase() !== 'z') return
  e.preventDefault()
  if (e.shiftKey) { if (canRedo.value) redo() }
  else if (canUndo.value) undo()
}
// only while the page is visible: a hidden kept-alive page would undo on a tree you can't see
useWindowListener('keydown', onKey)

// ── Change a gate's SHAPE in place: rectangle ⇄ polygon ───────────────────────────────────────
// The POPULATION survives — same name, colour, children, place in the tree; only the geometry is
// rewritten (`pop/set-gate` → Julia `set_gate!`, which re-derives membership for it and everything
// below it). Before this the only way to turn a rectangle into a polygon was to delete the pop and
// redraw it, which took its children with it.
// rect → poly is LOSSLESS (the four corners, same region, same cells) so it fires on the first
// click; poly → rect is the vertices' BOUNDING BOX, which can only widen the gate, so that
// direction arms first (ConfirmButton `needs-confirm`). Geometry lives in gateGeometry.ts.
const convertTo = (p: FlatPop) => p.gate ? otherGateKind(p.gate.kind) : null
const convertIcon = (p: FlatPop) => convertTo(p) === 'polygon' ? 'pi pi-share-alt' : 'pi pi-stop'
// SHORT on purpose. This panel is ~250px and the button sits at the LEFT of the icon cluster, so a
// wide `.left` tooltip cannot fit beside it: the directive flips left → right → top → bottom and
// drops it onto a neighbouring row, hiding the controls there (docs/ui/COPY.md — a tooltip that covers the
// thing you were about to click). "Rectangle" already implies the bounding box; the widening is in
// docs/POPULATION.md, not in hover help.
const convertTip = (p: FlatPop) =>
  convertTo(p) === 'polygon' ? 'Convert to polygon' : 'Convert to rectangle'
async function convertGate(p: FlatPop) {
  const gate = p.gate && convertGateKind(p.gate)
  if (!gate) { log.error('This gate has no geometry to convert', { source: 'gating' }); return }
  await g.setGate(p.path, gate)
}

// ── Cluster mode (clust / trackclust): a population IS a set of cluster IDs (a filter on
// clusters.{suffix}). Instead of drawing gates, the user ticks cluster IDs into a pop here. A
// cluster belongs to AT MOST ONE pop (ticking it into B moves it off A) — mirrors old R
// setClusterForPop. Writes go set-wide via the store's mirrorUids. ────────────────────────────
const clusterMode = computed(() => isClusterPopType(props.popType))
// a tree mirrored to the run's other images counts over all of them (the store pools the stats) — say so
const pooledNote = computed(() => pooledNoteText(g.mirrorUids.length + 1, g.mirrorUids.length ? g.pooledCounted : 0))
const POP_PALETTE = POPULATION_PALETTE
// PER-RUN scoping (cluster mode): a run's populations are exactly the pops whose filter targets THIS
// run's `clusters.{suffix}` column. The store holds every run's pops for the segmentation in ONE
// sidecar (gating/{vn}__{popType}.json), so we scope to the active run here — switching the run
// (suffix) dropdown then shows that run's pops, not another run's. Non-cluster surfaces are unfiltered.
const visiblePops = computed<FlatPop[]>(() =>
  clusterMode.value
    ? g.flat.filter(p => p.filter?.measure === clusterMeasure(props.popType, props.suffix))
    : g.flat)
// REFINE TREE (docs/todo/CLUSTER_REFINE_PLAN.md): a refine run's populations sit under the population it
// refines, which belongs to ANOTHER run — so the rows are the run's own pops plus their ancestors, the
// ancestors shown as read-only context that switches to their run on click. Context rows never take part
// in ticking, highlighting or the "all" toggles (those read `visiblePops`).
const contextPaths = computed<Set<string>>(() => clusterMode.value
  ? contextAncestors(g.flat, visiblePops.value.map(p => p.path)) : new Set())
const treePops = computed<FlatPop[]>(() => {
  if (!contextPaths.value.size) return visiblePops.value
  const own = new Set(visiblePops.value.map(p => p.path))
  return g.flat.filter(p => own.has(p.path) || contextPaths.value.has(p.path))
})
const popRun = (p: FlatPop): string => clusterRunOf(props.popType, p.filter?.measure)
const refinedRuns = computed(() => refinedBy(props.runs))
const canRefine = computed(() => props.popType === 'clust' && !props.readonly)

// ── Multi-selection (ctrl/⌘-click, shift-click) ───────────────────────────────────────────────────
// The rows a bulk ⋯ action reaches. A plain click is unchanged — it picks the row the plots show —
// and restarts the selection at that row; a modified click only grows or shrinks the selection and
// leaves the plots alone. The active row seeds it, so ctrl-clicking a second row selects two.
// Transient (viewer) pops and read-only surfaces don't take part: nothing here acts on them.
const multiSel = ref<string[]>([])
let selAnchor: string | null = null
const selectablePaths = computed(() => visiblePops.value.filter(p => !p.transient).map(p => p.path))
// drop what left the list (deleted, renamed, another run's) so a stale path is never acted on
watch(selectablePaths, live => {
  const keep = multiSel.value.filter(x => live.includes(x))
  if (keep.length !== multiSel.value.length) multiSel.value = keep
  if (selAnchor && !live.includes(selAnchor)) selAnchor = null
})
const multiCount = computed(() => multiSel.value.length)
const isPicked = (p: FlatPop) => multiCount.value > 1 && multiSel.value.includes(p.path)
const clearMulti = () => { multiSel.value = []; selAnchor = null }
function onRowClick(p: FlatPop, e: MouseEvent) {
  const modified = e.shiftKey || e.ctrlKey || e.metaKey
  if (props.readonly || p.transient || !modified) {
    if (!p.transient && !props.readonly) { multiSel.value = [p.path]; selAnchor = p.path } else clearMulti()
    pick(p)
    return
  }
  const active = selectablePaths.value.includes(props.selected) ? props.selected : null
  const base = multiSel.value.length ? multiSel.value : active ? [active] : []
  const r = fileManagerPick(selectablePaths.value, base, selAnchor ?? active, p.path,
                            { shift: e.shiftKey, additive: e.ctrlKey || e.metaKey })
  multiSel.value = r.selected
  selAnchor = r.anchor
}
// no native text selection when shift-clicking a range (the browser's own shift-click)
function onRowMouseDown(e: MouseEvent) { if (e.shiftKey && !props.readonly) e.preventDefault() }
// the ids a pop OWNS — none for a `neq`/`gt` pop (clusterPopIds), never the ones it excludes
const popClusterIds = (p: FlatPop): number[] => clusterPopIds(p.filter)
// the ids a pop SELECTS among this run's clusters — what the cluster map paints for it (useClusterContext
// shownPopsFor): a `neq 3` pop selects every other id. Display only (hover light, row count), never ownership.
const popShownIds = (p: FlatPop): number[] => clusterPopIds(p.filter, props.clusterIds)
// the pops the strip assigns ids to: those that claim their values. A `neq`/`gt` pop can't be armed or
// rewritten by a tick — writing a ticked id list into it would keep its fun and invert the meaning.
const assignablePops = computed<FlatPop[]>(() => visiblePops.value.filter(p => p.filter && claimsClusterIds(p.filter)))
// a cluster ID belongs to at most one pop WITHIN the current run (scope to visiblePops so ticking is
// exclusive per run, not across runs that happen to share the segmentation's sidecar)
const clusterOwner = (id: number): FlatPop | undefined => visiblePops.value.find(p => popClusterIds(p).includes(id))

// every population of this run → its cluster IDs: the state the assignment history checks against
const currentAssign = (): Assign =>
  Object.fromEntries(assignablePops.value.map(p => [p.path, popClusterIds(p)]))
// write lists back, drops before gains so a cluster is never in two pops at once (server refuses that)
async function writeAssign(target: Assign) {
  for (const [path, values] of writePlan(currentAssign(), target)) await g.updatePop(path, { filter: { values } })
}

// a click: into `p` (moved off its current pop), or out of `p` if already there — one undo step
async function toggleCluster(p: FlatPop, id: number) {
  const step = toggleStep(currentAssign(), p.path, id)
  await writeAssign(step.after)
  recordStep(assignHistory.value, step)
}

// Undo / redo of the strip's clicks (utils/clusterAssignHistory.ts — why it is not the server's
// gating history). Keyed by run, so each run keeps its own steps.
const assignHistory = computed(() =>
  assignHistoryFor([viewerSetUid.value, g.valueName, props.popType, props.suffix].join('\u0000')))
const assignBusy = ref(false)
async function stepAssign(dir: 'undo' | 'redo') {
  if (assignBusy.value) return
  assignBusy.value = true
  try {
    const target = takeStep(assignHistory.value, dir, currentAssign())
    if (target) await writeAssign(target)
    else log.info('Populations changed since — nothing to ' + dir, { source: 'gating' })
  } finally { assignBusy.value = false }
}

async function addClusterPopulation() {
  if (!isClusterPopType(props.popType)) return
  // named for its run and numbered past every name in the segmentation, not just this run's
  const n = visiblePops.value.length
  const name = nextClusterPopName(props.suffix, props.popType, g.flat.map(p => p.name))
  await g.addClusterPop(name, props.suffix, POP_PALETTE[n % POP_PALETTE.length])
  // select the new pop so the strip's next click fills it — "add, then click clusters" in one go
  const made = [...visiblePops.value].reverse().find(p => p.name === name)
  if (made) pick(made)
}

// the shared strip's target: the selected row, if it is one of THIS run's cluster pops
const armedPop = computed(() => clusterMode.value
  ? assignablePops.value.find(p => p.path === props.selected) : undefined)
const hoverPath = ref<string | null>(null)
const hoverPop = computed(() => hoverPath.value ? visiblePops.value.find(p => p.path === hoverPath.value) : undefined)
// strip focus: the hovered row, else the selected (armed) one — so filling a pop keeps its clusters lit
const focusPop = computed(() => hoverPop.value ?? armedPop.value)
const isFocusLit = (id: number) => !!focusPop.value && popShownIds(focusPop.value).includes(id)
const isFocusDim = (id: number) => !!focusPop.value && !isFocusLit(id)
function chipStyle(id: number) {
  const o = clusterOwner(id)
  return o ? { background: o.colour, borderColor: o.colour, color: 'var(--cc-on-bright)' } : {}
}
function chipTip(id: number) {
  const o = clusterOwner(id), a = armedPop.value
  if (props.readonly) return o ? `In “${o.name}”` : 'In no population'
  if (!a) return o ? `In “${o.name}” — select a population to move it` : 'Select a population first'
  if (o?.path === a.path) return `Take out of “${a.name}”`
  return o ? `Move from “${o.name}” to “${a.name}”` : `Put into “${a.name}”`
}

// ── Filter-population form (Decision 15): define a pop by an AND-ed filter on ANY obs measure, for the
// current popType. Reuses pop/add (compound `conditions`). Aligned with the old populationUI.R dialog,
// modernised — colour is user-picked (not random) and it's the same Population underneath (badged, not
// a separate manager). ──
interface FpCond { measure: string; fun: string; values: string }
const FILTER_FUNS = ['gt', 'gte', 'lt', 'lte', 'eq', 'neq', 'in']
const showFilterForm = ref(false)
const fpEditPath = ref<string | null>(null)   // null → creating; a path → editing that filter pop
const fpName = ref('')
const fpParent = ref('root')
const fpColour = ref(POP_PALETTE[0])
const fpConds = ref<FpCond[]>([{ measure: '', fun: 'gt', values: '' }])
// measures: per-cell obs (regions/clusters/aggregate/hmm/speed…) + gateable var columns (intensities),
// headed by family (utils/measureGroups.ts — the same grouping the gate axis pickers use). Sorted
// WITHIN each family: one alphabetical run put `area` next to `cell_id` next to `mean_intensity_0`.
const filterGroups = computed(() => measureGroups({
  columns: [...g.columns].sort(), channels: g.channels,
  obsColumns: [...g.obsColumns].sort(), popType: g.popType }))
const filterMeasures = computed(() => groupedCols(filterGroups.value))
// Parent choices for the pop-defining forms (filter + combination). When EDITING, the pop's own
// subtree is excluded — moving a population under its own descendant is a cycle (Julia `move_pop!`
// rejects it; this never offers it). One helper, because both forms need exactly this list.
// As the tree picker (`popPickGroups`): every population dropdown indents, colours and counts the same.
const parentChoices = (exclude: string | null) => popPickGroups(visiblePops.value
  .filter(p => !p.transient && (!exclude || !isInSubtree(p.path, exclude))),
  { root: { value: 'root', label: rootLabel(isTrackPopType(g.popType)) }, count: p => g.stats[p]?.count })
const parentOptions = computed(() => parentChoices(fpEditPath.value))

function addFpCond() { fpConds.value.push({ measure: filterMeasures.value[0] ?? '', fun: 'gt', values: '' }) }
function removeFpCond(i: number) { fpConds.value.splice(i, 1) }

function resetFilterForm() {
  fpEditPath.value = null; fpName.value = ''; fpParent.value = 'root'
  fpColour.value = POP_PALETTE[0]; fpConds.value = [{ measure: '', fun: 'gt', values: '' }]
}
function openCreateFilter() { resetFilterForm(); showFilterForm.value = true }
// EDIT reuses the same form (nothing special about editing): pre-fill from the pop's stored filter.
function beginEditFilter(p: FlatPop) {
  const f = p.filter
  const conds = f?.conditions?.length ? f.conditions
    : (f ? [{ measure: f.measure, fun: f.fun, values: f.values }] : [])
  fpEditPath.value = p.path; fpName.value = p.name; fpParent.value = p.parent; fpColour.value = p.colour
  fpConds.value = conds.length
    ? conds.map(c => ({ measure: String(c.measure ?? ''), fun: String(c.fun ?? 'gt'),
        values: Array.isArray(c.values) ? c.values.join(', ') : (c.values == null ? '' : String(c.values)) }))
    : [{ measure: '', fun: 'gt', values: '' }]
  showFilterForm.value = true
}

async function submitFilterPop() {
  const name = fpName.value.trim()
  const conds = fpConds.value.filter(c => c.measure)
    .map(c => ({ measure: c.measure, fun: c.fun, values: parseFilterValues(c.fun, c.values) }))
  if (!conds.length) return
  const cur = fpEditPath.value ? visiblePops.value.find(p => p.path === fpEditPath.value) : undefined
  // reserved-prefix + duplicate (same list) checked here; cross-pop-type collision → server toast
  const nameErr = popNameError(name, g.flat.map(x => x.name), { currentName: cur?.name })
  if (nameErr) { log.error(nameErr, { source: 'gating' }); return }
  if (fpEditPath.value) {
    let path = fpEditPath.value
    await g.updateFilterPop(path, conds)                                   // conditions
    if (cur && cur.colour !== fpColour.value) await g.updatePop(path, { colour: fpColour.value })  // colour
    // rename and move BOTH change the path, so they go last and each one re-derives it for the next
    if (cur && name !== cur.name) { await g.renamePop(path, name); path = popPath(cur.parent, name) }
    if (cur && fpParent.value !== cur.parent) await g.movePop(path, fpParent.value)
  } else {
    await g.addFilterPop(name, fpParent.value, fpColour.value, conds)
  }
  resetFilterForm(); showFilterForm.value = false
}

// "Add tracked cells": the population's tracked cells as a filter child (`track_id > 0`), in its colour,
// so gates can be drawn under it. docs/todo/TRACK_SUBPOP_GATING_PLAN.md P4.
// On a multi-selection it reaches every selected population that can take one (one request, one undo).
const trackedTargets = computed(() => props.readonly ? []
  : menuPops.value.filter(p => canAddTrackedChild(p, g.flat, g.obsColumns, g.popType)))
async function addTrackedChildren() {
  const under = trackedTargets.value.map(p => ({ parent: p.path, colour: p.colour }))
  if (under.length === 1) await g.addFilterPop(TRACKED_CHILD_NAME, under[0].parent, under[0].colour, [IS_TRACKED])
  else if (under.length) await g.addFilterPopUnder(TRACKED_CHILD_NAME, under, [IS_TRACKED])
}

// "Add mostly populations": per sub-population, the parent's cells whose TRACK is mostly in it
// (TRACK_SUBPOP_GATING_PLAN P7) — one request for all of them
const canMostly = (p: FlatPop) => !props.readonly && !bulk.value && canAddMostlyPops(p, g.flat, g.obsColumns, g.popType)
const mostlyTip = (p: FlatPop) => `Tracks mostly in ${g.flat.find(c => c.path === p.trackClassOf)?.name ?? p.trackClassOf}`

// a hand-drawn gate vs a declarative filter pop (badge in the list)
const isFilterPop = (p: FlatPop) => !!p.filter && !p.gate
const popFilterSummary = (p: FlatPop) => filterSummary(p.filter, g.colLabel)

// ── Combined (boolean) populations (Decision 16) ──────────────────────────────────────────────
// A population defined by COMBINING others rather than by a shape on a plot: "positive for nuc-GFP
// or mem-TOM", "double positive but not CD169". No single 2D gate can express either — before this
// the answer was to draw one gate and re-gate its children by hand. Same form creates and edits, as
// the filter form does; each term carries its own is / is not.
const showBoolForm = ref(false)
const bpEditPath = ref<string | null>(null)     // null → creating; a path → editing that pop
const bpName = ref('')
const bpParent = ref('root')
const bpColour = ref(POP_PALETTE[0])
const bpOp = ref<'and' | 'or'>('or')
const bpTerms = ref<BooleanTerm[]>([{ path: '', negate: false }])
// What can be combined: any real population except the one being edited and its own subtree (which
// depends on it, so combining it would be a loop the server rejects) and the transient viewer pop.
const boolTermOptions = computed(() => popPickGroups(visiblePops.value
  .filter(p => !p.transient && (!bpEditPath.value || !isInSubtree(p.path, bpEditPath.value))),
  { count: p => g.stats[p]?.count }))
const boolParentOptions = computed(() => parentChoices(bpEditPath.value))
// a path → the population's own name, for the summary line (paths get long and the leaf is the name)
// a combined pop's terms can come from anywhere in the tree: two sharing a name are named apart
const flatLabels = computed(() => popDisplayLabels(g.flat.map(x => x.path), q => g.flat.find(x => x.path === q)?.name))
const popLabel = (path: string) => flatLabels.value.get(path) ?? path

function addBoolTerm() { bpTerms.value.push({ path: '', negate: false }) }
function removeBoolTerm(i: number) { bpTerms.value.splice(i, 1) }
function resetBoolForm() {
  bpEditPath.value = null; bpName.value = ''; bpParent.value = 'root'
  bpColour.value = POP_PALETTE[0]; bpOp.value = 'or'; bpTerms.value = [{ path: '', negate: false }]
}
// `seed` = the ⋯ → "Combine with…" entry: the row you opened the menu on becomes the first term and
// its parent the new pop's parent, so the common case is two clicks and a second population.
// One form at a time: opening either (create button or ⋯ → Edit) closes the other. Done here rather
// than at the four open sites so a future opener can't forget it.
watch(showFilterForm, on => { if (on) showBoolForm.value = false })
watch(showBoolForm, on => { if (on) showFilterForm.value = false })
// A multi-selection seeds every selected population as a term (and an empty one only when it is
// just the one), under the parent they share, else all cells.
function openCreateBool(seed: FlatPop[] = []) {
  resetBoolForm()
  if (seed.length) {
    bpTerms.value = [...seed.map(p => ({ path: p.path, negate: false })),
                     ...(seed.length === 1 ? [{ path: '', negate: false }] : [])]
    bpParent.value = sharedParent(seed, seed.map(p => p.path))
  }
  showBoolForm.value = true
}
function beginEditBool(p: FlatPop) {
  bpEditPath.value = p.path; bpName.value = p.name; bpParent.value = p.parent; bpColour.value = p.colour
  bpOp.value = p.boolean?.op === 'and' ? 'and' : 'or'
  const terms = specToTerms(p.boolean)
  bpTerms.value = terms.length ? terms : [{ path: '', negate: false }]
  showBoolForm.value = true
}

async function submitBoolPop() {
  const name = bpName.value.trim()
  const spec = termsToSpec(bpOp.value, bpTerms.value)
  if (!booleanSpecValid(spec)) return
  const cur = bpEditPath.value ? visiblePops.value.find(p => p.path === bpEditPath.value) : undefined
  const nameErr = popNameError(name, g.flat.map(x => x.name), { currentName: cur?.name })
  if (nameErr) { log.error(nameErr, { source: 'gating' }); return }
  if (bpEditPath.value) {
    let path = bpEditPath.value
    await g.updateBooleanPop(path, spec)
    if (cur && cur.colour !== bpColour.value) await g.updatePop(path, { colour: bpColour.value })
    // rename and move BOTH change the path, so they go last and each re-derives it for the next —
    // and the server rewrites every reference to this pop along with it.
    if (cur && name !== cur.name) { await g.renamePop(path, name); path = popPath(cur.parent, name) }
    if (cur && bpParent.value !== cur.parent) await g.movePop(path, bpParent.value)
  } else {
    await g.addBooleanPop(name, bpParent.value, bpColour.value, spec)
  }
  resetBoolForm(); showBoolForm.value = false
}

const isBoolPop = (p: FlatPop) => !!p.boolean
const popBoolSummary = (p: FlatPop) => booleanSummary(p.boolean, popLabel)

// ── Row actions overflow menu (⋯) ────────────────────────────────────────────────────────────
// Same shape as the image table's per-image menu (TeleportPopover + the shared `.cc-actions-*`
// utilities in style.css). The row keeps only what the user toggles WHILE reading it — colour,
// highlight, viewer visibility — and everything episodic (rename, convert the gate, open its plot,
// re-parent, delete) moves in here. This panel is ~250px wide, so each icon added to a row came
// straight out of the name and the count; the actions were also outgrowing what fits beside them.
const actionsPath   = ref<string | null>(null)
const actionsAnchor = ref<HTMLElement | null>(null)   // the clicked ⋯ button (drives placement)
const actionsPop    = computed(() => actionsPath.value
  ? (visiblePops.value.find(p => p.path === actionsPath.value) ?? null) : null)
const actionsOpen   = computed({ get: () => actionsPath.value !== null,
                                 set: v => { if (!v) closeActions() } })
function closeActions() { actionsPath.value = null; moveMode.value = false }
function openActions(p: FlatPop, e: MouseEvent) {
  if (actionsPath.value === p.path) { closeActions(); return }
  actionsAnchor.value = e.currentTarget as HTMLElement
  moveMode.value = false
  actionsPath.value = p.path
}
// run the chosen action, THEN close — the item closures read `actionsPop`, which is derived from
// `actionsPath`, so closing first would null it out from under them (the ImageTable menu's ordering).
function runAction(fn: () => void) { fn(); closeActions() }
// how many populations sit BELOW this one — what "delete" takes with it, and what "delete children"
// removes on its own.
const childCount = (p: FlatPop) => g.flat.filter(x => x.path.startsWith(p.path + '/')).length

// ── Move (re-parent) ──────────────────────────────────────────────────────────────────────────
// A pop's cells are its own gate ∩ its parent's, so re-parenting RE-DERIVES membership: lifting a
// population out of a QC gate re-evaluates it against all cells, keeping the gate, the children and
// the colours. Before this the only way there was to delete and redraw the whole branch.
// "Move under…" reuses the SAME popover rather than opening a second one: the choice is a list of
// populations, which is exactly what a menu renders.
const moveMode = ref(false)
// every pop except the ones being moved, their own subtrees (that would be a cycle), the transient
// viewer selection (never persisted, so it can't parent anything) and a parent they all already have.
const moveTargets = computed<string[]>(() => actionsPop.value ? moveTargetsFor(visiblePops.value, menuPaths.value) : [])
function moveTo(target: string) {
  const paths = selectionRoots(menuPaths.value)
  closeActions()
  if (paths.length === 1) g.movePop(paths[0], target)
  else if (paths.length) g.movePops(paths, target)
}

// ── What the ⋯ menu acts on: the multi-selection when it was opened on one of its rows ─────────
// Which actions reach more than one population, and why, is `MULTI_ACTIONS` (utils/popSelection.ts);
// the rest stay in the menu, disabled with a one-line reason, so the menu never changes shape.
const menuPaths = computed<string[]>(() => actionsPath.value
  ? actionTargets(multiSel.value, actionsPath.value, selectablePaths.value) : [])
const menuPops  = computed<FlatPop[]>(() => visiblePops.value.filter(p => menuPaths.value.includes(p.path)))
const bulk      = computed(() => menuPaths.value.length > 1)
const can       = (a: PopAction) => actionEnabled(a, menuPaths.value.length)
const onlyTip   = (a: PopAction) => can(a) ? '' : SINGLE_ONLY_TIP
const gatedMenuPaths = computed(() => menuPops.value.filter(p => p.gate && !p.transient).map(p => p.path))
const toggleMenuGatesHidden = () => {
  if (actionsPop.value) emit('setGatesHidden', gatedMenuPaths.value, !gateHidden(actionsPop.value))
}
// over the WHOLE map, not the listed rows: in cluster mode a pop's child can be on another measure
// (not listed), and the server's cascade takes it all the same — the label must count it
const deleteTotal = computed(() => deleteCount(g.flat, menuPaths.value))
// The pops a delete takes that made tracks: the tracks stay in the cell table, but nothing draws them
// as ribbons until the next tracking run, so the armed click says so (a warning on the click you
// already make — a delete is undoable, so it never blocks the way a combination's term does).
const deleteTrackTip = computed(() => deleteArmedTip(
  deletedTrackPops(g.flat, menuPaths.value, g.trackSources), actionsPath.value ?? undefined))
const deleteBelowTrackTip = computed(() => deleteArmedTip(
  actionsPath.value ? deletedTrackPops(g.flat, [actionsPath.value], g.trackSources, true) : []))
function deleteMenuPops() {
  const paths = selectionRoots(menuPaths.value)
  if (paths.length === 1) g.deletePop(paths[0])
  else if (paths.length) g.deletePops(paths)
}
function addMenuPopsToKiwi() {
  for (const p of menuPops.value)
    kiwi.addRef({ kind: 'population', imageUid: g.imageUid!, valueName: g.valueName, popPath: p.path })
}
</script>

<template>
  <CanvasSidePanel :count="visiblePops.length" :note="pooledNote" note-tip="Counts summed over these images" :scope="scope" :vis="vis" :readout="readout" :docked="docked"
                        :manual-apply="manualApply" :has-staged="hasStaged"
                        :staged-change-count="stagedChangeCount" :reloadable="reloadable"
                        @update:scope="emit('update:scope', $event)" @update:vis="emit('update:vis', $event)"
                        @update:manualApply="emit('update:manualApply', $event)"
                        @apply:staged="emit('apply:staged')" @discard:staged="emit('discard:staged')"
                        @reload="emit('reload')" list-key="popManager.populations">
    <!-- ── population list (default slot; the shell's header chevron folds it) ── -->
      <!-- cluster mode: pops are made here (no gate to draw), then clusters ticked into them -->
      <div v-if="clusterMode && !readonly" class="pm-add cc-row cc-row-tight">
        <button class="pm-add-btn" data-guide="popmanager.addClusterPop" @click="addClusterPopulation"
                v-tooltip.bottom="'Create a population, then tick cluster IDs into it'">
          <i class="pi pi-plus" /> Add population
        </button>
        <span class="pm-add-spacer" />
          <button class="pm-icon cc-btn cc-btn-bare cc-btn-icon" :disabled="!canUndo"
                  v-tooltip.bottom="'Undo (Ctrl+Z)'" @click="undo()">
            <i class="pi pi-undo" />
          </button>
          <button class="pm-icon pm-redo cc-btn cc-btn-bare cc-btn-icon" :disabled="!canRedo"
                  v-tooltip.bottom="'Redo (Ctrl+Shift+Z)'" @click="redo()">
            <i class="pi pi-undo" />
          </button>
      </div>

      <!-- Filter + Combine + history in one row, `+[icon]` compact form — matches `+ Plot` / `+ Pairs`
           in the gating toolbar. Two labelled rows was a whole extra bar of
           height for a control the user reaches for once per pop, and the icons are what a repeat
           user reads for anyway (pi-filter = filter pop, pi-link = combined pop).
           Decision 15: filter pop = AND-ed filter on any obs measure. Same form creates AND edits.
           Decision 16: combined pop = "nuc-GFP OR mem-TOM", which no single 2D gate can draw.  -->
      <div v-if="!readonly && !clusterMode" class="pm-add cc-row cc-row-tight">
        <button class="pm-add-icon cc-btn cc-btn-ghost" :class="{ 'cc-btn-on cc-btn-on-tint': showFilterForm }"
                :aria-pressed="showFilterForm"
                @click="showFilterForm ? (showFilterForm = false) : openCreateFilter()"
                v-tooltip.bottom="'New filter population'" aria-label="New filter population">
          <i class="pi pi-plus" /><i class="pi pi-filter" />
        </button>
        <button class="pm-add-icon cc-btn cc-btn-ghost" :class="{ 'cc-btn-on cc-btn-on-tint': showBoolForm }"
                :aria-pressed="showBoolForm"
                @click="showBoolForm ? (showBoolForm = false) : openCreateBool()"
                v-tooltip.bottom="'Combine populations'" aria-label="Combine populations">
          <i class="pi pi-plus" /><i class="pi pi-link" />
        </button>
        <!-- Undo/redo for hand-drawn gating. In this bar rather than a bar of their own: the panel is
             the document these act on. -->
        <template v-if="historyMode">
          <span class="pm-add-spacer" />
          <button class="pm-icon cc-btn cc-btn-bare cc-btn-icon" :disabled="!canUndo"
                  v-tooltip.bottom="'Undo (Ctrl+Z)'" @click="undo()">
            <i class="pi pi-undo" />
          </button>
          <button class="pm-icon pm-redo cc-btn cc-btn-bare cc-btn-icon" :disabled="!canRedo"
                  v-tooltip.bottom="'Redo (Ctrl+Shift+Z)'" @click="redo()">
            <i class="pi pi-undo" />
          </button>
        </template>
      </div>
      <div v-if="showFilterForm && !readonly && !clusterMode" class="pm-ff">
        <div class="pm-ff-title">{{ fpEditPath ? 'Edit filter population' : 'New filter population' }}</div>
        <div class="pm-ff-head">
          <input v-model="fpName" class="pm-ff-name" placeholder="Population name"
                 v-tooltip.top="'Name for the new population'" />
          <ColourPicker v-model="fpColour" />
        </div>
        <label class="pm-ff-row cc-muted cc-fs-xs">Under
          <SearchSelect v-model="fpParent" :groups="parentOptions" aria-label="Parent population"
                        v-tooltip.top="'Parent population — its cells are the ones this filters'" />
        </label>
        <div v-for="(c, i) in fpConds" :key="i" class="pm-ff-cond cc-muted cc-fs-xs">
          <select v-model="c.measure" class="pm-ff-measure" v-tooltip.top="'Measure this condition filters on'">
            <option value="" disabled>measure…</option>
            <optgroup v-for="grp in filterGroups" :key="grp.title" :label="grp.title">
              <option v-for="m in grp.cols" :key="m" :value="m">{{ g.colLabel(m) }}</option>
            </optgroup>
          </select>
          <select v-model="c.fun" class="pm-ff-fun" v-tooltip.top="'How the measure is compared'">
            <option v-for="f in FILTER_FUNS" :key="f" :value="f">{{ f }}</option>
          </select>
          <input v-model="c.values" class="pm-ff-vals" :placeholder="c.fun === 'in' ? 'a, b, c' : 'value'"
                 v-tooltip.top="'Value to compare against; comma-separated for in'" />
          <button v-if="fpConds.length > 1" class="pm-icon cc-btn cc-btn-bare cc-btn-icon" @click="removeFpCond(i)" v-tooltip.left="'Remove condition'">
            <i class="pi pi-times" />
          </button>
        </div>
        <div class="pm-ff-actions">
          <button class="pm-ff-cond-add" @click="addFpCond"><i class="pi pi-plus" /> AND condition</button>
          <span class="pm-ff-spacer" />
          <button class="pm-ff-cancel" @click="showFilterForm = false; resetFilterForm()">Cancel</button>
          <button class="pm-add-btn" :disabled="!fpName.trim() || !fpConds.some(c => c.measure)"
                  @click="submitFilterPop">{{ fpEditPath ? 'Save' : 'Create' }}</button>
        </div>
      </div>

      <!-- combined-population form (Decision 16): pick the populations, say how they combine, and
           mark any that must NOT be in it. Same form creates and edits (bpEditPath). -->
      <div v-if="showBoolForm && !readonly && !clusterMode" class="pm-ff">
        <div class="pm-ff-title">{{ bpEditPath ? 'Edit combined population' : 'New combined population' }}</div>
        <div class="pm-ff-head">
          <input v-model="bpName" class="pm-ff-name" placeholder="Population name"
                 v-tooltip.top="'Name for the new population'" />
          <ColourPicker v-model="bpColour" />
        </div>
        <!-- parent + operator on ONE line: two short selects, and the sentence reads across them
             ("Under (all cells), in any of"). `cc-row-group` keeps each label with its own select if
             a long parent path pushes the pair onto a second line. -->
        <div class="cc-row cc-row-tight cc-muted cc-fs-xs">
          <label class="cc-row-group pm-ff-parent">Under
            <SearchSelect v-model="bpParent" :groups="boolParentOptions" aria-label="Parent population"
                          v-tooltip.top="'Parent population — the cells this combination is drawn from'" />
          </label>
          <label class="cc-row-group">, in
            <select v-model="bpOp" v-tooltip.top="'How the included populations combine'">
              <option value="or">any of</option>
              <option value="and">all of</option>
            </select>
          </label>
        </div>
        <div v-for="(t, i) in bpTerms" :key="i" class="pm-ff-cond cc-muted cc-fs-xs">
          <select v-model="t.negate" class="pm-ff-neg" v-tooltip.top="'Must be in it, or must not'">
            <option :value="false">is</option>
            <option :value="true">is not</option>
          </select>
          <SearchSelect v-model="t.path" class="pm-ff-measure" :groups="boolTermOptions" placeholder="population…"
                        aria-label="Population to combine" v-tooltip.top="'Population to combine'" />
          <button v-if="bpTerms.length > 1" class="pm-icon cc-btn cc-btn-bare cc-btn-icon"
                  @click="removeBoolTerm(i)" v-tooltip.left="'Remove'">
            <i class="pi pi-times" />
          </button>
        </div>
        <div class="pm-ff-actions">
          <button class="pm-ff-cond-add" @click="addBoolTerm"><i class="pi pi-plus" /> population</button>
          <span class="pm-ff-spacer" />
          <button class="pm-ff-cancel" @click="showBoolForm = false; resetBoolForm()">Cancel</button>
          <button class="pm-add-btn" :disabled="!bpName.trim() || !bpTerms.some(t => t.path)"
                  @click="submitBoolPop">{{ bpEditPath ? 'Save' : 'Create' }}</button>
        </div>
      </div>

      <!-- cluster mode: ONE shared strip of the run's clusters, each chip coloured by the population that
           holds it (white = in none). Clicking puts the cluster into the SELECTED population row (or takes
           it out, if it is already there).
           The hovered row (else the selected one) lights its clusters here. -->
      <div v-if="clusterMode && visiblePops.length" class="pm-clusters" data-guide="popmanager.clusterChips">
        <div class="pm-clusters-head cc-fs-2xs">
          <template v-if="readonly">Clusters</template>
          <template v-else-if="armedPop">Click to put into <b :style="{ color: armedPop.colour }">{{ armedPop.name }}</b>
            <button class="cc-btn cc-btn-bare cc-btn-icon cc-btn-micro pm-disarm" v-tooltip.bottom="'Deselect'"
                    @click.stop="emit('update:selected', '')"><i class="pi pi-times" /></button></template>
          <template v-else>Select a population, then click clusters</template>
        </div>
        <span v-if="tooManyClustersToDraw(props.clusterIds.length)" class="pm-chip-empty cc-empty-inline cc-fs-2xs">
          {{ tooManyClustersText(props.clusterIds.length) }}</span>
        <div v-else class="pm-chip-grid cc-row cc-row-tight">
          <button v-for="id in props.clusterIds" :key="id" class="pm-chip"
                  :class="{ on: !!clusterOwner(id), ro: readonly || !armedPop, lit: isFocusLit(id), dim: isFocusDim(id) }"
                  :disabled="readonly || !armedPop"
                  :style="chipStyle(id)"
                  v-tooltip.bottom="chipTip(id)"
                  @click.stop="armedPop && !readonly && toggleCluster(armedPop, id)">{{ id }}</button>
        </div>
        <span v-if="!props.clusterIds.length" class="pm-chip-empty cc-empty-inline cc-fs-2xs">no clusters at this suffix</span>
      </div>

      <div v-if="!visiblePops.length" class="pm-empty cc-muted">
        {{ clusterMode ? 'No populations yet — add one, then tick clusters into it.' : 'No populations yet — draw a gate.' }}
      </div>

      <!-- a multi-selection (ctrl/⌘- or shift-click): how many, and the way out. The ⋯ menu of any
           selected row acts on all of them. -->
      <div v-if="multiCount > 1" class="pm-multi cc-row cc-row-tight cc-fs-2xs cc-muted">
        <span>{{ multiCount }} selected</span>
        <button class="cc-btn cc-btn-bare cc-btn-icon cc-btn-micro" v-tooltip.bottom="'Clear selection (Esc)'"
                aria-label="Clear selection" @click.stop="clearMulti"><i class="pi pi-times" /></button>
      </div>

      <!-- "All" row: the eye + viewer toggles for every population at once, in the rows' own columns.
           Only worth its height once there is more than one row to tick. -->
      <div v-if="visiblePops.length > 1" class="pm-row pm-allrow" data-guide="popmanager.allToggles">
        <span class="pm-name cc-fs-2xs cc-muted">All populations</span>
        <button class="pm-icon cc-btn cc-btn-bare cc-btn-icon" :class="{ lit: allLit }"
                v-tooltip.left="highlightTurnsOn ? 'Highlight all on plots' : 'Hide all on plots'"
                @click.stop="toggleAllHighlight">
          <i :class="allLit ? 'pi pi-eye' : 'pi pi-eye-slash'" />
        </button>
        <button v-if="viewerPops.length" class="pm-icon cc-btn cc-btn-bare cc-btn-icon" :class="{ lit: allViewerOn }"
                v-tooltip.left="viewerTurnsOn ? 'Show all in viewer' : 'Hide all in viewer'"
                @click.stop="toggleAllViewer">
          <i class="pi pi-images" />
        </button>
        <span class="pm-icon pm-allrow-pad cc-btn cc-btn-bare cc-btn-icon" aria-hidden="true"><i class="pi pi-ellipsis-h" /></span>
      </div>

      <template v-for="p in treePops" :key="p.path">
        <div v-if="contextPaths.has(p.path)" class="pm-row pm-context"
             :style="{ paddingLeft: 6 + p.depth * 14 + 'px' }"
             v-tooltip.bottom="'Show its run'" @click="popRun(p) && emit('update:suffix', popRun(p))">
          <i class="pi pi-circle-fill pm-context-dot" :style="{ color: p.colour }" />
          <span class="pm-name">{{ p.name }}</span>
          <span class="pm-ncl cc-fs-2xs">{{ runLabel(popRun(p), runs[popRun(p)]) }}</span>
        </div>
        <div v-else class="pm-row" data-guide="popmanager.row"
             :class="{ active: p.path === props.selected, picked: isPicked(p), transient: p.transient }"
             :style="{ paddingLeft: 6 + p.depth * 14 + 'px' }"
             @mouseenter="hoverPath = p.path" @mouseleave="hoverPath = null"
             @mousedown="onRowMouseDown" @click="onRowClick(p, $event)">
          <!-- `.bottom`, not `.left`: this marker is the row's LEFTMOST element, so there is never room
               beside it and the flip drops the tip somewhere it covers a pop row. The injected viewer
               pop is always the last root child, so below it is the panel edge, not a control. The row
               already reads "Viewer selection" — the tip carries only what the label can't. -->
          <i v-if="p.transient" class="pi pi-map-marker pm-viewer"
             v-tooltip.bottom="'Temporary — not saved'" :style="{ color: p.colour }" />
          <ColourPicker
            v-else :model-value="p.colour" :disabled="readonly || p.transient"
            @update:model-value="c => g.updatePop(p.path, { colour: c })"
          />

          <!-- rename lives in the ⋯ menu, not on a double-click of the name: the first click of a
               double-click also picks the row, so renaming re-parented the active plot. -->
          <span v-if="!isEditing(p.path)" class="pm-name">{{ p.name }}</span>
          <input v-else class="pm-rename" v-model="editName" :ref="focusInput"
                 v-tooltip.top="'Enter to save the new name'"
                 @keyup.enter="commitRename(p)" @keyup.esc="cancelRename"
                 @blur="commitRename(p)" @click.stop />

          <!-- filter pops are badged (vs hand-drawn gates); the badge is the EDIT affordance (click →
               open the same form pre-filled). Read-only surfaces show a static badge. Tooltip = predicate. -->
          <button v-if="isFilterPop(p) && !readonly && !p.transient" type="button"
                  class="pm-icon cc-btn cc-btn-bare cc-btn-icon pm-filter-badge" v-tooltip.top="`Edit: ${popFilterSummary(p)}`"
                  @click.stop="beginEditFilter(p)"><i class="pi pi-filter" /></button>
          <i v-else-if="isFilterPop(p)" class="pi pi-filter pm-filter-badge"
             v-tooltip.top="popFilterSummary(p)" />

          <!-- combined pops carry the same kind of badge, and it is likewise the EDIT affordance —
               the tooltip is the combination itself, which is the only way to read it from the list. -->
          <button v-if="isBoolPop(p) && !readonly && !p.transient" type="button"
                  class="pm-icon cc-btn cc-btn-bare cc-btn-icon pm-filter-badge pm-bool-badge"
                  v-tooltip.top="`Edit: ${popBoolSummary(p)}`"
                  @click.stop="beginEditBool(p)"><i class="pi pi-link" /></button>
          <i v-else-if="isBoolPop(p)" class="pi pi-link pm-filter-badge pm-bool-badge"
             v-tooltip.top="popBoolSummary(p)" />

          <!-- a "mostly <child>" pop: its cells are the parent's tracks classed as that child -->
          <i v-if="p.trackClassOf" class="pi pi-share-alt pm-filter-badge" v-tooltip.top="mostlyTip(p)" />

          <!-- a gate Claude proposed (observer add_gate) — the same ✦ that marks Claude's work elsewhere -->
          <i v-if="claudeProposal(p.createdBy)" class="pi pi-sparkles pm-filter-badge pm-claude-badge"
             v-tooltip.top="claudeProposal(p.createdBy, p.updatedBy)"
             :aria-label="claudeProposal(p.createdBy, p.updatedBy)" />

          <!-- its gate outline is hidden on the plots (⋯ → Show gate brings it back) -->
          <i v-if="gateHidden(p)" class="pi pi-eye-slash pm-filter-badge pm-gate-hidden"
             v-tooltip.top="'Gate hidden on plots'" aria-label="Gate hidden on plots" />

          <!-- why a pop reads 0 here: a column its gate/filter (or an ancestor's) reads is not in this
               image's table, e.g. `clusters.<run>` after a gating copy (#1769). Shape + colour, tip = the reason. -->
          <i v-if="missingReason(p.path)" class="pi pm-missing-col" :class="SEVERITY.warn.icon"
             :style="{ color: SEVERITY.warn.color }" v-tooltip.left="missingReason(p.path)"
             :aria-label="missingReason(p.path)" />
          <button v-if="runStale(p) && !readonly" type="button" class="pm-icon cc-btn cc-btn-bare cc-btn-icon"
                  v-tooltip.left="RUN_STALE_TIP" :aria-label="RUN_STALE_TIP" @click.stop="g.confirmClusterRun(p.path)">
            <i class="pi pm-missing-col" :class="SEVERITY.warn.icon" :style="{ color: SEVERITY.warn.color }" /></button>
          <i v-else-if="runStale(p)" class="pi pm-missing-col" :class="SEVERITY.warn.icon"
             :style="{ color: SEVERITY.warn.color }" v-tooltip.left="'Clustering re-run since — check its clusters'" />
          <span v-if="clusterMode && p.filter" class="pm-ncl cc-fs-2xs" v-tooltip.left="popShownIds(p).join(', ') || 'No clusters yet'">
            {{ popShownIds(p).length }} cl</span>
          <button v-if="refinedRuns[p.path]" class="pm-icon cc-btn cc-btn-bare cc-btn-icon"
                  v-tooltip.left="`Refined in ${refinedRuns[p.path].join(', ')}`"
                  @click.stop="emit('update:suffix', refinedRuns[p.path][0])">
            <i class="pi pi-angle-double-down" /></button>
          <span class="pm-stat" v-tooltip.left="'cells · % of parent'">
            {{ g.stats[p.path]?.count ?? '–' }}
            <small>{{ fmtPct(g.stats[p.path]?.pctParent) }}</small>
          </span>

          <!-- these `.left` tips are kept SHORT: this panel is ~250px, so a wide tooltip can't fit
               beside an icon and the flip drops it onto the row below (docs/ui/COPY.md). -->
          <button class="pm-icon cc-btn cc-btn-bare cc-btn-icon" :class="{ lit: isLit(p) }"
                  v-tooltip.left="isLit(p) ? 'Hide colour on plots' : 'Highlight colour on plots'"
                  @click.stop="emit('toggleHighlight', p.path)">
            <i :class="isLit(p) ? 'pi pi-eye' : 'pi pi-eye-slash'" />
          </button>
          <button v-if="!p.transient" class="pm-icon cc-btn cc-btn-bare cc-btn-icon" :class="{ lit: viewerEyeOn(p) }"
                  v-tooltip.left="viewerEyeOn(p) ? 'Hide in viewer' : 'Show in viewer'"
                  @click.stop="toggleViewer(p)">
            <i class="pi pi-images" />
          </button>
          <!-- everything episodic (rename, gate shape, its plot, move, delete) is one ⋯ menu — same pattern
               as the image table's row menu. Read-only surfaces keep only the gate's plot. -->
          <button v-if="!readonly || !!p.gate" class="pm-icon pm-actions-btn cc-btn cc-btn-bare cc-btn-icon"
                  :class="{ on: actionsPath === p.path }" v-tooltip.left="'More'"
                  @click.stop="openActions(p, $event)">
            <i class="pi pi-ellipsis-h" />
          </button>
        </div>

      </template>

      <!-- ⋯ row menu — the per-population actions that don't fit beside the row. Shares the
           `.cc-actions-*` utilities with the image table's menu. -->
      <TeleportPopover v-model="actionsOpen" :anchor="actionsAnchor" placement="bottom-end" flush>
        <div v-if="actionsPop" class="cc-actions-menu pm-actions">
          <!-- MOVE: the same popover becomes the parent list (the choice IS a list of populations) -->
          <template v-if="moveMode">
            <div class="cc-actions-head">Move {{ bulk ? `${menuPaths.length} populations` : `“${actionsPop.name}”` }} under</div>
            <button v-for="t in moveTargets" :key="t" class="cc-actions-item pm-move-target"
                    @click.stop="moveTo(t)">{{ t === 'root' ? rootLabel(isTrackPopType(g.popType)) : t }}</button>
            <div v-if="!moveTargets.length" class="cc-actions-head">nowhere else to put it</div>
          </template>
          <template v-else>
            <!-- a multi-selection: say what the menu acts on. Single-only actions stay, disabled with
                 the reason (aria-disabled, not `disabled`: a disabled button shows no tooltip). -->
            <div v-if="bulk" class="cc-actions-head pm-bulk-head">{{ menuPaths.length }} populations</div>
            <button v-if="observer.ai.enabled && !actionsPop.transient && g.imageUid && g.valueName" class="cc-actions-item"
                    @click.stop="runAction(addMenuPopsToKiwi)">
              <i class="pi pi-at" /> Add to Kiwi
            </button>
            <button v-if="actionsPop.gate" class="cc-actions-item" :aria-disabled="!can('plot')"
                    v-tooltip.right="onlyTip('plot')"
                    @click.stop="can('plot') && runAction(() => emit('showDefiningPlot', actionsPop!))">
              <i class="pi pi-search" /> Show the gate's plot
            </button>
            <button v-if="actionsPop.gate && hiddenGates && !actionsPop.transient" class="cc-actions-item pm-hide-gate"
                    @click.stop="runAction(toggleMenuGatesHidden)">
              <i :class="gateHidden(actionsPop) ? 'pi pi-eye' : 'pi pi-eye-slash'" />
              {{ gateHidden(actionsPop) ? 'Show gate' : 'Hide gate' }}{{ gatedMenuPaths.length > 1 ? `s (${gatedMenuPaths.length})` : '' }}
            </button>
            <!-- rectangle ⇄ polygon on the SAME population (no delete-and-redraw). Widening
                 (poly → rect) arms first; the label names the shape you get. Armed items keep their
                 label (the menu never resizes under the cursor); the armed tooltip says what happens. -->
            <ConfirmButton v-if="actionsPop.gate && convertTo(actionsPop) && !readonly && !actionsPop.transient"
                           :needs-confirm="actionsPop.gate.kind === 'polygon'"
                           @confirm="runAction(() => convertGate(actionsPop!))" v-slot="{ armed, press }">
              <button class="cc-actions-item" :class="{ armed }" :aria-disabled="!can('convert')"
                      @click.stop="can('convert') && press()"
                      v-tooltip.right="onlyTip('convert') || (armed ? 'Click again — the gate widens' : '')">
                <i :class="armed ? 'pi pi-exclamation-triangle' : convertIcon(actionsPop)" />
                {{ convertTip(actionsPop) }}
              </button>
            </ConfirmButton>
            <button v-if="canRefine && actionsPop.filter && !actionsPop.transient" class="cc-actions-item"
                    :aria-disabled="!can('refine')"
                    v-tooltip.right="onlyTip('refine') || 'Cluster it again, finer'"
                    @click.stop="can('refine') && runAction(() => emit('refine', actionsPop!))">
              <i class="pi pi-search-plus" /> Refine
            </button>
            <button v-if="!readonly && !actionsPop.transient" class="cc-actions-item" :aria-disabled="!can('rename')"
                    v-tooltip.right="onlyTip('rename')"
                    @click.stop="can('rename') && runAction(() => beginRename(actionsPop!))">
              <i class="pi pi-pencil" /> Rename
            </button>
            <button v-if="!readonly && !actionsPop.transient" class="cc-actions-item"
                    @click.stop="moveMode = true">
              <i class="pi pi-arrows-h" /> Move under…
            </button>
            <!-- combine THIS one with another: opens the form with this population already in it, so
                 the "…or the other marker too" case is two clicks rather than a form from scratch.
                 On a multi-selection every selected population is a term. -->
            <button v-if="!readonly && !actionsPop.transient && !clusterMode" class="cc-actions-item"
                    @click.stop="runAction(() => openCreateBool(menuPops))">
              <i class="pi pi-link" /> {{ bulk ? 'Combine these…' : 'Combine with…' }}
            </button>
            <button v-if="trackedTargets.length" class="cc-actions-item"
                    v-tooltip.right="'Its cells in a track, as a population to gate under'"
                    @click.stop="runAction(addTrackedChildren)">
              <i class="pi pi-share-alt" /> Add tracked cells{{ bulk ? ` to ${trackedTargets.length}` : '' }}
            </button>
            <button v-if="canMostly(actionsPop)" class="cc-actions-item"
                    v-tooltip.right="'One per sub-population: the tracks mostly in it'"
                    @click.stop="runAction(() => g.addTrackClassPops(actionsPop!.path))">
              <i class="pi pi-share-alt" /> Add “mostly” populations
            </button>
            <ConfirmButton v-if="!readonly && !actionsPop.transient && childCount(actionsPop) > 0"
                           @confirm="runAction(() => g.deletePopChildren(actionsPop!.path))"
                           v-slot="{ armed, press }">
              <button class="cc-actions-item danger" :class="{ armed }" :aria-disabled="!can('deleteBelow')"
                      @click.stop="can('deleteBelow') && press()"
                      v-tooltip.right="onlyTip('deleteBelow') || (armed ? deleteBelowTrackTip : '')">
                <i :class="armed ? 'pi pi-exclamation-triangle' : 'pi pi-trash'" />
                Delete {{ childCount(actionsPop) }} below it
              </button>
            </ConfirmButton>
            <ConfirmButton v-if="!readonly && !actionsPop.transient"
                           @confirm="runAction(deleteMenuPops)"
                           v-slot="{ armed, press }">
              <button class="cc-actions-item danger" :class="{ armed }" @click.stop="press"
                      v-tooltip.right="armed ? deleteTrackTip : ''">
                <i :class="armed ? 'pi pi-exclamation-triangle' : 'pi pi-trash'" />
                <template v-if="bulk">{{ deleteTotal > menuPaths.length
                  ? `Delete ${menuPaths.length} and ${deleteTotal - menuPaths.length} below` : `Delete ${menuPaths.length} populations` }}</template>
                <template v-else>{{ childCount(actionsPop) ? `Delete it and ${childCount(actionsPop)} below` : 'Delete population' }}</template>
              </button>
            </ConfirmButton>
            <!-- The cell-selection pop is transient (never persisted) — this clears it so it
                 doesn't linger forever; there's no persisted pop to delete. -->
            <button v-if="actionsPop.transient && !readonly" class="cc-actions-item danger"
                    @click.stop="runAction(() => g.clearSelection())">
              <i class="pi pi-trash" /> Clear selection
            </button>
          </template>
        </div>
      </TeleportPopover>


    <!-- ── plot options (host-specific, #options slot). Cluster mode has no gates, so nothing to set.
         No viewer controls here: they live in the viewer (point size → its Populations section). ── -->
    <template v-if="!clusterMode" #options>
      <div class="pm-opts">
        <CollapsibleSection label="Options" :default-open="false" max-height="none"
                            storage-key="popManager.options">
        <div class="pm-opts-body">
          <div class="pm-opt-head cc-eyebrow cc-fs-2xs"><span>plot</span></div>
          <div class="pm-opt-row">
            <span class="pm-opt-label cc-muted cc-fs-xs">Gate labels</span>
            <button class="seg-btn cc-btn cc-btn-ghost cc-btn-icon cc-btn-lg"
                    :class="{ 'cc-btn-on cc-btn-on-tint': gateLabels }"
                    v-tooltip.top="'Show population names on gates'"
                    @click="emit('update:gateLabels', !gateLabels)"><i class="pi pi-tag" /></button>
          </div>
          <div class="pm-opt-row">
            <span class="pm-opt-label cc-muted cc-fs-xs">Line width</span>
            <input type="range" min="0.5" max="4" step="0.5" :value="lineWidth"
                   v-tooltip.top="'Gate line thickness'"
                   @input="emit('update:lineWidth', parseFloat(($event.target as HTMLInputElement).value))" />
            <span class="pm-opt-val cc-readout cc-fs-xs">{{ lineWidth.toFixed(1) }}</span>
          </div>
          <!-- scatter dot size: the PLOT twin of the viewer's point size. The default (0.7 → a
               1.4px square) is the FlowJo speckle, which reads on a dense cloud but is hard to see on a
               sparse one or when the dots carry a colour-by measure. Scales every dot on the plot. -->
          <div class="pm-opt-row">
            <span class="pm-opt-label cc-muted cc-fs-xs">Dot size</span>
            <input type="range" min="0.25" max="3" step="0.25" :value="dotSize ?? DOT_R"
                   v-tooltip.top="'Radius of each plotted cell'"
                   @input="emit('update:dotSize', parseFloat(($event.target as HTMLInputElement).value))" />
            <span class="pm-opt-val cc-readout cc-fs-xs">{{ (dotSize ?? DOT_R).toFixed(2) }}</span>
          </div>
          <div class="pm-opt-row">
            <span class="pm-opt-label cc-muted cc-fs-xs">Axis</span>
            <ChipSelect class="pm-seg" variant="segmented" :options="AXIS_OPTIONS"
                        :model-value="axisFromZero ? 'zero' : 'auto'" aria-label="Axis scale"
                        @update:model-value="v => emit('update:axisFromZero', v === 'zero')" />
          </div>
        </div>
        </CollapsibleSection>
      </div>
    </template>
  </CanvasSidePanel>
</template>

<style scoped>
/* row / options styles — applied to content rendered into CanvasSidePanel's slots (slotted
   content keeps THIS component's scoped styles; the floating chrome + scope footer live in the shell). */
.pm-empty { padding: 12px; }   /* + .cc-muted */
.pm-row { display: flex; align-items: center; gap: 6px; padding: 4px 8px 4px 6px; cursor: pointer; border-bottom: 1px solid var(--cc-border); }
.pm-row:hover { background: var(--cc-surface-2); }
.pm-row.active { background: color-mix(in srgb, var(--cc-accent) 22%, transparent); }
/* a refine run's source population (another run) — context above its children, click = its run */
.pm-row.pm-context { color: var(--cc-text-dim); font-style: italic; }
.pm-context-dot { font-size: 0.6em; }
/* in a multi-selection: the house selection mark (`--cc-selected`, as SelectionTable's rows) — a left
   rule + faint tint, so it reads apart from the accent-filled ACTIVE row it can sit on */
.pm-row.picked { box-shadow: inset 2px 0 0 var(--cc-selected);
                 background: color-mix(in srgb, var(--cc-selected) 12%, transparent); }
.pm-multi { padding: 2px 8px; }
.pm-row.active.picked { background: color-mix(in srgb, var(--cc-accent) 22%, transparent); }
/* the "All" row is a control strip, not a population: no pick-hover, the ⋯ column kept as a spacer */
.pm-allrow { cursor: default; }
.pm-allrow:hover { background: none; }
.pm-allrow-pad { visibility: hidden; }
.pm-row.transient { font-style: italic; background: color-mix(in srgb, var(--cc-ink-cyan) 8%, transparent); }
.pm-viewer { width: 16px; text-align: center; font-size: var(--cc-fs-md); }
.pm-name { flex: 1; white-space: nowrap; overflow: hidden; text-overflow: ellipsis; }
.pm-rename { flex: 1; background: var(--cc-bg); border: 1px solid var(--cc-accent); border-radius: var(--cc-radius-xs); padding: 1px 4px; }
.pm-stat { color: var(--cc-text-dim); font-variant-numeric: tabular-nums; }
.pm-missing-col { font-size: var(--cc-fs-2xs); }
.pm-stat small { opacity: 0.7; margin-left: 3px; }
/* .pm-icon → cc-btn cc-btn-bare cc-btn-icon; only the STATE variants are its own (the plain `:hover`
   rule was byte-identical to `.cc-btn-bare:hover` and is gone) */
.pm-icon.lit { color: var(--cc-accent); }
/* ⋯ trigger: faintly visible at rest (discoverable without shouting), full on hover, when open, and
   on the selected row — the image table's row menu makes the same call. */
.pm-actions-btn { opacity: 0.55; }
.pm-row:hover .pm-actions-btn, .pm-row.active .pm-actions-btn, .pm-actions-btn.on { opacity: 1; }
/* the menu's own width: a move target is a pop PATH, which can be long — wrap rather than stretch
   the popover across the canvas. */
.pm-actions { max-width: 260px; }
.pm-actions .cc-actions-item { word-break: break-word; }
/* move targets carry no icon (the text IS the population path) — indent to the icon gutter so the
   list still lines up under its heading */
.pm-move-target { padding-left: 2.15rem; }

/* ── cluster mode: add-pop bar + per-pop cluster-ID toggle chips ── */
/* layout is `.cc-row` (it WRAPS: at ~250px the two pop-defining buttons — filter, combine — don't
   fit on one line beside undo/redo, and a squashed row hides one behind an overflow nobody looks
   for). Only the bar's own chrome stays here. */
.pm-add { padding: 6px 8px; border-bottom: 1px solid var(--cc-border); }
.pm-add-spacer { flex: 1; }
/* Redo is `pi-undo` MIRRORED, the way every icon set draws the pair — the set had no redo glyph,
   and the two nearest candidates are both wrong: `pi-replay` is pixel-identical to `pi-undo` (same
   counter-clockwise arrow, so the two buttons looked the same), and `pi-refresh` already means
   "reload / restart a service". Mirroring keeps ONE glyph for stepping through history and lets the
   direction carry the difference. See docs/UI.md → Icons. */
.pm-redo i { transform: scaleX(-1); }
.pm-add-btn { display: inline-flex; align-items: center; gap: 5px; font-size: var(--cc-fs-xs); padding: 4px 9px;
  border: 1px solid var(--cc-border); border-radius: var(--cc-radius-xs); background: var(--cc-surface-2);
  color: var(--cc-text); cursor: pointer; }
.pm-add-btn:hover { border-color: var(--cc-accent-strong); color: var(--cc-accent-soft); }
.pm-add-btn:disabled { opacity: 0.5; cursor: not-allowed; }
/* `+[icon]` compact add buttons. Two icons in one primary button — same
   idiom as `+ Plot` / `+ Pairs` in the gating toolbar, minus the label. Sized to fit both glyphs
   comfortably (default `.cc-btn-icon` is a 1.5rem square built for ONE glyph and clipped these). */
.pm-add-icon { padding: 3px 8px; font-size: var(--cc-fs-xs); }
.pm-add-icon i + i { margin-left: 3px; }
/* filter-population form (Decision 15) */
.pm-ff { display: flex; flex-direction: column; gap: 5px; padding: 6px 8px; border-bottom: 1px solid var(--cc-border);
  background: var(--cc-surface-1); }
.pm-ff-head { display: flex; gap: 5px; align-items: center; }
.pm-ff-name { flex: 1; font-size: var(--cc-fs-xs); padding: 3px 6px; border-radius: var(--cc-radius-xs); }
.pm-ff-row, .pm-ff-cond { display: flex; gap: 4px; align-items: center; }
.pm-ff-cond select, .pm-ff-row select, .pm-ff-vals { font-size: var(--cc-fs-xs);
  border-radius: var(--cc-radius-xs); }
.pm-ff-cond select, .pm-ff-row select { padding: 2px 1.4rem 2px 4px; }
.pm-ff-measure { flex: 1; min-width: 0; }
/* the parent picker (SearchSelect, a tree) takes the row's slack */
.pm-ff-row .ss { flex: 1; min-width: 0; }
.pm-ff-fun { width: 56px; }
.pm-ff-vals { width: 64px; padding: 2px 4px; }
.pm-ff-actions { display: flex; justify-content: space-between; align-items: center; }
.pm-ff-cond-add { background: none; border: none; color: var(--cc-text-dim); font-size: var(--cc-fs-xs); cursor: pointer; padding: 2px; }
.pm-ff-cond-add:hover { color: var(--cc-text); }
.pm-ff-title { font-size: var(--cc-fs-xs); font-weight: 600; color: var(--cc-text); }
.pm-ff-spacer { flex: 1; }
.pm-ff-cancel { background: none; border: none; color: var(--cc-text-dim); font-size: var(--cc-fs-xs); cursor: pointer; padding: 4px 6px; }
.pm-ff-cancel:hover { color: var(--cc-text); }
/* combined-population form (Decision 16): the term row reuses the filter form's layout — only the
   is / is not select is wider than a comparison operator, and the badge takes its own hue so a
   combination is distinguishable from a filter at a glance. */
.pm-ff-neg { width: 62px; }
/* the parent pair shares its line with the operator, so IT takes the slack (and shrinks) rather than
   sizing to its longest option — a deep path would otherwise push "in any of" off the row */
.pm-ff-parent, .pm-ff-parent .ss { flex: 1; min-width: 0; }
.pm-bool-badge { color: var(--cc-ink-blue); }
.pm-filter-badge { font-size: var(--cc-fs-2xs); color: var(--cc-accent); margin-left: 2px; opacity: 0.8; }
button.pm-filter-badge { border: none; background: none; cursor: pointer; padding: 2px; }
button.pm-filter-badge:hover { opacity: 1; }
.pm-claude-badge { color: var(--cc-kiwi); }
.pm-gate-hidden { color: var(--cc-text-dim); }
.pm-clusters { padding: 4px 8px 6px; border-bottom: 1px solid var(--cc-border); }
/* fixed height: the armed name + ✕ appearing must not push the chips down */
.pm-clusters-head { height: 1rem; line-height: 1rem; color: var(--cc-text-dim); margin-bottom: 3px; white-space: nowrap; overflow: hidden; text-overflow: ellipsis; }
.pm-chip-grid { gap: 2px; }
.pm-disarm { margin-left: 2px; vertical-align: top; }
.pm-chip.lit { outline: 2px solid var(--cc-accent-strong); outline-offset: 1px; }
.pm-chip.dim { opacity: 0.35; }
.pm-ncl { color: var(--cc-text-dim); white-space: nowrap; }
.pm-chip { min-width: 1.4rem; height: 1.4rem; padding: 0 4px; font-size: var(--cc-fs-xs); line-height: 1;
  border: 1px solid var(--cc-border); border-radius: var(--cc-radius-xs); background: var(--cc-surface-1);
  color: var(--cc-text-dim); cursor: pointer; font-variant-numeric: tabular-nums; transition: background 0.1s, color 0.1s, border-color 0.1s; }
.pm-chip:hover { border-color: var(--cc-accent-strong); color: var(--cc-text); }
.pm-chip.on { font-weight: 700; }
/* read-only (Analysis board): chips show assignment but aren't clickable */
.pm-chip.ro { cursor: default; }
.pm-chip.ro:hover { border-color: var(--cc-border); color: var(--cc-text-dim); }
.pm-chip.ro.on:hover { color: var(--cc-on-bright); }
.pm-chip-empty { font-style: italic; }   /* + .cc-empty-inline .cc-fs-2xs (row/colour/10px tier) */

/* segmented toggle (axis option in the #options slot; the shell owns the footer scope toggle) */
.pm-seg { margin-left: auto; }
.seg-btn { transition: background 0.1s, color 0.1s, border-color 0.1s; }   /* + cc-btn cc-btn-ghost cc-btn-icon cc-btn-lg */
.seg-btn:hover { color: var(--cc-text); border-color: var(--cc-border-hover); }

/* ── extra options ── */
/* wraps CollapsibleSection, which brings its own toggle chrome; just the border-top matches the
   plot-options block below it. */
.pm-opts { border-top: 1px solid var(--cc-border); }
.pm-opts-body { padding: 4px 10px 10px; display: flex; flex-direction: column; gap: 8px; }
/* small section heading: ──── plot ──── */
.pm-opt-head { display: flex; align-items: center; gap: 6px; margin-top: 2px; }
.pm-opt-head::before, .pm-opt-head::after { content: ""; flex: 1; height: 1px; background: var(--cc-border); }
.pm-opt-head:first-child { margin-top: 0; }
.pm-opt-row { display: flex; align-items: center; gap: 8px; }
.pm-opt-label { flex: 1; }
.pm-opt-row input[type="range"] { flex: 1; max-width: 110px; }
.pm-opt-val { width: 1.8rem; text-align: right; }
</style>
