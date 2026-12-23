<!--
  Cluster workspace below the image table — the ONE cluster canvas, reused for cell clustering
  (Cluster cells, popType="clust") and track clustering (Cluster tracks, popType="trackclust"). Built
  on the shared canvas shell (useCanvasPanels + CanvasPanel; docs/UI.md), like gating/summary.

  Plots come in two families, both added from the one "+ Plot" picker and rendered GENERICALLY from
  their registry — the SAME mechanism the Analysis board uses (see LayoutCanvas), so there is one way
  to host a plot, not one per surface:
   • INTERACTIVE (registry `INTERACTIVE_VIEWS`, e.g. UMAP) → generic InteractivePanel.
   • CLUSTER PANELS (registry `CLUSTER_PANELS`, e.g. heatmap, HMM behaviour) → generic <component :is>.
  Adding a cluster plot = a new component (to the contract) + one registry line; no change here.

  Page-level: the clustering-run (suffix) dropdown — you view one run at a time, like picking a
  segmentation. Clustering is set-scope, so plots pool across the selected images (shared UMAP space +
  cluster numbering; the heatmap pools via setUid).
-->
<script setup lang="ts">
import { scopeCopy, scopeSetter } from '../../utils/scopeSwitch'
import { toggleSelected } from '../../utils/selection'
import { remapPopKeys, watchPopRenames } from '../../utils/popRenameRemap'
import { usePopSelectionMode } from '../../composables/usePopSelectionMode'
import { ref, computed, watch } from 'vue'
import CanvasArrangeButtons from '../../components/canvas/CanvasArrangeButtons.vue'
import CanvasExportMenu from '../../components/canvas/CanvasExportMenu.vue'
import { useProjectMetaStore } from '../../stores/projectMeta'
import CanvasZoomControl from '../../components/canvas/CanvasZoomControl.vue'
import { useProjectStore } from '../../stores/project'
import { provideGatingStore } from '../../stores/gating'
import type { CanvasItem } from '../../composables/useCanvasPanels'
import { useFloatingCanvas } from '../../composables/useFloatingCanvas'
import FloatingCanvasHost from '../../components/canvas/FloatingCanvasHost.vue'
import CanvasTray from '../../components/canvas/CanvasTray.vue'
import { useViewState } from '../../composables/useViewState'
import { useClusterContext } from '../../composables/useClusterContext'
import InteractivePanel from '../../components/canvas/InteractivePanel.vue'
import { isInteractiveView, pageViews, viewOption, migrateViewKey } from '../../components/canvas/interactiveViews'
import PlotPicker from '../../components/canvas/PlotPicker.vue'
import type { PlotOption } from '../../plots/plotPicker'
import { CLUSTER_PANELS, isClusterPanel, registeredControls } from './clusterPanels'
import PopulationManager from '../../components/canvas/PopulationManager.vue'
import { defaultVis, DEFAULT_VIS, type VisProps } from '../../plots/plot'
import { declaredReadout } from '../../plots/plotReadout'
import CanvasSelectionOverlay from '../../components/canvas/CanvasSelectionOverlay.vue'
import FrameAnnotator from '../../components/FrameAnnotator.vue'
import CaptureViewSurface from '../../components/CaptureViewSurface.vue'
import { useCaptureReshowStore } from '../../stores/captureReshow'
import { resolveStoredAddress } from '../../utils/captureAddress'
import type { CaptureEnvelope } from '../../utils/kiwiCaptures'
import { useCanvasShare, type SharePanelExported } from '../../composables/useCanvasShare'
import { useParamHandoffStore } from '../../stores/paramHandoff'
import { runTreeOrder, runOptionText, refineFormValues } from '../../utils/clusterRefine'
import { getJson } from '../../utils/api'

// index signature so a panel's state is assignable to the generic InteractivePanel's
// `Record<string, unknown>` state (views read their own keys: umap→labels, heatmap→features).
// `hl` = this panel's LOCAL highlighted pops (used when scope==='local'; see GatingPlots).
// `vis` = this panel's LOCAL plot styling (used when scope==='local'; else the canvas-global vis).
interface ClusterPanelState { [key: string]: unknown; kind: string; features?: string[]; featuresSeen?: string[]; labels?: boolean; hl?: string[]; measure?: string; vis?: VisProps }

const props = defineProps<{
  imageUids: string[]; popType: 'clust' | 'trackclust' | 'region'
  selectUids?: (uids: string[]) => void   // drive the image selection (from ModuleLayout)
}>()
const meta = useProjectMetaStore()
const project = useProjectStore()
// this page's own gating store (the cluster pop tree) — see provideGatingStore
const g = provideGatingStore(props.popType)
const projectUid = computed(() => meta.current?.uid ?? '')
const setUid = computed(() => project.activeSetUid)

// Clustering is SET-scope (plots pool across the set's images), so persist per-set — rebinds when the
// active set changes. (Gating/summary key per-image; cluster per-set is the "where it makes sense".)
const ckey = computed(() => `clust:${props.popType}:${setUid.value ?? 'none'}`)
const exportTitle = computed(() => `Cluster plots (${props.popType === 'trackclust' ? 'tracks' : props.popType})`)
// Workspace shell + zoomable panels + zoom provided to plot components inside. See
// useFloatingCanvas — the wiring that used to be four hand-rolled statements here (and identically
// in SummaryCanvas + GatingPlots).
// NB: no `features: []` default — leave it undefined so the heatmap panel self-seeds its features
// from the run (its seed watch only fires when `features === undefined`, to avoid clobbering a
// deliberate empty pick). Seeding `[]` here silently blocked that → heatmap never rendered on the page.
const {
  bindCanvas, bindZoom, workspaceStyle, hostStyle,
  panels, activeId, activePanel, shared, snap,
  add, duplicate, remove, removeAll, arrangeGrid, arrangeCascade,
  zoom, fitWidth, fitHeight, setZoom, resetZoom,
} = useFloatingCanvas<ClusterPanelState>(
  ckey,
  () => ({ kind: 'clusterMap', labels: true, hl: [] }),
)

// migrate persisted panel kinds to the CLUSTER_PANELS registry keys (legacy hyphenated → camelCase),
// so old canvases keep working now that the page renders panels generically from the registry.
const KIND_ALIASES: Record<string, string> = { 'hmm-states': 'hmmStates', 'hmm-transitions': 'hmmTransitions' }
for (const p of panels.value) { const a = KIND_ALIASES[p.state.kind]; if (a) p.state.kind = a; else migrateViewKey(p.state) }

// suffix is PAGE-LEVEL (you view one clustering run at a time, like picking a segmentation).
// Highlighting the eye shows a pop on the UMAP (its colour, other clusters greyed) + breaks the
// heatmap out per-population. `scope` mirrors gating: GLOBAL = one highlight set for every plot;
// LOCAL = each plot (panel) has its own (state.hl). All persisted per canvas via the shared bag.
const { suffix, highlighted, scope, vis: gVis, showManager, tileCols } = useViewState(shared, {
  suffix: 'default', highlighted: [] as string[], scope: 'global' as 'global' | 'local',
  vis: defaultVis() as VisProps, showManager: true,
  // Tile Columns knob (0 = Auto) — persisted per canvas; see CanvasArrangeButtons
  tileCols: 0 })

// run list + per-run features/cluster metadata + valid-image resolution + the gating-store drive +
// highlight→shownPops resolution (shared with the Analysis board via useClusterContext).
const {
  suffixes, labelMap, channelNames, clusterIds, clusterRunAt, featureOptions, hmmStateCols, hmmTransitionCols,
  runMembers, validUids, strayUids, missingUids, shownPopsFor, clusterAxes, allFeatures,
  clusterRuns, clusterFeatures, resolvedVn,
} = useClusterContext({
  projectUid, imageUids: computed(() => props.imageUids),
  popType: computed(() => props.popType), suffix, g,
})

// Runs in tree order — a refine run under the run it refines (docs/todo/CLUSTER_REFINE_PLAN.md).
const runOptions = computed(() => runTreeOrder(suffixes.value, clusterRuns.value)
  .map(r => ({ value: r.suffix, text: runOptionText(r.suffix, r.depth, clusterRuns.value[r.suffix]) })))
const runStaleWhy = computed(() => clusterRuns.value[suffix.value]?.stale ?? '')

// Refine a population: fill the Cluster cells form (the TaskRunner beside this canvas) with the run's
// own settings, the population as input, a finer resolution and a new run name. Fills, never runs.
// The run's saved params are the source; a run without a matched record falls back to what its
// manifest recorded (params + features).
const handoff = useParamHandoffStore()
async function refinePop(pop: { path: string; name: string }) {
  const run = suffix.value
  let base: Record<string, unknown> | null = null
  const anchor = validUids.value[0]
  if (projectUid.value && anchor) {
    try {
      const d = await getJson<{ params?: Record<string, unknown> | null; matched?: boolean } | null>('/api/tasks/funparams',
        { query: { projectUid: projectUid.value, fun: 'clustPops.cluster', imageUid: anchor, valueName: run,
                   setUid: setUid.value || undefined } })
      if (d?.matched && d.params) base = d.params
    } catch { /* the manifest below */ }
  }
  base ??= { ...(clusterRuns.value[run]?.params ?? {}), clusterMeasures: clusterFeatures.value[run] ?? [] }
  const values = refineFormValues(base, { popPath: pop.path, popName: pop.name,
                                          fallbackVn: resolvedVn.value, suffixes: suffixes.value })
  handoff.offer({ funName: 'clustPops.cluster', values, source: `Refine ${pop.name}` })
}

// Manual-apply staging — the same "wait for population selection to update plots" toggle the
// summary hosts offer, wired here via the shared composable. Only affects GLOBAL scope; local
// scope commits per-click as before (docs/todo/POP_SYNC_PLAN.md).
const { manualApply, stagedSel, hasStaged, stagedChangeCount, applyStaged, discardStaged,
        remapStaged, deferUntilApply, dropHeld } = usePopSelectionMode({ shared, live: highlighted })
// Manual apply also holds the viewer reload each gate write triggers — the plots here stay live.
g.holdViewerPings({ defer: run => deferUntilApply('viewer', run), drop: () => dropHeld('viewer') })

// Manual reload token — bumped by the manager's reload button. Threaded into each cluster panel
// via `clusterPanelProps` so its fetch watch re-fires on manual reload (same shape as
// SummaryPanel.reloadToken). Ungated by autoRefreshOnTask: the user asked for it explicitly.
const reloadToken = ref(0)
const reload = () => { reloadToken.value++ }

// the ONE selection toggle (utils/selection.ts) — four hosts had a copy of it each
const toggle = (arr: string[], v: string) => toggleSelected(arr, v)
function toggleHighlight(path: string) {
  if (scope.value === 'global') {
    // manual-apply mode: stage the toggle; plots stay on `highlighted` until Apply. Mirrors
    // SummaryCanvas.toggleTarget.
    if (manualApply.value) stagedSel.value = toggle(stagedSel.value, path)
    else highlighted.value = toggle(highlighted.value, path)
  } else if (activePanel.value) activePanel.value.state.hl = toggle(activePanel.value.state.hl ?? [], path)
}
// effective highlight set for a panel (drives the PLOTS — always the applied selection so plots
// don't refetch until Apply), and the set the MANAGER shows/edits (staged when manualApply is on).
const panelHL = (s: ClusterPanelState) => scope.value === 'global' ? highlighted.value : (s.hl ?? [])
const activeHL = computed(() => scope.value === 'global'
  ? (manualApply.value ? stagedSel.value : highlighted.value)
  : (activePanel.value?.state.hl ?? []))

// plot styling (VisProps) follows the SAME global/local scope as the highlights (like the summary
// canvas): GLOBAL = one styling bag for every plot; LOCAL = the active plot's own. The pop manager
// edits the active scope's bag; each panel renders with its own effective bag.
// global → local keeps what's drawn: every plot's own copy starts from the committed global values
const setScope = scopeSetter(scope, () => {
  for (const p of panels.value) { p.state.hl = scopeCopy(highlighted.value); p.state.vis = scopeCopy(gVis.value) }
})
const panelVis = (s: ClusterPanelState) => scope.value === 'global' ? gVis.value : (s.vis ?? DEFAULT_VIS)
const activeVis = computed(() =>
  scope.value === 'global' ? gVis.value : (activePanel.value?.state.vis ?? DEFAULT_VIS))
// which of those settings the ACTIVE plot reacts to, from its registry entry (plots/plotControls.ts)
const activeReadout = computed(() => declaredReadout(registeredControls(String(activePanel.value?.state.kind ?? ''))))
function setVis(patch: Partial<VisProps>) {
  if (scope.value === 'global') gVis.value = { ...gVis.value, ...patch }
  else if (activePanel.value) activePanel.value.state.vis = { ...(activePanel.value.state.vis ?? defaultVis()), ...patch }
}

// duplicate a panel: a new panel with a deep copy of the source's state (so the user can tweak one
// thing — measure, styling — without disturbing the original). Mirrors SummaryCanvas.duplicatePanel.
function duplicatePanel(srcId: number, s: ClusterPanelState) {
  const id = duplicate(srcId)   // same size as the source, offset
  const p = panels.value.find(x => x.id === id)
  if (p) p.state = { ...s, features: s.features ? [...s.features] : undefined,
                     featuresSeen: s.featuresSeen ? [...s.featuresSeen] : undefined,
                     hl: s.hl ? [...s.hl] : undefined, vis: s.vis ? { ...s.vis } : undefined }
  activeId.value = id
}

// Rename-preserve highlights (global + each panel's local) across pop mutations. A path-only
// intersect (the pre-uid pruner) silently dropped a rename — the pop's uid stays but the path
// changes, so the highlight vanished from the plots. `makePopPathRemap` follows uid → new path
// for a rename, drops a delete, and falls back to path-presence for the first mount and for
// synthetic pops (no uid). Add is not represented: a fresh pop is not in `highlighted` until
// the user clicks the eye (deliberate gate, docs/todo/POP_SYNC_PLAN.md).
watchPopRenames(() => g.flat, remap => {
  highlighted.value = remapPopKeys(highlighted.value, remap)
  for (const p of panels.value) if (p.state.hl) p.state.hl = remapPopKeys(p.state.hl, remap)
  // Carry a rename through the staged bag too — a pending pop must not vanish because of a rename
  // mid-edit. `remapStaged` uses the SAME remap and mirrors `remapPopKeys` semantics.
  remapStaged(remap)
})

// plot types in the "+ Plot" picker, discovered from the SAME two registries the Analysis board uses
// (no per-plot wiring): cluster-page interactive views (UMAP) + the CLUSTER_PANELS (heatmap, and — for
// track clustering with the right obs columns — the HMM behaviour plots).
const plotTypes = computed<PlotOption[]>(() => [
  // only cluster-page interactive views (UMAP) — gatingStrategy/filmstrip are Analysis-board-only
  ...pageViews('clusterPage').map(v => ({ ...v, value: v.key })),
  ...Object.entries(CLUSTER_PANELS).filter(([, def]) => {
    if (def.trackOnly && props.popType !== 'trackclust') return false
    if (def.needsCols === 'hmmState' && !hmmStateCols.value.length) return false
    if (def.needsCols === 'hmmTransition' && !hmmTransitionCols.value.length) return false
    return true
  }).map(([kind, def]) => ({ ...viewOption(kind, def), value: kind })),
])
function addKind(kind: string) {
  const id = add()
  const p = panels.value.find(x => x.id === id)
  if (p) p.state.kind = kind
  activeId.value = id
}

const nameOf = (uid: string) =>
  project.activeSet()?.images.find(i => i.uid === uid)?.name ?? uid

// props for a cluster PANEL (CLUSTER_PANELS): the common bag + the registry entry's panel-specific
// props mapped from the shared cluster context — so the page renders every cluster panel with one
// generic <component v-bind>, exactly like the Analysis board (LayoutCanvas.clusterPanelProps). Panels
// self-seed their own defaults (e.g. heatmap features), so no host-side seeding is needed.
function clusterPanelProps(p: CanvasItem<ClusterPanelState>) {
  const ctx = { featureOptions: featureOptions.value, nameMap: labelMap.value, channelNames: channelNames.value,
                hmmStateCols: hmmStateCols.value, hmmTransitionCols: hmmTransitionCols.value }
  return {
    projectUid: projectUid.value, setUid: setUid.value, imageUids: validUids.value,
    popType: props.popType, suffix: suffix.value,
    shownPops: shownPopsFor(panelHL(p.state)), vis: panelVis(p.state), state: p.state,
    reloadToken: reloadToken.value,
    ...(CLUSTER_PANELS[p.state.kind].props?.(ctx) ?? {}),
  }
}

// the generic context an interactive view receives, per panel (so LOCAL scope can show different
// pops per panel). Plots run on the run-MEMBER images (validUids), not the raw selection — a cluster
// pop only exists on member images, so querying a non-member errors ("pop_membership: not found").
const ctxFor = (s: ClusterPanelState) => ({
  projectUid: projectUid.value, imageUids: validUids.value, setUid: setUid.value,
  popType: props.popType, suffix: suffix.value, shownPops: shownPopsFor(panelHL(s)),
  vis: panelVis(s),   // canvas styling (dark-theme etc.) — interactive views read it if they theme
  axes: clusterAxes.value[suffix.value] ?? null,   // the run's diffusion axis names (cluster map layout)
  nameMap: labelMap.value,
  features: allFeatures.value,   // what the run clustered on — the map can be coloured by one
})

// the population row the manager treats as selected (clicking a row); cluster ticking is per-row,
// so this is just for the highlight affordance — kept local and unused by the cluster plots for now.
const selectedPop = ref('')

// Seed a UMAP + a heatmap for any set that has none yet — on first bind AND after a set switch (the
// reactive per-set key rebinds to a fresh entry; the component doesn't remount). Restored canvases
// come back non-empty, so they're left as-is; persisted per set, so no stacking on remount.
watch(ckey, () => { if (panels.value.length === 0) { addKind('clusterMap'); addKind('heatmap') } }, { immediate: true })

// ── Canvas Share (Kiwi's canvas Share button) ──────────────────────────────
// Same shape as SummaryCanvas — the composable owns the Phase 1→2 machinery + POST + toast; this
// host provides the cluster-panel envelope shape (kind + full state on plotRef.ui) + reshow.
// The `module` tag on the address is `clusterPage:{popType}` so a Kiwi refocus routes back to the
// right page (cluster cells vs cluster tracks).
const panelsSnapshot = panels
const reshown = ref<CaptureEnvelope | null>(null)
const reshowStore = useCaptureReshowStore()
const moduleTag = computed(() => `clusterPage:${props.popType}`)
watch(() => reshowStore.pending, () => {
  const env = reshowStore.consumeFor(moduleTag.value)
  if (env) reshown.value = env
}, { immediate: true })
const share = useCanvasShare({
  projectUid: () => projectUid.value,
  canvasKey: () => ckey.value,
  panels: () => panels.value,
  label: () => `cluster · ${props.popType === 'trackclust' ? 'tracks' : props.popType} · plot canvas`,
  buildPlotSpec: ({ panelCount }) => ({ specId: 'cluster-multi-panel',
    params: { popType: props.popType, suffix: suffix.value, panelCount } }),
  buildEnvelope: ({ selected, workspaceOrigin }) => {
    // Cluster panels carry their full state (kind + panel-specific bag: features / hl / vis / measure)
    // — mirror SummaryCanvas's plotRef.ui shape so a zoom-to-source can rehydrate the panel exactly.
    const { x: x0, y: y0 } = workspaceOrigin
    return selected.map((e: SharePanelExported) => {
      const panel = panelsSnapshot.value.find(pp => pp.id === e.id)
      const st = panel?.state
      const specId = st?.kind ? String(st.kind) : ''
      const plotRef: Record<string, unknown> = { specId }
      if (st) plotRef.ui = { ...st }
      return {
        panelId: String(e.id),
        position: { x: e.geom.x - x0, y: e.geom.y - y0, w: e.geom.w, h: e.geom.h },
        plotRef,
        dataSlice: {
          imageUids: validUids.value,
          setUid: setUid.value ?? null,
          popType: props.popType,
          suffix: suffix.value,
          shownPops: st ? shownPopsFor(panelHL(st)) : [],
        },
      }
    })
  },
  onSaveSuccess: (env) => { reshown.value = env },
})
const { shareSel, sharePanelHits, pendingShare, shareBusy, shareToast,
        onShareCancel, onShareConfirm, onAnnotateCancel, onAnnotateSave, dismissShareToast } = share
watch(() => shareSel.active.value, on => { if (on) reshown.value = null })

// Reshow surface bindings — Kiwi refocus / Blackboard click mounts CaptureViewSurface over the
// canvas. Cluster-page zoom-to-source is a follow-up: the panel state shape is on the wire
// (`plotRef.ui`) but the cluster canvas has no `restorePanelsFromCapture` equivalent yet
// (SummaryCanvas has `reresolvePops` for its per-pop rebinding; the cluster page's `hl` array
// carries paths that don't need the uid two-pass). For now the reshow surface shows the frozen
// composite + marks; zoom-to-source is disabled.
const reshownAddress = computed(() => resolveStoredAddress(reshown.value?.address, projectUid.value))
const reshownAddressLine = computed(() => {
  const panelsN = (reshown.value?.panels?.length) ?? 0
  return panelsN > 0 ? `cluster · ${props.popType} · ${panelsN} panels`
                     : `cluster · ${props.popType} · plot canvas`
})
function onReshowClose() { reshown.value = null }
function onReshowReannotate(payload: { captureId: string; frameDataUrl: string; overlay: unknown; notes: string }) {
  if (!reshown.value) return
  reshown.value = { ...reshown.value,
    captureId: payload.captureId, frame: payload.frameDataUrl,
    overlay: payload.overlay as CaptureEnvelope['overlay'], notes: payload.notes }
}
</script>

<template>
  <div class="cluster-plots">
    <div v-if="!imageUids.length" class="cc-empty-inline cc-empty-pane">Select clustered images above to explore clusters</div>
    <template v-else>
      <div class="cc-row cc-row-loose cp-bar">
        <label class="cc-row-group">clustering
          <select v-model="suffix" v-tooltip.bottom="'Which clustering run (clusters.&lt;suffix&gt;) to show'">
            <option v-if="!suffixes.length" :value="suffix">{{ suffix }}</option>
            <option v-for="o in runOptions" :key="o.value" :value="o.value">{{ o.text }}</option>
          </select>
        </label>
        <PlotPicker :options="plotTypes" @pick="addKind" />
        <CanvasArrangeButtons :count="panels.length" :cols="tileCols" :snap="snap"
                              @update:cols="tileCols = $event" @update:snap="snap = $event"
                              @tile="arrangeGrid(tileCols)" @cascade="arrangeCascade"
                              @close-all="removeAll" />
        <CanvasExportMenu :canvas-key="ckey" :panels="panels" :title="exportTitle" source="cluster" />
        <div class="cc-btn-group">
          <button class="cc-btn cc-btn-bare cc-btn-icon" data-guide="cluster.popManager"
                  :class="{ 'cc-btn-on cc-btn-on-tint': showManager }"
                  @click="showManager = !showManager"
                  v-tooltip.bottom="showManager ? 'Hide the population manager' : 'Show the population manager'">
            <i class="pi pi-sitemap" />
          </button>
        </div>
        <CanvasZoomControl :zoom="zoom" @update:zoom="setZoom" @fit-width="fitWidth" @fit-height="fitHeight" @reset="resetZoom" />
        <CanvasTray />
        <span class="cp-hint cc-muted cc-fs-xs">drag plots by their title · resize from the corner</span>
      </div>

      <!-- a refine run that no longer matches the population it refines -->
      <div v-if="runStaleWhy" class="cp-members cc-callout-warn">
        <i class="pi pi-exclamation-triangle" />
        <span>Run “{{ suffix }}” is out of date: {{ runStaleWhy }}. Re-run it.</span>
      </div>

      <!-- membership: cluster pops only apply to images that were in the run (carry clusters.{suffix}).
           Tell the user when their selection doesn't match, so they can fix it. -->
      <div v-if="strayUids.length || missingUids.length" class="cp-members cc-callout-warn">
        <i class="pi pi-info-circle" />
        <span>
          Clustering run “{{ suffix }}” covers {{ runMembers.length }} image{{ runMembers.length === 1 ? '' : 's' }}.
          <template v-if="strayUids.length">
            {{ strayUids.length }} selected ({{ strayUids.map(nameOf).join(', ') }})
            {{ strayUids.length === 1 ? 'is' : 'are' }} not in it — populations won’t be written there.
          </template>
          <template v-if="missingUids.length">
            Also in the run but not selected: {{ missingUids.map(nameOf).join(', ') }}.
          </template>
        </span>
        <button v-if="selectUids && runMembers.length" class="cp-fix"
                @click="selectUids(runMembers)"
                v-tooltip.bottom="'Set the image selection to exactly this run’s images'">
          Select clustered images
        </button>
      </div>

      <FloatingCanvasHost :bind-canvas="bindCanvas" :bind-zoom="bindZoom" :workspace-style="workspaceStyle" :host-style="hostStyle">
        <template v-for="(p, i) in panels" :key="`${ckey}:${p.id}`">
          <!-- interactive (UMAP, …) → generic InteractivePanel -->
          <InteractivePanel v-if="isInteractiveView(p.state.kind)" :index="i" :arrange="p.arrange"
                            :active="p.id === activeId" :view="p.state.kind"
                            :context="ctxFor(p.state)" :state="p.state" :duplicable="true"
                            :persist-key="`${ckey}:${p.id}`"
                            @activate="activeId = p.id" @remove="remove(p.id)" @duplicate="duplicatePanel(p.id, p.state)" />
          <!-- cluster panels (heatmap / HMM behaviour) → GENERIC render from the CLUSTER_PANELS
               registry — the SAME mechanism the Analysis board uses (LayoutCanvas). Adding a cluster
               plot is one registry line; no per-plot branch here. -->
          <component v-else-if="isClusterPanel(p.state.kind)" :is="CLUSTER_PANELS[p.state.kind].component"
                            :index="i" :arrange="p.arrange" :active="p.id === activeId"
                            v-bind="clusterPanelProps(p)" :persist-key="`${ckey}:${p.id}`"
                            @activate="activeId = p.id" @remove="remove(p.id)" @duplicate="duplicatePanel(p.id, p.state)" />
        </template>
        <!-- Share mode: dim veil + drag/click selection + toolbar. Same shape as SummaryCanvas. -->
        <CanvasSelectionOverlay v-if="shareSel.active.value"
                                :panels="sharePanelHits"
                                :selection="shareSel"
                                :address-line="`cluster · ${popType === 'trackclust' ? 'tracks' : popType} · plot canvas`"
                                @cancel="onShareCancel" @share="onShareConfirm" />
        <!-- Annotate (Phase 2): frozen composite + DrawSurface. Save fires the POST. -->
        <FrameAnnotator v-if="pendingShare && !reshown"
                        :frame-data-url="pendingShare.composite"
                        :address-line="`cluster · ${popType === 'trackclust' ? 'tracks' : popType} · ${pendingShare.panels.length} panels`"
                        :busy="shareBusy"
                        @save="onAnnotateSave" @cancel="onAnnotateCancel" />
        <!-- Reshow (Kiwi refocus / Blackboard click). Zoom-to-source disabled — cluster canvas has
             no restore path yet (SummaryCanvas has `reresolvePops`; the cluster page's `hl` array
             carries paths without the uid two-pass); the frame + marks still show. -->
        <CaptureViewSurface v-if="reshown && !pendingShare"
                            :project-uid="projectUid"
                            :capture-id="reshown.captureId"
                            :frame-data-url="reshown.frame"
                            :overlay="reshown.overlay"
                            :notes="reshown.notes"
                            :address="reshownAddress"
                            :address-line="reshownAddressLine"
                            surface="plot"
                            :extra-post-fields="reshown.panels ? { panels: reshown.panels } : {}"
                            :show-zoom-to-source="false"
                            @close="onReshowClose"
                            @reannotate="onReshowReannotate" />
        <!-- Absolute-positioned CanvasSidePanel needs a positioned ancestor, so the manager goes
             in the host's `overlay` slot (inside `.floating-canvas`, outside the zoom transform)
             — same pattern as GatingPlots' rail and SummaryCanvas's share toast. -->
        <template #overlay>
          <div v-if="shareToast" class="cc-hud-chip cc-hud-chip-corner"
               :class="{ 'cc-hud-chip-error': shareToast.kind === 'fail' }">
            <i :class="['pi', shareToast.kind === 'ok' ? 'pi-clipboard' : 'pi-exclamation-triangle']" />
            <span>{{ shareToast.message }}</span>
            <button class="cc-btn cc-btn-bare cc-btn-icon cc-btn-micro cc-hud-chip-dismiss"
                    @click="dismissShareToast" v-tooltip.top="'Dismiss'"
                    aria-label="Dismiss share notice"><i class="pi pi-times" /></button>
          </div>
          <PopulationManager v-if="showManager && validUids.length" :selected="selectedPop" :highlighted="activeHL" :scope="scope"
                             :line-width="1" :gate-labels="false" :axis-from-zero="false"
                             :pop-type="popType" :cluster-ids="clusterIds[suffix] ?? []" :suffix="suffix"
                             :run-at="clusterRunAt[suffix]" :runs-at="clusterRunAt" :runs="clusterRuns"
                             :vis="activeVis" :readout="activeReadout"
                             :manual-apply="manualApply" :has-staged="hasStaged"
                             :staged-change-count="stagedChangeCount" :reloadable="true"
                             @update:selected="selectedPop = $event" @update:scope="setScope"
                             @update:vis="setVis" @toggle-highlight="toggleHighlight"
                             @update:manualApply="manualApply = $event"
                             @apply:staged="applyStaged" @discard:staged="discardStaged"
                             @reload="reload" @refine="refinePop" @update:suffix="suffix = $event" />
        </template>
      </FloatingCanvasHost>
    </template>
  </div>
</template>

<style scoped>
.cluster-plots { display: flex; flex-direction: column; height: 100%; min-height: 80vh; }
/* a `.cc-row`, so it wraps on a narrow window instead of running off the right edge (as Gate's) */
.cp-bar { padding: 8px 4px; font-size: var(--cc-fs-sm); flex-shrink: 0; }
.cp-bar label { display: flex; align-items: center; gap: 6px; color: var(--cc-text-dim); }
.cp-bar select { min-width: 7rem; }
.cp-hint { opacity: 0.7; white-space: nowrap; }
.cp-members { display: flex; align-items: flex-start; gap: 6px; margin: 0 4px 6px; padding: 6px 9px;
  font-size: var(--cc-fs-xs); }
.cp-members .pi { margin-top: 1px; }
.cp-fix { flex-shrink: 0; margin-left: auto; align-self: center; font-size: var(--cc-fs-xs); padding: 3px 9px;
  border: 1px solid color-mix(in srgb, var(--cc-warn) 60%, transparent); border-radius: var(--cc-radius-xs); background: var(--cc-tint-amber); color: var(--cc-ink-amber); cursor: pointer; white-space: nowrap; }
.cp-fix:hover { background: color-mix(in srgb, var(--cc-warn) 28%, transparent); }

</style>
