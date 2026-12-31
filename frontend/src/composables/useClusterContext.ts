// Shared CLUSTER context — the run list, per-run feature/cluster metadata, valid-image resolution, the
// gating-store drive that loads a run's pop tree set-wide, and highlight→shownPops resolution. Extracted
// from ClusterPlots so the Analysis board can host the cluster UMAP/heatmap without a divergent
// re-implementation (feedback_use_existing_framework). Both callers own the `suffix` ref (page-level on
// the cluster module; board-level on the analysis board — one run per board) and pass it in.
//
// NB: cluster pops live in the caller's gating store (`provideGatingStore` in ClusterPlots /
// LayoutCanvas, passed in as `g`; loaded via g.selectImage(uid, vn, popType)). A store holds one
// (popType, suffix) at a time — that's why the analysis board enforces ONE cluster run per board, so
// this context drives its store once, unambiguously.
import type { BehaviourAxes } from '../utils/behaviourAxes'
import type { ClusterRun } from '../utils/clusterRefine'
import { ApiError, getJson } from '../utils/api'
import { ref, computed, watch, type Ref } from 'vue'
import type { GatingStore } from '../stores/gating'
import { useLogStore } from '../stores/log'
import { useDataRefresh } from './useDataRefresh'
import { useImageMetaRefresh } from './useImageMetaRefresh'
import { clusterMeasure, clusterPopIds, clusterPopOutOfDate, clusterRunOf, type ClusterPopType } from '../utils/clusterMeasure'
import type { ShownPop } from '../components/plots/cardsPanel'
import { channelColumnName } from '../utils/channelNames'
import { clusterFeatureOptions } from '../utils/clusterHeatmapFeatures'
import { clusterStoreBinding, sameClusterStoreBinding } from '../utils/clusterStoreBinding'

export type { ShownPop }

export function useClusterContext(opts: {
  projectUid: Ref<string>
  imageUids: Ref<string[]>
  popType: Ref<ClusterPopType>
  suffix: Ref<string>
  // gate the store drive + feature load (the Analysis board only wants this when a cluster slot
  // exists; the cluster module leaves it on). Defaults to always-on.
  enabled?: Ref<boolean>
  // the caller's own gating store — it calls provideGatingStore(), so it cannot inject it
  g: GatingStore
}) {
  const g = opts.g
  const log = useLogStore()
  const { projectUid, imageUids, popType, suffix } = opts
  const enabled = opts.enabled ?? computed(() => true)

  // per-suffix feature list each run actually used (interpretive columns), from the channels endpoint's
  // clusterFeatures sidecar; fall back to markers/motility if a run predates feature tracking.
  const clusterFeatures = ref<Record<string, string[]>>({})
  const featureFallback = ref<string[]>([])
  // the image's channel names — a heatmap pick saved as raw columns migrates to names with them
  // (features themselves arrive as channel names: docs/todo/CHANNEL_NAMES_PLAN.md)
  const channelNames = ref<string[]>([])
  const featureLabels = ref<Record<string, Record<string, string>>>({})  // per-suffix: column → label
  const clusterIds = ref<Record<string, number[]>>({})     // per-suffix tickable cluster universe
  const clusterMembers = ref<Record<string, string[]>>({}) // per-suffix uids the run clustered together
  const clusterRunAt = ref<Record<string, string>>({})     // per-suffix: when the run ran (stale cluster pops)
  const clusterAxes = ref<Record<string, BehaviourAxes>>({}) // per-suffix diffusion axis names (track runs)
  const clusterRuns = ref<Record<string, ClusterRun>>({})  // per-suffix params + refine lineage (CLUSTER_REFINE_PLAN)
  const resolvedVn = ref('default')                    // segmentation value_name the channels resolved to
  const hmmStateCols = ref<string[]>([])               // live.cell.hmm.state.<name>
  const hmmTransitionCols = ref<string[]>([])          // live.cell.hmm.transitions.<name>
  const suffixes = ref<string[]>([])
  // the popType the feature metadata above was loaded FOR — a host that switches popType (the Analysis
  // board's cells/tracks select) must not hand the previous run's columns to the new one meanwhile
  const loadedPopType = ref<ClusterPopType | null>(null)

  // HMM behaviour columns are categorical-behaviour features → the dedicated HMM plots, NOT the heatmap.
  const HMM_RE = /live\.cell\.hmm\.(state|transitions)\b/
  const featureArgs = () => ({ clusterFeatures: clusterFeatures.value, fallback: featureFallback.value,
    suffix: suffix.value, loadedPopType: loadedPopType.value, popType: popType.value })
  const allFeatures = computed<string[]>(() => clusterFeatureOptions(featureArgs()))
  const featureOptions = computed<string[]>(() => clusterFeatureOptions({ ...featureArgs(), exclude: HMM_RE }))

  async function loadFeatures() {
    if (!enabled.value) return
    if (!projectUid.value || !imageUids.value[0]) { clusterFeatures.value = {}; featureFallback.value = []; return }
    const pt = popType.value
    const query = { projectUid: projectUid.value, imageUid: imageUids.value[0], popType: pt }
    const superseded = () => pt !== popType.value || query.imageUid !== imageUids.value[0]
      || query.projectUid !== projectUid.value
    try {
      // no reply (status 0) is logged by the catch below, as before — so not twice
      const d = await getJson<Record<string, any>>('/api/gating/channels', { query, quiet: [0] }) ?? {}   // eslint-disable-line @typescript-eslint/no-explicit-any
      if (superseded()) return                      // a popType / image switch since — that load applies
      loadedPopType.value = pt
      clusterFeatures.value = d.clusterFeatures ?? {}
      clusterIds.value = d.clusterIds ?? {}
      clusterMembers.value = d.clusterMembers ?? {}
      clusterRunAt.value = d.clusterRunAt ?? {}
      clusterAxes.value = d.clusterAxes ?? {}
      clusterRuns.value = d.clusterRuns ?? {}
      resolvedVn.value = d.valueName ?? 'default'
      const chans: string[] = d.channels ?? [], names: string[] = d.channelNames ?? []
      channelNames.value = names
      // a run that predates feature tracking falls back to the markers (by channel name) / motility
      featureFallback.value = popType.value === 'trackclust' ? (d.columns ?? [])
        : chans.map(c => channelColumnName(c, names, d.columns ?? []))
      // the run's own recorded column → label map. Region runs cluster on composition columns
      // (`spatial.comp.B_qc__tracked.immune`) whose meaning is a population name ("B/qc/_tracked"), so
      // the heatmap rows need that relabelling; cluster runs record none — their features are names.
      featureLabels.value = d.clusterFeatureLabels ?? {}
      const obs: string[] = d.cellObsMeasures ?? []
      hmmStateCols.value = obs.filter(c => c.startsWith('live.cell.hmm.state.'))
      hmmTransitionCols.value = obs.filter(c => c.startsWith('live.cell.hmm.transitions.'))
      suffixes.value = d.clusterSuffixes ?? []
      if (suffixes.value.length && !suffixes.value.includes(suffix.value)) suffix.value = suffixes.value[0]
    } catch (e) {
      if (superseded()) return
      // an error reply was logged by the client; it just clears the features
      if (e instanceof ApiError && e.status !== 0) { clusterFeatures.value = {}; featureFallback.value = []; return }
      log.error(`Cluster features: ${e instanceof Error ? e.message : String(e)}`, { source: 'cluster' })
      clusterFeatures.value = {}; featureFallback.value = []
    }
  }

  // Cluster pops only apply to images IN THE RUN (carry clusters.{suffix} — the recorded `partOf`).
  const runMembers = computed<string[]>(() => clusterMembers.value[suffix.value] ?? [])
  const validUids = computed<string[]>(() =>
    runMembers.value.length ? imageUids.value.filter(u => runMembers.value.includes(u)) : imageUids.value)
  const strayUids = computed<string[]>(() =>
    runMembers.value.length ? imageUids.value.filter(u => !runMembers.value.includes(u)) : [])
  const missingUids = computed<string[]>(() =>
    runMembers.value.filter(u => !imageUids.value.includes(u)))

  // resolve a highlight set (pop paths) to shown populations (colour + owned cluster IDs) via the store.
  // Scoped to the CURRENT run: only pops filtering this run's `clusters.{suffix}` — the store holds every
  // run's pops for the segmentation in one sidecar, so a stale highlight from another run is ignored here
  // (keeps the per-population heatmap / UMAP colouring on the run you're viewing). The owned ids are
  // `clusterPopIds` over the run's ids: a `neq 3` pop holds every cluster but 3, never 3 itself.
  // `stale`: picked before a run it reads was re-run, or built under a population that was (as Julia
  // `cluster_pop_stale_in`) — the plots warn (`shownPopsStale`)
  const outOfDate = (path: string) => g.flat.some(p => (path === p.path || path.startsWith(`${p.path}/`)) &&
    clusterPopOutOfDate(p, clusterRunAt.value[clusterRunOf(popType.value, p.filter?.measure)], clusterRunAt.value))
  const shownPopsFor = (hl: string[]): ShownPop[] => g.flat
    .filter(p => hl.includes(p.path) && p.filter?.measure === clusterMeasure(popType.value, suffix.value))
    .map(p => ({ path: p.path, name: p.name, colour: p.colour,
                 clusterIds: clusterPopIds(p.filter, clusterIds.value[suffix.value] ?? []),
                 ...(outOfDate(p.path) ? { stale: true } : {}) }))

  // drive the caller's gating store for the pop tree: primary = first valid image,
  // the rest mirror every mutation so cluster pops land set-wide. Re-sync on selection/suffix change.
  // `resolvedVn` is a dependency (not just read): loadFeatures resolves it asynchronously, so without it
  // the tree could stay pinned to the initial 'default' after the real segmentation value_name lands.
  // Gated on `loadedPopType` (like featureOptions): on a popType switch the members and value_name on
  // hand are the previous popType's, so binding waits for the new response (clusterStoreBinding).
  const currentBinding = () => clusterStoreBinding({ enabled: enabled.value, projectUid: projectUid.value,
    validUids: validUids.value, resolvedVn: resolvedVn.value, popType: popType.value,
    loadedPopType: loadedPopType.value })
  const bindStore = () => {
    const b = currentBinding()
    if (!b) return
    g.selectImage(b.uid, b.vn, b.popType).then(() => {
      // a newer bind superseded this one while it loaded — it sets the mirror set for its own run
      if (sameClusterStoreBinding(b, currentBinding())) g.mirrorUids = b.mirror
    })
  }
  watch([validUids, suffix, popType, projectUid, enabled, resolvedVn, loadedPopType], bindStore, { immediate: true })
  // reload the run/feature metadata when the image set / project / popType changes (or on enable)
  watch([projectUid, () => imageUids.value.join(','), popType, enabled], loadFeatures, { immediate: true })
  // A task finishing on one of THESE images must also reload the run METADATA, not just the panels'
  // data. The plots (heatmap / UMAP) each call useDataRefresh themselves, so they refetch — but this
  // context owns the run (suffix) list, the tickable cluster/region IDs, the heatmap's feature rows and
  // their labels, and it used to reload only when the image selection or popType changed. So re-running
  // clustering left the page showing the OLD run list, the old ID universe and the old feature rows,
  // with the heatmap still requesting the previous run's columns — "I re-ran it and nothing changed".
  // Same primitive, same global autoRefreshOnTask toggle, so cluster/region pages behave like the rest.
  useDataRefresh(() => imageUids.value, loadFeatures)
  // a channel rename renames the features (the server names them) — refetch
  useImageMetaRefresh(() => imageUids.value, loadFeatures)

  // the label map a plot should use for the CURRENT run: the run's own column→label map (region runs).
  // Hosts pass this as `nameMap`.
  const labelMap = computed<Record<string, string>>(() => featureLabels.value[suffix.value] ?? {})

  return {
    suffixes, clusterFeatures, featureFallback, channelNames, featureLabels, labelMap,
    clusterIds, clusterMembers, clusterRunAt, clusterAxes, clusterRuns, resolvedVn,
    hmmStateCols, hmmTransitionCols, allFeatures, featureOptions,
    runMembers, validUids, strayUids, missingUids, loadFeatures, shownPopsFor,
  }
}
