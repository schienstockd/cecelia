import { ref, shallowRef, computed, watch, onMounted, onUnmounted, type Ref } from 'vue'
import { useWsStore } from '../stores/ws'
import { useDataRefresh } from './useDataRefresh'
import { useWhenVisible } from './useKeepAlive'
import { useViewState } from './useViewState'
import { tkey, parseTkey, attrGroupsOf, orderedAttrGroups } from '../plots/series'
import { useProjectStore } from '../stores/project'
import { resolvePopType, granularityFor, popTypeOptions, type PopTypeSpecLike } from '../plots/popTypes'
import { defaultVis, type VisProps } from '../plots/plot'
import { fetchImageAttrs, type ImageAttr } from './useImageAttrs'
import type { PlotSpec, PlotSeries, SegmentationPops, SeriesTarget } from '../plots/types'
import { fetchSegmentationPops, type PopsQuery } from '../plots/populations'
import { latestRun } from '../utils/debouncedLatest'
import { getJson, tryApi } from '../utils/api'
import { makePopPathRemap, type PopIdent } from '../utils/popRenameRemap'
import { usePopSelectionMode } from './usePopSelectionMode'
import { gateSignatures, changedPopPaths, booleanDeps, popChangeKey, seriesReloadToken, type SigNode } from '../utils/popChanges'
import { UNASSIGNED_POP } from '../plots/fixedColours'
import { useSetDesign } from './useSetDesign'
import { designCompare, designCompareApply, designMark, designReplicateAttrs, designUnitAttrs, dotLevels, resolveDots,
         uidReplicates } from '../utils/experimentDesign'
import type { StatUnit } from '../utils/statUnitState'

// Data + shared view-state for a summary-plot surface — the part that is IDENTICAL whether the plots
// float freely (SummaryCanvas, per-module) or sit in a grid (LayoutCanvas, /analysis). Extracted so the
// two hosts share ONE implementation (see feedback_use_existing_framework): plot-spec registry,
// populations-by-segmentation, image attributes + the compare cluster, and the canvas-level shared bag
// (compare mode / scope / global eye-selection + vis / pool). The PANEL vs SLOT model stays in the host.
//
// `shared` is the per-canvas persisted bag (from useCanvasPanels for SummaryCanvas, from the layout
// store for LayoutCanvas) — canvas-level options live in it via useViewState so they survive navigation.
export function useSummaryData(opts: {
  projectUid: Ref<string>
  imageUids: Ref<string[]>
  setUid: Ref<string | null>
  module: string | null | undefined
  shared: Ref<Record<string, unknown>>
  // The id of the ACTIVE slot's/panel's spec. The population picker's popType/granularity follow the
  // ACTIVE plot's spec rather than the first registered one, so a canvas hosting a MIX of popTypes
  // (flow / live / clust / trackclust / region) surfaces the RIGHT pops for whichever plot is selected.
  // Passed by BOTH hosts (LayoutCanvas and SummaryCanvas) — it was board-only while every module page's
  // specs happened to share a popType, which the per-poptype population summaries broke. Still optional
  // so a host with a single spec need not thread it; `specs[0]` is then correct by definition.
  activeSpecId?: Ref<string | null>
  // The ACTIVE panel's chosen pop type, for a spec that offers several (the collapsed "Population
  // summary"). This is what makes the population manager a view of the active plot's family: the plot
  // owns the choice, the manager follows it. Ignored when the active spec offers only one.
  activePopType?: Ref<string | null>
  // The ACTIVE slot's population FAMILIES when that slot is not a summary spec at all — an interactive
  // plot that slices by population (the two track plots) declares them on its registry entry
  // (`popTypeSpecFor`). Without this the picker would fall back to `specs[0]` — whichever summary spec the
  // registry happens to return first — and list a family the active plot cannot draw. Same three readers
  // (`resolvePopType`/`granularityFor`/`popTypeOptions`) either way; only where the list comes from differs.
  activeFamily?: Ref<PopTypeSpecLike | null>
}) {
  const { projectUid, imageUids, setUid, module } = opts
  const ws = useWsStore()
  const imageUid = computed(() => imageUids.value[0] ?? null)

  const { compareMode, compareAttr, compareAttr2, attrOrder, scope, sel: gSel, vis: gVis, poolGroups, designApplied, dots } =
    useViewState(opts.shared, {
      // DEFAULT = per_image, not 'image'. `'image'` means "the first selected image only", so with the
      // old default you could tick five images and see one, with nothing but a dropdown labelled
      // `compare` to say so. `canCompare` already gates this on there BEING several images, so a
      // single-image selection behaves exactly as before; picking `image` explicitly is still how you
      // focus on one. Only NEW canvases take this — `useViewState` seeds a default just once, so a
      // saved canvas keeps whatever it stored.
      compareMode: 'per_image' as 'image' | 'per_image' | 'summarised' | 'by_attr',
      compareAttr: '' as string,
      compareAttr2: '' as string,
      // the user's order of the attribute groups, per attribute combination (`groupOrderKey`) — so
      // switching Treatment → Mouse and back keeps each one's order
      attrOrder: {} as Record<string, string[]>,
      scope: 'global' as 'global' | 'local',
      sel: [] as string[],
      vis: defaultVis() as VisProps,
      poolGroups: false as boolean,
      // the set's experiment design was applied to the compare row once (designCompareApply)
      designApplied: false as boolean,
      // what each point on the canvas's plots is — each cell/track, image, or the design's unit or
      // replicate; '' = the design's replicate (each cell/track with no design). A plot can override it.
      dots: '' as StatUnit | '',
    })
  // MANUAL APPLY (opt-in) — for a user with many pops/images where every toggle firing a fetch
  // trickles pops into the plot. When on, the picker's toggles stage into `stagedSel` and the
  // plots stay on `gSel` until Apply. Default off. Only affects GLOBAL scope pop selection
  // (local-scope selection is per-panel and doesn't have the same burst pattern). Shared shape
  // with the cluster + gate hosts via `usePopSelectionMode` — one toggle, one Apply chip.
  // Note: `remapStaged` not destructured — the segPops watcher below applies the same array-level
  // remap (`localSelRemap`) to both gSel and stagedSel inline, since it's already popType-filtered.
  const { manualApply, stagedSel, hasStaged, stagedChangeCount, applyStaged, discardStaged,
          deferUntilApply } = usePopSelectionMode({ shared: opts.shared, live: gSel })

  const canCompare = computed(() => !!setUid.value && imageUids.value.length > 1)
  const crossImage = computed(() => compareMode.value !== 'image' && canCompare.value)
  const panelSetUid = computed(() => crossImage.value ? setUid.value : null)
  const panelImageUids = computed(() => crossImage.value ? imageUids.value : undefined)
  const panelScope = computed<'per_image' | 'summarised'>(() =>
    compareMode.value === 'summarised' ? 'summarised' : 'per_image')

  // image attributes available across the set (for "by attribute" compare); the chosen one is sent as
  // groupAttr so images sharing a value pool into one series labelled by the value. Fetch via the
  // shared helper (same impl as the UMAP colour/facet-by-attribute picker).
  const setAttrs = ref<ImageAttr[]>([])
  async function loadAttrs() {
    setAttrs.value = canCompare.value
      ? await fetchImageAttrs(projectUid.value, setUid.value, imageUids.value) : []
  }
  watch([compareMode, setAttrs, compareAttr], () => {
    if (compareMode.value === 'by_attr' && !compareAttr.value && setAttrs.value.length)
      compareAttr.value = setAttrs.value[0].name
    if (compareAttr2.value && (compareAttr2.value === compareAttr.value
        || !setAttrs.value.some(a => a.name === compareAttr2.value)))
      compareAttr2.value = ''
  })
  // The set's experiment design (T1, T2): an untouched canvas compares by its group, once; the plots
  // take its replicate as the unit they offer (`designReplicateAttrs`).
  const { design, grid: designGrid } = useSetDesign(projectUid, setUid)
  watch([design, setAttrs], () => {
    const patch = designCompareApply({ compareMode: compareMode.value, compareAttr: compareAttr.value,
      compareAttr2: compareAttr2.value, designApplied: designApplied.value }, design.value, setAttrs.value.map(a => a.name))
    if (!patch) return
    if (patch.compareAttr !== undefined) compareAttr.value = patch.compareAttr
    if (patch.compareAttr2 !== undefined) compareAttr2.value = patch.compareAttr2
    if (patch.compareMode !== undefined) compareMode.value = patch.compareMode as typeof compareMode.value
    designApplied.value = true
  })
  const designReplicate = computed(() => designReplicateAttrs(design.value))
  const designUnit = computed(() => designUnitAttrs(design.value))
  // image uid → its replicate key, so a plot can say "9 locations from 3 mice"
  const designUidReplicate = computed(() => uidReplicates(designGrid.value))
  // the canvas's dots: the levels on offer, and the one picked (the design's n until someone picks)
  const dotsLevels = computed(() => dotLevels(designReplicate.value, designUnit.value,
    granularity.value === 'track' ? { one: 'track', many: 'tracks' } : { one: 'cell', many: 'cells' }))
  const canvasDots = computed<StatUnit>({
    get: () => resolveDots(dots.value, dotsLevels.value, designReplicate.value.length ? 'replicate' : 'individual'),
    set: v => (dots.value = v),
  })
  const designMarkState = computed(() =>
    designMark(design.value, compareMode.value, panelGroupAttr.value, setAttrs.value.map(a => a.name)))
  // the bullseye's click: compare as the design does (the user can change it again; it sticks)
  function useDesignCompare() {
    const c = designCompare(design.value)
    if (!c) return
    compareMode.value = 'by_attr'
    compareAttr.value = c.compareAttr
    compareAttr2.value = c.compareAttr2
  }
  const panelGroupAttr = computed<string[]>(() =>
    compareMode.value === 'by_attr' && crossImage.value
      ? [compareAttr.value, compareAttr2.value].filter(Boolean) : [])
  const attrOptions2 = computed(() => setAttrs.value.filter(a => a.name !== compareAttr.value))
  // The attribute groups the selected images form, in the order the plots draw them: the user's dragged
  // order first, the rest category-sorted — the server applies the same rule to `groupOrder`
  // (`_ordered_cats`, plot_data.jl), so the strip and the plots agree.
  const project = useProjectStore()
  const groupOrderKey = computed(() => panelGroupAttr.value.join(' × '))
  const attrGroups = computed<string[]>(() => {
    if (!panelGroupAttr.value.length) return []
    const present = attrGroupsOf(imageUids.value.map(uid => ({ uid, attr: project.imageAttr(uid) })), panelGroupAttr.value)
    return orderedAttrGroups(present, attrOrder.value[groupOrderKey.value])
  })
  function setAttrOrder(groups: string[]) {
    if (groupOrderKey.value) attrOrder.value = { ...attrOrder.value, [groupOrderKey.value]: [...groups] }
  }

  // available plot specs (per-module registry; null module = universal → all specs)
  const specs = ref<PlotSpec[]>([])
  const specById = computed(() => Object.fromEntries(specs.value.map(s => [s.id, s])))
  // active plot's spec (board only; each spec carries ONE popType because the plots are split per
  // module page) — its popType/granularity drive the picker so a mixed board surfaces the right pops.
  const activeSpec = computed(() => opts.activeSpecId?.value ? specById.value[opts.activeSpecId.value] : undefined)
  // The pop type the population picker lists = the ACTIVE plot's. For a spec offering a choice that is
  // the panel's own pick (resolved against what this page offers, so a pick carried over from the board
  // can't ask for a family this page hasn't got); for a single-family spec it is simply that family.
  // Granularity always follows the pop type — never the spec — because they differ per family.
  // an interactive slot's declared families win over any spec: it IS the active plot
  const effSpec = computed(() => opts.activeFamily?.value ?? activeSpec.value ?? specs.value[0])
  const popType = computed(() =>
    effSpec.value ? resolvePopType(effSpec.value, opts.activePopType?.value ?? null) : 'live')
  const granularity = computed(() =>
    effSpec.value ? granularityFor(effSpec.value, popType.value)
      : (specs.value.some(s => s.dataSource.granularity === 'track') ? 'track' : 'cell'))
  async function loadSpecs() {
    const r = await tryApi(getJson<typeof specs.value>('/api/plots/definitions', { query: { module } }))
    specs.value = r.ok ? (r.data ?? []) : []
  }

  // populations across the selected images, grouped by segmentation (drives the picker — holds ONLY the
  // active popType on the mixed board, since it follows the active slot).
  const segPops = ref<SegmentationPops[]>([])
  // Population colours, ACCUMULATING across popTypes (keyed `${valueName}${path}`; colours are stable).
  // A plain computed(segPops) would drop every OTHER popType's colours the moment the active slot
  // switches — so the non-active slots (and a full-board PDF export) render grey. We instead MERGE each
  // load into a persistent map so once a popType's colours have loaded they stay available for its
  // slots even while another popType is active; pop tree reload re-merges to refresh any changed colour.
  const popColors = ref(new Map<string, string>())
  function mergeColors(groups: SegmentationPops[]) {
    if (!groups.length) return
    const m = new Map(popColors.value)
    for (const g of groups) for (const p of g.populations) m.set(`${g.valueName}${p.path}`, p.colour)
    popColors.value = m
  }
  // The query grammar lives in `plots/populations.ts` — ONE reader, because the Track canvas's rail asks
  // the same question and a second copy of the setUid/imageUid branch is how the two would drift.
  const popsQuery = (pt: string, gran: string) =>
    ({ projectUid: projectUid.value, imageUids: imageUids.value, setUid: setUid.value,
       popType: pt, granularity: gran as 'cell' | 'track' })
  // latest-wins: an image / set / popType switch whose earlier reply lands last must not list the
  // previous selection's populations
  const popsLoader = latestRun<PopsQuery>(async (q, isCurrent, signal) => {
    const groups = await fetchSegmentationPops(q, signal)
    if (!isCurrent()) return
    segPops.value = groups
    mergeColors(groups)
    warmColors()
  })
  function loadPops(): Promise<void> {
    if (!imageUid.value && !imageUids.value.length) { popsLoader.cancel(); segPops.value = []; return Promise.resolve() }
    return popsLoader.run(popsQuery(popType.value, granularity.value))
  }
  // Pre-warm colours for EVERY (popType, granularity) the specs can offer — the board hosts a mix, but
  // loadPops only fetches the ACTIVE slot's popType. Without this, a slot never made active has no
  // colours, so a full-board PDF export paints it grey. Colours are stable → a single seed each is
  // enough. Enumerates each spec's FULL option list (not just its default), so a page whose one spec
  // offers several families — Phenotype's gated + cell clusters — is warmed for all of them.
  async function warmColors() {
    if (!imageUid.value && !imageUids.value.length) return
    const combos = new Map<string, { pt: string; gran: string }>()
    for (const s of specs.value)
      for (const o of popTypeOptions(s))
        combos.set(`${o.popType}|${o.granularity}`, { pt: o.popType, gran: o.granularity })
    if (combos.size <= 1) return
    await Promise.all([...combos.values()].map(async c => {
      mergeColors(await fetchSegmentationPops(popsQuery(c.pt, c.gran)))
    }))
  }

  // series colour = the POPULATION colour so a population reads identically across images. A COMPUTED
  // returning the resolver (not a plain function) so its IDENTITY changes whenever popColors updates →
  // the panel's buildOpts (which captures colorOf) recomputes and the plot re-renders. A stable
  // function reference would leave colours grey until the next data change — the "grey on load until I
  // toggle a population" bug (colours arrive from loadPops AFTER the first render).
  const seriesColor = computed(() => {
    const m = popColors.value
    return (s: PlotSeries): string => m.get(s.pop) ?? UNASSIGNED_POP
  })

  // live updates: the server broadcasts gating:pop-tree after any gate mutation. The picker list
  // refreshes at once; plot refetches are TARGETED — only panels plotting a changed pop (or one under
  // it) refetch, by the rule the gating plots use (`utils/popChanges.ts`) — and held for Apply in
  // manual-apply mode. `reloadToken` is the untargeted part: manual reload + task completion.
  const reloadToken = ref(0)
  const popChanges = ref<Record<string, number>>({})   // popChangeKey → change counter
  const anyPopChange = ref(0)                          // panels that plot no pop follow every change
  const lastSigs = new Map<string, Map<string, string>>()   // per broadcast document
  const heldChanged = new Set<string>()
  function applyPopChanges() {
    const next = { ...popChanges.value }
    for (const k of heldChanged) next[k] = (next[k] ?? 0) + 1
    heldChanged.clear()
    popChanges.value = next
    anyPopChange.value++
  }
  // a WS handler is not a watcher, so the kept-alive pause doesn't reach it — defer by hand, so a
  // hidden page doesn't refetch on every gate edit made elsewhere (composables/useKeepAlive.ts)
  const whenVisible = useWhenVisible()
  const reloadFromPopTree = () => { loadPops(); deferUntilApply('plots', applyPopChanges) }
  function onPopTree(d: unknown) {
    const m = d as { imageUid?: string; valueName?: string; popType?: string
                     tree?: { populations?: SigNode[] } }
    if (m.imageUid && imageUids.value.length && !imageUids.value.includes(m.imageUid)) return
    const vn = m.valueName ?? ''
    if (m.tree) {
      const doc = `${m.imageUid}\t${vn}\t${m.popType}`
      const pops = m.tree.populations ?? []
      const sigs = gateSignatures(pops)
      for (const p of changedPopPaths(lastSigs.get(doc), sigs, booleanDeps(pops))) heldChanged.add(popChangeKey(vn, p))
      lastSigs.set(doc, sigs)
    }
    whenVisible(reloadFromPopTree)   // stable identity: whenVisible dedupes a hidden page's queue by it
  }
  /** The refetch token of a panel plotting `series` — bind it to the panel's `reloadToken`. */
  const panelReloadToken = (series: readonly SeriesTarget[]) =>
    seriesReloadToken(reloadToken.value, popChanges.value, series, anyPopChange.value)
  // a task finishing on one of THESE images → refetch (pop list may have new pops; data may have
  // changed in place). Same mechanism as the gate pop tree above; targeted per-image via useDataRefresh.
  useDataRefresh(() => imageUids.value, () => { loadPops(); reloadToken.value++ })
  // Manual reload — hosts wire this to the CanvasSidePanel reload button. Same chokepoint as the
  // auto path (bump reloadToken → every panel that watches it refetches), but ungated.
  const reload = () => { loadPops(); reloadToken.value++ }
  watch([() => imageUids.value.join(','), popType, setUid], () => { loadPops(); loadAttrs() })
  // Prune / rename-preserve gSel across pop mutations. ONLY once we actually have populations —
  // segPops is transiently [] during load / image-switch / a failed fetch; pruning then would wipe a
  // restored selection (and it would save back empty). Guard so an empty segPops never clears gSel.
  // popType-AWARE: only remap keys of the CURRENTLY-LOADED popType. On the mixed board (popType follows
  // the active slot), segPops holds only one popType at a time — pruning blindly would drop the OTHER
  // plots' selections (e.g. selecting a trackclust pop-summary slot wiped the track-measure plots'
  // live/track pops). Keep any key whose popType isn't the current one; it belongs to another slot.
  // Rename-preserve: `Population.uid` (per `SegmentationPops`) survives a rename, so we key by uid
  // via `makePopPathRemap` — a rename swaps in the pop's NEW tkey, a delete drops it. The pre-uid
  // pruner intersected on tkey and silently dropped every rename. See docs/todo/POP_SYNC_PLAN.md.
  const _asTkeyIdents = (groups: typeof segPops.value): PopIdent[] => {
    const out: PopIdent[] = []
    for (const gp of groups) for (const p of gp.populations) {
      out.push({ key: tkey(p.popType, gp.valueName, p.path), uid: p.uid })
    }
    return out
  }
  let _prevSegIdents: PopIdent[] = []
  // Snapshot of {prev, next} idents at the last segPops change — hosts read `localSelRemap` from
  // their OWN segPops watcher to prune each panel's LOCAL selection with the same uid-aware
  // semantics. Composable's watcher is registered first (during setup) → it fires FIRST and updates
  // this pair before the host's watcher observes it.
  const _segPopsIdentsPair = shallowRef<{ prev: PopIdent[]; next: PopIdent[] }>({ prev: [], next: [] })
  const localSelRemap = computed(() => {
    const { prev, next } = _segPopsIdentsPair.value
    const map = makePopPathRemap(prev, next)
    const pt = popType.value
    return (sel: readonly string[]): string[] => sel.flatMap(k => {
      if (parseTkey(k).popType !== pt) return [k]
      const mapped = map(k)
      return mapped !== null ? [mapped] : []
    })
  })
  watch(segPops, (next) => {
    if (!next.length) return
    const nextIdents = _asTkeyIdents(next)
    _segPopsIdentsPair.value = { prev: _prevSegIdents, next: nextIdents }
    const remap = localSelRemap.value
    gSel.value = remap(gSel.value)
    // The staged bag needs the same remap for the same reason gSel does — a rename mid-edit
    // would otherwise drop the pending pop. Reuse `localSelRemap`, which already filters by
    // the currently-loaded popType (mixed board: don't touch other-popType keys).
    stagedSel.value = remap(stagedSel.value)
    _prevSegIdents = nextIdents
  })
  onMounted(async () => { ws.on('gating:pop-tree', onPopTree); await loadSpecs(); await loadPops(); await loadAttrs() })
  onUnmounted(() => { ws.off('gating:pop-tree', onPopTree); popsLoader.cancel() })

  return {
    // data
    specs, specById, popType, granularity, segPops, popColors, setAttrs, seriesColor, reloadToken,
    panelReloadToken, anyPopChange,
    localSelRemap, reload, loadSpecs, loadPops, loadAttrs,
    // shared view-state
    compareMode, compareAttr, compareAttr2, scope, gSel, gVis, poolGroups,
    // manual-apply staging (opt-in)
    manualApply, stagedSel, hasStaged, stagedChangeCount, applyStaged, discardStaged,
    // compare-derived
    canCompare, crossImage, panelSetUid, panelImageUids, panelScope, panelGroupAttr, attrOptions2, designReplicate, designMarkState, useDesignCompare,
    designUnit, designUidReplicate, dotsLevels, canvasDots,
    attrGroups, setAttrOrder,
  }
}
