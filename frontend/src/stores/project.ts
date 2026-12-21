import { defineStore, acceptHMRUpdate } from 'pinia'
import { ref, nextTick, watch } from 'vue'
import { useCanvasPanelsStore } from './canvasPanels'
import { useAnalysisTabsStore } from './analysisTabs'
import { useAnalysisLayoutStore } from './analysisLayout'
import { useSettingsStore } from './settings'
import { imageVersionsChanged, prunedImageVersion } from '../utils/staleImageVersion'
import type { CropSource } from '../utils/cropSource'
import type { AcquisitionSettings, AcquisitionMissing } from '../utils/acquisitionSettings'
import type { CleanupFactsChannel } from '../utils/acquisitionLightPath'
import { publishViewerImageMeta } from '../lib/viewerImageMetaChannel'
import { getJson, postJson } from '../utils/api'
import { clearFrameGeometryCache } from '../tasks/paramAdvisors'
import { clearThumbCache } from '../utils/imageThumbs'
import type { AttrRule } from '../utils/attrRules'
import { fillFromRules } from '../utils/attrRulesApi'
import { useLogStore } from './log'

// Image-table sort preference (which column + direction) — see utils/imageTable.sortImages.
export interface ImageSort { key: string; dir: 'asc' | 'desc' }

export interface CciaImage {
  uid: string
  name: string
  status: 'pending' | 'converting' | 'done' | 'failed'
  sizeC?: number | null
  sizeT?: number | null
  sizeZ?: number | null
  physicalSizeX?: number | null
  physicalSizeY?: number | null
  physicalSizeZ?: number | null
  physicalSizeUnit?: string | null
  physicalSizeZCorrected?: boolean | null
  timeIncrement?: number | null
  timeIncrementUnit?: string | null
  channelNames?: string[]
  oriPath?: string | null                 // original source file location (before OME-Zarr conversion)
  extraMeta?: Record<string, string | number | boolean>  // any other meta not surfaced as a field
  acquisition?: AcquisitionSettings | null  // source-file microscope settings (utils/acquisitionSettings.ts)
  acquisitionMissing?: AcquisitionMissing | null  // why there are none (omezarr/acquisition.jl)
  cleanupFacts?: { channels?: CleanupFactsChannel[] } | null  // import probe per channel (qc.jl img_cleanup_facts)
  cropSource?: CropSource | null           // set on a crop: source image + version + pixel box
  filepath?: string                       // active version filename (for display)
  activeValueName?: string                // active value name (the _active key from versioned dict)
  filepaths?: Record<string, string>      // valueName → filename (all versions, excludes _active)
  labels?: Record<string, string[]>        // valueName → [filename, …] (segmentation outputs)
  // Value names with a MEASUREMENT TABLE, which is not the same set as `labels`: they are two
  // independent ccid.json registries. A directly-imported track set has a table and NO mask, so it
  // appears here and not in `labels` — the viewer unions the two so it is not invisible.
  labelPropsNames?: string[]
  activeLabelSet?: string                 // the label set the image opens on; '' when its readers disagree (label_props_active_pin)
  // Skeleton-labels from segment.branching — kept separate from `labels` so the generic labels
  // picker never lists them (see BRANCHING_PLAN Decision 6). Viewer surfaces them as a distinct toggle.
  branchLabels?: Record<string, string[]>
  // Spatial neighbour graphs from spatialAnalysis.cellNeighbours, keyed by RUN suffix (the graph pools
  // across segmentations, so it is not a value_name). Feeds `valueNameSelection` with
  // `field: "spatialGraphs"` on the analyses that consume a graph.
  spatialGraphs?: Record<string, string>
  // Segmentations with MEASURED tracks — the `{vn}__tracks.h5ad` sidecars found on disk (see
  // img_track_value_names). THE local answer to "is this image tracked": the run log is not (a
  // migrated project carries tracks with no `tracking.*` entry), and `labels` reads the same either way.
  trackValueNames?: string[]
  // Run suffixes for the namespaces a `valueNameInput` can suggest from (VALUE_NAME_INPUT_PLAN).
  // Plain arrays, not versioned dicts: these are listed from disk / a sidecar manifest, never
  // registered in ccid.json, so there is no `_active` to carry.
  statsSuffixes?: string[]      // spatialAnalysis.neighbourStats runs
  roiSuffixes?: string[]        // spatialAnalysis.roiDiscovery ROI sets (rois/{suffix}.json)
  patternSuffixes?: string[]    // spatialAnalysis.spatialPattern runs (spatialPattern/{suffix}.json)
  proximitySuffixes?: string[]  // spatialAnalysis.proximityProfile runs (proximity/{suffix}.json)
  regionEdgeSuffixes?: string[] // spatialAnalysis.regionEdge runs (regionEdges/{name}.json)
  clusterSuffixes?: string[]    // clustPops / clustTracks runs, for the ACTIVE segmentation
  regionSuffixes?: string[]     // clustRegions runs, same segmentation, separate family
  gatedValueNames?: string[]    // segmentations with cell gates below the root (`img_gated_value_names`)
  attr?: Record<string, string>           // user-defined metadata attributes
  included?: boolean                      // false ⇒ excluded from processing (default/absent = included)
  note?: string                           // optional free-text reason (e.g. why excluded)
  // The user's rating, any number per set: '' / 'good' (the star) / 'caution' (read with care).
  // Drives the rating button and the Scored row filter, nothing else — no effect on selection,
  // runs, or processing (utils/inclusion.ts → IMAGE_RATINGS).
  rating?: import('../utils/inclusion').ImageRating
  qc?: Record<string, import('../lib/qc').QcDoc>  // "funName/valueName" → QC doc (docs/todo/QC_PLAN.md)
  runLog?: import('../utils/runLog').RunLogEntry[]  // automatic per-image run history (provenance)
  intensitySources?: Record<string, string>  // version holding denoised pixels → the version to measure intensities from, '' = none lines up
  derivedFrom?: string | null   // the image it was made from (crop, copy, projection…), else null
}

export interface CciaSet {
  uid: string
  name: string
  recipe?: string | null   // the processing recipe it follows (GUI_CLARITY_PLAN Decision 13); utils/setRecipe.ts
  attrRules?: AttrRule[] | null   // how its image attributes are derived; utils/attrRules.ts
  images: CciaImage[]
}

export const useProjectStore = defineStore('project', () => {
  const sets = ref<CciaSet[]>([])
  // WHICH project the sets above belong to. The store holds no other clue: a set carries a uid and a
  // name and nothing that says where it came from, so every consumer of `sets` was trusting that
  // whoever wrote them wrote the open project's. Recorded so that trust is checkable — see
  // `belongsToOpenProject` and its use in `projectMeta.openProject`.
  const loadedProjectUid = ref<string | null>(null)
  const activeSetUid = ref<string | null>(null)
  const viewerImageUid = ref<string | null>(null)
  // WHICH image the user is currently focused on IN A VIEWER — viewer or the browser (WebGPU) viewer.
  // Read by the Viewer chip (`useViewerLauncher`), the guide ctx and the autoshow claims; `viewerImageUid`
  // is napari's and no longer written.
  //
  // Writers: the image table's ↗ (ImageTable `openViewer`) and the viewer window's focus bridge
  // (`cc.viewerFocus`, below).
  const openImageUid = ref<string | null>(null)
  // Data freshness — TARGETED per-image invalidation. A finished task (ws `task:status` == 'done')
  // bumps only the image(s) it touched; a plot watches `dataVersionFor(itsImages)` and refetches ONLY
  // when one of the images IT shows changed — not on every task in the project. This replaces the
  // per-plot reload buttons without the Shiny-style "invalidate the world". Set-scope tasks report one
  // representative member uid (see api/src/sockets.jl), so set plots — which watch all their member
  // images incl. the rep — still refresh; a non-rep member's single-image plot is the one gap (rare).
  // See docs/todo/TASK_DATA_REFRESH_PLAN.md.
  const dataVersion = ref<Record<string, number>>({})
  const bumpDataVersion = (imageUid: string) => {
    if (imageUid) dataVersion.value[imageUid] = (dataVersion.value[imageUid] ?? 0) + 1
  }
  // combined version for a set of images — reactive (reads the per-uid counters), so a plot can
  // `watch(() => dataVersionFor(itsImageUids), refetch)` and only fire when one of them bumps.
  const dataVersionFor = (uids: string[]): number =>
    uids.reduce((sum, u) => sum + (dataVersion.value[u] ?? 0), 0)
  // A reset counts every image from 0 again, so a module cache keyed on (uid, rev) — frame geometry,
  // thumbnails — goes with it; else a re-run's rev 1 becomes rev 0 again and hits the old store's entry.
  // `dataEpoch` counts the resets, for a component's own map keyed on the rev (ImageTable's thumbnails).
  const dataEpoch = ref(0)
  function resetDataVersions() {
    dataVersion.value = {}
    dataEpoch.value++
    clearFrameGeometryCache()
    clearThumbCache()
  }

  // Remembered per-page image selection (the run-table checkboxes), keyed by `${scope}|${setUid}`
  // so it survives navigating away from a module page and back. `scope` is the module name (so a
  // module's selection is its own — e.g. gating's single-select doesn't bleed into segment).
  // In-memory (session-scoped); generic for every module page via ModuleLayout/ImageTable.
  const imageSelection = ref<Record<string, string[]>>({})
  const _selKey = (scope: string, setUid: string) => `${scope}|${setUid}`
  const getImageSelection = (scope: string, setUid: string): string[] =>
    imageSelection.value[_selKey(scope, setUid)] ?? []
  function setImageSelection(scope: string, setUid: string, uids: string[]) {
    imageSelection.value = { ...imageSelection.value, [_selKey(scope, setUid)]: uids }
  }

  /**
   * Land a page on these images: make `setUid` the active set and select `uids` in module `scope`.
   * Returns what to put back for an undo. The selection is written on the NEXT tick because this is
   * normally called around a navigation, and the arriving page's `ImageTable` seeds its checkboxes
   * from this same slot `onMounted` — a first-visit mount landing after us would commit the old
   * selection straight back over ours. One tick puts the write after the seed either way.
   */
  function focusImages(scope: string, setUid: string, uids: string[]) {
    const prev = { setUid: activeSetUid.value, selection: getImageSelection(scope, setUid) }
    if (activeSetUid.value !== setUid) activeSetUid.value = setUid
    if (uids.length) void nextTick(() => setImageSelection(scope, setUid, uids))
    return prev
  }

  // Remembered per-page image-table sort (column + direction), keyed like the selection so it
  // survives navigating away and back. null = natural (import) order. Session-scoped, per-project.
  const imageSort = ref<Record<string, ImageSort | null>>({})
  const getImageSort = (scope: string, setUid: string): ImageSort | null =>
    imageSort.value[_selKey(scope, setUid)] ?? null
  function setImageSort(scope: string, setUid: string, sort: ImageSort | null) {
    imageSort.value = { ...imageSort.value, [_selKey(scope, setUid)]: sort }
  }

  const activeSet = () => sets.value.find(s => s.uid === activeSetUid.value) ?? null

  /**
   * Do the loaded sets belong to `uid`?
   *
   * The image table showed a PREVIOUS project's images while the sidebar named the new one — a state
   * the load path cannot produce on its own (one caller, `current` and the sets written in the same
   * tick, everything downstream a computed), so something else has to be writing one of the two. This
   * is what makes that answerable instead of a guess: whoever loads the sets says which project they
   * are, and the answer is checked at the point where the two could disagree.
   *
   * `null` (nothing loaded, or a caller that predates the stamp) counts as belonging — the guard is
   * for a KNOWN mismatch, and treating "unknown" as wrong would empty the table on the honest path.
   */
  const belongsToOpenProject = (uid: string | null | undefined) =>
    !loadedProjectUid.value || !uid || loadedProjectUid.value === uid

  // Which set an image belongs to (an image lives in exactly one set). Used to key per-set viewer
  // viewer preferences (colour-by / show-3D / point size / overlay toggles) — see settings store.
  const setUidOfImage = (imageUid: string): string | null =>
    sets.value.find(s => s.images.some(i => i.uid === imageUid))?.uid ?? null

  // The image record for a uid, from whichever set holds it — image uids are unique project-wide, so
  // callers never need to know the set. One lookup instead of each caller re-walking `sets`.
  const imageByUid = (imageUid: string): CciaImage | null => {
    for (const set of sets.value) {
      const img = set.images.find(i => i.uid === imageUid)
      if (img) return img
    }
    return null
  }

  // Called when a project is opened — replaces the in-memory set/image list.
  function loadFromApi(apiSets: CciaSet[], projectUid?: string) {
    sets.value = apiSets
    loadedProjectUid.value = projectUid ?? null
    activeSetUid.value = sets.value[0]?.uid ?? null
    imageSelection.value = {}     // selections are per-project; don't carry across loads
    imageSort.value = {}          // …nor the per-page table sort
    resetDataVersions()           // per-image versions are per-project too (uids don't cross projects)
    useCanvasPanelsStore().clear()   // open plots are per-project too
    useAnalysisTabsStore().clear()   // …and the Analysis-canvas boards
    useAnalysisLayoutStore().clear() // …and their grid layouts
  }

  function clear() {
    sets.value = []
    loadedProjectUid.value = null
    activeSetUid.value = null
    viewerImageUid.value = null
    openImageUid.value = null
    imageSelection.value = {}
    imageSort.value = {}
    resetDataVersions()
    useCanvasPanelsStore().clear()
    useAnalysisTabsStore().clear()
    useAnalysisLayoutStore().clear()
  }

  function addSetFromApi(uid: string, name: string): CciaSet {
    const s: CciaSet = { uid, name, images: [] }
    sets.value.push(s)
    activeSetUid.value = s.uid
    return s
  }

  // Display name only — the uid is the identity, so nothing else in the store has to move (images are
  // held on the set object itself, and every per-set setting is keyed by uid).
  function renameSet(uid: string, name: string) {
    const set = sets.value.find(s => s.uid === uid)
    if (set) set.name = name
  }

  // The recipe a set follows, after `POST /api/sets/recipe` succeeded (null clears it).
  function setSetRecipe(uid: string, recipe: string | null) {
    const set = sets.value.find(s => s.uid === uid)
    if (set) set.recipe = recipe
  }

  // The set's attribute rules, after `POST /api/sets/attr-rules` stored them.
  function setSetAttrRules(uid: string, rules: AttrRule[]) {
    const set = sets.value.find(s => s.uid === uid)
    if (set) set.attrRules = rules
  }

  function deleteSet(uid: string) {
    sets.value = sets.value.filter(s => s.uid !== uid)
    if (activeSetUid.value === uid)
      activeSetUid.value = sets.value[0]?.uid ?? null
  }

  // Called after /api/images/register — images already have Cecelia UIDs on disk.
  function addImagesFromApi(setUid: string, images: CciaImage[]) {
    const set = sets.value.find(s => s.uid === setUid)
    if (!set) return
    set.images.push(...images)
  }

  function addImages(setUid: string, paths: string[]) {
    const set = sets.value.find(s => s.uid === setUid)
    if (!set) return
    for (const p of paths) {
      set.images.push({
        uid: crypto.randomUUID(),
        name: p.split('/').pop() ?? p,
        status: 'pending',
        filepath: p,
      })
    }
  }

  function deleteImage(setUid: string, imageUid: string) {
    const set = sets.value.find(s => s.uid === setUid)
    if (!set) return
    set.images = set.images.filter(i => i.uid !== imageUid)
  }

  // Ensure a set exists in the store (used when a move creates its destination on the fly).
  // Unlike addSetFromApi, does NOT switch the active set — a move shouldn't yank the user away.
  function ensureSet(uid: string, name: string): CciaSet {
    let s = sets.value.find(x => x.uid === uid)
    if (!s) { s = { uid, name, images: [] }; sets.value.push(s) }
    return s
  }

  // Move an image between two sets already in the store (manifest-only, mirrors the backend).
  // The destination must exist first (call ensureSet for a freshly created set).
  function moveImage(fromSetUid: string, toSetUid: string, imageUid: string) {
    if (fromSetUid === toSetUid) return
    const from = sets.value.find(s => s.uid === fromSetUid)
    const to   = sets.value.find(s => s.uid === toSetUid)
    if (!from || !to) return
    const idx = from.images.findIndex(i => i.uid === imageUid)
    if (idx === -1) return
    if (to.images.some(i => i.uid === imageUid)) { from.images.splice(idx, 1); return }
    const [img] = from.images.splice(idx, 1)
    to.images.push(img)
  }

  function updateImageStatus(imageUid: string, status: CciaImage['status']) {
    for (const set of sets.value) {
      const img = set.images.find(i => i.uid === imageUid)
      if (img) { img.status = status; return }
    }
  }

  // Merge partial image metadata — called on task:result to sync dimensions/channels.
  function updateImageMeta(imageUid: string, patch: Partial<CciaImage>) {
    for (const set of sets.value) {
      const img = set.images.find(i => i.uid === imageUid)
      if (!img) continue
      // An open viewer (in-panel or pop-out) holds the names it read at open — tell it on a real
      // rename. Compared, not just present: `refreshImageMeta` re-sends the same list on every task.
      const renamed = patch.channelNames !== undefined
        && JSON.stringify(patch.channelNames) !== JSON.stringify(img.channelNames ?? [])
      // ... and on a version added, removed or made active — its version picker lists them.
      const versions = imageVersionsChanged(img, patch)
      Object.assign(img, patch)
      if (renamed || versions) publishViewerImageMeta(imageUid)
      // A version can vanish under the stored pick (re-import, storage reclaim, a headless
      // importImages.remove). Re-point it at the active version so an open pop-out switches too.
      if (patch.filepaths !== undefined) {
        const settings = useSettingsStore()
        const next = prunedImageVersion(settings.getImageVersion(imageUid), img.filepaths, img.activeValueName)
        if (next !== null) settings.setImageVersion(imageUid, next)
      }
      return
    }
  }

  // Re-pull an image's metadata from the backend and merge it into the store. A completed task may
  // have changed the on-disk ccid.json (new filepaths / labels / value_names / channel names) — e.g.
  // legacy migration, import, segmentation, tracking — that the store's in-memory copy doesn't know
  // about, leaving the viewer/table stale (versions + segmentations missing). Called on task:done.
  async function refreshImageMeta(projectUid: string, imageUid: string) {
    try {
      const body = await getJson<{ image?: Partial<CciaImage> } | null>('/api/images/meta', { query: { projectUid, imageUid } })
      if (body?.image) updateImageMeta(imageUid, body.image)
    } catch { /* leave the store as-is on any error */ }
  }

  // Re-read images' metadata from their stores and source files (`resync_ome_meta!`: fill-only — size,
  // timing, the source's acquisition settings) and merge the whole returned payload, so every field
  // the resync can fill reaches the table and the metadata dialog. Throws on an HTTP error.
  // `measure` also runs the import's pixel probe where it is missing (per-depth profile; a full pass).
  async function resyncImageMeta(projectUid: string, imageUids: string[], measure = false): Promise<void> {
    // quiet: both callers (ImageTable, ImageMetadataDialog) log the failure themselves
    const body = await postJson<{ images?: Record<string, Partial<CciaImage>> } | null>('/api/images/meta/resync',
      { projectUid, imageUids, measure }, { quiet: true })
    for (const [uid, img] of Object.entries(body?.images ?? {})) updateImageMeta(uid, img)
  }

  // Add an attr key (empty string value) to all images in a set.
  function addAttrKey(setUid: string, attrName: string) {
    const set = sets.value.find(s => s.uid === setUid)
    if (!set) return
    for (const img of set.images) {
      if (!img.attr) img.attr = {}
      if (!(attrName in img.attr)) img.attr[attrName] = ''
    }
  }

  // Remove an attr key from all images in a set.
  function removeAttrKey(setUid: string, attrName: string) {
    const set = sets.value.find(s => s.uid === setUid)
    if (!set) return
    for (const img of set.images) {
      if (img.attr) delete img.attr[attrName]
    }
  }

  function removeLabelSet(imageUid: string, valueName: string) {
    for (const set of sets.value) {
      const img = set.images.find(i => i.uid === imageUid)
      if (img?.labels) { delete img.labels[valueName]; return }
    }
  }

  // Reflect a per-image user-flag change immediately, no reload. Only the provided keys change.
  // One setter for all three because they share a route (api_images_inclusion_set) and a shape.
  function setInclusion(imageUid: string, patch: { included?: boolean; note?: string; rating?: import('../utils/inclusion').ImageRating }) {
    for (const set of sets.value) {
      const img = set.images.find(i => i.uid === imageUid)
      if (img) {
        if (patch.included !== undefined) img.included = patch.included
        if (patch.note !== undefined) img.note = patch.note
        if (patch.rating !== undefined) img.rating = patch.rating
        return
      }
    }
  }

  // Set per-image attr values for one key. values = {imageUid: value}
  function setAttrValues(attrName: string, values: Record<string, string>) {
    for (const set of sets.value) {
      for (const img of set.images) {
        if (img.uid in values) {
          if (!img.attr) img.attr = {}
          img.attr[attrName] = values[img.uid]
        }
      }
    }
  }

  // per-image attribute map (uid → {attr: value}), used to colour/facet a plot by an image attribute
  // client-side (e.g. the cluster UMAP tags each point with its image, then joins to the attr here).
  function imageAttr(uid: string): Record<string, string> {
    for (const s of sets.value) { const im = s.images.find(i => i.uid === uid); if (im) return im.attr ?? {} }
    return {}
  }
  // Cross-window focus bridge. The WebGPU viewer runs in a popup with its own Pinia store, so a
  // focus change there doesn't reach `openImageUid` here. The popup writes `cc.viewerFocus = imageUid`
  // on mount and window focus; this listener picks it up, so the Viewer chip and the guides name the
  // image the viewer is actually showing.
  if (typeof window !== 'undefined') {
    window.addEventListener('storage', e => {
      if (e.key !== 'cc.viewerFocus' || !e.newValue) return
      // Payload: `<imageUid>:<ts>`. The timestamp is there to defeat same-value writes — every focus
      // fires the event, whether the imageUid changed or not.
      const [uid] = e.newValue.split(':')
      if (uid) openImageUid.value = uid
    })
  }

  // union of attribute names (+ their distinct non-empty values) across the given images — the SAME
  // client-side source `imageAttr` colours from, so a picker built on this can't offer an attr the
  // colouring can't resolve (no setUid dependency, unlike GET /api/plots/attrs). First-appearance order.
  function imageAttrsFor(uids: string[]): { name: string; values: string[] }[] {
    const order: string[] = [], vals = new Map<string, Set<string>>()
    for (const uid of uids) {
      for (const [k, v] of Object.entries(imageAttr(uid))) {
        if (!vals.has(k)) { vals.set(k, new Set()); order.push(k) }
        if (v) vals.get(k)!.add(v)
      }
    }
    return order.map(n => ({ name: n, values: [...vals.get(n)!] }))
  }

  // Images that join a set with saved attribute rules get their missing attributes filled from them
  // (utils/attrRules.ts → pendingFills): on project load, on import, when a conversion settles. Keyed on
  // the settled images of sets with rules, so nothing runs for a set without any. One fill per set at a
  // time; a change while one runs is picked up by the rerun.
  const filling = new Set<string>()
  const refill = new Set<string>()
  async function runRuleFill(setUid: string) {
    if (filling.has(setUid)) { refill.add(setUid); return }
    const projectUid = loadedProjectUid.value
    const set = sets.value.find(s => s.uid === setUid)
    if (!projectUid || !set?.attrRules?.length) return
    filling.add(setUid)
    try {
      const filled = await fillFromRules(projectUid, set, { setAttrValues, setSetAttrRules })
      const parts = Object.entries(filled).map(([a, n]) => `${a} on ${n}`)
      if (parts.length)
        useLogStore().info(`Filled ${parts.join(', ')} new image(s) of "${set.name}" from saved rules.`, { source: 'metadata' })
    } catch (e) {
      useLogStore().error(`Saved attribute rules not applied: ${(e as Error).message}`, { source: 'metadata' })
    } finally {
      filling.delete(setUid)
      if (refill.delete(setUid)) void runRuleFill(setUid)
    }
  }
  watch(() => sets.value.filter(s => s.attrRules?.length).map(s => s.uid + ':' + s.images
          .filter(i => i.status !== 'pending' && i.status !== 'converting').map(i => i.uid).join(',')),
        (now, before) => { for (const k of now) if (!before?.includes(k)) void runRuleFill(k.split(':')[0]) },
        { immediate: true })

  return { focusImages, sets, loadedProjectUid, belongsToOpenProject, activeSetUid, viewerImageUid, openImageUid, dataVersion, dataEpoch, bumpDataVersion, dataVersionFor, activeSet, setUidOfImage, imageByUid, getImageSelection, setImageSelection, getImageSort, setImageSort, loadFromApi, clear, addSetFromApi, renameSet, setSetRecipe, setSetAttrRules, deleteSet, addImages, addImagesFromApi, deleteImage, ensureSet, moveImage, updateImageStatus, updateImageMeta, refreshImageMeta, resyncImageMeta, addAttrKey, removeAttrKey, setAttrValues, imageAttr, imageAttrsFor, setInclusion, removeLabelSet }
})

// Replace the live instance on hot-reload — see the note in `stores/customModules.ts`.
if (import.meta.hot) import.meta.hot.accept(acceptHMRUpdate(useProjectStore, import.meta.hot))
