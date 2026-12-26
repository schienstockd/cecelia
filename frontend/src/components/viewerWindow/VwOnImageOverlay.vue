<!--
  The viewer window's "On the image" overlay (docs/todo/VIEWER_ON_THE_IMAGE_PLAN.md, Decisions 2–3):
  WHAT is drawn, floating top left of the image and folding like the play bar. Every control here picks
  something from the project — a segmentation, a population type, a ribbon family, a column to colour
  by, a highlight to clear. HOW it looks (eyes per row, size,
  opacity, colour) stays in the right sidebar's sections; a slider or a colour does not belong here.

  The switches write the per-image (label, track, skeleton, neighbour-graph and label-file visibility) and per-set (`popVisible`,
  `showGatedTracks`) settings that movies and stills read, so they still match (`drawSpec.ts` RECORDED). The window watches
  those settings and refetches; this component owns only the placement, the rows and the fold.

  Folded (per profile, `cc.vw.onImage`) it is a pill naming what is on.
-->
<script setup lang="ts">
import { computed, ref, toRef, watch, onBeforeUnmount } from 'vue'
import { latestRun } from '../../utils/debouncedLatest'
import CcToggle from '../CcToggle.vue'
import ChipSelect from '../ChipSelect.vue'
import SearchSelect from '../SearchSelect.vue'
import { useViewerStore, type LabelsDimMismatch } from '../../stores/viewer'
import { allColourBy, colourByGroups, colourByLabel, fetchColourByColumns, NO_COLOUR_BY, type ColourByColumns } from '../../utils/viewer/colourByColumns'
import { useTrackValueNames } from '../../composables/useTrackValueNames'
import { segRows, segRowActive, flipMaskVisibility, flipTracks, mismatchTip, shortLevelsTip } from '../../utils/viewer/segRows'
import { useSettingsStore } from '../../stores/settings'
import { useStoredSectionOpen } from '../../utils/sectionOpen'
import { onImageSwitches } from '../../utils/overlayAutoShow'
import type { PresentPopTypes } from '../../utils/viewerOverlays'
import { popTypeInfo } from '../../plots/popTypeRegistry'
import { BRANCH_TYPE_NAMES, branchTypeColour } from '../../utils/viewerOverlays'
import { livePreviews, previewShown, togglePreview } from '../../composables/useLivePreview'
import { scratchLayerOf, scratchLayerForVersion } from '../../utils/viewer/scratchLayers'
import VwScratchLayerChip from './VwScratchLayerChip.vue'

const props = defineProps<{
  /** the image's set — every switch here is per set. '' = no set context: nothing to switch */
  setUid: string
  /** px to keep clear at the top: the timestamp sits in this corner (`StillOverlay`, 8 px down) */
  clearTop?: number
  imageUid: string
  /** segmentations with mask pixels / with a cell table (tracks) — from the viewer's meta */
  labelNames: string[]
  trackNames: string[]
  /** skeletons (`segment.branching`) with drawable lines — from the viewer's meta */
  branchNames: string[]
  /** neighbour graphs (`spatialAnalysis.cellNeighbours`), by run suffix — from the viewer's meta */
  graphNames: string[]
  /** region boundaries (`spatialAnalysis.regionEdge`), by run name — from the viewer's meta */
  edgeNames?: string[]
  /** each segmentation's derived files (halo, nuc), outlined on its mask */
  labelFiles: Record<string, string[]>
  /** masks that do not fit the shown image version (the window publishes it) */
  dims: LabelsDimMismatch | null
  projectUid: string
  /** the image version on screen — its segmentation's columns are the colour-by options */
  version: string
  /** more than one timepoint: a still image has no tracks, so every track switch is hidden */
  timecourse: boolean
  /** the pop types this image has pops of — a switch shows only for those; null = not known yet */
  present: PresentPopTypes | null
  /** the image's channel names — the scratch image layer's row names the channel it replaces */
  channelNames?: string[]
  /** the scratch image layer is not drawn: the brick renderer does not swap its channel */
  scratchImageNotDrawn?: boolean
  /** bumped when a cell column was written (the lens's Find similar): the colour-by list refetches */
  columnsTick?: number
}>()
const settings = useSettingsStore()
const viewerStore = useViewerStore()
const open = useStoredSectionOpen('cc.vw.onImage', true)

const label = (popType: string) => popTypeInfo(popType)?.label ?? popType
const popOn = (popType: string) => !!props.setUid && settings.getPopVisible(props.setUid, popType)
const setPop = (popType: string, v: boolean) => { if (props.setUid) settings.setPopVisible(props.setUid, popType, v) }
const switches = computed(() => onImageSwitches(props.present))
const ribbonsOn = computed(() => !!props.setUid && settings.getShowGatedTracks(props.setUid))
const setRibbons = (v: boolean) => { if (props.setUid) settings.setShowGatedTracks(props.setUid, v) }

// ── Segmentations: one mask at a time, tracks per segmentation, the mask's derived files ──
const labelVis = computed(() => props.imageUid ? settings.getLabelVisibility(props.imageUid, props.labelNames) : {})
const trackVis = computed(() => props.imageUid ? settings.getTrackVisibility(props.imageUid, props.trackNames) : {})
const rows = computed(() => segRows(props.labelNames, props.trackNames, props.dims, livePreviews.value.map(p => p.valueName)))
const activeRows = computed(() => rows.value.filter(r => segRowActive(r, labelVis.value, trackVis.value)))
// Rows in use only, the rest one click away: seven segmentations is an ordinary image, and a row each
// would make this taller than the image. Per image, like the panel's fold.
const segsExpanded = ref(false)
watch(() => props.imageUid, () => { segsExpanded.value = false })
const shownRows = computed(() => segsExpanded.value ? rows.value : activeRows.value)
const foldedCount = computed(() => rows.value.length - activeRows.value.length)
function flipMask(vn: string) {
  if (props.imageUid) settings.setLabelVisibility(props.imageUid, flipMaskVisibility(props.labelNames, labelVis.value, vn))
}
function flipTrack(vn: string) {
  if (props.imageUid) settings.setTrackVisibility(props.imageUid, flipTracks(trackVis.value, vn))
}
// Skeletons: lines coloured by branch type, each on or off (`settings.getBranchVisibility`, default on)
const branchVis = computed(() => props.imageUid ? settings.getBranchVisibility(props.imageUid, props.branchNames) : {})
function setBranch(vn: string, v: boolean) {
  if (props.imageUid) settings.setBranchVisibility(props.imageUid, { ...branchVis.value, [vn]: v })
}
// Neighbour graphs: each edge a line, each graph on or off (`settings.getGraphVisibility`, default off)
const graphVis = computed(() => props.imageUid ? settings.getGraphVisibility(props.imageUid, props.graphNames) : {})
function setGraph(sfx: string, v: boolean) {
  if (props.imageUid) settings.setGraphVisibility(props.imageUid, { ...graphVis.value, [sfx]: v })
}
const graphPopsOnly = computed(() => !!props.imageUid && settings.getGraphPopsOnly(props.imageUid))
const setGraphPopsOnly = (v: boolean) => { if (props.imageUid) settings.setGraphPopsOnly(props.imageUid, v) }
// Region boundaries: one outline per run, each on or off (`settings.getEdgeVisibility`, default on)
const edgeVis = computed(() => props.imageUid ? settings.getEdgeVisibility(props.imageUid, props.edgeNames ?? []) : {})
function setEdge(name: string, v: boolean) {
  if (props.imageUid) settings.setEdgeVisibility(props.imageUid, { ...edgeVis.value, [name]: v })
}
// Which segmentations have tracks (a `track_id` column) — the tracks button is off without them.
const { trackedNames } = useTrackValueNames(toRef(props, 'projectUid'), toRef(props, 'imageUid'), ref(''))
const hasTracks = (vn: string) => trackedNames.value.includes(vn) || !!trackVis.value[vn]
const filesOf = (vn: string) => props.labelFiles[vn] ?? []
const shownFilesOf = (vn: string) => {
  const hidden = props.imageUid ? settings.getLabelFilesHidden(props.imageUid, vn) : new Set<string>()
  return filesOf(vn).filter(f => !hidden.has(f))
}
// stored as what is HIDDEN (`settings.getLabelFilesHidden`)
function setShownFiles(vn: string, shown: string[]) {
  if (props.imageUid) settings.setLabelFilesHidden(props.imageUid, vn, new Set(filesOf(vn).filter(f => !shown.includes(f))))
}

// ── Colour: the one pick for points, mask and ribbons — populations, a track clustering, or a column of the
//    segmentation's table (the column is a pick; recolouring is a look). The mask and the ribbons follow it
//    (`maskColourFor`, `ribbonColourMode`). ──
const colourCols = ref<ColourByColumns>(NO_COLOUR_BY)
// `columnsTick`: a column was just written (the lens's Find similar) — refetch so it can be picked
// latest-wins: an image / version switch whose earlier reply lands last must not offer its columns
const colourColsLoader = latestRun<[string, string, string]>(async ([p, i, v], isCurrent, signal) => {
  const cols = await fetchColourByColumns(p, i, v, signal)
  if (isCurrent()) colourCols.value = cols
})
onBeforeUnmount(() => colourColsLoader.cancel())
watch(() => [props.projectUid, props.imageUid, props.version, props.columnsTick] as const,
      ([p, i, v]) => { void colourColsLoader.run([p, i, v]) }, { immediate: true })
// per set; shown only when this image's table has it (segmentations differ across a set)
const colourBy = computed(() => {
  const c = props.setUid ? settings.getColourBy(props.setUid) : ''
  return allColourBy(colourCols.value).includes(c) ? c : ''
})
// a long list on a 60-marker panel: searchable, cell columns and markers grouped
const colourGroups = computed(() => colourByGroups(colourCols.value))
const setColourBy = (c: string) => {
  if (props.setUid) settings.setColourBy(props.setUid, c, colourCols.value.trackClusters.includes(c))
}
// a pick written without knowing its kind (a lens, an older pick, a restored still) is told it here
watch([colourBy, colourCols], ([c, cols]) => {
  if (!props.setUid || !c) return
  const track = cols.trackClusters.includes(c)
  if (track !== settings.getColourByTrack(props.setUid)) settings.setColourBy(props.setUid, c, track)
})

// The agent's scratch layers on this image (`show_layer`): labels in the mask slot, an image in place of
// one channel; each closed only by its row in VwScratchLayerChip.
const scratchLayer = computed(() => scratchLayerOf(viewerStore.scratchLayers, props.imageUid, 'labels'))
const scratchImage = computed(() => scratchLayerOf(viewerStore.scratchLayers, props.imageUid, 'image'))

/** the folded pill's summary: the population types and ribbon families that are on */
const summary = computed(() => [
  // the summary names only a layer drawn over this version; the chip below says where another one is
  ...(scratchLayerForVersion(scratchLayer.value, props.version) ? [`✦ ${scratchLayer.value!.name}`] : []),
  ...(scratchLayerForVersion(scratchImage.value, props.version) ? [`✦ ${scratchImage.value!.name} image`] : []),
  ...props.labelNames.filter(vn => labelVis.value[vn]),
  ...props.branchNames.filter(vn => branchVis.value[vn]).map(vn => `${vn} skeleton`),
  ...props.graphNames.filter(sfx => graphVis.value[sfx]).map(sfx => `${sfx} graph`),
  ...(props.edgeNames ?? []).filter(n => edgeVis.value[n]).map(n => `${n} edge`),
  ...switches.value.popTypes.filter(popOn).map(label),
  ...(props.timecourse && switches.value.cellTrackRibbons && ribbonsOn.value ? ['cell-track ribbons'] : []),
  ...(props.timecourse && switches.value.trackClusterRibbons && popOn('trackclust') ? ['track-cluster ribbons'] : []),
  ...(colourBy.value ? [`by ${colourByLabel(colourBy.value)}`] : []),
].join(' · ') || 'nothing')
/** the box itself, for what must not sit under it */
const root = ref<HTMLElement | null>(null)
defineExpose({ root })
</script>

<template>
  <div v-if="setUid" ref="root" class="cc-card vw-onimg" :class="{ 'vw-onimg-folded': !open }" data-guide="viewer.onImage"
       :style="{ top: `calc(0.75rem + ${clearTop ?? 0}px)` }">
    <div class="vw-onimg-head">
      <span class="cc-eyebrow cc-fs-2xs">On the image</span>
      <span v-if="!open" class="cc-fs-2xs vw-onimg-summary">{{ summary }}</span>
      <button class="cc-btn cc-btn-ghost cc-btn-icon cc-btn-dense" :aria-expanded="open"
              :aria-label="open ? 'Fold what is on the image' : 'Show what is on the image'"
              v-tooltip.bottom="open ? 'Fold to a summary' : 'Select what is drawn on the image'"
              @click="open = !open">
        <i class="pi" :class="open ? 'pi-chevron-left' : 'pi-chevron-right'" />
      </button>
    </div>
    <template v-if="open">
      <div v-if="scratchLayer || scratchImage" class="vw-onimg-group">
        <VwScratchLayerChip :image-uid="imageUid" :version="version" :channel-names="channelNames" :image-not-drawn="scratchImageNotDrawn" />
      </div>
      <div v-if="rows.length" class="vw-onimg-group">
        <div class="cc-eyebrow cc-fs-3xs" v-tooltip.bottom="'One mask at a time; tracks per segmentation; ⚡ a run writing now'">Segmentation</div>
        <template v-for="r in shownRows" :key="r.valueName">
          <div class="vw-onimg-seg">
            <span class="cc-fs-2xs vw-onimg-seg-name" :title="r.valueName">{{ r.valueName }}</span>
            <i v-if="r.dimMismatch" class="pi pi-exclamation-triangle cc-muted-warn" v-tooltip.bottom="mismatchTip(dims, r.valueName)" />
            <i v-else-if="r.shortLevels" class="pi pi-exclamation-triangle cc-muted-warn" v-tooltip.bottom="shortLevelsTip(dims, r.valueName)" />
            <!-- Live preview: exists only while the run does, so it is first and always shown. -->
            <button v-if="r.live" class="cc-btn cc-btn-ghost cc-btn-icon cc-btn-dense"
                    :class="{ 'cc-btn-on cc-btn-on-tint': previewShown[r.valueName] }"
                    :aria-pressed="!!previewShown[r.valueName]" :aria-label="`Live preview of ${r.valueName}`"
                    v-tooltip.bottom="previewShown[r.valueName] ? 'Hide the live preview' : 'Preview this run while it writes'"
                    @click="togglePreview(r.valueName)"><i class="pi pi-bolt" /></button>
            <button v-if="r.registered && timecourse" class="cc-btn cc-btn-ghost cc-btn-icon cc-btn-dense" data-guide="viewer.toggleTracks" :class="{ 'cc-btn-on cc-btn-on-tint': trackVis[r.valueName] }"
                    :aria-pressed="!!trackVis[r.valueName]" :aria-label="`Tracks of ${r.valueName}`"
                    :disabled="!hasTracks(r.valueName)"
                    v-tooltip.bottom="!hasTracks(r.valueName) ? 'No tracks — run Track first' : trackVis[r.valueName] ? 'Hide its tracks' : 'Show its tracks'"
                    @click="flipTrack(r.valueName)"><i class="pi pi-share-alt" /></button>
            <button v-if="r.masked" class="cc-btn cc-btn-ghost cc-btn-icon cc-btn-dense" data-guide="viewer.toggleLabels"
                    :class="{ 'cc-btn-on cc-btn-on-tint': labelVis[r.valueName] }"
                    :aria-pressed="!!labelVis[r.valueName]" :aria-label="`Mask of ${r.valueName}`"
                    v-tooltip.bottom="labelVis[r.valueName] ? 'Hide its mask' : 'Show its mask'"
                    @click="flipMask(r.valueName)"><i class="pi pi-eye" /></button>
          </div>
          <ChipSelect v-if="r.masked && labelVis[r.valueName] && filesOf(r.valueName).length"
                      class="cc-fs-2xs" multiple :collapse-above="0"
                      :options="filesOf(r.valueName).map(f => ({ value: f, tip: `Outline the ${f}` }))"
                      :model-value="shownFilesOf(r.valueName)" :aria-label="`${r.valueName} label files`"
                      @update:model-value="v => setShownFiles(r.valueName, v as string[])" />
        </template>
        <button v-if="foldedCount > 0" class="cc-btn cc-btn-ghost cc-btn-dense cc-fs-2xs vw-onimg-more"
                v-tooltip.bottom="segsExpanded ? 'Show only the segmentations in use' : 'Show every segmentation on this image'"
                @click="segsExpanded = !segsExpanded">{{ segsExpanded ? 'Show fewer' : `${foldedCount} more` }}</button>
      </div>
      <div v-if="branchNames.length" class="vw-onimg-group">
        <div class="cc-eyebrow cc-fs-3xs" v-tooltip.bottom="'Lines coloured by branch type'"><i class="pi pi-wave-pulse" /> Skeletons</div>
        <CcToggle v-for="vn in branchNames" :key="vn" class="cc-fs-2xs" :label="vn"
                  :model-value="!!branchVis[vn]" @update:model-value="v => setBranch(vn, v)" />
        <div v-if="branchNames.some(vn => branchVis[vn])" class="cc-row cc-row-tight cc-fs-3xs cc-muted">
          <span v-for="(name, t) in BRANCH_TYPE_NAMES" :key="name">
            <span class="vw-onimg-swatch" :style="{ background: branchTypeColour(t) }" />{{ name }}</span>
        </div>
      </div>
      <div v-if="graphNames.length" class="vw-onimg-group">
        <div class="cc-eyebrow cc-fs-3xs" v-tooltip.bottom="'Neighbour graph edges as lines'">Neighbour graphs</div>
        <CcToggle v-for="sfx in graphNames" :key="sfx" class="cc-fs-2xs" :label="sfx"
                  :model-value="!!graphVis[sfx]" @update:model-value="v => setGraph(sfx, v)" />
        <CcToggle v-if="graphNames.some(sfx => graphVis[sfx])" class="cc-fs-2xs" label="Only between shown populations"
                  v-tooltip.bottom="'Edges whose two cells are both in a shown population'"
                  :model-value="graphPopsOnly" @update:model-value="setGraphPopsOnly" />
      </div>
      <div v-if="edgeNames?.length" class="vw-onimg-group">
        <div class="cc-eyebrow cc-fs-3xs" v-tooltip.bottom="'Region boundaries as lines'">Region edges</div>
        <CcToggle v-for="n in edgeNames" :key="n" class="cc-fs-2xs" :label="n"
                  :model-value="!!edgeVis[n]" @update:model-value="v => setEdge(n, v)" />
      </div>
      <div v-if="switches.popTypes.length" class="vw-onimg-group">
        <div class="cc-eyebrow cc-fs-3xs" v-tooltip.bottom="'Population types drawn as points'">Populations</div>
        <CcToggle v-for="pt in switches.popTypes" :key="pt" class="cc-fs-2xs" :label="label(pt)"
                  :model-value="popOn(pt)" @update:model-value="v => setPop(pt, v)" />
      </div>
      <div v-if="timecourse && (switches.cellTrackRibbons || switches.trackClusterRibbons)" class="vw-onimg-group">
        <div class="cc-eyebrow cc-fs-3xs" v-tooltip.bottom="'Ribbons along the tracks of shown populations'">Tracks</div>
        <CcToggle v-if="switches.cellTrackRibbons" class="cc-fs-2xs" label="Cell-track ribbons" :model-value="ribbonsOn" @update:model-value="setRibbons" />
        <CcToggle v-if="switches.trackClusterRibbons" class="cc-fs-2xs" label="Track-cluster ribbons" :model-value="popOn('trackclust')"
                  @update:model-value="v => setPop('trackclust', v)" />
      </div>
      <div v-if="colourGroups.length > 1" class="vw-onimg-group">
        <div class="cc-eyebrow cc-fs-3xs" v-tooltip.bottom="'Colours points, masks and ribbons'">Colour</div>
        <SearchSelect class="cc-fs-2xs" :model-value="colourBy" :groups="colourGroups" aria-label="Colour"
                      v-tooltip.bottom="'Populations, track clusters or a measure'" @update:model-value="setColourBy" />
      </div>
      <div v-if="viewerStore.trackHighlight || viewerStore.pickHighlight" class="vw-onimg-group vw-onimg-clear">
        <button v-if="viewerStore.pickHighlight" class="cc-btn cc-btn-ghost cc-btn-dense cc-fs-2xs"
                v-tooltip.bottom="'Clear the highlighted cells'" @click="viewerStore.setPickHighlight(null)">
          <i class="pi pi-eraser" /> {{ viewerStore.pickHighlight.labels.length }} cell{{ viewerStore.pickHighlight.labels.length === 1 ? '' : 's' }}
        </button>
        <button v-if="viewerStore.trackHighlight" class="cc-btn cc-btn-ghost cc-btn-dense cc-fs-2xs"
                v-tooltip.bottom="'Clear the highlighted tracks'" @click="viewerStore.setTrackHighlight(null)">
          <i class="pi pi-filter-slash" /> {{ viewerStore.trackHighlight.trackIds.length }} track{{ viewerStore.trackHighlight.trackIds.length === 1 ? '' : 's' }}
        </button>
      </div>
    </template>
  </div>
</template>

<style scoped>
.vw-onimg {
  position: absolute; top: 0.75rem; left: 0.75rem; z-index: 2;
  min-width: 11rem; max-width: min(18rem, calc(100% - 1.5rem));
  padding: 0.3rem 0.5rem 0.45rem;
  box-shadow: 0 2px 10px var(--cc-shadow);
}
.vw-onimg-folded { min-width: 0; padding-bottom: 0.3rem; border-radius: var(--cc-radius-pill); }
.vw-onimg-head { display: flex; align-items: center; gap: 0.4rem; }
.vw-onimg-head .cc-eyebrow { flex: 1; white-space: nowrap; }
.vw-onimg-summary { white-space: nowrap; overflow: hidden; text-overflow: ellipsis; color: var(--cc-accent); }
.vw-onimg-group { display: flex; flex-direction: column; gap: 0.2rem; padding-top: 0.35rem;
  border-top: 1px solid var(--cc-border); margin-top: 0.3rem; }
.vw-onimg-seg { display: flex; align-items: center; gap: 0.2rem; }
.vw-onimg-seg-name { flex: 1; min-width: 0; overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
.vw-onimg-more { align-self: flex-start; }
.vw-onimg-clear { flex-direction: row; flex-wrap: wrap; }
.vw-onimg-swatch { display: inline-block; width: 0.6rem; height: 0.15rem; margin-right: 0.2rem; vertical-align: middle; }
</style>
