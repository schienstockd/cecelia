<!--
  The viewer tracks layer, as a plot: every track's path, in µm, optionally coloured by one of its
  own properties — for a COHORT, not one image.

  Until now tracks could only be LOOKED at, in viewer — `lib/tips.ts` said so outright. That is fine
  for judging one cell and useless for a figure: a viewer screenshot cannot be recoloured by speed,
  cannot be put beside the same field from another mouse, and cannot leave the app as vectors. This
  view is the plot half of that pair, so the Analysis board can carry tracks next to the populations
  they came from.

  **It compares like every other plot on the board.** The board's `compare` selector (this image / per
  image / pooled / by attribute) and its population rail drive this plot exactly as they drive a summary
  plot: one GROUP per (images × population) cell. Nothing here is a private control —
  `plots/trackGroups.ts` translates the board's own controls into the query, and the server resolves the
  grouping once (`app/src/tracking/track_cohort.jl`). Before that, a two-condition figure meant two
  screenshots.

  **Three modes, because "the tracks" is three different questions.**
  - *Paths* — where the cells actually were. The spatial picture, the one viewer shows.
  - *Star* — every track translated to a common origin (celltrackR's `plotTracks`/rose family, Wortel
    et al. 2021, doi:10.1016/j.immuno.2021.100003). Position is discarded and SHAPE survives, which
    is what you compare between conditions: directed migration fans out, random walk fills a disc.
  - *Rose* — one straight arrow per track, start to end. Net displacement, when hundreds of paths
    have turned the star into a scribble.

  **A cohort always SPLITS, never overlays.** One cell per group, named by a title — never a colour and a
  legend. Two conditions in one box is unreadable in all three modes (paths have unrelated coordinate
  frames; a star/rose fan turns to scribble), and identifying a group by colour would spend the colour
  channel that `colorBy` exists for. So `splitsByGroup` splits, and the rail offers no `Facet by`.

  The axes are always SQUARE (`pathDomain` + `facetBox`) — a track plot stretched to fill a panel turns a
  straight run into a diagonal, which destroys the only thing these modes exist to show. Facets share
  ONE domain for the same reason: two conditions on two scales are not a comparison, and their cells stay
  square in a grid (`plots/facetGrid.ts`) rather than becoming a row of slivers.

  Geometry comes from `GET /api/tracking/paths` in the same wire shape the correction worklist reads
  (`plots/trackPaths.ts` parses either). The colour-by vocabulary is NOT a second list: it comes from
  `/api/gating/channels?popType=track`, the same call the track-gating axes use, so the two pickers
  cannot drift apart. Colouring is limited to columns the per-track table holds directly (the motility
  measures) — a cell measure would need an aggregate chosen first, and this plot has nowhere to ask.
-->
<script setup lang="ts">
import { useDelayedLoading } from '../../composables/useDelayedLoading'
import { ref, computed, toRef, watch, onMounted, onBeforeUnmount, nextTick, useTemplateRef } from 'vue'
import ChipSelect, { type ChipOption } from '../ChipSelect.vue'
import PlotSpinner from './PlotSpinner.vue'
import { rowsToCsv, downloadBlob, downloadDataUrl, elementToImageURL, imageUrlWithCaption, svgTextWithCaption, svgOf, figureToSvg } from '../../plots/export'
import { stalePopsCaption } from '../../utils/statUnitState'
import { useDataRefresh } from '../../composables/useDataRefresh'
import { useTrackValueNames } from '../../composables/useTrackValueNames'
import { debouncedLatest } from '../../utils/debouncedLatest'
import { followSelection, selectionMissed, EMPTY_TRACK_SELECTION,
         type CanvasTrackSelection } from '../../lib/trackSelection'
import { usePlotResize } from '../../composables/usePlotResize'
import { useViewerStore } from '../../stores/viewer'
import { getJson } from '../../utils/api'
import { distinctColors, fitCellTitles } from '../../plots/plot'
import type { PopTypeOption } from '../../plots/popTypes'
import { usePopFamily } from '../../composables/usePopFamily'
import PopFamilySelect from './PopFamilySelect.vue'
import { facetGrid, facetSlot, facetBox } from '../../plots/facetGrid'
import {
  pathDomain, displacementVectors, pathCsvRows, groupedPathPoints, trackEndpoints, trackKeysOf,
  type GroupedPathPoint, type PathGroup, type TrackKeySource,
} from '../../plots/trackPaths'
import {
  cohortParams, cohortKey, splitsByGroup, groupLabel, cohortNote,
  type CompareMode, type TrackGroupMeta,
} from '../../plots/trackGroups'
import { resolveTrackValueName } from '../../plots/trackDiagnostics'
import type { SeriesTarget, StalePops } from '../../plots/types'
import { applyPlotTheme, plotTheme } from '../../plots/overlays'
import { AXIS_TITLE_STYLE, yTitleRoomPx } from '../../plots/axisLabelFit'
import { usePlotDark } from '../../composables/usePlotDark'
import { tokenColour } from '../../utils/colour'
import { NEUTRAL } from '../../plots/fixedColours'

type Mode = 'paths' | 'star' | 'rose'

const props = defineProps<{
  projectUid: string; imageUids: string[]; setUid: string | null
  // the board's comparison context — absent on a module page, which is then exactly the old behaviour
  series?: SeriesTarget[]
  compareMode?: CompareMode
  groupAttr?: string[]
  groupOrder?: string[]
  poolGroups?: boolean
  popTypes?: PopTypeOption[]
  // THE CROSS-PANEL LINK (canvas `shared` bag, provided by GatingPlots). When the timeline selects
  // lanes, this plot draws exactly those tracks instead of the top-N — the timeline answers WHEN,
  // this one answers WHERE, about the same cells. Optional, so a host that shares no selection (a
  // board slot) still gets a working plot.
  trackSel?: CanvasTrackSelection
  setTrackSel?: (v: CanvasTrackSelection) => void
  // every user-settable option lives in the panel's persisted bag, not a bare ref
  state: { valueName?: string; mode?: Mode; colorBy?: string; limit?: number; popType?: string
           ends?: boolean }
}>()

// the FIRST selected image answers "which segmentations / which columns" — the pickers are about the
// vocabulary, and asking every image for it would offer columns half the cohort lacks
const imageUid = computed(() => props.imageUids[0] ?? '')
// a TRACKED segmentation, never 'default' or the active one — see resolveTrackValueName.
// The track vocabulary — value names, the per-track `columns` this plot colours by, and `activeName`
// (the segmentation the rest of the app is pointed at) — through the shared loader (latest-wins on an
// image switch). This view awaits `reloadVocab()` before its own load, so the composable's watch is off.
const { valueNames, trackedNames, activeName, columns: colorOptions, answered, reload: reloadVocab } =
  useTrackValueNames(toRef(props, 'projectUid'), imageUid, computed(() => valueName.value), { auto: false })
const valueName = computed({
  get: () => resolveTrackValueName(props.state.valueName, trackedNames.value, valueNames.value,
                                   activeName.value),
  set: v => (props.state.valueName = v),
})
const mode = computed({ get: () => props.state.mode ?? 'paths',
                        set: v => (props.state.mode = v) })
const colorBy = computed({ get: () => props.state.colorBy ?? '',
                           set: v => (props.state.colorBy = v) })
const limit = computed({ get: () => props.state.limit ?? 500,
                         set: v => (props.state.limit = v) })
// START/END MARKERS, on by default. They carry the direction a bare polyline cannot — but on a dense
// cohort they are two extra marks per track, and at 500 tracks the circles and crosses are most of the
// ink. So it is a toggle rather than a judgement made once for every image: the plot that answers "which
// way did they go" and the plot that answers "how much did they cover" want opposite answers.
const showEnds = computed({ get: () => props.state.ends ?? true,
                            set: v => (props.state.ends = v) })
// the population FAMILY, one per plot (docs/PLOTS.md) — the rail lists whichever this is, so the pick
// resolves through the same `resolvePopType` the rail uses and cannot disagree with it
const { options: familyOptions, popType } =
  usePopFamily(() => props.popTypes, () => props.state.popType, v => (props.state.popType = v))

interface PathGroupResponse extends TrackGroupMeta {
  total: number; shown: number; stepScale: number
  colorBy: string; colorKind: 'numeric' | 'categorical' | 'none'
  values: Record<string, number | string | null>
  paths: PathGroup['paths']
  sources?: TrackKeySource[]
}
interface PathsResponse {
  valueName: string; tracked: boolean; dropped: number
  total: number; shown: number
  colorBy: string; colorKind: 'numeric' | 'categorical' | 'none'
  groups: PathGroupResponse[]
  stalePops?: StalePops
}

const data = ref<PathsResponse | null>(null)
const loading = ref(false)
// board idle (utils/plotReady): a board export / headless render waits on this load, not a guess
useDelayedLoading(loading)
const error = ref('')

const MODES: ChipOption[] = [
  { value: 'paths', label: 'Paths' },
  { value: 'star', label: 'Star' },
  { value: 'rose', label: 'Rose' },
]
const LIMITS = [100, 500, 2000]

/** The track vocabulary — value names + the per-track columns, from the track-gating source. */
// `ids=` bypasses the endpoint's cap by NAMING the tracks. The selection also carries its SCOPE, and
// this plot ADOPTS the segmentation it names: a track id only means something within one label set, so
// with this panel on `memTom` (396 tracks) and the timeline on `importTest2` (314), selecting lane 277
// asked memTom for a track it does not have and drew an empty box reading "0 selected tracks of 396".
const follow = computed(() =>
  followSelection(props.trackSel ?? EMPTY_TRACK_SELECTION, imageUid.value))
const pinned = computed(() => follow.value?.ids ?? [])
const effectiveValueName = computed(() => follow.value?.valueName || valueName.value)

// a colour-by the current image does not have is cleared once ITS list lands — not with no image
// chosen, nor after a failed load: an empty or previous image's list says nothing about the saved pick
async function loadColumns(): Promise<void> {
  await reloadVocab()
  if (answered.value && colorBy.value && !colorOptions.value.includes(colorBy.value)) colorBy.value = ''
}

/** The cohort query: the board's compare/population context, translated once (plots/trackGroups.ts). */
const cohort = computed(() => ({
  imageUids: props.imageUids, compareMode: props.compareMode, groupAttr: props.groupAttr, groupOrder: props.groupOrder,
  poolGroups: props.poolGroups, series: props.series, popType: popType.value,
}))

/**
 * LAST REQUEST WINS. Selecting tracks in the timeline fires one `load` per click, and each is a
 * different request (`ids=80` then `ids=80,277`) — so without this the older, smaller response can
 * land last and the plot draws ONE track while two are selected. `debouncedLatest` is the canonical
 * scheduler for a request (docs/UI.md → Continuous controls), placed at the SINK so every caller is
 * protected; `isCurrent()` after the await is the part a plain debounce misses, and `signal` stops the
 * superseded request so the newer selection does not wait for it.
 */
const runLoad = debouncedLatest<void>(async (_arg, isCurrent, signal) => {
  if (!props.projectUid || !imageUid.value) { data.value = null; return }
  error.value = ''
  try {
    const p = cohortParams(cohort.value)
    p.set('projectUid', props.projectUid)
    const vn = effectiveValueName.value
    if (vn) p.set('valueName', vn)
    p.set('colorBy', colorBy.value)
    // a named selection ignores the cap; otherwise the top-N by length
    if (pinned.value.length) p.set('ids', pinned.value.join(','))
    else p.set('limit', String(limit.value))
    const d = await getJson<PathsResponse>(`/api/tracking/paths?${p}`, { signal })
    if (!isCurrent()) return                       // a newer selection is already on its way
    data.value = d
    // the server falls a column this cohort lacks back to uncoloured — follow it rather than keeping
    // a picker that claims a colour the plot is not using
    if (data.value.colorBy !== colorBy.value) colorBy.value = data.value.colorBy
  } catch (e) {
    if (!isCurrent()) return
    error.value = e instanceof Error ? e.message : String(e)
    data.value = null
  } finally {
    if (isCurrent()) { await nextTick(); plotBox.redraw() }
  }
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

onMounted(async () => { await loadColumns(); await load() })
// a tracking or correction run rewrites exactly what this draws — the ONE refresh chokepoint, so the
// global autoRefreshOnTask setting governs it like every other plot
useDataRefresh(() => props.imageUids, () => { void loadColumns(); load() })
watch([() => props.projectUid, imageUid], async () => { await loadColumns(); await load() })
// one watcher over the whole cohort query, so a compare-mode / population / family change refetches
// without a per-prop list that can fall behind the params it builds
watch([() => cohortKey(cohort.value), valueName, colorBy, limit], load)
// THE CROSS-PANEL LINK, and it must be its own watcher: `cohortKey` covers the cohort params and knows
// nothing about `ids=` or the segmentation this panel ADOPTS from the selection. It was dropped when the
// watch list above was rewritten around `cohortKey`, and the panel then answered a lane click by
// changing `pinned` and never refetching — the timeline selected, this plot sat still, and the two
// looked like they had never been connected.
watch([pinned, effectiveValueName], load)

// ── drawing ───────────────────────────────────────────────────────────────────
const host = useTemplateRef<HTMLElement>('host')
const forceLight = ref(false)
const plotDark = usePlotDark()
watch(plotDark, () => render())
let Plot: typeof import('@observablehq/plot') | null = null
let node: SVGElement | null = null

const groups = computed<PathGroupResponse[]>(() => data.value?.groups ?? [])
/** Position is discarded for star and rose — both start every track from a common origin. */
const normalise = computed(() => mode.value !== 'paths')
const rows = computed<GroupedPathPoint[]>(() => groupedPathPoints(
  groups.value.map(g => ({ key: g.key, label: g.label, paths: g.paths, values: g.values })),
  { normalise: normalise.value }))
const coloured = computed(() => data.value?.colorKind === 'numeric' || data.value?.colorKind === 'categorical')
const split = computed(() => splitsByGroup(groups.value.length))
const slots = computed(() => {
  const grid = facetGrid(groups.value.length)
  const m = new Map<string, { fx: number; fy: number }>()
  groups.value.forEach((g, i) => m.set(g.key, facetSlot(i, grid.cols)))
  return m
})
// A capped plot that says nothing is a plot that lies — and so is one following a selection while
// reporting a cohort cap. Two different truths.
const missed = computed(() =>
  selectionMissed(props.trackSel ?? EMPTY_TRACK_SELECTION, data.value?.shown ?? 0))
const note = computed(() => {
  if (!pinned.value.length) return cohortNote(data.value?.shown ?? 0, data.value?.total ?? 0,
                                              data.value?.dropped ?? 0, groups.value.length)
  if (missed.value) return `None of the ${pinned.value.length} selected tracks are in ${effectiveValueName.value}`
  const n = data.value?.shown ?? 0
  return `${n} selected track${n === 1 ? '' : 's'} of ${data.value?.total ?? 0}`
})

// BIDIR PR #4b (Decision 19). The drawn tracks (`GroupedPathPoint.track`) that Claude's `mark_tracks`
// named. A mark is ids in one (image, segmentation) and a group can pool several, so each key is
// matched through the source it comes from.
const viewerStore = useViewerStore()
const claudeTracks = computed<Set<string>>(() => {
  const hl = viewerStore.trackHighlight
  if (!hl || hl.origin !== 'claude' || !hl.trackIds.length) return new Set()
  const of = { imageUid: hl.imageUid, valueName: hl.valueName, ids: hl.trackIds }
  return new Set(groups.value.flatMap(g =>
    trackKeysOf(Object.keys(g.paths), g.sources ?? [], of).map(k => `${g.key}#${k}`)))
})

async function render() {
  if (!host.value) return
  if (!Plot) Plot = await import('@observablehq/plot')
  if (!host.value) return                        // closed while the library loaded
  // the host is emptied and refilled in ONE step at the end (`replaceChildren`). Removing the old node
  // up front and appending the new one after an `await` lets two renders interleave — the resize
  // observer fires while a data-driven render is mid-import — and leaves TWO figures in the box, which
  // reads as one plot drawn with two different colour scales.
  const pts = rows.value
  if (!pts.length) { host.value.replaceChildren(); node = null; return }

  const dark = !forceLight.value && plotDark.value
  const { ink: fg, ground: bg } = plotTheme(dark)
  const facet = split.value
  const grid = facetGrid(facet ? groups.value.length : 1)
  // the rotated y title's room is part of ML: the square cells are sized from the margins
  const ML = 44 + yTitleRoomPx(11), MB = 34, MT = 12, MR = 12
  const avail = Math.max(160, Math.min(host.value.clientWidth || 320, host.value.clientHeight || 320))
  const box = facetBox({ cols: grid.cols, rows: grid.rows, w: host.value.clientWidth || avail,
                         h: host.value.clientHeight || avail, mx: ML + MR, my: MB + MT })

  // rose reduces each track to its net vector; the domain must be computed on what is drawn
  const vectors = mode.value === 'rose' ? displacementVectors(pts) : []
  const domain = pathDomain(mode.value === 'rose'
    ? vectors.flatMap(v => ([v, { ...v, x: 0, y: 0 }]))
    : pts)

  // the facet channels, when faceting: a (column, row) pair per group so six conditions are a grid and
  // not six slivers — and a text mark per cell, since a facet HEADER is per column and cannot name one
  const fxOf = (r: { g: string }) => slots.value.get(r.g)?.fx ?? 0
  const fyOf = (r: { g: string }) => slots.value.get(r.g)?.fy ?? 0
  const fch = facet ? { fx: fxOf, fy: fyOf } : {}

  // TWO colour vocabularies, and the group is not one of them: the facet title names the group, so the
  // colour channel belongs entirely to `colorBy` (and to per-track identity when nothing is picked).
  const stroke = coloured.value ? 'v' : 'track'
  const tracks = [...new Set(pts.map(p => p.track))]
  const colourScale = coloured.value
    ? (data.value?.colorKind === 'numeric'
        ? { scheme: 'turbo' as const, legend: true as const, label: colorBy.value }
        : { legend: true as const, label: colorBy.value })
    // one colour per track and a legend of 500 entries is not a legend
    : { domain: tracks, range: distinctColors(tracks.length), legend: false as const }

  // ONE pass over the points, not one per mark — `trackEndpoints` walks every point to find each
  // track's last index, and it was being called twice for the two marks that share its answer.
  const endpoints = mode.value !== 'rose' && showEnds.value ? trackEndpoints(pts) : null
  const marks = mode.value === 'rose'
    ? [
        Plot.link(vectors, { x1: 0, y1: 0, x2: 'x', y2: 'y', stroke,
                             strokeWidth: 1.2, markerEnd: 'arrow', ...fch }),
      ]
    : [
        // START and END, told apart at a glance: a HOLLOW CIRCLE where a track starts and an X where it
        // ends. The old marker was a filled dot in the line's own colour at r=1.8, on the start only —
        // it read as a bend rather than a beginning, and the end was unmarked entirely. Two distinct
        // shapes carry the direction, so the line needs no arrowhead competing with them.
        Plot.line(pts, { x: 'x', y: 'y', z: 'track', stroke, strokeWidth: 1.2, ...fch }),
        // where each track STARTS — without it a path is a line with no direction
        ...(endpoints ? [
          Plot.dot(endpoints.starts,
                   { x: 'x', y: 'y', stroke, fill: 'none', r: 6, strokeWidth: 1.6, ...fch }),
          Plot.dot(endpoints.ends,
                   { x: 'x', y: 'y', stroke, symbol: 'times', r: 5, strokeWidth: 1.8, ...fch }),
        ] : []),
      ]
  if (facet) {
    marks.push(Plot.text(fitCellTitles(groups.value.map(g => ({ ...slots.value.get(g.key)!, t: groupLabel(g) })),
                                       box.width - ML - MR, grid.cols, 10),
                         { fx: 'fx', fy: 'fy', text: 't', title: 'full', frameAnchor: 'top-left',
                           dx: 4, dy: 4, fill: fg, fontSize: 10 }))
  }

  // BIDIR PR #4b (Decision 19) — Claude-marked tracks overlay. ONE wider magenta mark ON TOP of the
  // base marks so the highlighted track reads at a glance regardless of the base stroke encoding.
  // Palette per Decision 8 amendment. `Plot.line` for paths/star (per-timepoint polyline), `Plot.link`
  // for rose (one arrow per track). Same facet channels so a per-facet render lands the highlight
  // in the correct cell.
  const claude = claudeTracks.value
  if (claude.size) {
    const claudeMark = tokenColour('--cc-claude-mark', NEUTRAL)
    if (mode.value === 'rose') {
      const hlV = vectors.filter(v => claude.has(v.track))
      if (hlV.length) {
        marks.push(Plot.link(hlV, { x1: 0, y1: 0, x2: 'x', y2: 'y', stroke: claudeMark,
                                    strokeWidth: 2.6, markerEnd: 'arrow', ...fch }))
      }
    } else {
      const hlPts = pts.filter(p => claude.has(p.track))
      if (hlPts.length) {
        marks.push(Plot.line(hlPts, { x: 'x', y: 'y', z: 'track', stroke: claudeMark,
                                      strokeWidth: 2.6, strokeOpacity: 0.9, ...fch }))
      }
    }
  }

  node = Plot.plot({
    width: box.width, height: box.height,
    marginLeft: ML, marginBottom: MB, marginTop: MT, marginRight: MR,
    style: { background: bg, color: fg, fontSize: '11px' },
    // µm on both axes, same span — see the header: a stretched track plot is a wrong track plot, and
    // facets share ONE domain so the small multiple is a comparison
    x: { domain: domain?.x, label: 'x (µm)', grid: true, ...AXIS_TITLE_STYLE },
    // Y GROWS DOWNWARD. `centroid_y` is an IMAGE row index — row 0 is the top of the frame, which is
    // what viewer draws. A chart's upward y axis is a MIRROR of the image: a cell drifting down-screen
    // appears to drift up. See docs/PLOTS.md → *Y grows downward*.
    y: { domain: domain?.y, label: 'y (µm)', grid: true, reverse: true, ...AXIS_TITLE_STYLE },
    color: colourScale,
    ...(facet ? { fx: { axis: null }, fy: { axis: null } } : {}),
    marks,
  }) as SVGElement
  // Plot fills a tip rect from `--plot-background`, which its own stylesheet sets to white — see
  // `applyPlotTheme`. Without this the hover is theme-ink text on a white box.
  applyPlotTheme(node, dark)
  host.value.replaceChildren(node)
}

// the observer's callback appends into the element it observes — see usePlotResize for why
// that loops, and what stops it. `slowPaint`: 2000 tracks a group, split, with ends, is many thousands
// of SVG elements built in one synchronous draw — a mode / split / ends / theme / resize redraw with no
// request behind it, so without the wheel the control looks like it did nothing.
const plotBox = usePlotResize(host, render, { slowPaint: true })
const redrawing = plotBox.redrawing
onBeforeUnmount(() => { node?.remove(); node = null })
// `showEnds` is a REDRAW, not a refetch — the endpoints are derived from points the panel already
// holds, so the toggle must be in this list and not in the load watchers above.
watch([mode, rows, split, showEnds, claudeTracks], () => nextTick(() => plotBox.redraw()))

// ── export (the generic panel contract — plots/export.ts, same helpers as the other views) ──
const exportFormats = ['png', 'svg', 'csv']
const stem = computed(() => `tracks_${mode.value}_${valueName.value || 'default'}`.replace(/[^\w.-]+/g, '_'))
const csv = () => (rows.value.length
  ? rowsToCsv(pathCsvRows(rows.value, {}, colorBy.value || 'value'))
  : null)
function exportAs(kind: string) {
  if (kind === 'csv') {
    const text = csv()
    if (text) downloadBlob(`${stem.value}.csv`, new Blob([text], { type: 'text/csv' }))
  } else if (kind === 'png' || kind === 'svg') {
    return lightImage(kind).then(url => url && downloadDataUrl(`${stem.value}.${kind}`, url))
  }
}
// board PDF/CSV/SVG: a plot-only LIGHT re-render, per the contract in docs/UI.md
// every export is light (a figure goes on paper); the on-screen plot follows the app scheme
async function lightImage(kind: 'png' | 'svg'): Promise<string | null> {
  forceLight.value = true
  await nextTick(); await render()
  const ground = plotTheme(false).ground
  const url = await imageUrlWithCaption(await elementToImageURL(host.value, kind, ground),
                                        stalePopsCaption(data.value?.stalePops), host.value?.clientWidth ?? 0, ground)
  forceLight.value = false; await render()
  return url
}
const exportImage = () => lightImage('png')
async function exportSvg(): Promise<string | null> {
  forceLight.value = true
  await nextTick(); await render()
  // a coloured view is a Plot <figure> (chart + its colour legend): export both, not its first <svg>
  const fig = host.value?.querySelector('figure')
  const svg = fig ? figureToSvg(fig, null) : (svgOf(host.value)?.outerHTML ?? null)
  forceLight.value = false; await render()
  return svg && svgTextWithCaption(svg, stalePopsCaption(data.value?.stalePops))
}
defineExpose({ exportFormats, exportAs, exportImage, exportSvg, stalePops: () => data.value?.stalePops, getCsv: csv })
</script>

<template>
  <div class="tpv">
    <div class="tpv-ctrl cc-panel-controls">
      <div class="cc-row">
        <ChipSelect :options="MODES" :model-value="mode" variant="segmented" aria-label="Track plot mode"
                    v-tooltip.top="'Paths: where the cells were · Star: same origin · Rose: net displacement'"
                    @update:model-value="v => (mode = v as Mode)" />
        <span class="tpv-spacer" />
        <button class="cc-btn cc-btn-bare cc-btn-icon" v-tooltip.left="'Reload'"
                :disabled="loading" @click="load">
          <i class="pi pi-refresh" :class="{ 'pi-spin': loading }" />
        </button>
      </div>
      <div class="cc-row">
        <PopFamilySelect :options="familyOptions" v-model="popType" />
        <button v-if="mode !== 'rose'" class="cc-btn cc-btn-bare cc-btn-dense"
                :class="{ 'cc-btn-on': showEnds }"
                v-tooltip.top="'Mark where each track starts (circle) and ends (×)'"
                @click="showEnds = !showEnds">ends</button>
        <select v-model="colorBy" v-tooltip.top="'Colour each track by a whole-track property, all its cells'"
                aria-label="Colour by">
          <option value="">colour: track</option>
          <option v-for="c in colorOptions" :key="c" :value="c">{{ c }}</option>
        </select>
        <select v-model.number="limit" v-tooltip.top="'Cap on how many tracks to draw, per group, longest first'"
                aria-label="Max tracks">
          <option v-for="n in LIMITS" :key="n" :value="n">max {{ n }}</option>
        </select>
      </div>
    </div>

    <p v-if="error" class="cc-muted-warn">{{ error }}</p>
    <p v-else-if="data && !data.tracked" class="cc-muted">Not tracked — run Track cells first.</p>
    <p v-else-if="data && data.total === 0" class="cc-muted">No tracks.</p>

    <div ref="host" class="tpv-host" :class="{ 'tpv-host--stale': redrawing }" />
    <PlotSpinner v-if="loading" label="Reading tracks" />
    <PlotSpinner v-else-if="redrawing" label="Redrawing…" />
    <span v-if="note" class="tpv-note cc-muted cc-fs-2xs">
      {{ note }}
      <!-- the way BACK from a selection. Without it a canvas-wide pick can only be undone in whichever
           other panel made it, and the note reads "3 selected tracks" with no way out. -->
      <button v-if="pinned.length && setTrackSel" class="cc-btn cc-btn-bare cc-btn-icon cc-btn-micro"
              v-tooltip.left="'Show all tracks again'"
              @click="setTrackSel({ ...EMPTY_TRACK_SELECTION })">
        <i class="pi pi-times" />
      </button>
    </span>
  </div>
</template>

<style scoped>
/* position: relative so the overlaid .tpv-ctrl (.cc-panel-controls) anchors to the plot box */
.tpv { position: relative; display: flex; flex-direction: column; height: 100%; min-height: 0; }
.tpv-ctrl { display: flex; flex-direction: column; gap: 0.35rem; padding: 4px 6px; }
.tpv-spacer { flex: 1; }
/* overflow:hidden so a plot sized to its own floor cannot GROW this box and
   re-trigger the resize observer — see usePlotResize */
.tpv-host { flex: 1; min-height: 0; overflow: hidden; display: flex; align-items: center; justify-content: center; }
/* the chart on screen is about to be replaced — say so (docs/UI.md → *Plot loading state*) */
.tpv-host--stale > :deep(*) { opacity: 0.45; }
.tpv-note { position: absolute; right: 6px; bottom: 4px; }
</style>
