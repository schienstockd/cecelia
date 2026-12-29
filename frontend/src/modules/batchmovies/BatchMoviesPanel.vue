<!--
  Batch-movie authoring + run (F1.3 "make a movie for all images", docs/todo/ANIMATION_PLAN.md → F1).
  Author ONE config — which channels + colormap, which overlays (tracks / track-clusters / populations),
  a colour-by measure, fps, and which attributes name the output file — then Generate one attr-named
  mp4 per selected image. The batch runs through the offline renderer (see api/src/movie_rail.jl →
  run_batch_offline), one image at a time.

  Two halves like the module pages' TaskRunner — the movie CONFIG or the batch's task list, never both,
  switched by the shared `PaneExpandBar` primitive (`utils/paneExpand.ts`); a one-line task summary sits
  under Generate.

  Config is persisted per-set in the settings store (getBatchMovieConfig/setBatchMovieConfig); fps
  reuse the same per-set movie config as QuickMovie. Progress/cancel ride the normal task
  UI (a client task record + `movie:batch` WS message; the backend emits task:progress/log/status/result).
-->
<script setup lang="ts">
import { colourByGroups, fetchColourByColumns, NO_COLOUR_BY, type ColourByColumns } from '../../utils/viewer/colourByColumns'
import SearchSelect from '../../components/SearchSelect.vue'
import { computed, ref, watch, onBeforeUnmount } from 'vue'
import { latestRun } from '../../utils/debouncedLatest'
import { useProjectStore } from '../../stores/project'
import { useProjectMetaStore } from '../../stores/projectMeta'
import { useSettingsStore } from '../../stores/settings'
import { useTaskStore } from '../../stores/tasks'
import { useViewerStore } from '../../stores/viewer'
import { useWsStore } from '../../stores/ws'
import { useLogStore } from '../../stores/log'
import { CHANNEL_COLORMAP_OPTIONS, distinctChannelOptions } from '../../utils/viewerColormap'
import { readViewerLook } from '../../utils/viewer/viewerLook'
import { buildBatchMovieConfig, batchMaskColour, batchMaskKeys, BATCH_POP_EDIT, batchTrackSources, defaultTrackSourceColour, movieFilename, RENDER_QUALITY_DEFAULT, type RenderQuality, defaultChannelSeed, MOVIE_CHANNELS_TOKEN, TITLE_CARD_DEFAULT, clampContour, withCustomColours, type BatchMovieCfg, type TitleCardCfg } from '../../utils/batchMovie'
import { versionsFromConfig, compareSuffix, compareActionTip,
         COMPARE_LAYOUT_DEFAULT, COMPARE_CONTRAST_DEFAULT,
         segmentationsFromConfig, compareShape,
         type CompareLayout, type CompareContrast } from '../../utils/movieCompare'
import SwatchSelect, { type SwatchOption } from '../../components/SwatchSelect.vue'
import ChipSelect, { type ChipOption } from '../../components/ChipSelect.vue'
import { maskColourFor } from '../../utils/maskPopTable'
import { makePopPathRemap, remapPopKeys, type PopIdent } from '../../utils/popRenameRemap'
import SceneAid from '../../components/SceneAid.vue'
import { buildOverlayScene, drawsTails, renderOverlayPreview } from './overlayPreview'
import CcToggle from '../../components/CcToggle.vue'
import ColourPicker from '../../components/ColourPicker.vue'
import { PALETTES } from '../../plots/plot'
import MovieCompareControls from '../../components/MovieCompareControls.vue'
import TaskSummaryLine from '../../tasks/TaskSummaryLine.vue'
import TaskList from '../../tasks/TaskList.vue'
import PaneExpandBar from '../../components/PaneExpandBar.vue'
import { usePaneExpand } from '../../composables/usePaneExpand'
import TitleCardControls from '../../components/TitleCardControls.vue'
import MovieOutputControls from '../../components/MovieOutputControls.vue'
import MovieTimeRange from '../../components/MovieTimeRange.vue'
import { movieSizeParams } from '../../utils/movieSize'
import { useViewerMovieDefaults } from '../../composables/useViewerMovieDefaults'
import { lookRestore, missingRefs, restoreNote, restoreTargetSet, type MovieRegistryEntry } from '../../utils/movieRestore'
import { usePopTreeRefresh } from '../../composables/usePopTreeRefresh'
import { useMovieRestore } from '../../composables/useMovieRestore'
import RestoreNotice from '../../components/RestoreNotice.vue'
import { useMovieSuffixes } from '../../composables/useMovieSuffixes'
import { getJson, tryApi } from '../../utils/api'

const props = defineProps<{ selectedUids: string[]; selectedNames: string[] }>()

const project     = useProjectStore()
const projectMeta = useProjectMetaStore()

// Suffixes already used in this project, offered in the recorder's "name" field. Lazily fetched and
// cached across the three recorder panels — see composables/useMovieSuffixes.ts.
const { suffixes: movieSuffixes, ensure: ensureMovieSuffixes } = useMovieSuffixes()
watch(() => projectMeta.current?.uid ?? '', (uid: string) => { void ensureMovieSuffixes(uid) }, { immediate: true })
const settings    = useSettingsStore()
const tasks       = useTaskStore()
const viewer      = useViewerStore()
const ws          = useWsStore()
// the browser viewer's canvas size, for the size fields' placeholder (see useViewerMovieDefaults)
const { canvasSizeX, canvasSizeY } = useViewerMovieDefaults()
const log         = useLogStore()

const uniq = (xs: string[]) => [...new Set(xs)]
const setUid = computed(() => project.activeSetUid ?? '')

// selected image objects (from the project store — same lookup TaskRunner uses)
const imgs = computed(() => {
  const all = project.sets.flatMap(s => s.images)
  return props.selectedUids.map(u => all.find(i => i.uid === u)).filter((i): i is NonNullable<typeof i> => !!i)
})
const channelList  = computed(() => uniq(imgs.value.flatMap(i => i.channelNames ?? [])))
const attrKeys     = computed(() => uniq(imgs.value.flatMap(i => Object.keys(i.attr ?? {}))))
const versionNames = computed(() => uniq(imgs.value.flatMap(i => Object.keys(i.filepaths ?? {}))))
const segNames     = computed(() => uniq(imgs.value.flatMap(i => Object.keys(i.labels ?? {}))))

// ── persisted config (per set) ────────────────────────────────────────────────
const cfg = computed(() => setUid.value ? settings.getBatchMovieConfig(setUid.value) : {})
function patch(p: Record<string, unknown>) { if (setUid.value) settings.setBatchMovieConfig(setUid.value, p) }
// fps + output size reuse QuickMovie's per-set config (null size = the viewer's canvas size)
const movie = computed(() => setUid.value
  ? settings.getMovieConfig(setUid.value)
  // no set open yet — the store's own defaults, so every reader below sees the same shape
  : { fps: 15, sizeX: null, sizeY: null, suffix: null, showTimestamp: true, showScaleBar: true })
const fps   = computed<number>({ get: () => movie.value.fps,   set: v => setUid.value && settings.setMovieConfig(setUid.value, { fps: v }) })
const sizeX = computed<number | null>({ get: () => movie.value.sizeX, set: v => setUid.value && settings.setMovieConfig(setUid.value, { sizeX: v }) })
const sizeY = computed<number | null>({ get: () => movie.value.sizeY, set: v => setUid.value && settings.setMovieConfig(setUid.value, { sizeY: v }) })
// filename addition; defaults to the version this batch opens (blank = the active one), so a corrected
// run and a raw run don't write over each other. null = untouched, '' = deliberately cleared.
const suffix = computed<string>({
  get: () => movie.value.suffix ?? compareSuffix(compareVersions.value, compareSegmentations.value),
  set: v => { if (setUid.value) settings.setMovieConfig(setUid.value, { suffix: v }) } })

// Which versions each movie shows, in column order (docs/todo/MOVIE_COMPARE_PLAN.md). Reads a config
// saved before comparisons existed through `versionsFromConfig`, so a batch that was set to the
// corrected version doesn't quietly revert to the active one.
const compareVersions = computed<string[]>({
  get: () => versionsFromConfig(cfg.value, versionNames.value),
  set: v => patch({ valueNames: v }),
})
// Which segmentation masks each movie DRAWS, in column order — and on the segmentation axis, the
// columns themselves. Empty means no masks: an authored batch config always says what it wants, so the
// backend gets an explicit empty list rather than "leave the canvas alone".
const compareSegmentations = computed<string[]>({
  get: () => segmentationsFromConfig(cfg.value, segNames.value),
  set: v => patch({ labelValueNames: v }),
})
// Mask outline width (0 = filled). Persisted only — unlike the viewer's recorder this page drives no
// live layers of its own; the value is applied per image when the batch renders it.
const labelContour = computed<number>({
  get: () => clampContour(cfg.value.labelContour), set: v => patch({ labelContour: clampContour(v) }) })
// Whole z stack (3D) or one slice. Authored per SET here rather than read from the live viewer — the
// batch opens each image itself, so there is no "what is on screen" to inherit.
const show3D = computed<boolean>({ get: () => !!cfg.value.show3D, set: v => patch({ show3D: v }) })
// 3D ray-cast quality. The 3D CAMERA every image is rendered from (`camera3d`) is not a control: Fill
// from view captures the viewer's angle + zoom, the way it captures the channel colours.
const renderQuality = computed<RenderQuality>({
  get: () => cfg.value.renderQuality ?? RENDER_QUALITY_DEFAULT, set: v => patch({ renderQuality: v }) })
const zSlice = computed<number | null>({
  get: () => cfg.value.zSlice ?? null, set: v => patch({ zSlice: v }) })
const zRange = computed<[number, number] | null>({
  get: () => cfg.value.zRange ?? null, set: v => patch({ zRange: v }) })
// the shallowest stack in the selection — a slice index deeper than that would not exist on every image
const zDepth = computed(() => {
  const zs = imgs.value.map(i => i.sizeZ ?? 1).filter(n => n > 1)
  return zs.length ? Math.min(...zs) : 1
})
// Which stretch of the timelapse each movie sweeps. Unlike `zDepth` the bound here is the LONGEST, not
// the shortest: a z INDEX outside an image simply does not exist, while a frame RANGE is clamped per
// image by the recorder — so bounding by the shortest would make the extra frames of a longer image
// unreachable for no benefit.
const tStart = computed<number>({
  get: () => cfg.value.tStart ?? 0, set: v => patch({ tStart: v }) })
const tEnd = computed<number | null>({
  get: () => cfg.value.tEnd ?? null, set: v => patch({ tEnd: v }) })
const tFrames = computed(() => Math.max(1, ...imgs.value.map(i => i.sizeT ?? 1)))
// baked overlays, burnt into every frame: a config filled from the view carries the viewer's on / off
// (`viewerLook`), and the switch then edits that; otherwise per set, like fps / size
const movieTimestamp = computed<boolean>({
  get: () => cfg.value.showTimestamp ?? movie.value.showTimestamp,
  set: v => {
    if (cfg.value.showTimestamp !== undefined) patch({ showTimestamp: v })
    else if (setUid.value) settings.setMovieConfig(setUid.value, { showTimestamp: v })
  } })
const movieScaleBar = computed<boolean>({
  get: () => cfg.value.showScaleBar ?? movie.value.showScaleBar,
  set: v => {
    if (cfg.value.showScaleBar !== undefined) patch({ showScaleBar: v })
    else if (setUid.value) settings.setMovieConfig(setUid.value, { showScaleBar: v })
  } })
const compareLayout = computed<CompareLayout>({
  get: () => cfg.value.compareLayout ?? COMPARE_LAYOUT_DEFAULT, set: v => patch({ compareLayout: v }) })
// Versions across, masks down — picking from BOTH lists fully determines the layout. One list leaves
// the arrangement (across / stacked / wrapped into a grid) to `compareLayout`, so the shape needs it.
const compareShapeNow = computed(() =>
  compareShape(compareVersions.value, compareSegmentations.value, compareLayout.value))
const compareContrast = computed<CompareContrast>({
  get: () => cfg.value.compareContrast ?? COMPARE_CONTRAST_DEFAULT, set: v => patch({ compareContrast: v }) })
const colourBy     = computed<string>({ get: () => cfg.value.colourBy ?? '',         set: v => patch({ colourBy: v, ...maskFor(cellIds.value, v) }) })
const showTracks   = computed<boolean>({ get: () => !!cfg.value.showTracks,          set: v => patch({ showTracks: v }) })
const showTrackclust = computed<boolean>({ get: () => !!cfg.value.showTrackclust,    set: v => patch({ showTrackclust: v }) })
const showGated    = computed<boolean>({ get: () => !!cfg.value.showGatedTracks,     set: v => patch({ showGatedTracks: v }) })
const showPops     = computed<boolean>({ get: () => !!cfg.value.showPopulations,     set: v => patch({ showPopulations: v }) })
// The mask, as the viewer's: *cell ids*, else as the points by the one *Colour* pick (`maskColourFor`),
// written on each edit of either (and on the changes below, `settleMask`).
const maskFor = (ids: boolean, cb: string) => ({ maskColour: maskColourFor(ids ? 'id' : 'pops', {
  colourBy: cb, track: obsCols.value.trackClusters.includes(cb), popsOn: showPops.value, timecourse: tFrames.value > 1 }) })
const cellIds      = computed<boolean>({ get: () => batchMaskColour(cfg.value) === 'id', set: v => patch(maskFor(v, colourBy.value)) })
// A viewer look's pops (every segmentation's, its eyes) until a pop pick here (`BATCH_POP_EDIT`).
const popsFromView = computed(() => !!cfg.value.popAllSegmentations)
const popType      = computed<string>({ get: () => cfg.value.popType ?? 'flow',      set: v => patch({ popType: v, ...BATCH_POP_EDIT }) })
// Which segmentation the pop tree is fetched from. Pop trees are per-segmentation, so a batch that
// draws mask `flowTom` while filtering `/qc/CD169-` needs to know the pop path was authored on
// `flowTom`. Empty → first mask column, else the first available segmentation.
const popValueName = computed<string>({
  get: () => cfg.value.popValueName ?? (compareSegmentations.value[0] ?? segNames.value[0] ?? ''),
  set: v => patch({ popValueName: v, ...BATCH_POP_EDIT }),
})
const tailWidth    = computed<number>({ get: () => cfg.value.tailWidth ?? 4,         set: v => patch({ tailWidth: v }) })
// every track kind (plain, cell-track, trackclust) draws its ribbons at `tailWidth`
const showTail     = computed<boolean>(() => drawsTails(cfg.value))
const pointsSize   = computed<number>({ get: () => cfg.value.pointsSize ?? 6,        set: v => patch({ pointsSize: v }) })
// a look filled from the viewer counts tail + point sizes in image px (`BatchMovieCfg.overlaySizeUnit`)
const sizeUnit = computed(() => cfg.value.overlaySizeUnit === 'image' ? 'image px' : 'px')

// Title card — merge-patch so each control keeps the others' values.
function patchTitle(p: Partial<TitleCardCfg>) {
  patch({ titleCard: { ...TITLE_CARD_DEFAULT, ...(cfg.value.titleCard ?? {}), ...p } })
}
// TitleCardControls owns the clamp and emits a whole config; this just persists it.
const titleCardModel = computed<TitleCardCfg>({
  get: () => ({ ...TITLE_CARD_DEFAULT, ...(cfg.value.titleCard ?? {}) }),
  set: v => patchTitle(v),
})

// channel-colormap picker options: a leading "hidden" (no colour) + the standard swatch palette +
// any custom hex the config already carries (a viewer colour the palette doesn't name)
const channels = computed<Record<string, string>>(() => cfg.value.channels ?? {})
// + the viewer's Distinct colours (one per channel, so a Distinct look restores by name)
const colormapOpts = computed<SwatchOption[]>(() => withCustomColours<SwatchOption>(
  [{ value: '', label: '— hidden —', hex: null }, ...CHANNEL_COLORMAP_OPTIONS,
   ...distinctChannelOptions(channelList.value.length)],
  Object.values(channels.value)))
function setChannel(ch: string, cmap: string) {
  const next = { ...channels.value }
  if (!cmap) delete next[ch]; else next[ch] = cmap
  patch({ channels: next })
}
// Ordered filename tokens (attribute keys and/or the channels sentinel). The order IS the filename
// order — the user drags the chips to reorder. Persisted per set.
const fileAttrs = computed<string[]>({
  get: () => cfg.value.fileAttrs ?? [],
  set: v => patch({ fileAttrs: v }),
})
// Chip options: one per attribute key, plus a "channels" token (only when the images have channels).
const attrOptions = computed<ChipOption[]>(() => {
  const opts: ChipOption[] = attrKeys.value.map(k => ({ value: k, label: k }))
  if (channelList.value.length)
    opts.push({ value: MOVIE_CHANNELS_TOKEN, label: 'channels', icon: 'pi pi-palette',
                tip: 'Insert the shown channel names (joined by -) into the filename' })
  return opts
})
// Channels actually shown in the movie (have a colormap), in channel order — what the token expands to.
const shownChannels = computed(() => channelList.value.filter(c => channels.value[c]))

// Overlay toggles — four independent feature flags surfaced as one multi-select chip row. (The mask is
// coloured as the points unless *Cell ids*, beside the mask — `maskFor`.)
const OVERLAY_OPTIONS: ChipOption[] = [
  { value: 'tracks',     label: '', icon: 'pi pi-directions',     tip: 'Tracks — all tracked segmentations' },
  { value: 'trackclust', label: '', icon: 'pi pi-sitemap',        tip: 'Track-cluster populations' },
  { value: 'gated',      label: '', icon: 'pi pi-filter',         tip: 'Cell-track ribbons' },
  { value: 'pops',       label: '', icon: 'pi pi-chart-scatter',  tip: 'Populations (points)' },
]
const overlaysModel = computed<string[]>({
  get: () => [showTracks.value && 'tracks', showTrackclust.value && 'trackclust', showGated.value && 'gated',
              showPops.value && 'pops'].filter(Boolean) as string[],
  set: (v) => { showTracks.value = v.includes('tracks'); showTrackclust.value = v.includes('trackclust')
                showGated.value = v.includes('gated'); showPops.value = v.includes('pops') },
})

// ── colour-by options (obs columns of a representative segmentation) ───────────
const obsCols = ref<ColourByColumns>(NO_COLOUR_BY)
// cell columns and markers, searchable — a 60-marker panel is past a native select
const colourGroups = computed(() => colourByGroups(obsCols.value))
// latest-wins: an image or segmentation switch whose earlier reply lands last must not offer its columns
const obsLoader = latestRun<{ projectUid: string; uid: string; seg: string }>(async (a, isCurrent, signal) => {
  const cols = await fetchColourByColumns(a.projectUid, a.uid, a.seg, signal)
  if (isCurrent()) obsCols.value = cols
})
function loadObs() {
  const uid = props.selectedUids[0]
  const projectUid = projectMeta.current?.uid
  const seg = segNames.value[0]
  if (!uid || !projectUid || !seg) { obsLoader.cancel(); obsCols.value = NO_COLOUR_BY; return }
  void obsLoader.run({ projectUid, uid, seg })
}
watch(() => [props.selectedUids[0], segNames.value[0]] as const, loadObs, { immediate: true })
// The mask (`maskFor`) is worked out again when what it reads changes: Populations toggled here (pops
// on → only the shown pops are shaded) and, for a mask set here, the selection's frames (track
// clusters colour a timecourse's mask) or its columns arriving (whether the pick is a track clustering
// is theirs to say) — the last settles it whatever order they land in. A look's mask (`fillFromView`
// clears `maskColour`, `batchMaskColour` reads the look's keys) stays as the viewer drew it — unless
// it is a track-cluster mask and the selection holds no timecourse, which the viewer never draws.
const settleMask = (edit = false) => {
  if (!edit && !imgs.value.length) return            // nothing selected (or not loaded) is not stills
  const lookTrackOnStills = batchMaskColour(cfg.value) === 'trackclust' && tFrames.value <= 1
  if (!edit && cfg.value.maskColour === undefined && !lookTrackOnStills) return
  const m = maskFor(cellIds.value, colourBy.value)
  if (cfg.value.maskColour !== m.maskColour) patch(m)
}
watch(showPops, () => settleMask(true))
watch([tFrames, obsCols], () => settleMask())

// ── populations to draw (paths from the representative image's pop tree) ─────────
// The batch shares ONE config across the selection, but pop paths live per-image. Fetching the
// representative image (first selected) is enough — the backend clamps unknown paths per image, and
// a batch designed around a set typically has parallel pop trees. Refreshes when the image, the
// segmentation, or the `popType` changes (each yields a different tree).
// `uid` is emitted by the server on every pop node (`persistence.jl:14`) — carried so the
// saved popsFilter can be remapped by uid rather than by path (`followPops`).
interface PopNode { name: string; uid?: string; children?: PopNode[]; transient?: boolean }
interface PopTree { populations?: PopNode[] }
const popPaths = ref<{ path: string; label: string; uid: string }[]>([])
// latest-wins: a stale tree landing after a switch would also remap the saved popsFilter (`followPops`)
type PopTreeQuery = { projectUid: string; uid: string; seg: string; pt: string }
let popPathsOf = ''   // which tree `popPaths` lists: a failed re-read of that same tree keeps it
let pickedFrom: { set: string; list: string } | null = null   // the picks the last tree was read for (`followPops`)
const popPathsLoader = latestRun<PopTreeQuery>((q, isCurrent, signal) => readPopPaths(q, isCurrent, signal))
onBeforeUnmount(() => { popPathsLoader.cancel(); obsLoader.cancel() })
function loadPopPaths() {
  const uid = props.selectedUids[0]
  const projectUid = projectMeta.current?.uid
  const seg = popValueName.value
  const pt = popType.value
  if (!uid || !projectUid || !seg || !pt) { popPathsLoader.cancel(); popPaths.value = []; popPathsOf = ''; return }
  void popPathsLoader.run({ projectUid, uid, seg, pt })
}
async function readPopPaths({ projectUid, uid, seg, pt }: PopTreeQuery, isCurrent: () => boolean, signal: AbortSignal) {
  const doc = [projectUid, uid, seg, pt].join('\t')
  const failed = () => { if (popPathsOf !== doc) popPaths.value = [] }
  try {
    const res = await tryApi(getJson<{ tree?: PopTree }>('/api/gating/pop-tree',
      { query: { projectUid, imageUid: uid, valueName: seg, popType: pt }, signal }))
    if (!isCurrent()) return
    if (!res.ok) { failed(); return }
    const j = res.data ?? {}
    const out: { path: string; label: string; uid: string }[] = []
    const walk = (nodes: PopNode[] | undefined, parent: string, depth: number) => {
      for (const n of nodes ?? []) {
        if (n.transient) continue                // ephemeral (viewer selection), never a batch input
        const path = parent === 'root' ? `/${n.name}` : `${parent}/${n.name}`
        out.push({ path, label: `${'  '.repeat(depth)}${n.name}`, uid: n.uid ?? '' })
        walk(n.children, path, depth + 1)
      }
    }
    walk(j.tree?.populations, 'root', 0)
    const before = popPaths.value
    popPaths.value = out
    popPathsOf = doc
    followPops(before, out)
  } catch { if (isCurrent()) failed() }
}
watch(() => [props.selectedUids[0], popValueName.value, popType.value] as const, loadPopPaths, { immediate: true })
// …and when a population of it is added, renamed or deleted elsewhere (Gate page, another tab, an agent)
usePopTreeRefresh(() => ({ imageUid: props.selectedUids[0], valueName: popValueName.value }), loadPopPaths)
// Selected pop paths — persist under `popsFilter`. Empty = draw ALL pops (backend rule).
const popsFilter = computed<string[]>({
  get: () => (cfg.value.popsFilter as string[] | undefined) ?? [],
  set: v => patch({ popsFilter: v, ...BATCH_POP_EDIT }),
})
// Carry the saved pick over to a newly read tree. A RENAME follows by uid (docs/todo/POP_SYNC_PLAN.md).
// A pick the tree doesn't have stays: deleted, or another image is first now. Dropping the last one would
// leave an empty filter, which draws ALL populations. Only choosing another population type or
// segmentation here drops it: that asks for a different list.
function followPops(before: typeof popPaths.value, now: typeof popPaths.value) {
  const from = { set: setUid.value, list: `${cfg.value.popValueName ?? ''}\t${popType.value}` }
  const otherList = pickedFrom?.set === from.set && pickedFrom.list !== from.list
  pickedFrom = from
  const idents = (ps: typeof now): PopIdent[] => ps.map(p => ({ key: p.path, uid: p.uid }))
  const remap = makePopPathRemap(idents(before), idents(now))
  const here = new Set(now.map(p => p.path))
  const kept = remapPopKeys(popsFilter.value, k => remap(k) ?? (otherList && !here.has(k) ? null : k))
  const same = kept.length === popsFilter.value.length &&
               kept.every((k, i) => k === popsFilter.value[i])
  if (!same) patch({ popsFilter: kept })
}
// a pick this image has no population for is listed last, so it shows and can be taken off
const popPathOptions = computed<ChipOption[]>(() => {
  const here = new Set(popPaths.value.map(p => p.path))
  return [...popPaths.value.map(p => ({ value: p.path, label: p.label.trim(), tip: p.path })),
          ...popsFilter.value.filter(p => !here.has(p)).map(p => ({ value: p, label: p, tip: props.selectedUids.length ? 'Not on this image' : p }))]
})

// ── Per-segmentation track sources — under `showTracks`, with or without the pops ──
// The backend `viewer_overlay_closure` composes one overlay closure per visible source, each in its
// own colour. The tracked
// segmentations come from the first selected image's payload (`img.trackValueNames` — populated
// server-side by `img_track_value_names`), so the picker offers only segs that actually have a
// `track_id` obs column. Persisted map so an untick + re-tick restores the same colour.
const trackedSegs = computed<string[]>(() =>
  (imgs.value[0]?.trackValueNames ?? []) as string[])
type TrackSourceCfg = { visible: boolean; colour: string }
const trackSources = computed<Record<string, TrackSourceCfg>>({
  get: () => (cfg.value.trackSources as Record<string, TrackSourceCfg> | undefined) ?? {},
  set: v => patch({ trackSources: v }),
})
function setTrackSourceVisible(vn: string, visible: boolean) {
  const cur = trackSources.value[vn] ?? { visible: true, colour: trackSourceColour(vn) }
  trackSources.value = { ...trackSources.value, [vn]: { ...cur, visible } }
}
function setTrackSourceColour(vn: string, colour: string) {
  const cur = trackSources.value[vn] ?? { visible: true, colour: trackSourceColour(vn) }
  trackSources.value = { ...trackSources.value, [vn]: { ...cur, colour } }
}
function trackSourceVisible(vn: string): boolean {
  return trackSources.value[vn]?.visible ?? true
}
function trackSourceColour(vn: string): string {
  return trackSources.value[vn]?.colour
    || defaultTrackSourceColour(Math.max(0, trackedSegs.value.indexOf(vn)))
}

// Overlay preview — a schematic frame that shows what the batch's overlay config will draw,
// without generating a real movie. Deterministic scene (see modules/batchmovies/overlayPreview.ts),
// so two toggles-of-the-same-config produce the same picture; every branch rule locked with the
// backend `_overlays_raw_from_config` (api/src/movie_rail.jl) via the producer's tests.
const _previewScene = buildOverlayScene()
const overlayPreview = computed(() => renderOverlayPreview({
  showPopulations: cfg.value.showPopulations,
  showTracks: cfg.value.showTracks,
  showGatedTracks: cfg.value.showGatedTracks,
  showTrackclust: cfg.value.showTrackclust,
  colourLabels: batchMaskKeys(cfg.value).colourLabels,
  labelValueNames: cfg.value.labelValueNames,
  showTimestamp: movieTimestamp.value,
  showScaleBar: movieScaleBar.value,
  titleCard: cfg.value.titleCard,
  popsFilter: cfg.value.popsFilter,
  // what the request sends (`undefined` = the backend's grey, `[]` = none)
  trackSources: batchTrackSources(cfg.value, trackedSegs.value),
  trackColourMode: cfg.value.trackColourMode,
}, _previewScene))

// ── seed the config so it's not blank (colours + pops of the first selected image) ─────────────
// Prefer the first image's LIVE viewer view (its actual channel colours + shown overlays) when that
// image is the one open; otherwise fall back to a default palette so the pickers are still populated.
// The set's last colour-by seeds `colourBy`. Only fills EMPTY fields — never clobbers the user's edits.
const seeding = ref(false)
async function fillFromView(force = false) {
  const projectUid = projectMeta.current?.uid
  const first = props.selectedUids[0]
  const rep = imgs.value[0]
  if (!projectUid || !first || !rep) return
  if (!force && Object.keys(channels.value).length) return   // already authored → leave alone
  seeding.value = true
  let seed: BatchMovieCfg = {}
  // Read the browser volume viewer's published viewState (`useViewerStore.viewState`). The popup
  // writes it on every camera / channel change. Auto-seed only trusts the source when its OPEN image
  // is the first selected one; forced (button click) reads whatever the browser viewer currently
  // has. If the browser viewer isn't open yet, `seed` stays empty and the palette default below
  // kicks in.
  //
  // The whole look, not just channels: `readViewerLook` (shared with the viewer's Record and the
  // Animation page) also reads the version, mask, pops, tracks, z / 3D and overlay sizes the viewer is
  // drawing with. A forced fill with the viewer on a different image still reads its overlay
  // settings for THIS image — those are per image, and exist whether or not it is open.
  const browserOpenUid = viewer.openImage?.imageUid
  if (viewer.viewState && (force || browserOpenUid === first)) {
    seed = readViewerLook(rep, setUid.value, settings, { requireOpen: false }) ?? {}
  } else if (force) {
    // User pressed the button expecting a fill — tell them why nothing changed rather than
    // silently defaulting.
    log.info('Open the image in the viewer first — fill-from-view reads the live view.',
             { source: 'movies' })
  }
  // no usable live channels → default palette so the picker isn't blank
  if (!Object.keys(seed.channels ?? {}).length) {
    seed = { channels: defaultChannelSeed(rep.channelNames ?? [], CHANNEL_COLORMAP_OPTIONS.map(o => o.value)) }
  }
  const cb = setUid.value ? settings.getColourBy(setUid.value) : ''
  if (cb && !cfg.value.colourBy) seed.colourBy = cb
  // the look's mask keys say its *Colour* (`batchMaskColour`) — an earlier pick here must not outrank it
  patch({ ...seed, ...(seed.labelValueNames ? { maskColour: undefined } : {}) } as Record<string, unknown>)
  seeding.value = false
}
// auto-seed when the selection changes and nothing's been authored yet
watch(() => props.selectedUids[0], () => { if (props.selectedUids.length) fillFromView(false) }, { immediate: true })

// Terminate each filename with the image NAME rather than its uid — what a single viewer recording
// does. Persisted with the config, so a restored viewer look regenerates the same file name.
const nameByImage = computed<boolean>({
  get: () => !!cfg.value.nameByImage, set: v => patch({ nameByImage: v }) })
// output filename preview (mirrors the backend _movie_basename)
const filenamePreview = computed(() =>
  movieFilename(fileAttrs.value, imgs.value[0]?.attr ?? {}, imgs.value[0]?.uid ?? 'uid',
                shownChannels.value, nameByImage.value ? (imgs.value[0]?.name ?? '') : ''))

// ── build request + run ───────────────────────────────────────────────────────
function buildConfig() {
  const overrides = setUid.value ? settings.getColourOverrides(setUid.value, colourBy.value) : {}
  return buildBatchMovieConfig(cfg.value, segNames.value, overrides, trackedSegs.value)
}

const running = computed(() =>
  tasks.forModule('batchMovies', projectMeta.current?.uid).some(t => t.status === 'running' || t.status === 'queued'))
const canRun = computed(() => props.selectedUids.length > 0 && !!projectMeta.current?.uid && !running.value)

function generate() {
  const uids = props.selectedUids
  const projectUid = projectMeta.current?.uid
  if (!uids.length || !projectUid) return
  const rep = uids[0]
  const repName = imgs.value[0]?.name ?? rep
  const t = tasks.add({
    module: 'batchMovies', label: `Batch movies (${uids.length} image${uids.length > 1 ? 's' : ''})`,
    imageUid: rep, imageName: repName, status: 'queued',
    taskName: 'movie.batch', funName: 'movie.batch', params: {}, projectUid,
  })
  ws.send({
    type: 'movie:batch', taskId: t.id, projectUid, imageUids: uids,
    config: { ...buildConfig(), showTimestamp: movieTimestamp.value, showScaleBar: movieScaleBar.value },
    fileAttrs: fileAttrs.value, fps: fps.value, suffix: suffix.value,
    ...movieSizeParams(sizeX.value, sizeY.value),
  })
  log.info(`Batch movies started for ${uids.length} image(s)`, { source: 'movies' })
}

// ── Editing a movie's saved config (Phase 6, docs/todo/MOVIE_MANAGEMENT_PLAN.md) ───────────────
// Arriving from the Movies page with `?fromMovie=…`. Both `look` producers land here — a viewer
// recording and a batch are the same KIND, so they edit in the same place (Decision 7).
//
// Everything this touches is REPLACED rather than patched, and snapshotted first: the config is being
// swapped as a whole, and a merge could not undo it — it has no way to remove a key, so undoing would
// leave behind every option the restored config set and the previous one did not.
// Takes the set explicitly rather than reading the active one: a restore can SWITCH sets, and what has
// to be snapshotted is the config of the set about to be overwritten.
function outputSnapshot(uid: string) {
  const m = settings.getMovieConfig(uid)
  return { fps: m.fps, sizeX: m.sizeX, sizeY: m.sizeY, suffix: m.suffix,
           showTimestamp: m.showTimestamp, showScaleBar: m.showScaleBar }
}

// What the RESTORED images offer, read straight from the project store rather than from `imgs` — the
// selection is being set in the same breath, and the prop carrying it back down has not updated yet.
// `colourBy` is deliberately absent: `obsCols` is fetched per segmentation and is empty on arrival, so
// checking against it would report every colour-by as dead. A colour-by that no longer exists shows as
// a blank picker instead, which is its own signal.
function availableFor(uids: string[]) {
  const all = project.sets.flatMap(s => s.images)
  const found = uids.map(u => all.find(i => i.uid === u)).filter((i): i is NonNullable<typeof i> => !!i)
  const pool = found.length ? found : imgs.value
  if (!pool.length) return {}
  return {
    versions: uniq(pool.flatMap(i => Object.keys(i.filepaths ?? {}))),
    segmentations: uniq(pool.flatMap(i => Object.keys(i.labels ?? {}))),
    channels: uniq(pool.flatMap(i => i.channelNames ?? [])),
  }
}

const { notice: restoreNotice, undo: undoRestore, dismiss: dismissRestore } = useMovieRestore({
  kind: 'look',
  projectUid: () => projectMeta.current?.uid ?? '',
  onError: m => log.error(m, { source: 'movies' }),
  apply: (entry: MovieRegistryEntry) => {
    const r = lookRestore(entry.config)
    if (!r) return null

    // WHICH SET, from the movie's own images rather than from whichever set happens to be active — and
    // switch to it. Config, output and selection are all stored per set, so this has to be settled
    // before anything is written. Checking the active set instead used to report "images from another
    // set" and leave the user to go and switch; a restore is one click and should
    // repair what it can. Images spanning two sets have no single answer, so that keeps the active set
    // and says what it dropped.
    const known = new Set(project.sets.flatMap(s => s.images).map(i => i.uid))
    const set = restoreTargetSet(r.imageUids.map(u => project.setUidOfImage(u)), setUid.value)
    if (!set) return null
    const prevSetUid = project.activeSetUid

    // A batch reproduces its whole selection, not the one row that was clicked. Only the ones in this
    // set: a uid from a deleted image (or another set) would sit in the selection unselectable and
    // invisible.
    const inSet = new Set((project.sets.find(s => s.uid === set)?.images ?? []).map(i => i.uid))
    const wanted = r.imageUids.filter(u => inSet.has(u))
    const gone = r.imageUids.filter(u => !known.has(u))
    const elsewhere = r.imageUids.filter(u => known.has(u) && !inSet.has(u))

    const prevCfg = { ...settings.getBatchMovieConfig(set) }
    const prevOut = outputSnapshot(set)

    settings.replaceBatchMovieConfig(set, r.cfg)
    // `titleCard` deliberately NOT patched into the per-set `movie` bag: this page reads its card from
    // its OWN config (`cfg.titleCard`), and that bag is the viewer recorder's card. Restoring a batch
    // would otherwise silently rewrite the title card of QuickMovie's Record.
    const { titleCard: _card, ...output } = r.output
    settings.setMovieConfig(set, output)
    // AFTER the current tick, because arriving here is a NAVIGATION: `ImageTable` seeds its checkboxes
    // from this same store slot `onMounted`, and on the first visit that mount can land after this
    // callback — reading the old (empty) selection and committing it straight back over ours. On a
    // second click the page is already mounted, which is exactly why it worked the second time.
    // One tick puts us unambiguously after the seed either way.
    const prevSel = project.focusImages('batchMovies', set, wanted).selection

    const dropped = [...r.dropped]
    if (gone.length) dropped.push(`${gone.length} image(s) that no longer exist`)
    if (elsewhere.length) dropped.push(`${elsewhere.length} image(s) from another set`)
    // Nothing banked WHICH image — every movie recorded before that was banked. Worth saying, because
    // the config lands and the selection does not, which otherwise looks like the restore half-failed.
    if (!r.imageUids.length) dropped.push('which image(s) it was recorded on — select them yourself')
    return {
      undo: () => {
        settings.replaceBatchMovieConfig(set, prevCfg)
        settings.setMovieConfig(set, prevOut)
        if (wanted.length) project.setImageSelection('batchMovies', set, prevSel)
        project.activeSetUid = prevSetUid
      },
      note: restoreNote(missingRefs(r.cfg, availableFor(wanted)), dropped),
    }
  },
})

// ── Which half is showing — the shared two-half panel primitive (utils/paneExpand.ts) ──
// Same arrangement as the module pages' TaskRunner: config or task list. Its own storage key, so this
// panel remembers its arrangement separately from the runner's.
const { pane, toggle: togglePane } = usePaneExpand('cc-batchmovies-pane')
function showTaskList() { if (pane.value !== 'bottom') togglePane('bottom') }
</script>

<template>
  <div class="bm cc-side-panel" :class="'pane-' + pane">
    <!-- Above the hint as well as the config: arriving here with nothing selected still means the page
         was filled in, and the Undo has to be reachable either way. -->
    <RestoreNotice v-if="restoreNotice" class="bm-restored" :source="restoreNotice.movie"
                   :note="restoreNotice.note" @undo="undoRestore" @dismiss="dismissRestore" />
    <p v-if="!selectedUids.length" class="bm-hint cc-muted">Select one or more images (left) to author a batch of movies.</p>

    <template v-else>
      <PaneExpandBar
        :pane="pane"
        top-label="movie config" bottom-label="task list"
        top-icon="pi-cog" bottom-icon="pi-bars"
        @toggle="togglePane"
      />

      <!-- Batch progress lives in the runner (this panel's own task list + TasksModule), so no
           in-panel busy banner — one place per event, no redundant chrome. -->

      <!-- ── The CONFIG half ── every `.bm-sec` below, plus the actions row: hidden as a group by the
           `pane-bottom` rule in this file's CSS rather than a guard on each one, so a section added
           later is covered without remembering to guard it. -->

      <!-- Channels -->
      <section class="bm-sec cc-panel-section">
        <div class="cc-panel-heading">
          <h3 class="cc-eyebrow cc-fs-2xs" v-tooltip.left="'Shown channels and their colourmap; the others are hidden'">Channels</h3>
          <div class="cc-panel-heading-actions">
            <button class="cc-btn cc-btn-bare cc-fs-xs" :disabled="seeding || !viewer.openImage?.imageUid"
                    @click="fillFromView(true)"
                    v-tooltip.left="'Copy the channel colours + overlays from the image currently open in the viewer'">
              <i class="pi pi-sync" /> fill from view
            </button>
          </div>
        </div>
        <p v-if="!channelList.length" class="bm-hint cc-muted">No channel names on the selected images.</p>
        <div v-for="ch in channelList" :key="ch" class="bm-row">
          <span class="bm-ch">{{ ch }}</span>
          <SwatchSelect :model-value="channels[ch] ?? ''" :options="colormapOpts"
                        @update:model-value="v => setChannel(ch, v)"
                        v-tooltip.bottom="'Colourmap this channel renders in'" />
        </div>
      </section>

      <!-- Overlays -->
      <section class="bm-sec cc-panel-section">
        <h3 class="cc-panel-heading cc-eyebrow cc-fs-2xs" v-tooltip.left="'Click to toggle'">Overlays</h3>
        <ChipSelect class="bm-toggles" multiple :options="OVERLAY_OPTIONS" v-model="overlaysModel"
                    aria-label="Movie overlays" />
        <!-- Schematic frame that shows what the current config will draw, live-updating as toggles
             flip. Not a preview of the user's data (that would need per-image plot fetches); a
             deterministic schematic whose branch rules mirror the backend overlay author. See
             modules/batchmovies/overlayPreview.ts. -->
        <div class="bm-preview-row">
          <SceneAid :render="overlayPreview" :size="180" />
        </div>
        <!-- popType + segmentation picks share one row; tail + size sliders share a second one. Each
             range is width-capped (`.bm-range`) so a lone tail slider doesn't stretch to eat the row
             (old layout gave `tail` 4× the width of `size` for that reason — both are 1..20). -->
        <div v-if="showPops && popsFromView" class="bm-inset">
          <span class="bm-hint cc-muted" v-tooltip.bottom="'Drawn as the viewer shows them until a setting below changes'">populations as in the viewer</span>
        </div>
        <div v-if="showPops" class="bm-inset">
          <select v-model="popType" class="bm-mini" v-tooltip.bottom="'Which population type to draw as points'">
            <option value="flow">gating</option>
            <option value="clust">clusters</option>
            <option value="region">regions</option>
          </select>
          <select v-if="segNames.length" v-model="popValueName" class="bm-mini"
                  v-tooltip.bottom="'Segmentation whose population tree to draw from'">
            <option v-for="s in segNames" :key="s" :value="s">{{ s }}</option>
          </select>
        </div>
        <div v-if="showTail || showPops" class="bm-inset">
          <template v-if="showTail">
            <span class="bm-lbl cc-muted">tail</span>
            <input type="range" min="1" max="20" step="1" v-model.number="tailWidth"
                   class="bm-range" v-tooltip.bottom="`Thickness of the track tail, ${sizeUnit}`" />
            <span class="bm-val">{{ tailWidth }}</span>
          </template>
          <template v-if="showPops">
            <span class="bm-lbl cc-muted">size</span>
            <input type="range" min="1" max="20" step="1" v-model.number="pointsSize"
                   class="bm-range" v-tooltip.bottom="`Size of the population points, ${sizeUnit}`" />
            <span class="bm-val">{{ pointsSize }}</span>
          </template>
        </div>
        <div v-if="showPops" class="bm-inset">
          <span class="bm-lbl cc-muted" v-tooltip.left="'From the first selected image; empty = all populations'">populations</span>
          <ChipSelect v-if="popPathOptions.length" v-model="popsFilter" :options="popPathOptions"
                      multiple aria-label="Populations to draw" />
          <span v-else class="bm-hint cc-muted">no populations for {{ popValueName || 'this segmentation' }} / {{ popType }}</span>
        </div>
        <!-- Per-segmentation track sources — one row per tracked seg on the first selected image,
             each with an eye toggle + colour swatch. Shown under `showTracks`: a segmentation's
             tracks are their own layer, drawn whether or not the pops are on (as in the viewer). -->
        <template v-if="showTracks && trackedSegs.length">
          <div class="bm-inset bm-lbl-row">
            <span class="bm-lbl cc-muted"
                  v-tooltip.left="'Which tracked segmentations to draw, and their colour'">track sources</span>
          </div>
          <div v-for="vn in trackedSegs" :key="vn" class="bm-inset bm-track-row">
            <CcToggle :model-value="trackSourceVisible(vn)"
                      @update:modelValue="v => setTrackSourceVisible(vn, v)"
                      :aria-label="'Show tracks from ' + vn"
                      v-tooltip.bottom="'Draw tracks from ' + vn" />
            <!-- chips = the track palette its default comes from (as VwTracksSection), not the pop one -->
            <ColourPicker :model-value="trackSourceColour(vn)" :palette="PALETTES.cecelia"
                          @update:model-value="hex => setTrackSourceColour(vn, hex)"
                          :tip="'Colour for ' + vn + ' tracks'" />
            <span class="bm-track-name cc-fs-sm" :title="vn">{{ vn }}</span>
          </div>
        </template>
      </section>

      <!-- Colour — the viewer's one pick: points, mask and ribbons -->
      <section class="bm-sec cc-panel-section">
        <h3 class="cc-panel-heading cc-eyebrow cc-fs-2xs" v-tooltip.left="'Colours points, masks and ribbons'">Colour</h3>
        <SearchSelect v-model="colourBy" :groups="colourGroups" aria-label="Colour"
                      v-tooltip.bottom="'Populations, track clusters or a measure'" />
      </section>

      <!-- Versions and masks — one chip = that version / mask, two or more = a side-by-side comparison.
           Shown with one version too: the mask picker lives here. -->
      <section v-if="versionNames.length > 1 || segNames.length" class="bm-sec cc-panel-section">
        <h3 class="cc-panel-heading cc-eyebrow cc-fs-2xs" v-tooltip.left="'Click to include · drag to order'">Versions and masks</h3>
        <MovieCompareControls :available="versionNames"
                              :available-segmentations="segNames"
                              v-model:versions="compareVersions"
                              v-model:segmentations="compareSegmentations"
                              v-model:contour="labelContour"
                              v-model:layout="compareLayout"
                              v-model:contrast="compareContrast" />
        <div v-if="compareSegmentations.length" class="bm-inset">
          <CcToggle v-model="cellIds" class="cc-fs-2xs" label="Cell ids" aria-label="Colour the mask by cell id"
                    v-tooltip.bottom="'A colour per cell — off: coloured as the points'" />
        </div>
      </section>

      <!-- Movie — the same controls as the viewer recorder and the animation page -->
      <section class="bm-sec cc-panel-section">
        <h3 class="cc-panel-heading cc-eyebrow cc-fs-2xs">Movie</h3>
        <MovieOutputControls :suffix-options="movieSuffixes" v-model:fps="fps" v-model:sizeX="sizeX" v-model:sizeY="sizeY"
                             v-model:suffix="suffix" :canvas-x="canvasSizeX" :canvas-y="canvasSizeY"
                             v-model:timestamp="movieTimestamp" v-model:scale-bar="movieScaleBar"
                             :size-z="zDepth" v-model:show3D="show3D" v-model:zSlice="zSlice" v-model:zRange="zRange"
                             v-model:renderQuality="renderQuality" :blank-size="show3D && compareShapeNow.cells <= 1 ? 'canvas' : 'full'" />
        <!-- Only when there is a timelapse to trim. The bound is the LONGEST in the selection — the
             backend clamps each image to its own length, so a shorter one records to its end. -->
        <MovieTimeRange v-if="tFrames > 1" v-model:tStart="tStart" v-model:tEnd="tEnd" :frames="tFrames" />
        <TitleCardControls v-model="titleCardModel" />
      </section>

      <!-- Output — what is batch-specific: how each file gets named -->
      <section class="bm-sec cc-panel-section">
        <h3 class="cc-panel-heading cc-eyebrow cc-fs-2xs">Output</h3>
        <div class="bm-attrs">
          <span class="bm-lbl cc-muted" v-tooltip.left="'Attributes joined to build each movie filename'">filename attrs <span class="bm-sub cc-muted">click to include · drag to reorder</span></span>
          <ChipSelect v-if="attrOptions.length" v-model="fileAttrs" :options="attrOptions" multiple reorderable
                      aria-label="Filename attributes" />
          <span v-else class="bm-hint cc-muted">no attributes — files named by {{ nameByImage ? 'image name' : 'uid' }}</span>
        </div>
        <!-- What ENDS the filename. The two recorders had chosen differently — a single viewer
             recording is named after the image, a batch after the uid — so a restored viewer config
             wrote a uid-named twin beside the original. Restoring one turns this on. -->
        <div class="bm-inset">
          <!-- the caveat, not a restatement of the label — two images CAN share a name, uids cannot -->
          <CcToggle v-model="nameByImage" label="name files after the image"
                    v-tooltip.bottom="'Images sharing a name overwrite each other'" />
        </div>
        <p class="bm-preview cc-muted">→ movies/<b>{{ filenamePreview }}</b></p>
      </section>

      <!-- Actions -->
      <div class="bm-actions cc-panel-section">
        <button class="cc-btn cc-btn-primary cc-btn-run" data-guide="batchMovies.generate" :disabled="!canRun" @click="generate"
                v-tooltip.top="compareActionTip(compareShapeNow, 'Record one movie per selected image')">
          <i class="pi pi-video" /> Generate movies ({{ selectedUids.length }})
        </button>
        <TaskSummaryLine module="batchMovies" @show="showTaskList" />
      </div>

      <!-- ── The TASKS half ── wrapped so the same `pane-<mode>` CSS hides it: TaskList's root belongs to
           that component, and reaching into it from here would be a scoped-CSS trick waiting to break. -->
      <div class="bm-tasks cc-panel-section">
        <TaskList module="batchMovies" />
      </div>
    </template>
  </div>
</template>

<style scoped>
/* sections run edge to edge, split by dividers (.cc-panel-section) — no gap, no inset of our own */
.bm { overflow-y: auto; }   /* + .cc-side-panel; scrolls itself so its surface runs the full height */
.bm-hint { margin: 2px 0; }
.bm > .bm-hint { margin: 0; padding: var(--cc-space-md); }
.bm-restored { margin: var(--cc-space-sm) var(--cc-space-md) 0; }
/* Which half is showing, declared once per half — the same mechanism TaskRunner uses. Every config
   member is a direct `.bm-sec` child plus the actions row, so one rule covers the group AND a section
   added later, which a per-element guard would miss. The busy banner is in neither half on purpose:
   the running state matters MOST while you are watching the task list. */
.bm.pane-bottom > .bm-sec,
.bm.pane-bottom > .bm-actions { display: none; }
.bm.pane-top    > .bm-tasks   { display: none; }
/* The tasks half OWNS its overflow, the way TaskRunner's `.tasks-section`/`.tasks-scroll` pair does.
   Without a scroll container here a wide task row (a long image name, the five row buttons) made the
   whole PANEL wider and put a horizontal scrollbar under the config — every section shifted left
   while a task ran. `min-height: 0` is what lets it scroll instead of growing
   the column; `min-width: 0` the same for the cross axis. */
.bm-tasks {
  display: flex; flex-direction: column;
  flex: 1 1 auto; min-width: 0;
  min-height: 0;
  overflow: auto;
  border-bottom: none; padding-bottom: 0;   /* + .cc-panel-section: the last one, so no divider */
}
/* .bm-sec / .bm-actions are .cc-panel-section (style.css): divider, never a box */
/* Centred wrapper for the schematic overlay preview — small margin below the chip row so the
   frame reads as a separate element rather than part of the toggle row. */
.bm-preview-row { display: flex; justify-content: center; margin: 6px 0 2px; }
/* One row per tracked segmentation in the Track sources list — eye, swatch, name. `.bm-track-name`
   is allowed to grow into the leftover space and truncate on the tail. */
.bm-track-row { gap: 8px; }
.bm-track-name { flex: 1; min-width: 0; overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
.bm-lbl-row { margin-top: 4px; }
.bm-mini { min-width: 0; padding: 0.2rem 1.4rem 0.2rem 0.4rem; }
.bm-sub { margin-left: 6px; }
.bm-row { display: flex; align-items: center; gap: 8px; margin: 3px 0; }
.bm-ch { flex: 1; font-size: var(--cc-fs-md); overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
.bm-row select, .bm-sec > select { min-width: 150px; max-width: 100%; }
.bm-chk { display: flex; align-items: center; gap: 6px; font-size: var(--cc-fs-md); margin: 3px 0; cursor: pointer; }
.bm-chk.inline { display: inline-flex; margin-right: 10px; }
.bm-inset { display: flex; align-items: center; gap: 6px; margin: 5px 0 1px; }
/* range inputs default to a fixed intrinsic width (~129px) and don't shrink, so a slider sharing a row
   with the size fields overflows the sidebar. Let it flex down to share the available width. */
.bm-inset input[type="range"] { flex: 1; min-width: 0; }
/* Cap tail / size slider width — both are 1..20, so both should look the same width regardless of
   whether they share the row with a select. Without this the flex:1 above lets a lone `tail` slider
   stretch to ~4× the `size` slider (which shares its row with two selects). */
.bm-inset .bm-range { flex: 0 1 9rem; min-width: 4rem; }

.bm-val { font-size: var(--cc-fs-sm); min-width: 1.6rem; }
.bm-attrs { margin-top: 6px; display: flex; flex-direction: column; gap: 4px; }
.bm-preview { margin: 6px 0 0; word-break: break-all; }
.bm-preview b { color: var(--cc-text); }
</style>
