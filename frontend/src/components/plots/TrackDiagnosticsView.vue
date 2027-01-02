<!--
  Can this tracking result be trusted, and what kind of motion is in it — the celltrackR quality-control
  battery as four plots (Wortel et al. 2021, doi:10.1016/j.immuno.2021.100003; the 32.7° plane
  expectation is Beltman et al. 2009, doi:10.1038/nri2638).

  **Why this exists at all.** The pair diagnostics were ported months ago and shipped reachable from
  nothing: exported Julia functions, no task, no route, no view. A diagnostic nobody can open is a
  diagnostic nobody has. So the battery now arrives two ways from ONE package roll-up — this panel, and
  QC findings that `tracking.track_measures` banks on every run whether or not anyone opens it.

  **It compares like every other plot on the board.** One cell per GROUP — per image, per treatment
  (the board's `compare by attribute`), per population — so "is WT's motion different from MerTK's" is
  one plot instead of two screenshots. A group's images are POOLED, which is exactly right for every
  diagnostic here (MSD at a lag is the mean over every segment of that lag, from whichever movie it came)
  and is handled where it belongs: the pair scan never pairs two tracks from different movies
  (`app/src/tracking/track_cohort.jl`).

  **A cohort SPLITS, it does not overlay** — the same rule as the track plot (`splitsByGroup`), and for the
  same two reasons: identifying a group by colour needs a swatch legend the house style rules out (Plot's
  inline legend wraps the svg in a `<figure>` that clips the bottom axis — `plots/plot.ts`), and the
  curves' own colours (blue for the measurement, amber for the fit it is read against) mean something
  already. The group's name is its facet title; the header line and the findings name it too.

  **The verdicts come from the server.** "Drifting", "confined", "artefact near the edge" are computed
  in `track_diagnostics` and shipped as `findings`, the same objects the QC doc holds. Nothing here
  re-derives a threshold from the curves — that is how a panel ends up disagreeing with the QC line
  about the same image.

  One question per mode:
  - *Displacement* — MSD against lag, log-log. The slope IS the answer: 1 random walk, 2 directed,
    below 1 confined. The fitted line uses the server's slope, so the line and the printed number
    cannot differ.
  - *Persistence* — velocity autocorrelation against lag, with 1/e marked. How long a cell remembers
    its direction; flat at zero means it doesn't.
  - *Volume edge* — step angle against distance to the lower z boundary, with 32.7° marked. Angles that
    sag ONLY near the edge are a tracking artefact there. 3D only, so the mode is absent for 2D data
    rather than an empty box — offered if ANY group has it, since a mixed cohort has one arm that can answer.
  - *Track pairs* — angle between two tracks' paths against how far apart they were. Unrelated cells
    average 90°; a lower average among the FAR pairs means the whole field moves together.
  - *Step size* — each step against the track's own median step, with the two limits the viewer's *Next* flags a
    jump by. Its dots and those of *Track pairs* open the viewer on that track and frame; red = *Next* flags it.
  - *Heading* — which way the tracks went, per MOVIE (a bearing means nothing across images, so a pooled
    group splits into its movies here): an area-true rose of net headings, the mean vector (one-way)
    and the mean axis (two-way), and the ring either must pass for p = α — the display radiatR
    (Kirwan, CRAN 0.1.3, `add_angle_rose` + `add_critical_r`) draws, with the ring and arrows zoomed
    onto their own scale (`headingOverlay`). The two-way axis is the case Alignment and Drift miss.
-->
<script setup lang="ts">
import { useDelayedLoading } from '../../composables/useDelayedLoading'
import { ref, computed, toRef, watch, onMounted, onBeforeUnmount, nextTick, useTemplateRef } from 'vue'
import ChipSelect, { type ChipOption } from '../ChipSelect.vue'
import PlotSpinner from './PlotSpinner.vue'
import { useDotSelection } from '../../composables/useDotSelection'
import { useDataRefresh } from '../../composables/useDataRefresh'
import { usePlotResize } from '../../composables/usePlotResize'
import { useViewerStore } from '../../stores/viewer'
import { useSettingsStore } from '../../stores/settings'
import { openViewerWindow } from '../../utils/viewerWindow'
import { holdsDot } from '../../utils/brushSelection'
import { attachDotGestures, stampCircles, BRUSH_DOT_CLASS } from '../../plots/dotGestures'
import { getJson } from '../../utils/api'
import { debouncedLatest } from '../../utils/debouncedLatest'
import { useTrackValueNames } from '../../composables/useTrackValueNames'
import { rowsToCsv, downloadBlob, downloadDataUrl, elementToImageURL, imageUrlWithCaption, svgTextWithCaption, svgOf } from '../../plots/export'
import { stalePopsCaption } from '../../utils/statUnitState'
import { fitCellTitles } from '../../plots/plot'
import type { PopTypeOption } from '../../plots/popTypes'
import { usePopFamily } from '../../composables/usePopFamily'
import PopFamilySelect from './PopFamilySelect.vue'
import { facetGrid, facetSlot, facetBox } from '../../plots/facetGrid'
import {
  availableModes, resolveMode, modeHint, referenceLine, axisLabels,
  cohortSummary, cohortFindings, pairCapNote, diagnosticsCsvRows, resolveTrackValueName,
  diagGroups, diagCurveRows, diagCloudRows, diagFitRows, furthFitRows, lengthRows, orderRows, DIAG_LABEL,
  headingCells, headingSummary, headingLine, roseWedges, headingOverlay,
  trackDots, trackJumps, stepLimits, stepNote, type TrackDot,
  type DiagnosticsResponse, type DiagMode,
} from '../../plots/trackDiagnostics'
import {
  cohortParams, cohortKey, splitsByGroup, groupLabel, type CompareMode,
} from '../../plots/trackGroups'
import type { SeriesTarget } from '../../plots/types'
import { applyPlotTheme, plotTheme } from '../../plots/overlays'
import { AXIS_TITLE_STYLE, yTitleRoomPx } from '../../plots/axisLabelFit'
import { usePlotDark } from '../../composables/usePlotDark'
import { TRACK_TONE } from '../../plots/fixedColours'

const props = defineProps<{
  projectUid: string; imageUids: string[]; setUid: string | null
  // the board's comparison context — absent on a module page, which is then exactly the old behaviour
  series?: SeriesTarget[]
  compareMode?: CompareMode
  groupAttr?: string[]
  groupOrder?: string[]
  poolGroups?: boolean
  popTypes?: PopTypeOption[]
  state: { valueName?: string; mode?: string; popType?: string }
}>()

// the FIRST selected image answers "which segmentations" — the picker is about the vocabulary
const imageUid = computed(() => props.imageUids[0] ?? '')
// a TRACKED segmentation, never 'default' or the active one — see resolveTrackValueName
// Which segmentations this image has — the same list the track-gating axes read, through the shared
// loader (latest-wins on an image switch). `activeName` is the segmentation the rest of the app is
// pointed at. This view awaits `reloadValueNames()` before its own load, so the composable's watch is off.
const { valueNames, trackedNames, activeName, reload: reloadValueNames } = useTrackValueNames(
  toRef(props, 'projectUid'), imageUid, computed(() => valueName.value), { auto: false })
// `wanted` is the RESOLVED name (empty until the lists load): a saved name the image has untracked
// would make the server echo it instead of naming the image's active tracked segmentation
const valueName = computed({
  get: () => resolveTrackValueName(props.state.valueName, trackedNames.value, valueNames.value,
                                   activeName.value),
  set: v => (props.state.valueName = v),
})
// the population FAMILY, one per plot (docs/PLOTS.md) — resolved through the same helper the rail uses
const { options: familyOptions, popType } =
  usePopFamily(() => props.popTypes, () => props.state.popType, v => (props.state.popType = v))

const data = ref<DiagnosticsResponse | null>(null)
const loading = ref(false)
// board idle (utils/plotReady): a board export / headless render waits on this load, not a guess
useDelayedLoading(loading)
const error = ref('')

const mode = computed<DiagMode | null>(() => resolveMode(data.value, props.state.mode))
const modeOptions = computed<ChipOption[]>(() =>
  availableModes(data.value).map(m => ({ value: m, label: DIAG_LABEL[m] })))
const summary = computed(() => (mode.value === 'heading' ? headingSummary(data.value) : cohortSummary(data.value)))
const capNote = computed(() => (mode.value === 'pairs' ? pairCapNote(data.value)
                                : mode.value === 'steps' ? stepNote(data.value) : ''))
const findings = computed(() => cohortFindings(data.value))
const groups = computed(() => diagGroups(data.value))
const dropped = computed(() => data.value?.dropped ?? 0)

/** The cohort query: the board's compare/population context, translated once (plots/trackGroups.ts). */
const cohort = computed(() => ({
  imageUids: props.imageUids, compareMode: props.compareMode, groupAttr: props.groupAttr, groupOrder: props.groupOrder,
  poolGroups: props.poolGroups, series: props.series, popType: popType.value,
}))

// LAST REQUEST WINS (`debouncedLatest`, as in TrackPathsView): a newer cohort aborts the older request
// (`signal`), and an older reply never lands over the newer one (`isCurrent()`).
const runLoad = debouncedLatest<void>(async (_a, isCurrent, signal) => {
  if (!props.projectUid || !imageUid.value) { data.value = null; return }
  error.value = ''
  try {
    const p = cohortParams(cohort.value)
    p.set('projectUid', props.projectUid)
    if (valueName.value) p.set('valueName', valueName.value)
    const d = await getJson<DiagnosticsResponse>(`/api/tracking/diagnostics?${p}`, { signal })
    if (!isCurrent()) return
    data.value = d
  } catch (e) {
    if (!isCurrent()) return
    error.value = e instanceof Error ? e.message : String(e)
    data.value = null
  }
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
// tracking, correction and re-measuring all change what this judges — the ONE refresh chokepoint
useDataRefresh(() => props.imageUids, () => { void reloadValueNames(); load() })
watch([() => props.projectUid, imageUid], async () => { await reloadValueNames(); await load() })
// one watcher over the whole cohort query — see TrackPathsView for why it is the params and not a
// per-prop list
watch([() => cohortKey(cohort.value), valueName], load)

// BIDIR PR #4b Decision 19 residual — TrackDiag renders per-group aggregated curves (`z: 'g'`);
// individual tracks have no distinct glyph to ring. Chip announces "Claude marked N tracks"
// scoped to this panel's image + valueName. Same shape as the SummaryPanel chip.
const viewerStore = useViewerStore()
const claudeChip = computed<{ count: number } | null>(() => {
  const hl = viewerStore.trackHighlight
  if (!hl || hl.origin !== 'claude' || !hl.trackIds.length) return null
  if (hl.imageUid !== imageUid.value || hl.valueName !== valueName.value) return null
  return { count: hl.trackIds.length }
})

// ── the dots of Track pairs and Step size: a click opens the viewer there, a lasso lights the tracks up ──
const settings = useSettingsStore()
const dots = computed(() => trackDots(data.value, mode.value))
const selection = useDotSelection(() => `track-diagnostics:${imageUid.value}`, o => trackJumps(data.value, o))
const dotOf = (c: SVGCircleElement): TrackDot | undefined => dots.value[Number(c.dataset.i)]

function onDotClick(c: SVGCircleElement, additive: boolean) {
  const dot = dotOf(c)
  if (!dot) return
  selection.clickIds('track', dot.src, additive)
  if (additive) return
  const { imageUid: uid, valueName: vn, ids } = dot.src
  settings.setLabelVisibility(uid, { [vn]: true })   // Edit works on what is shown
  openViewerWindow({ projectUid: props.projectUid, imageUid: uid, edit: 'tracks', track: ids[0], frame: dot.t })
}
/** Ring what is selected and fade the rest, on the circles already drawn: 10,000 dots are not redrawn for a click. */
function markSelected() {
  const sel = selection.current('track'), any = Object.keys(sel).length > 0
  host.value?.querySelectorAll<SVGCircleElement>(`.${BRUSH_DOT_CLASS} circle`).forEach(c => {
    const dot = dotOf(c)
    const on = any && !!dot && dot.src.ids.every(id => holdsDot(sel, { ...dot.src, id }))
    c.classList.toggle('tdv-dot-on', on)
    c.classList.toggle('tdv-dot-off', any && !on)
  })
}
watch(() => selection.current('track'), markSelected)

// ── drawing ───────────────────────────────────────────────────────────────────
const host = useTemplateRef<HTMLElement>('host')
const forceLight = ref(false)
const plotDark = usePlotDark()
watch(plotDark, () => render())
let Plot: typeof import('@observablehq/plot') | null = null
let node: SVGElement | null = null

// curves and clouds share one domain across facets — two conditions on two scales are not a comparison
const split = computed(() => splitsByGroup(groups.value.length))
const slots = computed(() => {
  const grid = facetGrid(groups.value.length)
  const m = new Map<string, { fx: number; fy: number }>()
  groups.value.forEach((g, i) => m.set(g.key, facetSlot(i, grid.cols)))
  return m
})

async function render() {
  if (!host.value) return
  if (!Plot) Plot = await import('@observablehq/plot')
  if (!host.value) return                        // closed while the library loaded
  // emptied and refilled in ONE step at the end (`replaceChildren`) — see TrackPathsView for the
  // interleaved-render ghost this prevents
  const m = mode.value
  const d = data.value
  if (!m || !d || !groups.value.length) { host.value.replaceChildren(); node = null; return }
  if (m === 'heading') { renderHeading(d); return }

  const dark = !forceLight.value && plotDark.value
  const { ink: fg, ground: bg } = plotTheme(dark)
  const facet = split.value
  const grid = facetGrid(facet ? groups.value.length : 1)
  // the facet grid is sized from the margins, so the rotated y title's room is part of ML, not added
  // by `fitAxisTitles` afterwards (docs/PLOTS.md → *Axis titles*)
  const ML = 54 + yTitleRoomPx(11), MB = 36, MT = 12, MR = 12
  const box = facetBox({ cols: grid.cols, rows: grid.rows,
                         w: Math.max(220, host.value.clientWidth || 360),
                         h: Math.max(160, host.value.clientHeight || 240),
                         mx: ML + MR, my: MB + MT, square: false })
  const [xLabel, yLabel] = axisLabels(m)
  const refLine = referenceLine(m, d)

  const fxOf = (r: { g: string }) => slots.value.get(r.g)?.fx ?? 0
  const fyOf = (r: { g: string }) => slots.value.get(r.g)?.fy ?? 0
  const fch = facet ? { fx: fxOf, fy: fyOf } : {}
  // ONE colour vocabulary, whatever the group count: blue is the measurement, amber the expectation it
  // is read against. Groups are told apart by their facet title, not by a colour and a legend.
  const stroke = TRACK_TONE.measured
  const fill = TRACK_TONE.measured

  const marks: unknown[] = []
  let xOpts: Record<string, unknown> = { label: xLabel, grid: true, ...AXIS_TITLE_STYLE }
  let yOpts: Record<string, unknown> = { label: yLabel, grid: true, ...AXIS_TITLE_STYLE }

  if (m === 'msd' || m === 'acor') {
    const pts = diagCurveRows(d, m)
    if (m === 'msd') {
      // log-log, because the SLOPE is the readout — on linear axes a power law is just "a curve"
      xOpts = { ...xOpts, type: 'log' }
      yOpts = { ...yOpts, type: 'log' }
      const fit = diagFitRows(d)
      if (fit.length) marks.push(Plot.line(fit, { x: 'lag', y: 'value', z: 'g',
                                                 stroke: TRACK_TONE.expected, strokeDasharray: '4,3', ...fch }))
      // the Fürth curve (server-fitted M, P, σ): its bend is the persistence time, its floor the noise
      const furth = furthFitRows(d)
      if (furth.length) marks.push(Plot.line(furth, { x: 'lag', y: 'value', z: 'g',
                                                     stroke: TRACK_TONE.expected, strokeWidth: 1, ...fch }))
    } else {
      // the sign matters here (a negative lag-1 is the jitter signature), so zero stays on screen
      yOpts = { ...yOpts, domain: [Math.min(-0.2, ...pts.map(p => p.value)), 1] }
    }
    if (pts.some(p => p.sem !== null))
      marks.push(Plot.ruleX(pts.filter(p => p.sem !== null),
        { x: 'lag', y1: p => p.value - (p.sem ?? 0), y2: p => p.value + (p.sem ?? 0),
          stroke: fg, strokeOpacity: 0.35, ...fch }))
    marks.push(Plot.line(pts, { x: 'lag', y: 'value', z: 'g', stroke, strokeWidth: 1.5, ...fch }))
    marks.push(Plot.dot(pts, { x: 'lag', y: 'value', fill, r: 2.5, tip: true, ...fch,
                               channels: { group: 'label' } }))
  } else if (m === 'length') {
    const pts = lengthRows(d)
    marks.push(Plot.dot(pts, { x: 'duration', y: 'speed', fill, r: 1.6, fillOpacity: 0.45, tip: true, ...fch,
                               channels: { group: 'label' } }))
    // the trend is the readout: flat = no length bias
    if (pts.length > 5)
      // a moving mean needs the points in x order — the window walks the data as given
      marks.push(Plot.line([...pts].sort((a, b) => a.duration - b.duration),
        Plot.windowY({ k: Math.max(5, Math.round(pts.length / 10)) },
          { x: 'duration', y: 'speed', z: 'g', stroke: TRACK_TONE.expected, strokeWidth: 1.5, ...fch })))
  } else if (m === 'order') {
    const pts = orderRows(d)
    // amber = the expectation: the φ random directions reach with this frame's steps. Few steps read
    // high by chance, so alignment is the gap ABOVE this line, not the height above 0.
    const chance = pts.filter(p => p.chance !== null)
    if (chance.length) marks.push(Plot.line(chance, { x: 't', y: 'chance', z: 'g', stroke: TRACK_TONE.expected,
                                                      strokeDasharray: '4,3', strokeWidth: 1, ...fch }))
    marks.push(Plot.line(pts, { x: 't', y: 'phi', z: 'g', stroke, strokeWidth: 1.5, ...fch }))
    marks.push(Plot.dot(pts, { x: 't', y: 'phi', fill, r: 2, tip: true, ...fch, channels: { group: 'label', steps: 'n', chance: 'chance' } }))
    yOpts = { ...yOpts, domain: [0, 1] }
  } else if (m === 'steps') {
    // sqrt: most steps are small, and the jumps still fit; a step of 0 stays on the axis
    xOpts = { ...xOpts, type: 'sqrt', zero: true }
    yOpts = { ...yOpts, type: 'sqrt', zero: true }
    marks.push(...dotMarks(fch))
    const limits = stepLimits(d), xs = limits.filter(l => l.x !== undefined), ys = limits.filter(l => l.y !== undefined)
    const line = { stroke: TRACK_TONE.alert, strokeDasharray: '3,3', ...fch }
    const text = { text: 'label', fill: TRACK_TONE.alert, fontSize: 10, ...fch }
    marks.push(Plot.ruleX(xs, { x: 'x', ...line }), Plot.ruleY(ys, { y: 'y', ...line }),
               Plot.text(xs, { x: 'x', frameAnchor: 'bottom', textAnchor: 'start', dx: 4, dy: -4, ...text }),
               Plot.text(ys, { y: 'y', frameAnchor: 'right', dx: -4, dy: -6, ...text }))
  } else {
    const cloud = diagCloudRows(d, m)
    const line = { x: 'distance', y: 'angle', z: 'g', stroke: TRACK_TONE.expected, strokeWidth: 1.5, ...fch }
    if (m === 'pairs') marks.push(...dotMarks(fch), Plot.line(cloud, { ...line, pointerEvents: 'none' }))
    else {
      marks.push(Plot.dot(cloud, { x: 'distance', y: 'angle', fill, r: 1.3, fillOpacity: 0.35, ...fch }))
      // the trend is what the vignette reads off this plot, not the individual points
      if (cloud.length > 5)
        marks.push(Plot.line([...cloud].sort((a, b) => a.distance - b.distance),
          Plot.windowY({ k: Math.max(5, Math.round(cloud.length / 20)) }, line)))
    }
    // two paths can run opposite ways; a step's angle to a plane stops at 90°
    yOpts = { ...yOpts, domain: [0, m === 'pairs' ? 180 : 90] }
  }

  if (refLine) {
    marks.push(Plot.ruleY([refLine.value], { stroke: TRACK_TONE.alert, strokeDasharray: '3,3' }))
    // the line needs to say WHAT it is, or it is a red line with no meaning
    marks.push(Plot.text([refLine], { y: 'value', text: 'label', frameAnchor: 'right',
                                      dx: -4, dy: -6, fill: TRACK_TONE.alert, fontSize: 10 }))
  }
  if (facet) {
    // a facet HEADER is per column and cannot name a cell of a grid — so the title is a mark
    marks.push(Plot.text(fitCellTitles(groups.value.map(g => ({ ...slots.value.get(g.key)!, t: groupLabel(g) })),
                                       box.width - ML - MR, grid.cols, 10),
                         { fx: 'fx', fy: 'fy', text: 't', title: 'full', frameAnchor: 'top-left',
                           dx: 4, dy: 4, fill: fg, fontSize: 10 }))
  }

  node = Plot.plot({
    width: box.width, height: box.height,
    marginLeft: ML, marginBottom: MB, marginTop: MT, marginRight: MR,
    style: { background: bg, color: fg, fontSize: '11px' },
    x: xOpts, y: yOpts,
    ...(facet ? { fx: { axis: null }, fy: { axis: null } } : {}),
    marks: marks as never[],
  }) as SVGElement
  // Plot fills a tip rect from `--plot-background`, which its own stylesheet sets to white — see
  // `applyPlotTheme`. Without this the hover is theme-ink text on a white box.
  applyPlotTheme(node, dark)
  host.value.replaceChildren(node)
  if (dots.value.length) {
    attachDotGestures(node as SVGSVGElement, {
      click: onDotClick,
      drag: cs => selection.drag('track', cs.flatMap(c => dotOf(c)?.src ?? [])),
    })
    if (!forceLight.value) markSelected()          // an export shows every dot
  }
}

/** The dots that can be picked: the flagged ones red, larger and on top. */
function dotMarks(fch: object): unknown[] {
  const first = dots.value.findIndex(p => p.flagged)
  const at = first < 0 ? dots.value.length : first
  const mark = (rows: TrackDot[], from: number, look: object) => rows.length ? [Plot!.dot(rows, {
    x: 'x', y: 'y', title: 'title', ...look, ...fch, className: BRUSH_DOT_CLASS,
    render: stampCircles((c, i) => { c.dataset.i = String(from + i) }) as never })] : []
  return [...mark(dots.value.slice(0, at), 0, { r: 1.8, fill: TRACK_TONE.measured, fillOpacity: 0.4 }),
          ...mark(dots.value.slice(at), at, { r: 3, fill: TRACK_TONE.alert, fillOpacity: 0.85 })]
}

/**
 * Heading mode: one SQUARE cell per movie (never per group, never overlaid — two movies' compass
 * frames are unrelated), whatever `Facet by` says. Rose = the measurement (blue), arrow and axis = the
 * fitted mean (amber), dashed ring = the p = α boundary (red), as the other modes colour them.
 */
function renderHeading(d: DiagnosticsResponse) {
  if (!host.value || !Plot) return
  const dark = !forceLight.value && plotDark.value
  const { ink: fg, ground: bg } = plotTheme(dark)
  const cells = headingCells(d)
  if (!cells.length) { host.value.replaceChildren(); node = null; return }
  const grid = facetGrid(cells.length)
  const M = 14
  const box = facetBox({ cols: grid.cols, rows: grid.rows,
                         w: Math.max(160, host.value.clientWidth || 360),
                         h: Math.max(160, host.value.clientHeight || 240), mx: 2 * M, my: 2 * M })
  const at = new Map(cells.map((c, i) => [c.key, facetSlot(i, grid.cols)]))
  const tag = <T extends object>(c: { key: string }, rows: T[]) =>
    rows.map(r => ({ ...r, c: c.key, fx: at.get(c.key)!.fx, fy: at.get(c.key)!.fy }))
  const ch = { fx: 'fx', fy: 'fy' }
  const unit = Array.from({ length: 73 }, (_, i) => ({ x: Math.cos((i / 72) * 2 * Math.PI),
                                                        y: Math.sin((i / 72) * 2 * Math.PI) }))
  const wedges = cells.flatMap(c => tag(c, roseWedges(c.movie.theta)).map(r => ({ ...r, z: `${c.key}:${r.k}` })))
  const disks = cells.flatMap(c => tag(c, unit))
  const over = cells.map(c => ({ c, o: headingOverlay(c.movie) }))
  const rings = over.flatMap(({ c, o }) => tag(c, o.ring))
  const arrows = over.flatMap(({ c, o }) => (o.arrow ? tag(c, [o.arrow]) : []))
  const axes = over.flatMap(({ c, o }) => (o.axis ? tag(c, [o.axis]) : []))
  const titles = fitCellTitles(cells.map(c => ({ ...at.get(c.key)!, t: c.title, line: headingLine(c.movie) })),
                               box.width - 2 * M, grid.cols, 10)
  const marks = [
    Plot.line(disks, { x: 'x', y: 'y', z: 'c', stroke: fg, strokeOpacity: 0.25, ...ch }),
    Plot.line(wedges, { x: 'x', y: 'y', z: 'z', curve: 'linear-closed', fill: TRACK_TONE.measured,
                        fillOpacity: 0.55, stroke: bg, strokeWidth: 0.5, ...ch }),
    Plot.line(rings, { x: 'x', y: 'y', z: 'c', stroke: TRACK_TONE.alert, strokeDasharray: '3,3', ...ch }),
    Plot.link(axes, { x1: 'x1', y1: 'y1', x2: 'x2', y2: 'y2', stroke: TRACK_TONE.expected,
                      strokeWidth: 2, strokeDasharray: '5,2', ...ch }),
    Plot.arrow(arrows, { x1: 'x1', y1: 'y1', x2: 'x2', y2: 'y2', stroke: TRACK_TONE.expected,
                         strokeWidth: 2, headLength: 6, ...ch }),
    Plot.text(titles, { fx: 'fx', fy: 'fy', text: 't', title: 'line', frameAnchor: 'top-left',
                        dx: 2, dy: 2, fill: fg, fontSize: 10 }),
  ]
  node = Plot.plot({
    width: box.width, height: box.height, margin: M,
    style: { background: bg, color: fg, fontSize: '11px' },
    // a square domain in a square cell: a stretched rose is a wrong rose
    x: { domain: [-1.08, 1.08], axis: null }, y: { domain: [-1.08, 1.08], axis: null },
    fx: { axis: null }, fy: { axis: null },
    marks: marks as never[],
  }) as SVGElement
  applyPlotTheme(node, dark)
  host.value.replaceChildren(node)
}

// the observer's callback appends into the element it observes — see usePlotResize for why
// that loops, and what stops it. `slowPaint`: the plane / pairs / length clouds are one SVG dot per
// point (the pair scan alone covers up to 800 tracks a group), built in one synchronous draw — a mode /
// split / theme / resize redraw with no request behind it, so without the wheel it reads as nothing.
const plotBox = usePlotResize(host, render, { slowPaint: true })
const redrawing = plotBox.redrawing
onBeforeUnmount(() => { node?.remove(); node = null })
watch([mode, data, split], () => nextTick(() => plotBox.redraw()))

// ── export (the generic panel contract — plots/export.ts) ──
const exportFormats = ['png', 'svg', 'csv']
const stem = computed(() => `track_${mode.value ?? 'diagnostics'}_${valueName.value || 'default'}`
  .replace(/[^\w.-]+/g, '_'))
function exportAs(kind: string) {
  if (kind === 'csv') {
    const rows = diagnosticsCsvRows(mode.value ?? 'msd', data.value)
    if (rows.length) downloadBlob(`${stem.value}.csv`, new Blob([rowsToCsv(rows)], { type: 'text/csv' }))
  } else if (kind === 'png' || kind === 'svg') {
    return lightImage(kind).then(url => url && downloadDataUrl(`${stem.value}.${kind}`, url))
  }
}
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
  const svg = svgOf(host.value)?.outerHTML ?? null
  forceLight.value = false; await render()
  return svg && svgTextWithCaption(svg, stalePopsCaption(data.value?.stalePops))
}
defineExpose({ exportFormats, exportAs, exportImage, exportSvg, stalePops: () => data.value?.stalePops })
</script>

<template>
  <div class="tdv">
    <div class="tdv-ctrl cc-panel-controls" :class="{ 'tdv-ctrl--above': dots.length }">
      <!-- wraps: on a narrow panel the picker drops below the six modes instead of overflowing -->
      <div class="cc-row">
        <ChipSelect v-if="modeOptions.length" :options="modeOptions" :model-value="mode ?? ''"
                    variant="segmented" aria-label="Diagnostic" class="tdv-modes"
                    v-tooltip.top="mode ? modeHint(mode) : 'Which diagnostic to show'"
                    @update:model-value="v => (state.mode = v as string)" />
        <!-- one unit, so a wrap moves the picker and its refresh together -->
        <span class="cc-row-group tdv-pick">
          <PopFamilySelect :options="familyOptions" v-model="popType" />
          <button class="cc-btn cc-btn-bare cc-btn-icon" v-tooltip.left="'Re-run the checks'"
                  :disabled="loading" @click="load">
            <i class="pi pi-refresh" :class="{ 'pi-spin': loading }" />
          </button>
        </span>
      </div>
    </div>

    <p v-if="error" class="cc-muted-warn">{{ error }}</p>
    <p v-else-if="data && !data.tracked" class="cc-muted">Not tracked — run Track cells first.</p>

    <!-- what the run already concluded, in its own words. Not re-derived here. -->
    <div v-if="findings.length" class="cc-row tdv-findings">
      <span v-for="(f, i) in findings" :key="`${f.group}:${f.code}:${i}`"
            class="cc-muted-warn cc-fs-xs tdv-finding" v-tooltip.bottom="f.long">
        <i class="pi pi-exclamation-triangle" /> {{ f.group ? `${f.group}: ${f.short}` : f.short }}
      </span>
    </div>

    <div ref="host" class="tdv-host" :class="{ 'tdv-host--stale': redrawing }" />
    <span v-if="dots.length" class="cc-gesture-line tdv-gestures">click opens the viewer there · drag lassoes · <kbd>Shift</kbd>-click adds</span>
    <!-- below the plot, in flow: in the overlaid controls it covered the top of the y-axis -->
    <span v-if="summary" class="cc-muted cc-fs-xs tdv-summary">{{ summary }}</span>
    <PlotSpinner v-if="loading" label="Running the checks" />
    <PlotSpinner v-else-if="redrawing" label="Redrawing…" />
    <span v-if="capNote || dropped" class="tdv-note cc-muted cc-fs-2xs">
      {{ [capNote, dropped ? `${dropped} more group${dropped === 1 ? '' : 's'} not shown` : ''].filter(Boolean).join(' · ') }}
    </span>
    <!-- BIDIR PR #4b Decision 19 residual — aggregate-plot chip. Curves are per-group, not
         per-track; the chip is the visual grounding for a Claude highlight scoped to this
         image + valueName. Same shape as SummaryPanel's chip. -->
    <span v-if="claudeChip" class="cc-claude-chip tdv-claude-chip"
          v-tooltip.top="`Claude highlighted ${claudeChip.count} track${claudeChip.count === 1 ? '' : 's'}`">
      <span class="cc-claude-badge">C</span>{{ claudeChip.count }}
    </span>
  </div>
</template>

<style scoped>
/* position: relative so the overlaid .tdv-ctrl (.cc-panel-controls) anchors to the plot box */
.tdv { position: relative; display: flex; flex-direction: column; height: 100%; min-height: 0; }
.tdv-ctrl { display: flex; flex-direction: column; gap: 0.3rem; padding: 4px 6px; }
/* over the plot they cover its top, where the jumps are, just as the pointer gets there: above it while dots can be picked */
.tdv-ctrl--above { position: static; opacity: 1; pointer-events: auto; box-shadow: none; }
:global(.controls-hidden .tdv-ctrl--above), :global(.capturing .tdv-ctrl--above) { display: none; }
.tdv-pick { margin-left: auto; }
.tdv-modes { max-width: 100%; overflow-x: auto; }
.tdv-summary, .tdv-gestures { padding: 2px 6px; }
/* picked dots, by the outline the other charts give theirs */
.tdv-host :deep(.tdv-dot-on) { stroke: currentColor; stroke-width: 1.5; fill-opacity: 1; }
.tdv-host :deep(.tdv-dot-off) { fill-opacity: 0.08; }
/* .tdv-findings → .cc-row for the flex row; only the wrap and inset are its own */
.tdv-findings { flex-wrap: wrap; padding: 0 6px; }
.tdv-finding { white-space: nowrap; }
/* overflow:hidden so a plot sized to its own floor cannot GROW this box and
   re-trigger the resize observer — see usePlotResize */
.tdv-host { flex: 1; min-height: 0; overflow: hidden; }
/* the chart on screen is about to be replaced — say so (docs/UI.md → *Plot loading state*) */
.tdv-host--stale > :deep(*) { opacity: 0.45; }
.tdv-note { position: absolute; right: 6px; bottom: 4px; }
/* BIDIR PR #4b Decision 19 residual — matches `.sp-claude-chip` in SummaryPanel. Top-right so it
   doesn't collide with the diagnostic-mode ChipSelect (top-left) or the cap note (bottom-right). */
.tdv-claude-chip { position: absolute; top: 6px; right: 6px; z-index: 5; }
</style>
