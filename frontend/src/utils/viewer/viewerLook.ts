// What the browser viewer is DRAWING, read into the one movie-config shape (`BatchMovieCfg`).
//
// Three surfaces want "the look on screen": QuickMovie's Record (match-viewer mode), the Batch
// page's Fill from view, and the Animation page's render. They used to read it from the published
// `viewState` alone (`seedConfigFromViewState`), which only carries CHANNEL layers — the browser viewer
// draws populations, tracks and masks from per-set / per-image settings, not from layers, so every
// one of those surfaces recorded channels and nothing else. The overlay half lives in settings; this
// is the one place that reads it.
//
// Split in two so the mapping is testable without stores: `viewerLook` is pure, `readViewerLook`
// gathers its inputs from the settings store (the caller passes it in) + the published viewer state.

import { seedConfigFromViewState, clampContour, type BatchMovieCfg, type ViewStateLike } from '../batchMovie'
import { viewPlaneZ, type ViewerViewState } from './viewState'
import { useViewerStore } from '../../stores/viewer'
import { CELL_POP_TYPES } from '../overlayAutoShow'
import { readDrawSpec, type DrawSpecSettings, type LookImage } from './drawSpec'
import { colourForRender, channelsForRender } from '../viewerColormap'
import type { PopEyes } from './popEyes'
import { maskColourKeys, type MaskColour } from '../maskPopTable'
import { SKELETON_BY_TYPE } from '../viewerOverlays'

export { readGatingCurrent, type LookImage } from './drawSpec'

export interface ViewerLookInput {
  viewState: (ViewStateLike & Partial<Pick<ViewerViewState, 'dims' | 'camera' | 'canvas' | 'lens'>>) | null
  channelNames: string[]
  /** the image's z depth — tells a 3D Depth crop from the whole stack (0 = unknown) */
  nZ?: number
  /** the image version on screen ('' = unknown → the recorder's own default) */
  version: string
  /** the segmentation whose mask is drawn ('' = none) */
  maskValueName: string
  /** that mask's derived files (halo / nuc) the viewer hides — every other one is drawn with it */
  labelFilesHidden?: string[]
  /** the pop manager's current (segmentation, popType) — what the viewer draws pops from */
  gating: { valueName: string; popType: string }
  /** per pop type (`SPEC_POP_TYPES`), whether the viewer draws it — a missing type is off */
  popVisible: Record<string, boolean>
  /** per-segmentation "directions" eye */
  trackVisible: Record<string, boolean>
  trackSourceColours: Record<string, string>
  showGatedTracks: boolean
  /** the segmentations whose untracked cells' dots are dimmed ("Tracked only", `UNTRACKED_DIM`) */
  dimUntracked: string[]
  /** of those, the segmentations whose untracked dots are not drawn at all (Untracked: hide) */
  hideUntracked: string[]
  /** per segmentation, the pops whose ribbon eye is off (`settings.getTrackPopHidden`) */
  hiddenTrackPops: Record<string, string[]>
  /** per segmentation, the viewer's point / ribbon eyes `{ "<popType>::<path>": on }`
   *  (`settings.getPopEyes`) — what it draws, whatever the pop manager's `show` */
  popEyes: Record<string, PopEyes>
  ribbonEyes: Record<string, PopEyes>
  pointSize: number
  pointBorder: number
  labelOpacity: number
  pointZTol: number
  trackZTol: number
  tailWidth: number
  tailLength: number
  labelContour: number
  /** where the mask's colours come from (`settings.viewerMaskColour`, `utils/maskPopTable.ts`) */
  maskColour: MaskColour
  trackColourMode: string
  colourBy: string
  colourOverrides: Record<string, string>
  /** per skeleton segmentation, its eye (`settings.getBranchVisibility`) — the shown ones draw as lines */
  branchVisible: Record<string, boolean>
  /** per neighbour graph (run suffix), its switch (`settings.getGraphVisibility`) — the shown ones draw as
   *  lines in `graphColour`, `graphWidth` wide (`settings.viewerGraphColour` / `viewerGraphWidth`) */
  graphVisible: Record<string, boolean>
  graphColour: string
  graphWidth: number
  /** only the edges between cells of the pops drawn (`settings.getGraphPopsOnly`) */
  graphPopsOnly: boolean
  /** per region-edge run, its switch (`settings.getEdgeVisibility`) — the shown ones draw their
   *  boundary in `edgeColour`, `edgeWidth` wide (`settings.viewerEdgeColour` / `viewerEdgeWidth`) */
  edgeVisible: Record<string, boolean>
  edgeColour: string
  edgeWidth: number
  /** the scale bar / timestamp, on or off (`settings.viewerScaleBar` / `viewerTimestamp`) */
  scaleBar: boolean
  timestamp: boolean
  /** their text px (`settings.viewerScaleBarPx` / `viewerTimestampPx`), on the viewer's canvas */
  scaleBarPx: number
  timestampPx: number
  /** 3D ray steps (`settings.viewerSteps`) — a recording's unless its Render quality overrides */
  steps: number
}

export function viewerLook(i: ViewerLookInput): BatchMovieCfg {
  const popType = i.gating.popType || 'flow'
  const tracked = Object.keys(i.trackVisible).filter(vn => i.trackVisible[vn])
  // Every cell pop type that is on, on every segmentation — the viewer's population layers.
  const popTypes = CELL_POP_TYPES.filter(pt => !!i.popVisible[pt])
  const popsOn = popTypes.length > 0
  const popSeg = (popsOn ? i.gating.valueName : '') || tracked[0] || i.gating.valueName || i.maskValueName
  const hidden = Object.fromEntries(Object.entries(i.hiddenTrackPops).filter(([, v]) => v.length))
  const eyes = (bag: Record<string, PopEyes>) =>
    Object.fromEntries(Object.entries(bag).filter(([, e]) => Object.keys(e).length).map(([vn, e]) => [vn, { ...e }]))
  const popEyes = eyes(i.popEyes), ribbonEyes = eyes(i.ribbonEyes)
  const is3D = i.viewState?.dims?.ndisplay === 3
  const c = i.viewState?.camera
  const canvas = i.viewState?.canvas
  const cam = c && Array.isArray(c.angles) && typeof c.zoom === 'number'
    ? { angles: [c.angles[0] ?? 0, c.angles[1] ?? 0, c.angles[2] ?? 0] as [number, number, number], zoom: c.zoom,
        ...(canvas?.width && canvas?.height ? { width: canvas.width, height: canvas.height } : {}),
        ...(c.perspective ? { perspective: 1 } : {}) }
    : null
  const z = viewPlaneZ(i.viewState)
  const zRange = lookZRange(i.viewState?.dims?.zRange, is3D, i.nZ ?? 0)
  const out: BatchMovieCfg = {
    ...seedConfigFromViewState(i.viewState, i.channelNames),
    ...(i.version ? { valueNames: [i.version] } : {}),
    labelValueNames: i.maskValueName ? [i.maskValueName] : [],
    // its halo / nuc files are drawn as the viewer draws them: all but the hidden ones
    ...(i.maskValueName && i.labelFilesHidden?.length
      ? { labelFilesHidden: { [i.maskValueName]: [...i.labelFilesHidden] } } : {}),
    // the viewer's mask is every cell of its segmentation in the per-id palette — or, with *Colour*
    // on pops and pops shown, coloured by its own segmentation's pops (`maskPopTable`; the movie
    // draws the same rule, `mask_pop_colours`). With no pop type on, the viewer keeps the palette too.
    // On track clusters it is coloured by them whatever the pop types; on *Colour by*, every cell by
    // the column (`maskColourKeys`, the batch's translation too — a batch reads the choice back off
    // these keys, `batchMaskColour`).
    ...maskColourKeys(i.maskColour, popsOn, i.colourBy),
    labelContour: clampContour(i.labelContour),
    show3D: is3D,
    zSlice: z,
    // the planes on screen when that is more than the one slice / the whole stack (±n window, Depth);
    // null otherwise, so a fill clears a range left from an earlier one
    zRange,
    // the 3D camera, for a batch that renders every image from the viewer's angle (Fill from view)
    ...(is3D && cam ? { camera3d: cam } : {}),
    showPopulations: popsOn,
    // the pops are every segmentation's, of these types (`popAllSegmentations`); `popType` /
    // `popValueName` stay the pop manager's — what a batch filled from this view picks
    popTypes,
    popAllSegmentations: true,
    popType,
    ...(popSeg ? { popValueName: popSeg } : {}),
    // the viewer's eyes, keyed by pop type + path: a pop it draws whose manager `show` is off is in the
    // movie, and a ribbon hide covers its own pop type only. A pop with no eye draws its `show`
    // (`look_eye_on`); `hiddenTrackPops` (path-only) stays for a pop with no ribbon eye.
    ...(Object.keys(popEyes).length ? { popEyes } : {}),
    ...(Object.keys(ribbonEyes).length ? { ribbonEyes } : {}),
    showGatedTracks: i.showGatedTracks,
    ...(i.dimUntracked.length ? { dimUntracked: [...i.dimUntracked] } : {}),
    ...(i.hideUntracked.length ? { hideUntracked: [...i.hideUntracked] } : {}),
    ...(Object.keys(hidden).length ? { hiddenTrackPops: hidden } : {}),
    // every segmentation's track clusters — not tied to the pops' segmentation (ViewerWindow
    // `loadTracks` fetches them for every trackable one)
    showTrackclust: !!i.popVisible.trackclust,
    showTracks: tracked.length > 0,
    // every tracked segmentation the viewer knows, hidden ones too — a source the map does not name is
    // drawn (`resolveTrackSources`)
    // (no colour = the viewer's default for it: the palette by its position among the drawn sources)
    trackSources: Object.fromEntries(Object.keys(i.trackVisible).map(vn =>
      [vn, { visible: !!i.trackVisible[vn], colour: i.trackSourceColours[vn] ?? '' }])),
    // the Tracks-legend colours of every ribbon source (`vn`, `vn::path`, `vn::trackclust::path`)
    ...(Object.keys(i.trackSourceColours).length ? { trackSourceColours: i.trackSourceColours } : {}),
    pointsSize: i.pointSize,
    // the viewer's sizes are image px (they scale with its zoom), so the movie scales them with its camera
    overlaySizeUnit: 'image',
    pointBorder: i.pointBorder,
    labelOpacity: i.labelOpacity,
    pointZTol: i.pointZTol,
    trackZTol: i.trackZTol,
    tailWidth: i.tailWidth,
    tailLength: i.tailLength,
    trackColourMode: i.trackColourMode,
  }
  // the viewer's scale bar / timestamp and 3D Steps (`_frame_text`, `_render_quality`). The text px
  // are the viewer canvas's (`textCanvasPx`, its height): a movie scales them to its own frame.
  out.showScaleBar = i.scaleBar
  out.showTimestamp = i.timestamp
  out.scaleBarPx = i.scaleBarPx
  out.timestampPx = i.timestampPx
  const canvasH = i.viewState?.canvas?.height ?? 0
  if (canvasH > 0) out.textCanvasPx = canvasH
  out.steps = i.steps
  // the channel lens, pinned to the tissue where the pointer left it; its channels in their viewer colours
  const lens = is3D ? undefined : i.viewState?.lens
  if (lens) {
    const layers = i.viewState?.layers ?? {}
    const channels = Object.fromEntries(lens.channels.flatMap(n => {
      const cm = layers[n]?.colormap
      return typeof cm === 'string' ? [[n, cm]] : []
    }))
    if (Object.keys(channels).length) out.lens = { x: lens.x, y: lens.y, r: lens.r, channels }
  }
  // the shown skeletons, as lines coloured by branch type (`appendSkeletonLines`)
  const skeletons = Object.keys(i.branchVisible).filter(vn => i.branchVisible[vn])
  if (skeletons.length) out.skeletons = Object.fromEntries(skeletons.map(vn => [vn, SKELETON_BY_TYPE]))
  // the shown neighbour graphs, one colour (`spatial_graph_segments`)
  const graphs = Object.keys(i.graphVisible).filter(sfx => i.graphVisible[sfx])
  if (graphs.length) {
    out.spatialGraphs = Object.fromEntries(graphs.map(sfx => [sfx, i.graphColour]))
    out.spatialGraphWidth = i.graphWidth
    if (i.graphPopsOnly) out.spatialGraphPopsOnly = true
  }
  // the shown region boundaries, one colour (`region_edge_segments`)
  const edges = Object.keys(i.edgeVisible).filter(n => i.edgeVisible[n])
  if (edges.length) {
    out.regionEdges = Object.fromEntries(edges.map(n => [n, i.edgeColour]))
    out.regionEdgeWidth = i.edgeWidth
  }
  if (i.colourBy) {
    out.colourBy = i.colourBy
    if (Object.keys(i.colourOverrides).length) out.colourOverrides = i.colourOverrides
  }
  return out
}

/** The viewer's loaded planes as a movie `zRange`, or null when they say nothing a slice / 3D does not:
 *  one plane in 2D, the whole stack in 3D. An unknown depth keeps a 3D range — losing a crop is the
 *  bug this carries, a redundant whole-stack range is harmless. */
function lookZRange(zr: [number, number] | undefined, is3D: boolean, nZ: number): [number, number] | null {
  if (!Array.isArray(zr) || zr.length !== 2) return null
  const lo = Math.max(0, Math.round(Math.min(zr[0], zr[1]))), hi = Math.max(0, Math.round(Math.max(zr[0], zr[1])))
  if (!is3D) return hi > lo ? [lo, hi] : null
  return nZ > 0 && lo === 0 && hi >= nZ - 1 ? null : [lo, hi]
}

/** `viewerLook` of the draw spec (`readDrawSpec`) — the one reader of what the viewer draws.
 *
 *  `requireOpen` (default): `null` unless the browser viewer is showing `img` — there is no "on
 *  screen" to read. Off: always a look — the overlay half is settings and exists whether or not the
 *  viewer is open; channels / z / 3D come from whatever the viewer publishes, if anything. */
export function readViewerLook(img: LookImage, setUid: string, settings: DrawSpecSettings,
                               { requireOpen = true }: { requireOpen?: boolean } = {}): BatchMovieCfg | null {
  const viewer = useViewerStore()
  const onImg = !!viewer.viewState && viewer.openImage?.imageUid === img.uid
  if (requireOpen && !onImg) return null
  return viewerLook(readDrawSpec(img, setUid, onImg, settings))
}

/** A look whose channel colours are the hex the viewer shows (`colourForRender`). */
export const lookForRender = (l: BatchMovieCfg): BatchMovieCfg => ({ ...l, channels: channelsForRender(l.channels) })

/** A view state whose layer colormaps are the hex the viewer shows (`colourForRender`). Not mutated. */
export function hexViewState<T extends { layers?: Record<string, { colormap?: unknown }> }>(vs: T): T {
  if (!vs?.layers) return vs
  const layers = Object.fromEntries(Object.entries(vs.layers).map(([n, l]) =>
    [n, typeof l?.colormap === 'string' ? { ...l, colormap: colourForRender(l.colormap) } : l]))
  return { ...vs, layers }
}

/** The view a 3D recording renders from: the viewer's own when it is in 3D, else straight on (no
 *  zoom → the renderer fits the image, as the viewer's reset does; no centre → the volume midpoint) with the viewer's channels, in the projection the viewer's 3D view
 *  would use (`perspective`, the toggle). For a Record set to 3D while the viewer sits in 2D — there
 *  is no 3D camera on screen to copy. */
export function volumeViewState(vs: ViewerViewState | null, perspective = false): ViewerViewState {
  if (vs?.dims?.ndisplay === 3) return vs
  const t = vs?.dims?.current_step?.[0] ?? 0
  const roll = Number(vs?.camera?.angles?.[2] ?? 0)   // the picture's turn carries; straight on otherwise
  return {
    camera: { angles: [0, 0, roll], perspective: perspective ? 1 : 0 } as unknown as ViewerViewState['camera'],
    dims: { ndisplay: 3, current_step: [t, 0], point: [t, 0] },
    layers: vs?.layers ?? {},
    canvas: vs?.canvas ?? { width: 0, height: 0 },
  }
}

/** A timelapse of ONE view: two keyframes identical but for t, `tStart` → `tEnd`, one frame per
 *  timepoint. How a live view is recorded through the keyframe renderer — the renderer that draws a
 *  3D volume with the viewer's camera — without authoring an animation. */
export function timelapseKeyframes(vs: ViewerViewState, tStart: number, tEnd: number):
    { viewState: ViewerViewState; steps: number }[] {
  const t0 = Math.max(0, Math.round(tStart))
  const t1 = Math.max(t0, Math.round(tEnd))
  const at = (t: number): ViewerViewState => {
    const step = [...(vs.dims?.current_step ?? [0, 0])]
    const point = [...(vs.dims?.point ?? step)]
    step[0] = t; point[0] = t
    return { ...vs, dims: { ...vs.dims, current_step: step, point } }
  }
  return [{ viewState: at(t0), steps: 1 }, { viewState: at(t1), steps: Math.max(1, t1 - t0) }]
}
