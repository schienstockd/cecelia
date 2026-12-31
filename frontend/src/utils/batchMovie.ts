// Pure helpers for the Batch Movies page (F1.3). Kept out of the SFC so they're unit-testable:
//  - buildBatchMovieConfig: the persisted per-set config → the `config` object the backend's batch
//    renderer consumes (api/src/movie_rail.jl). Tracks are shown for ALL segmentations when
//    `showTracks` is on (the backend skips ones without a track_id column).
//  - movieFilename: the output filename preview, mirroring the backend `_movie_basename`
//    (<attr1>_<attr2>_..._<uid|image name>.mp4; blanks dropped, unsafe chars → '_').

import { safeNamePart } from './safeName'
import { viewerColormapForHex, channelsForRender, colourForRender } from './viewerColormap'
import { LABEL_OPACITY, OVERLAY_Z_TOL } from './viewerLabels'
import { PALETTES } from '../plots/plot'
import type { PopEyes } from './viewer/popEyes'
import { maskColourKeys, type MaskColour } from './maskPopTable'
import { COMPARE_LAYOUT_DEFAULT, COMPARE_CONTRAST_DEFAULT,
         type CompareLayout, type CompareContrast } from './movieCompare'

// 3D render quality — the keyframe renderer's samples per ray: `viewer` the viewer's Steps (a look's
// `steps`), or a preset overriding it (`render_animation_run.py`: draft 128, standard 256, high 512).
// The only 3D knob it has: it always reads the full-res volume.
export const RENDER_QUALITIES = ['viewer', 'draft', 'standard', 'high'] as const
export type RenderQuality = typeof RENDER_QUALITIES[number]
export const RENDER_QUALITY_DEFAULT: RenderQuality = 'viewer'

// The 3D camera a batch renders every image from — the viewer's angle + zoom, captured by Fill from
// view, with the canvas the zoom was measured against (the default output size). The CENTRE is
// deliberately not stored: each image rotates about its own volume centre.
export interface Camera3D {
  angles: [number, number, number]; zoom: number; width?: number; height?: number
  /** 1 = perspective, 0 / absent = orthographic — the viewer's 3D projection toggle */
  perspective?: number
}

// Title-card options — a description slide prepended to each recorded movie.
export interface TitleCardCfg {
  enabled: boolean
  note: string
  durationSec: number
}

/**
 * The AUTHORED movie config — what the Batch page's controls edit and what the settings store persists
 * per set (`MovieSetPrefs.batchMovie` is this type, not a copy of it). Distinct from
 * `BatchMovieRequestConfig` below, which is what `buildBatchMovieConfig` turns it into for the wire:
 * everything here is optional and means "not chosen", everything there is resolved and always present.
 *
 * The store used to RESTATE all twenty fields, from a file that already imports from this one — so the
 * two drifted, and the copy accumulated three fields nothing read (`trackValueNames`, which the builder
 * derives; `tStart`/`tEnd`, which had no control at all until the frame-range one was added).
 */
/** What a movie's point size and tail width count — see `BatchMovieCfg.overlaySizeUnit`. */
export type OverlaySizeUnit = 'image' | 'screen'

/** The channel lens in a movie (`utils/viewer/channelLens.ts`): centre and radius in level-0 image
 *  px — pinned to the tissue — and the channels it draws, name → colormap (as `channels`). A 2D look
 *  only. Drawn by `shaders/lens.wgsl`, the viewer's own lens. */
export interface MovieLens { x: number; y: number; r: number; channels: Record<string, string> }

/** Channels the viewer drew in a multi-colour ramp (`multiColourLut`): the colour each goes by and its
 *  stops. The recorder draws the ramp while the channel's pick is still that colour (`_pick_lut`). */
export type ChannelRamps = Record<string, { colormap: string; colormap_lut: number[][] }>

export interface BatchMovieCfg {
  channelRamps?: ChannelRamps
  // The image versions each movie shows, in COLUMN order (docs/todo/MOVIE_COMPARE_PLAN.md). Two or
  // more record a side-by-side comparison. `valueName` is what configs saved before that carried —
  // read it through `versionsFromConfig`, never directly, so an old config keeps its version.
  valueNames?: string[]
  // The channel lens the viewer showed, where it was left (2D only).
  lens?: MovieLens
  // The segmentation masks each movie draws, in order. 2+ makes them the grid's ROWS (with the
  // versions as its columns); one draws it in every cell. Read via `segmentationsFromConfig`.
  labelValueNames?: string[]
  // Per segmentation, its derived files (halo / nuc suffixes) NOT drawn with its mask. Absent = all
  // drawn — the viewer's default (`cc.viewerLabelFilesHidden`); a viewer look carries its hidden ones.
  labelFilesHidden?: Record<string, string[]>
  // Mask outline width in px — 0 draws them filled, N draws an N-px contour so the channel signal
  // underneath stays readable. Clamped to 0..LABEL_CONTOUR_MAX.
  labelContour?: number
  // How much of the z stack a movie shows: the whole thing as a 3D render, or one slice in 2D.
  // `show3D` wins; `zSlice` undefined means "whatever is showing", which is what every recording did
  // before the setting existed. One switch for both layer kinds — image and mask.
  show3D?: boolean
  zSlice?: number | null
  // A range of planes `[lo, hi]`: in 2D the max over them (wins over `zSlice`), in 3D the box rendered.
  // Null / absent = one slice, or the whole stack. Fill from view sets it from the viewer's ±n window
  // or 3D Depth crop; clamped per image by the recorder.
  zRange?: [number, number] | null
  renderQuality?: RenderQuality
  camera3d?: Camera3D
  compareLayout?: CompareLayout
  compareContrast?: CompareContrast
  valueName?: string
  channels?: Record<string, string>
  colourBy?: string
  showTracks?: boolean
  showGatedTracks?: boolean
  showTrackclust?: boolean
  showPopulations?: boolean
  popType?: string
  // Which SEGMENTATION the pops in `popsFilter` belong to (a labelProps key like `flowTom`). Pop trees
  // are per-segmentation, so a batch that draws mask `default` while filtering `/qc/CD169-` needs to
  // know the pop path was authored on `flowTom` — otherwise the renderer looks it up against `default`
  // and misses. Empty/absent → the batch's first `labelValueNames` entry (else the first segmentation
  // of the first selected image), matching the pre-picker behaviour.
  popValueName?: string
  // Which pop paths to draw when `showPopulations` is on. Empty (or absent) = ALL pops of `popType`
  // for the selected segmentation, which is the pre-picker behaviour every batch already had. The
  // backend `_overlays_raw_from_config` forwards this as `popPaths` (see `_resolve_movie_overlays_mask`).
  popsFilter?: string[]
  // Per-segmentation track visibility + colour, active under `showTracks` (with or without the pops —
  // as in the viewer, a segmentation's tracks are their own layer). The batch panel enumerates every
  // tracked segmentation on the first selected image and lets the user pick which to draw and what
  // colour each gets; one it does not name is drawn, in the palette (`resolveTrackSources`). Backend:
  // `viewer_overlay_closure` composes one `build_overlays3d_for` closure per visible source and merges
  // their outputs, so cpSAM + flowTom + coastalFg all ticked draw together, each in its own colour.
  trackSources?: Record<string, { visible: boolean; colour: string }>
  // Pop paths whose cell-track ribbon the viewer hides (its per-pop ribbon eye) — dots still draw.
  // Per segmentation from a viewer look; a bare list = the pops' segmentation.
  hiddenTrackPops?: string[] | Record<string, string[]>
  // A viewer look: its population layers are these cell pop types on EVERY segmentation (the
  // recorder's `popAllSegmentations`). Kept until a batch pop control is touched (`batchPopEdit`) —
  // then the batch draws its one `popValueName` / `popType`.
  popTypes?: string[]
  popAllSegmentations?: boolean
  // A viewer look: its own eyes on its pops, per segmentation `{ "<popType>::<path>": on }` — points
  // (`popEyes`) and cell-track ribbons (`ribbonEyes`), apart from the pop manager's `show`, which
  // draws a pop with no eye (`settings.getPopEyes`, #1784). Sent with `popAllSegmentations` only.
  popEyes?: Record<string, PopEyes>
  ribbonEyes?: Record<string, PopEyes>
  // The viewer's Tracks-legend colours, keyed as its ribbon sources (`vn`, `vn::path`, …).
  trackSourceColours?: Record<string, string>
  // The skeletons (`segment.branching`) drawn as lines, `{segmentation → colour}` — a viewer look's
  // shown ones (`skeleton_segments` draws them). Absent / empty = none.
  skeletons?: Record<string, string>
  // The neighbour graphs drawn as lines, `{run suffix → colour}` — a viewer look's shown ones
  // (`spatial_graph_segments` draws them). Absent / empty = none.
  spatialGraphs?: Record<string, string>
  // their lines' width, in the tail width's units (`staticLineTEnd`); absent = `SPATIAL_GRAPH_WIDTH`
  spatialGraphWidth?: number
  // only the edges between cells of the pops drawn (`spatial_graph_between`)
  spatialGraphPopsOnly?: boolean
  // The region boundaries drawn as lines, `{run name → colour}` (`region_edge_segments`). Absent = none.
  regionEdges?: Record<string, string>
  // their lines' width, in the tail width's units; absent = `REGION_EDGE_WIDTH`
  regionEdgeWidth?: number
  // the segmentations whose untracked cells' dots are dimmed — a viewer look's "Tracked only"
  dimUntracked?: string[]
  // of those, the segmentations whose untracked cells' dots are not drawn at all ("Untracked: hide")
  hideUntracked?: string[]
  /** the viewer's scale bar / timestamp (on / off, text px on its canvas of `textCanvasPx` height)
   *  and 3D Steps — a look filled from the viewer. Absent: on, at the movie's own size. */
  showScaleBar?: boolean
  showTimestamp?: boolean
  scaleBarPx?: number
  timestampPx?: number
  textCanvasPx?: number
  steps?: number
  // Where the mask's colours come from — the viewer's *Colour* (`MaskColour`); the request's mask
  // keys are derived from it (`maskColourKeys`). Absent (a config saved before it): the three keys
  // below as stored — `colourLabels` was the batch's old "colour the masks by colour-by" chip.
  maskColour?: MaskColour
  maskAllCells?: boolean
  maskPopTypes?: string[]
  colourLabels?: boolean
  tailWidth?: number
  // Track tail length in frames, and how ribbons are coloured ('track' | 'speed' | 'solid' | 'pop' | 'cell').
  // Absent = the recorder's defaults (30, 'track'); the viewer's own values arrive via `viewerLook`.
  tailLength?: number
  trackColourMode?: string
  // value → hex recolourings of `colourBy`. The Batch page sends the set's overrides alongside the
  // config instead; a look read off the viewer carries them, so a recorded look keeps its colours.
  colourOverrides?: Record<string, string>
  pointsSize?: number
  // What `pointsSize` / `tailWidth` count: 'image' px — the viewer's unit, so the marker scales with
  // the movie's camera as it does with the viewer's zoom (a look read off the viewer) — or 'screen' px
  // of the output frame. Absent = 'screen': a hand-set batch and every older config.
  overlaySizeUnit?: OverlaySizeUnit
  // Black outline around each point (px, 0 = none) and the mask fill opacity — the viewer's own values
  // via `viewerLook`. Absent = no outline and the viewer's default opacity (`LABEL_OPACITY`).
  pointBorder?: number
  labelOpacity?: number
  // How many planes either side of a 2D movie's plane its points / tail ends still show — the
  // viewer's z tolerances. Absent = the viewer's default (`OVERLAY_Z_TOL`).
  pointZTol?: number
  trackZTol?: number
  titleCard?: TitleCardCfg
  // Which stretch of the timelapse each movie sweeps, as FRAME INDICES; `tEnd` null/absent = the last
  // frame, which is what every recording did before the control existed. Applied across a batch of
  // unequal timelapses it CLAMPS per image (`_t_range`/`_t_sweep_frames` in api/src/movie_rail.jl), so
  // a range longer than a given image records to its end rather than failing.
  tStart?: number
  tEnd?: number | null
  // Authoring-only — the ordered attribute keys (and `MOVIE_CHANNELS_TOKEN`) composing the output
  // filename. Not part of the recorder's config: it is sent alongside it, and `movieFilename` below is
  // what reads it.
  fileAttrs?: string[]
  // Terminate the filename with the IMAGE NAME instead of its uid. Off by default — the uid is unique
  // by construction, while two images in a set can share a name and would overwrite each other. On, a
  // batch names its files exactly the way a single recording does, which is what makes a restored
  // config regenerate the SAME file rather than a uid-named twin.
  nameByImage?: boolean
}

export interface BatchMovieRequestConfig {
  valueName: string
  valueNames: string[]
  labelValueNames: string[]
  labelFilesHidden: Record<string, string[]>
  labelContour: number
  show3D: boolean
  zSlice: number | null
  zRange: [number, number] | null
  renderQuality: RenderQuality
  camera3d: Camera3D | null
  compareLayout: CompareLayout
  compareContrast: CompareContrast
  tStart: number
  tEnd: number | null
  nameByImage: boolean
  channels: Record<string, string>
  channelRamps?: ChannelRamps
  colourBy: string
  showTracks: boolean
  tailWidth: number
  tailLength: number
  trackColourMode: string
  showGatedTracks: boolean
  showTrackclust: boolean
  /** pop paths whose cell-track ribbon is hidden (a look filled from the viewer), per segmentation */
  hiddenTrackPops?: string[] | Record<string, string[]>
  /** the viewer's Tracks-legend colours (a look filled from the viewer) */
  trackSourceColours?: Record<string, string>
  skeletons?: Record<string, string>
  spatialGraphs?: Record<string, string>
  spatialGraphWidth?: number
  spatialGraphPopsOnly?: boolean
  regionEdges?: Record<string, string>
  regionEdgeWidth?: number
  dimUntracked?: string[]
  hideUntracked?: string[]
  showScaleBar?: boolean
  showTimestamp?: boolean
  scaleBarPx?: number
  timestampPx?: number
  textCanvasPx?: number
  steps?: number
  /** the mask paints every cell, as the viewer's does */
  maskAllCells?: boolean
  /** the pop types the mask is coloured by when not the points' (track clusters) */
  maskPopTypes?: string[]
  /** a viewer look's pop layers: these types on every segmentation, with its eyes */
  popTypes?: string[]
  popAllSegmentations?: boolean
  popEyes?: Record<string, PopEyes>
  ribbonEyes?: Record<string, PopEyes>
  showPopulations: boolean
  popType: string
  popValueName: string
  popsFilter: string[]
  /** The per-segmentation tracks' sources (`resolveTrackSources`) — empty means none is drawn. Absent
   *  when tracks are off, or nothing is known to choose from: the backend then draws the overlay
   *  segmentation's tracks in grey. */
  trackSources?: TrackSource[]
  pointsSize: number
  overlaySizeUnit: OverlaySizeUnit
  pointBorder: number
  labelOpacity: number
  pointZTol: number
  trackZTol: number
  colourLabels: boolean
  colourOverrides: Record<string, string>
  titleCard: TitleCardCfg
}

// Title card is ON by default; duration clamped to 1–10s.
export const TITLE_CARD_DEFAULT: TitleCardCfg = { enabled: true, note: '', durationSec: 3 }

/** Mask outline width, clamped. 0 = filled. Mirrors `LABEL_CONTOUR_MAX` / `_label_contour`
 *  (api/src/movie_rail.jl) — both ends clamp rather than reject, since a bad value here is a display
 *  nicety and must not fail a whole batch. */
export const LABEL_CONTOUR_MAX = 10
export const clampContour = (v: number | undefined): number =>
  Math.min(LABEL_CONTOUR_MAX, Math.max(0, Math.round(v ?? 0) || 0))

export type TrackSource = { valueName: string; colour: string }

/** A tracked segmentation's default track colour: the house palette by position, so a first batch gets
 *  distinguishable sources without touching a picker. */
export function defaultTrackSourceColour(i: number): string {
  const p = PALETTES.cecelia
  return p[i % p.length] as string
}

/** The whole-segmentation track sources a batch movie draws, in order: every tracked segmentation the
 *  config's map does not hide, in its colour (else `defaultTrackSourceColour`), then any other source
 *  the map shows (one another image is tracked in). What the panel shows ticked is what is drawn. */
export function resolveTrackSources(
  map: Record<string, { visible: boolean; colour: string }> | undefined,
  tracked: string[],
): TrackSource[] {
  const m = map ?? {}
  const named = Object.keys(m).filter(vn => !tracked.includes(vn))
  return [...tracked, ...named]
    .filter(vn => m[vn]?.visible ?? true)
    .map(vn => ({ valueName: vn,
                  colour: m[vn]?.colour || defaultTrackSourceColour(Math.max(0, tracked.indexOf(vn))) }))
}

/** The request's `trackSources` — `resolveTrackSources` under `showTracks` (with or without the pops:
 *  per-segmentation tracks are their own layer, as in the viewer), else `undefined` (nothing to choose
 *  from: the backend's grey). An empty list draws no per-segmentation tracks. The panel's preview
 *  reads the same value. */
export function batchTrackSources(cfg: BatchMovieCfg, trackedSegs: string[]): TrackSource[] | undefined {
  return cfg.showTracks && (trackedSegs.length || cfg.trackSources)
    ? resolveTrackSources(cfg.trackSources, trackedSegs) : undefined
}

/** The mask *Colour* a batch config shows: its own, else what a config saved before it drew — a
 *  viewer look's track clusters or pops (with a colour-by both carry `colourLabels` too, `maskColourKeys`
 *  — pops on and `maskAllCells: false` tell its pops from every cell), the old chip's colour-by, the
 *  pops with pops on, else the palette. */
export function batchMaskColour(cfg: BatchMovieCfg): MaskColour {
  if (cfg.maskColour) return cfg.maskColour
  if (cfg.maskPopTypes?.includes('trackclust')) return 'trackclust'
  if (cfg.colourLabels) return cfg.showPopulations && cfg.maskAllCells === false ? 'pops' : 'colourBy'
  return cfg.showPopulations && !cfg.maskAllCells ? 'pops' : 'id'
}

/** The request's mask keys: `maskColourKeys` of the config's *Colour*. A batch's *Populations* is its one
 *  pop layer, on whenever the points are (`showPopulations`). */
export function batchMaskKeys(cfg: BatchMovieCfg): { maskAllCells: boolean; maskPopTypes: string[]; colourLabels: boolean } {
  return maskColourKeys(batchMaskColour(cfg), !!cfg.showPopulations, cfg.colourBy ?? '')
}

/** What touching a batch pop control (on / off, type, segmentation, which pops) writes besides its own
 *  key: a viewer look's every-segmentation layers and eyes give way to the batch's one layer. */
export const BATCH_POP_EDIT: Partial<BatchMovieCfg> = { popAllSegmentations: false }

export function buildBatchMovieConfig(
  cfg: BatchMovieCfg,
  segNames: string[],
  colourOverrides: Record<string, string>,
  trackedSegs: string[] = [],
): BatchMovieRequestConfig {
  const tc = cfg.titleCard
  // The version list is authoritative; `valueName` stays in the payload as the FIRST column, which is
  // what an older backend (and the filename/channel lookups) read.
  const versions = cfg.valueNames ?? (cfg.valueName ? [cfg.valueName] : [])
  return {
    valueName: versions[0] ?? '',
    valueNames: versions,
    // Always sent, even empty: the backend treats an ABSENT list as "leave the masks alone" and an
    // empty one as "no masks", and an authored batch config always means the latter.
    labelValueNames: cfg.labelValueNames ?? [],
    labelFilesHidden: cfg.labelFilesHidden ?? {},
    labelContour: clampContour(cfg.labelContour),
    show3D: !!cfg.show3D,
    // a z index alongside show3D is a leftover from the last time 2D was picked — Julia ignores it
    // (`_z_slice`), and sending null rather than dropping the key keeps the two ends reading alike
    zSlice: cfg.show3D ? null : (cfg.zSlice ?? null),
    zRange: cfg.zRange ? [cfg.zRange[0], cfg.zRange[1]] : null,
    // only read in 3D: the ray-cast density and the camera every image is rendered from
    renderQuality: cfg.renderQuality ?? RENDER_QUALITY_DEFAULT,
    camera3d: cfg.show3D ? (cfg.camera3d ?? null) : null,
    compareLayout: cfg.compareLayout ?? COMPARE_LAYOUT_DEFAULT,
    compareContrast: cfg.compareContrast ?? COMPARE_CONTRAST_DEFAULT,
    // The frame range, always sent — `null` for the end MEANS "to the last frame", and keeps meaning it
    // when one config runs across timelapses of different lengths (the recorder clamps per image).
    tStart: Math.max(0, Math.round(cfg.tStart ?? 0)),
    tEnd: cfg.tEnd === undefined || cfg.tEnd === null ? null : Math.max(0, Math.round(cfg.tEnd)),
    // read by `run_batch_movies` → `_movie_out_path`; the FILENAME is the only thing it changes
    nameByImage: !!cfg.nameByImage,
    // the hex the picker shows, not its name — the renderer's name table disagrees
    channels: channelsForRender(cfg.channels),
    ...(cfg.channelRamps ? { channelRamps: cfg.channelRamps } : {}),
    colourBy: cfg.colourBy ?? '',
    showTracks: !!cfg.showTracks,
    tailWidth: cfg.tailWidth ?? 4,
    tailLength: cfg.tailLength ?? 30,
    trackColourMode: cfg.trackColourMode ?? 'track',
    showGatedTracks: !!cfg.showGatedTracks,
    showTrackclust: !!cfg.showTrackclust,
    // a look filled from the viewer: its hidden ribbon eyes, and its every-cell mask
    ...(cfg.hiddenTrackPops && Object.keys(cfg.hiddenTrackPops).length ? { hiddenTrackPops: cfg.hiddenTrackPops } : {}),
    ...(cfg.trackSourceColours && Object.keys(cfg.trackSourceColours).length
      ? { trackSourceColours: cfg.trackSourceColours } : {}),
    // the mask's colours (`batchMaskKeys`) and, from a viewer look not since edited here, its pop
    // layers on every segmentation with its eyes
    ...batchMaskKeys(cfg),
    ...(cfg.popAllSegmentations ? {
      popAllSegmentations: true,
      popTypes: [...(cfg.popTypes ?? [])],
      ...(cfg.popEyes && Object.keys(cfg.popEyes).length ? { popEyes: cfg.popEyes } : {}),
      ...(cfg.ribbonEyes && Object.keys(cfg.ribbonEyes).length ? { ribbonEyes: cfg.ribbonEyes } : {}),
    } : {}),
    ...(cfg.skeletons && Object.keys(cfg.skeletons).length ? { skeletons: { ...cfg.skeletons } } : {}),
    ...(cfg.spatialGraphs && Object.keys(cfg.spatialGraphs).length
      ? { spatialGraphs: { ...cfg.spatialGraphs },
          ...(cfg.spatialGraphWidth ? { spatialGraphWidth: cfg.spatialGraphWidth } : {}),
          ...(cfg.spatialGraphPopsOnly ? { spatialGraphPopsOnly: true } : {}) } : {}),
    ...(cfg.regionEdges && Object.keys(cfg.regionEdges).length
      ? { regionEdges: { ...cfg.regionEdges },
          ...(cfg.regionEdgeWidth ? { regionEdgeWidth: cfg.regionEdgeWidth } : {}) } : {}),
    ...(cfg.dimUntracked?.length ? { dimUntracked: [...cfg.dimUntracked] } : {}),
    ...(cfg.hideUntracked?.length ? { hideUntracked: [...cfg.hideUntracked] } : {}),
    ...(cfg.scaleBarPx ? { scaleBarPx: cfg.scaleBarPx } : {}),
    ...(cfg.timestampPx ? { timestampPx: cfg.timestampPx } : {}),
    ...(cfg.textCanvasPx ? { textCanvasPx: cfg.textCanvasPx } : {}),
    ...(cfg.showScaleBar !== undefined ? { showScaleBar: cfg.showScaleBar } : {}),
    ...(cfg.showTimestamp !== undefined ? { showTimestamp: cfg.showTimestamp } : {}),
    ...(cfg.steps ? { steps: cfg.steps } : {}),
    showPopulations: !!cfg.showPopulations,
    popType: cfg.popType ?? 'flow',
    // Which segmentation the popsFilter paths belong to. Empty → the batch's first mask column,
    // else the first available segmentation (backend fallback matches).
    popValueName: cfg.popValueName ?? (cfg.labelValueNames?.[0] ?? segNames[0] ?? ''),
    // Empty list = ALL pops of the resolved popType (backend rule; matches the pre-picker default).
    popsFilter: cfg.showPopulations ? [...(cfg.popsFilter ?? [])] : [],
    // The sources the panel shows ticked, in their colours (`batchTrackSources`).
    ...((ts => ts ? { trackSources: ts } : {})(batchTrackSources(cfg, trackedSegs))),
    pointsSize: cfg.pointsSize ?? 6,
    overlaySizeUnit: cfg.overlaySizeUnit ?? 'screen',
    pointBorder: cfg.pointBorder ?? 0,
    labelOpacity: cfg.labelOpacity ?? LABEL_OPACITY,
    pointZTol: cfg.pointZTol ?? OVERLAY_Z_TOL,
    trackZTol: cfg.trackZTol ?? OVERLAY_Z_TOL,
    colourLabels: batchMaskKeys(cfg).colourLabels,
    colourOverrides: colourOverrides ?? {},
    titleCard: {
      enabled: tc?.enabled ?? TITLE_CARD_DEFAULT.enabled,
      note: tc?.note ?? '',
      durationSec: Math.min(10, Math.max(1, tc?.durationSec ?? TITLE_CARD_DEFAULT.durationSec)),
    },
  }
}

// Sentinel token that can appear in the ordered `fileAttrs` list to mean "the displayed channel
// names, joined by '-'" — so channel names can be positioned in the filename like any attribute
// (drag-reorderable). Chosen to not collide with a real user attribute key. Mirrored in the backend
// `_movie_basename` (api/src/movie_rail.jl) — keep the two in sync.
export const MOVIE_CHANNELS_TOKEN = '__channels__'

/** Output filename for one image — mirrors the backend `_movie_basename`. `fileAttrs` is the ordered
 *  list of attribute keys and/or the `MOVIE_CHANNELS_TOKEN`; `channelNames` are the channels shown in
 *  the movie (used only when the token is present, joined by '-'). Blanks drop, uid always terminates. */
export function movieFilename(
  fileAttrs: string[], attrValues: Record<string, string>, uid: string, channelNames: string[] = [],
  imageName = '',
): string {
  const parts: string[] = []
  for (const a of fileAttrs) {
    if (a === MOVIE_CHANNELS_TOKEN) {
      const chans = channelNames.map(c => c.trim()).filter(Boolean).join('-')
      if (chans) parts.push(chans)
    } else {
      const val = (attrValues[a] ?? '').trim()
      if (val) parts.push(val)
    }
  }
  // What TERMINATES the name: the image's, when asked for, else the uid. Mirrors `_movie_basename`'s
  // `name` keyword — including its fallback, since a name of pure punctuation sanitises to nothing and
  // a file still has to be written.
  parts.push(safeNamePart(imageName) || uid || 'uid')
  return safeNamePart(parts.join('_')) + '.mp4'
}

// ── the recording frame range ─────────────────────────────────────────────────
/**
 * A stored `(tStart, tEnd)` resolved against an actual timelapse length — the two thumb positions plus
 * whether that is the whole thing.
 *
 * The subtlety is `tEnd`: **null/absent means "the last frame", not a number**, and that is what a
 * full-range selection stores. Pinning the index instead would truncate the same config the moment it
 * ran on a longer image — which is exactly what a batch does. `resolveFrameRange` is where that
 * asymmetry lives (read null → last), and `storeFrameEnd` is its inverse (write last → null), so the
 * two surfaces that offer the control cannot disagree about it.
 */
export function resolveFrameRange(tStart: number | undefined, tEnd: number | null | undefined,
                                  frames: number): { lo: number; hi: number; full: boolean } {
  const last = Math.max(0, Math.round(frames) - 1)
  const lo = Math.max(0, Math.min(Math.round(tStart ?? 0), last))
  const hi = Math.max(lo, Math.min(Math.round(tEnd ?? last), last))
  return { lo, hi, full: lo === 0 && hi >= last }
}

/** What to STORE for a chosen end frame: `null` once it reaches the last one, so it keeps meaning
 *  "to the end" rather than freezing at this image's length. */
export const storeFrameEnd = (hi: number, frames: number): number | null =>
  hi >= Math.max(0, Math.round(frames) - 1) ? null : Math.max(0, Math.round(hi))

// ── seeding (so the config isn't blank) ────────────────────────────────────────
// The view-snapshot shape we read (subset of the captured view state): per-layer colormap + visibility.
/** The part of a view state this reads. Exported so a caller can TYPE its fetch instead of casting
 *  through `never` at the call site — two sites now read a live view into a config. */
export interface ViewStateLike { layers?: Record<string, { colormap?: unknown; colormap_lut?: number[][] | null; visible?: unknown }> }

/** The config patch for a colour picked on channel `ch` ('' hides it). A pick is a plain colour, so the
 *  ramp the channel was filled with goes, even when the pick is the colour the ramp goes by. */
export function pickBatchChannel(cfg: BatchMovieCfg, ch: string, cmap: string): Pick<BatchMovieCfg, 'channels' | 'channelRamps'> {
  const { [ch]: _was, ...channels } = cfg.channels ?? {}
  if (!cmap) return { channels, channelRamps: cfg.channelRamps }   // the lens may still draw it
  const { [ch]: _ramp, ...ramps } = cfg.channelRamps ?? {}
  return { channels: { ...cfg.channels, [ch]: cmap }, channelRamps: Object.keys(ramps).length ? ramps : undefined }
}

/** Seed a config from the FIRST selected image's live view: which channels are shown + their
 *  colormap, and which overlays are present (tracks / track-clusters / population points). Channel
 *  layers are plain-named; overlays are parenthesised `(popType) …`. Colour-by isn't in the
 *  snapshot — the caller supplies it (the set's last colour-by). Pure → testable. */
export function seedConfigFromViewState(vs: ViewStateLike | null | undefined, channelNames: string[]): BatchMovieCfg {
  const layers = vs?.layers ?? {}
  const channels: Record<string, string> = {}
  for (const ch of channelNames) {
    const l = layers[ch]
    if (l && l.visible !== false && typeof l.colormap === 'string') channels[ch] = l.colormap
  }
  const names = Object.keys(layers)
  const out: BatchMovieCfg = { channels }
  // hidden ones too: the lens can draw them
  const ramps = channelNames.flatMap(ch => {
    const l = layers[ch]
    return typeof l?.colormap === 'string' && l.colormap_lut?.length
      ? [[ch, { colormap: colourForRender(l.colormap), colormap_lut: l.colormap_lut }] as const] : []
  })
  if (ramps.length) out.channelRamps = Object.fromEntries(ramps)
  if (names.some(n => n.startsWith('(track)')))      out.showTracks = true          // whole-seg + gated ribbons
  if (names.some(n => n.startsWith('(trackclust)'))) out.showTrackclust = true
  const flow = names.some(n => n.startsWith('(flow)'))
  const clust = names.some(n => n.startsWith('(clust)'))
  if (flow || clust) { out.showPopulations = true; out.popType = flow ? 'flow' : 'clust' }
  return out
}

/** Fallback seed when there's no live view to read: assign each channel a colour from `palette` in order,
 *  so the picker is populated (not all "hidden"). Assumes images generated together share the channel set. */
export function defaultChannelSeed(channelNames: string[], palette: string[]): Record<string, string> {
  const out: Record<string, string> = {}
  if (!palette.length) return out
  channelNames.forEach((n, i) => { out[n] = palette[i % palette.length] })
  return out
}

/** The channel picker's options plus one entry per hex colour in use that the palette
 *  doesn't name. The viewer publishes a colour that matches no palette entry as its HEX
 *  (`viewState.ts` → `viewerColormapForHex(hex) ?? hex`), and fill-from-view / a restored movie carry
 *  that hex through — the renderer accepts it — but a picker listing only palette NAMES showed
 *  "Select..." for it, so a correct fill looked like it had done nothing. */
export function withCustomColours<T extends { value: string; label: string; hex: string | null }>(
  options: T[], used: Iterable<string>): (T | { value: string; label: string; hex: string })[] {
  const known = new Set(options.map(o => o.value.toLowerCase()))
  const extra: { value: string; label: string; hex: string }[] = []
  for (const v of used) {
    const k = v.toLowerCase()
    if (!/^#[0-9a-f]{6}$/.test(k) || known.has(k)) continue
    known.add(k)
    // a hex the palette happens to hold keeps its name; the value stays the hex, which is what's stored
    extra.push({ value: v, label: viewerColormapForHex(v) ?? 'custom', hex: v })
  }
  return [...options, ...extra]
}
