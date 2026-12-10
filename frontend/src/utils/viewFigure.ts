// "Save as figure" of the viewer's view — one place for the two ways in: the Share menu's one-click
// item (VwHeader, no form to open: a still image has no movie to set up first) and the figure button
// in the movie form (QuickMovie). Both read the per-set movie config the form edits (frame range,
// interval, split, grid, "_001" numbering), so the two give the same figure.
import { useViewerStore } from '../stores/viewer'
import type { CciaImage } from '../stores/project'
import type { ViewerViewState } from './viewer/viewState'
import type { DrawSpecSettings as Settings } from './viewer/drawSpec'
import { readViewerLook, lookForRender } from './viewer/viewerLook'
import { resolveFrameRange } from './batchMovie'
import { figureSpecFromView, figureFrames, figureName, niceFigureBarUm } from './figureSpec'
import { axisUnit, pixelSizeUm } from './physicalSize'
import type { Severity } from '../lib/severity'
import { postJson, tryApi } from './api'

export interface FigureNote { severity: Severity; short: string; detail?: string }

/** The frames a figure of `img` takes: the Record range at its interval; a single-frame image none
 *  (the spec then takes the frame on screen). */
export function viewFigureFrames(img: Pick<CciaImage, 'sizeT'>, setUid: string, settings: Settings) {
  const cfg = settings.getMovieConfig(setUid)
  const r = resolveFrameRange(cfg.tStart, cfg.tEnd, img.sizeT ?? 1)
  return figureFrames(r.lo, r.hi, cfg.figureEvery)
}

/** The view's figure spec — the shown version and look, the per-set split / grid. `ownCrop` = the
 *  caller frames it itself (one per ROI); `currentFrame` = only the frame on screen, not the Record range. */
export function viewFigureSpec(img: CciaImage, setUid: string, settings: Settings,
                               { ownCrop = false, currentFrame = false } = {}) {
  const viewer = useViewerStore()
  const onImg = viewer.openImage?.imageUid === img.uid
  const vs = onImg ? viewer.viewState as unknown as ViewerViewState | null : null
  const cfg = settings.getMovieConfig(setUid)
  const frames = !currentFrame && (img.sizeT ?? 1) > 1 ? viewFigureFrames(img, setUid, settings).frames : undefined
  // the look on screen (mask, populations, tracks, graph edges) is drawn on the tiles, as a Record draws it
  const look = vs ? readViewerLook(img, setUid, settings) : null
  return figureSpecFromView(vs, img.channelNames ?? [], {
    valueName: viewer.openImage?.valueName || undefined, frames, split: cfg.figureSplit, grid: cfg.figureGrid,
    look: look ? lookForRender(look) : null, ownCrop })
}

/** Render the view as a figure listed in Movies & figures; the note says what happened. Named like a
 *  movie: the image, the frames, then `suffix`; a taken name is overwritten unless "_001" is on. */
export async function saveViewFigure(projectUid: string, img: CciaImage, setUid: string, settings: Settings,
                                     suffix: string, { currentFrame = false } = {}): Promise<FigureNote> {
  const r = viewFigureSpec(img, setUid, settings, { currentFrame })
  if ('error' in r) return { severity: 'warn', short: r.error }
  r.spec.scaleBarUm = niceFigureBarUm(r.spec.sizePx, pixelSizeUm(img.physicalSizeX, axisUnit(img, 'X')))
  try {
    const res = await tryApi(postJson<{ name: string }>('/api/figures/render',
      { projectUid, imageUid: img.uid, spec: r.spec,
        name: figureName(img.name ?? img.uid, r.spec.frames, suffix),
        replace: !settings.getMovieConfig(setUid).numberIfTaken }))
    return res.ok
      ? { severity: 'ok', short: `Saved figure ${res.data.name}`, detail: 'Open it in Movies & figures.' }
      : { severity: 'fail', short: 'Could not save the figure', detail: res.error }
  } catch (e) {
    return { severity: 'fail', short: 'Could not save the figure', detail: String(e) }
  }
}
