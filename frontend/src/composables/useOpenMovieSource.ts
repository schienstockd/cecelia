// "Open in viewer" for a movie or figure: the image (its version) at the view it was made from — a
// figure's view (`figureViewState`), a recording's snapshot, an animation's first keyframe, an ROI
// movie's ROI. A lens figure opens with its lens pinned again. The Movies page and a figure on a board
// (FigureView) open through this one path.
import { useSettingsStore } from '../stores/settings'
import { useViewerStore } from '../stores/viewer'
import { openViewerWindow } from '../utils/viewerWindow'
import { lensOpenPending, type FigureLens } from '../utils/viewer/lensQuery'
import { figureViewState } from '../utils/figureSpec'
import type { ViewerViewState } from '../utils/viewer/viewState'
import { sourceOf } from '../utils/movies'
import { ROI_CONFIG_KIND, fetchMovieEntry, roiMovieFocus } from '../utils/movieRestore'
import { fetchRois, roiFocusTarget } from '../utils/rois'
import { buildFocusViewState } from '../utils/viewer/focusOnCell'

/** What opening needs of a movie: its file name, its image, and a lens figure's lens. */
export interface MovieSourceRef { name: string; imageUid: string; lens?: FigureLens | null }

export function useOpenMovieSource() {
  const viewer = useViewerStore()
  const settings = useSettingsStore()
  return async function openSource(projectUid: string, r: MovieSourceRef) {
    if (!projectUid || !r.imageUid) return
    if (r.lens) {
      viewer.setPendingViewState(lensOpenPending(r.lens))
      openViewerWindow({ projectUid, imageUid: r.lens.sourceUid })
      return
    }
    let entry: Record<string, unknown> = { imageUid: r.imageUid }
    try { entry = { imageUid: r.imageUid, ...(await fetchMovieEntry(projectUid, r.name)) } }
    catch { /* no entry — open the image anyway */ }
    const src = sourceOf(entry, figureViewState)
    if (!src) return
    // an ROI movie opens at its ROI (as the ROI list focuses one), not at whatever was on screen when it
    // was recorded — and the ROI list shows that ROI's set
    const focus = entry.configKind === ROI_CONFIG_KIND ? roiMovieFocus(entry.config as Record<string, unknown>) : null
    if (focus) {
      const row = (await fetchRois(projectUid, src.imageUid, focus.suffix)).rois.find(x => x.id === focus.id)
      if (row) {
        settings.viewerRoiSuffix = focus.suffix
        src.viewState = buildFocusViewState(src.viewState as ViewerViewState | null, roiFocusTarget(row)) ?? src.viewState
      }
    }
    if (src.viewState) viewer.setPendingViewState(src.viewState as ViewerViewState)
    openViewerWindow({ projectUid, imageUid: src.imageUid, valueName: src.valueName })
  }
}
