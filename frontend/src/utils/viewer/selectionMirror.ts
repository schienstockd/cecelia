// The linked selection and the viewer's track / pick highlights mirror each other's CLEAR, so no
// highlight outlives its selection: × on the viewer's highlight clears the selection, and a selection
// that goes takes its own outline along (`dropsHighlight` in `markLifetime.ts`). Installed once, at boot (`main.ts`).
import { watch } from 'vue'
import type { useLinkedSelectionStore } from '../../stores/linkedSelection'
import type { useViewerStore } from '../../stores/viewer'
import { clearsLinkedSelection, dropsHighlight } from './markLifetime'

export function mirrorSelectionClears(linkedSel: ReturnType<typeof useLinkedSelectionStore>,
                                      viewer: ReturnType<typeof useViewerStore>): void {
  watch(() => viewer.trackHighlight, (v, old) => {
    if (v === null && linkedSel.bag?.scope === 'tracks' && clearsLinkedSelection(old, linkedSel.bag)) linkedSel.clear()
  })
  watch(() => viewer.pickHighlight, (v, old) => {
    if (v === null && linkedSel.bag?.scope === 'cells' && clearsLinkedSelection(old, linkedSel.bag)) linkedSel.clear()
  })
  watch(() => linkedSel.bag, (v, old) => {
    if (dropsHighlight('tracks', viewer.trackHighlight, old, v)) viewer.setTrackHighlight(null)
    if (dropsHighlight('cells', viewer.pickHighlight, old, v))   viewer.setPickHighlight(null)
  })
}
