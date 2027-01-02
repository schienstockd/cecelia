// Dots picked on a chart (LINKED_BRUSHING_PLAN.md Option B write side): a click, a lasso and a rectangle all end in
// `select`. The selection keeps the source of every id, so only the dots picked light up; the viewer outlines one
// image of it (`selectionOutline`). An empty selection clears, and the viewer's highlight follows (`selectionMirror.ts`).
import type { TrackJump } from '../utils/viewerOverlays'
import { useLinkedSelectionStore } from '../stores/linkedSelection'
import { useProjectStore } from '../stores/project'
import { useViewerStore } from '../stores/viewer'
import { clickDot, clickIds, selectionOutline, sourcesSelection, type BrushDot, type BrushSource, type PerSource } from '../utils/brushSelection'

export type DotKind = 'track' | 'cell'

/** `source`: which plot this is, as `useLinkedSelectionSource` names it. `jumps`: the steps of the tracks the viewer
 *  draws that it should draw in red. */
export function useDotSelection(source: () => string,
                                jumps?: (shown: { imageUid: string; valueName: string; ids: number[] }) => TrackJump[]) {
  const linked = useLinkedSelectionStore(), viewer = useViewerStore(), project = useProjectStore()
  const scopeOf = (kind: DotKind) => kind === 'track' ? 'tracks' as const : 'cells' as const
  /** What is selected now, of this kind. */
  const current = (kind: DotKind): PerSource => linked.bag?.scope === scopeOf(kind) ? linked.bag.perSource ?? {} : {}

  function select(kind: DotKind, perSource: PerSource) {
    linked.set({ scope: scopeOf(kind), ids: [...new Set(Object.values(perSource).flat())], source: source(),
                 sourcePlotId: source(), perSource, pickedOnPlot: true })
    const o = selectionOutline(perSource, project.openImageUid ?? undefined)
    if (!o) return
    if (kind === 'cell')
      viewer.setPickHighlight({ imageUid: o.imageUid, valueName: o.valueName, labels: o.ids, focusId: 0, origin: 'user' })
    else
      viewer.setTrackHighlight({ imageUid: o.imageUid, valueName: o.valueName, trackIds: o.ids, jumps: jumps?.(o), origin: 'user' })
  }
  return {
    select, current,
    click: (kind: DotKind, dot: BrushDot, additive: boolean) => select(kind, clickDot(current(kind), dot, additive)),
    /** A dot that stands for several ids. */
    clickIds: (kind: DotKind, src: BrushSource, additive: boolean) => select(kind, clickIds(current(kind), src, additive)),
    drag: (kind: DotKind, sources: readonly BrushSource[]) => select(kind, sourcesSelection(sources)),
  }
}
