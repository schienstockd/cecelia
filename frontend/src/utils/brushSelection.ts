// Picking dots on a plot, the pure half: what a click makes of the selection, and what the viewer
// outlines for it. A dot is (image, segmentation, population, id), never the bare id: ids repeat across
// all three. The selection itself is `stores/linkedSelection.ts`; the write is `useDotSelection`.
import { linkedSourceKey, outlineSource, type LinkedSelectionBag } from '../stores/linkedSelection'

export interface BrushDot { imageUid: string; valueName: string; pop: string; id: number }
export interface BrushSource { imageUid: string; valueName: string; pop: string; ids: number[] }
/** `linkedSourceKey` → ids, as the bag holds it. */
export type PerSource = Record<string, number[]>

const uniq = (ids: number[]) => [...new Set(ids)]
export const idCount = (sel: PerSource): number => Object.values(sel).reduce((n, ids) => n + ids.length, 0)

/** How many things are selected, for the Clear button. */
export const selectedCount = (bag: Pick<LinkedSelectionBag, 'ids' | 'perSource'> | null): number =>
  !bag ? 0 : bag.perSource ? idCount(bag.perSource) : bag.ids.length

/** The selection a lasso or rectangle makes. */
export function sourcesSelection(sources: readonly BrushSource[]): PerSource {
  const out: PerSource = {}
  for (const s of sources) {
    const key = linkedSourceKey(s.imageUid, s.valueName, s.pop)
    if (s.ids.length) out[key] = uniq([...(out[key] ?? []), ...s.ids])
  }
  return out
}

// a writer that doesn't know the population selects under the shorter key, and lights this dot too
const holdingKeys = (sel: PerSource, dot: BrushDot): string[] =>
  [linkedSourceKey(dot.imageUid, dot.valueName, dot.pop), linkedSourceKey(dot.imageUid, dot.valueName)]
    .filter(k => sel[k]?.includes(dot.id))

/** The selection after a click on `dot`: that dot alone, or none when it was the only one selected.
 *  `additive` (Shift / Ctrl / ⌘) puts it in or takes it out and leaves the rest. */
export function clickDot(sel: PerSource, dot: BrushDot, additive: boolean): PerSource {
  const own = linkedSourceKey(dot.imageUid, dot.valueName, dot.pop)
  const holding = holdingKeys(sel, dot)
  if (!additive) return holding.length && idCount(sel) === 1 ? {} : { [own]: [dot.id] }
  if (!holding.length) return { ...sel, [own]: [...(sel[own] ?? []), dot.id] }
  return Object.fromEntries(Object.entries(sel)
    .map(([k, ids]): [string, number[]] => [k, holding.includes(k) ? ids.filter(id => id !== dot.id) : ids])
    .filter(([, ids]) => ids.length))
}

/** The same for a dot that stands for several ids (a pair of tracks): they go in, or out, together. */
export function clickIds(sel: PerSource, { ids, ...src }: BrushSource, additive: boolean): PerSource {
  if (!additive) return sourcesSelection([{ ...src, ids }])
  const has = (id: number) => holdsDot(sel, { ...src, id })
  const all = ids.every(has)
  return ids.filter(id => has(id) === all).reduce((s, id) => clickDot(s, { ...src, id }, true), sel)
}

/** Whether this dot is in the selection. */
export const holdsDot = (sel: PerSource, dot: BrushDot): boolean => holdingKeys(sel, dot).length > 0

/** What the viewer outlines: one segmentation of one image (`outlineSource` picks the image). Where an
 *  image has two, the one with more of the selection. */
export function selectionOutline(sel: PerSource, openImageUid: string | undefined) {
  const groups = new Map<string, { imageUid: string; valueName: string; ids: number[] }>()
  for (const [key, ids] of Object.entries(sel)) {
    const [imageUid, valueName] = key.split('|')
    if (!imageUid || !valueName) continue
    const k = linkedSourceKey(imageUid, valueName)
    groups.set(k, { imageUid, valueName, ids: uniq([...(groups.get(k)?.ids ?? []), ...ids]) })
  }
  return outlineSource([...groups.values()].sort((a, b) => b.ids.length - a.ids.length), openImageUid)
}
