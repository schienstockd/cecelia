/**
 * Gates the user hid from the gate plots (Populations ⋯ → Hide gate).
 *
 * A display choice, not data: the population, its cells and its counts are untouched, and its colour
 * highlight (the row's eye) is a separate switch — hiding the outline never changes it, and showing
 * the outline again never turns the colour on. The list lives in the gate page's canvas bag
 * (`GatingPlots` → `useViewState`, keyed per popType + image + segmentation, beside the eye's `hl`),
 * never in `gating/*.json`. docs/POPULATION.md → *Hiding a gate*.
 */

/** The outlines a gate plot draws: every gate except the hidden ones (by pop path). A hidden gate is
 *  not drawn, so it cannot be clicked, dragged or edited on the plot either. */
export function visibleGates<T extends { path: string }>(gates: readonly T[], hidden: readonly string[] | undefined): T[] {
  if (!hidden?.length) return gates as T[]
  const off = new Set(hidden)
  return gates.filter(g => !off.has(g.path))
}
