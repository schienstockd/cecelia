// The agent's units on a set's Workbench (docs/todo/WORKBENCH_PLAN.md → P2): what the page does with
// the list `GET /api/workbench/units` returns (written only by the agent's `add_to_workbench`,
// `app/src/workbench_units.jl`).
//
// Each unit is placed on the canvas ONCE, as a panel like any other; from then on its position, and
// the user's remove, live in the canvas layout. The ids already placed are kept in the canvas's
// persisted `shared` bag, so a unit the user closed stays closed after a reload.
//
// A unit is a board slot: `{kind: 'summary', ref: specId, state}` or `{kind: 'interactive', ref: view,
// state}`. The slot's `state` is the panel state the module canvases already use (specId, chartType,
// measure, sel, …), so the panel is built from it as zoom-to-source builds one from a capture.

export interface WorkbenchUnit {
  id: string
  kind: 'summary' | 'interactive'
  ref: string
  state?: Record<string, unknown>
  createdBy?: unknown
  at?: string
}

/** The `shared` key holding the unit ids this canvas has placed. */
export const PLACED_KEY = 'agentPlaced'

/** Parse the route's reply, dropping anything that is not a unit (a newer server's kind included). */
export function parseWorkbenchUnits(raw: unknown): WorkbenchUnit[] {
  const list = (raw as { units?: unknown } | null)?.units
  if (!Array.isArray(list)) return []
  return list.filter((u): u is WorkbenchUnit => !!u && typeof u === 'object'
    && typeof (u as WorkbenchUnit).id === 'string'
    && ((u as WorkbenchUnit).kind === 'summary' || (u as WorkbenchUnit).kind === 'interactive')
    && typeof (u as WorkbenchUnit).ref === 'string')
}

/** The units this canvas has not placed yet, oldest first. */
export function unplacedUnits(units: readonly WorkbenchUnit[], placed: unknown): WorkbenchUnit[] {
  const seen = new Set(Array.isArray(placed) ? placed.map(String) : [])
  return units.filter(u => !seen.has(u.id))
}

/** The panel-state fields a unit sets, laid over the canvas's fresh-panel defaults. A summary unit
 *  names its spec; an interactive one its view (`kind`), over that view's own initial state. The
 *  `createdBy` stamp rides along so the panel shows Claude's ✦. The slot `title` becomes the panel's
 *  `heading` (its header): on a board the title is a caption above the slot, here there is none. */
export function unitPanelState(u: WorkbenchUnit, viewInitial?: Record<string, unknown>): Record<string, unknown> {
  const { title, ...st } = { ...(u.state ?? {}) } as Record<string, unknown>
  if (typeof title === 'string' && title) st.heading = title
  const stamp = u.createdBy === undefined ? {} : { createdBy: u.createdBy }
  if (u.kind === 'interactive') return { ...(viewInitial ?? {}), ...st, kind: u.ref, ...stamp }
  return { ...st, specId: typeof st.specId === 'string' && st.specId ? st.specId : u.ref, ...stamp }
}

/** A canvas panel's header: the heading a Workbench unit gave it, else its plot's label. */
export const panelHeading = (state: Record<string, unknown> | undefined, label: string): string =>
  (typeof state?.heading === 'string' && state.heading) || label

/** Does placing these units need the canvas in LOCAL scope? A unit that names its own populations
 *  (`sel`) shows them only when each panel reads its own selection; in global scope every panel shows
 *  the canvas-wide one and the agent's populations would be ignored. */
export const unitsNeedLocalScope = (units: readonly WorkbenchUnit[]): boolean =>
  units.some(u => Array.isArray(u.state?.sel) && (u.state!.sel as unknown[]).length > 0)
