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

import { rowsOf } from './tileGrid'
import type { SlotContent } from '../stores/analysisLayout'

export interface WorkbenchUnit {
  id: string
  kind: 'summary' | 'interactive'
  ref: string
  state?: Record<string, unknown>
  createdBy?: unknown
  at?: string
}

/** Views the Workbench no longer has. `images` was the set's image table as a panel, beside the page's
 *  own image table that already lists and selects the same images. A saved panel of one is dropped on
 *  load, and an agent unit naming one is never placed. */
export const RETIRED_WORKBENCH_VIEWS: ReadonlySet<string> = new Set(['images'])

/** The `shared` key holding the unit ids this canvas has placed. */
export const PLACED_KEY = 'agentPlaced'

/** Parse the route's reply, dropping anything that is not a unit (a newer server's kind included) and
 *  any unit of a retired view. */
export function parseWorkbenchUnits(raw: unknown): WorkbenchUnit[] {
  const list = (raw as { units?: unknown } | null)?.units
  if (!Array.isArray(list)) return []
  return list.filter((u): u is WorkbenchUnit => !!u && typeof u === 'object'
    && typeof (u as WorkbenchUnit).id === 'string'
    && ((u as WorkbenchUnit).kind === 'summary' || (u as WorkbenchUnit).kind === 'interactive')
    && typeof (u as WorkbenchUnit).ref === 'string'
    && !((u as WorkbenchUnit).kind === 'interactive' && RETIRED_WORKBENCH_VIEWS.has((u as WorkbenchUnit).ref)))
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

/** A Workbench panel as "Send to board" reads it: its state and its box on the canvas. */
export interface CanvasPanelBox { state: Record<string, unknown>; geom: { x: number; y: number; w: number; h: number } }
/** A board made from a Workbench canvas: the grid, one slot per plot, the canvas's shared bag. */
export interface BoardFromCanvas {
  cols: number; rows: number; slotAreas: string[]
  contents: SlotContent[]
  shared: Record<string, unknown>
  /** Views the board does not offer (the Workbench's own: runs, populations, kept analyses, scratch): left on the Workbench. */
  skipped: string[]
}

const gcd = (a: number, b: number): number => (b ? gcd(b, a % b) : a)
/** Board columns at most this many: past it, rows of unequal length get one column per plot. */
const MAX_BOARD_COLS = 12

/**
 * The Analysis board a Workbench canvas becomes ("Send to board", docs/todo/WORKBENCH_PLAN.md →
 * Decision 12). Each plot becomes a slot as a board holds it: a summary panel by its spec, a view by
 * its key, its state carried over, its heading as the slot's title (the board's caption). The rows
 * the plots sit in on the canvas (`rowsOf`) become the board's rows; a row of fewer plots spans them
 * wider, over as many columns as every row's count divides. The canvas's shared bag (scope, the
 * populations, the comparison) goes with them, without the Workbench's own bookkeeping.
 */
export function boardFromCanvas(panels: readonly CanvasPanelBox[], onBoard: (view: string) => boolean,
                                shared: Record<string, unknown>): BoardFromCanvas {
  const skipped: string[] = []
  const kept = panels.filter(p => {
    const view = typeof p.state.kind === 'string' ? p.state.kind : null
    if (view && !onBoard(view)) { skipped.push(view); return false }
    return view !== null || (typeof p.state.specId === 'string' && !!p.state.specId)
  })
  const rows = rowsOf(kept)
  const lens = rows.map(r => r.length)
  const lcm = lens.reduce((a, n) => (a * n) / gcd(a, n), 1)
  const cols = lcm <= MAX_BOARD_COLS ? lcm : Math.max(1, ...lens)
  const slotAreas: string[] = []
  const contents: BoardFromCanvas['contents'] = []
  rows.forEach((row, r) => {
    const span = cols % row.length === 0 ? cols / row.length : 1
    row.forEach((p, c) => {
      slotAreas.push(`${r + 1} / ${c * span + 1} / ${r + 2} / ${(c + 1) * span + 1}`)
      const { heading, kind, ...st } = JSON.parse(JSON.stringify(p.state)) as Record<string, unknown>
      if (typeof heading === 'string' && heading) st.title = heading
      contents.push(typeof kind === 'string'
        ? { kind: 'interactive', ref: kind, state: st }
        : { kind: 'summary', ref: String(st.specId), state: st })
    })
  })
  const { [PLACED_KEY]: _placed, ...rest } = shared
  return { cols, rows: rows.length, slotAreas, contents, shared: JSON.parse(JSON.stringify(rest)), skipped }
}
