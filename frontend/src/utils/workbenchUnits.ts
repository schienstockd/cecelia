// The agent's units on a set's summary canvases, the Workbench and every module page's
// (docs/todo/WORKBENCH_PLAN.md → P2, Step 1): what a canvas does with the list `GET /api/canvas/units`
// returns for its page (written only by the agent's `add_to_canvas`, `app/src/workbench_units.jl`).
//
// Each unit is placed on the canvas ONCE, as a panel like any other; from then on its position, and
// the user's remove, live in the canvas layout. The ids already placed are kept in the canvas's
// persisted `shared` bag, so a unit the user closed stays closed after a reload. A unit that `replaces`
// an earlier one (the agent's redraw) swaps that panel's plot in place, keeping where the user put it;
// the panel knows its unit by `unitId` in its state.
//
// A unit is a board slot: `{kind: 'summary', ref: specId, state}` or `{kind: 'interactive', ref: view,
// state}`. The slot's `state` is the panel state the module canvases already use (specId, chartType,
// measure, sel, …), so the panel is built from it as zoom-to-source builds one from a capture.

import type { InjectionKey, Ref } from 'vue'
import { rowsOf } from './tileGrid'
import { ROUNDS_KEYS } from './workbenchRounds'   // that file imports only a type from this one
import type { SlotContent } from '../stores/analysisLayout'

export interface WorkbenchUnit {
  id: string
  kind: 'summary' | 'interactive'
  ref: string
  state?: Record<string, unknown>
  createdBy?: unknown
  at?: string
  /** An earlier unit on the same page this one redraws. */
  replaces?: string
  /** The redraw named no populations, so the server gave it the replaced unit's. */
  inheritedPops?: boolean
  /** The Blackboard entry and its `### sNN · ` section this add answered (one round of a thread;
   *  docs/todo/WORKBENCH_ROUNDS_PLAN.md → Decision 3). Absent on a loose add. */
  entry?: string
  section?: string
  /** Its thread was parked or resolved: the figure was kept as a capture, or could not be and says why
   *  (docs/todo/WORKBENCH_ROUNDS_PLAN.md → Decision 9). Absent until then, and on any non-scratch unit. */
  kept?: KeptRecord
  /** Threads it was put in after it was added, oldest first (a transcript backfill's `links`;
   *  docs/todo/WORKBENCH_ROUNDS_PLAN.md → Decision 11). Its thread is `unitThread`. */
  links?: ThreadRef[]
}

/** A Blackboard entry and one of its `### sNN · ` sections. */
export interface ThreadRef { entry: string; section: string }

/** One `kept` record of the units route: a capture id, or the reason the figure was not kept. */
export interface KeptRecord { captureId?: string; reason?: string }

/** A scratch panel's kept capture, by unit id: provided by the canvas, read by `ScratchFileView`, which
 *  shows the kept copy once there is one (the scratch file goes with the 30-day sweep). */
export const KEPT_CAPTURES_KEY: InjectionKey<Ref<ReadonlyMap<string, string>>> = Symbol('keptCaptures')

/** The capture each kept unit's figure lives in, by unit id and by `keptFileKey` (a duplicated panel
 *  drops its `unitId`, `userCopy`, but still shows the same file at the same content). */
export function keptCaptures(units: readonly WorkbenchUnit[]): Map<string, string> {
  const out = new Map<string, string>()
  for (const u of units) {
    const c = u.kept?.captureId
    if (!c) continue
    out.set(u.id, c)
    const k = keptFileKey(u.state ?? {})
    if (k) out.set(k, c)
  }
  return out
}

/** The capture a unit's figure is kept in, from `keptCaptures`: by its unit id, else by its file at its
 *  content; '' when it is not kept. */
export const keptCaptureId = (kept: ReadonlyMap<string, string>, unitId: string | undefined,
                              state: { file?: unknown; sha256?: unknown }): string =>
  (unitId ? kept.get(unitId) : undefined) ?? kept.get(keptFileKey(state)) ?? ''

/** A scratch figure's key in `keptCaptures`: its file at its `sha256`, or '' without both. */
export const keptFileKey = (state: { file?: unknown; sha256?: unknown }): string =>
  typeof state.file === 'string' && typeof state.sha256 === 'string' && state.file && state.sha256
    ? `file:${state.file}#${state.sha256}` : ''

/** Views the Workbench no longer has. `images` was the set's image table as a panel, beside the page's
 *  own image table that already lists and selects the same images. A saved panel of one is dropped on
 *  load, and an agent unit naming one is never placed. */
export const RETIRED_WORKBENCH_VIEWS: ReadonlySet<string> = new Set(['images'])

/** The `shared` key holding the unit ids this canvas has placed. */
export const PLACED_KEY = 'agentPlaced'
/** The Workbench's own `shared` keys (placed ids, the Rounds view's state): layout of this page, never
 *  carried to a board. */
export const WORKBENCH_BOOKKEEPING: ReadonlySet<string> = new Set([PLACED_KEY, ...ROUNDS_KEYS])

/** Parse the route's reply, dropping anything that is not a unit (a newer server's kind included) and
 *  any unit of a retired view; a scratch unit gets its `kept` record, any unit its `links`. */
export function parseWorkbenchUnits(raw: unknown): WorkbenchUnit[] {
  const list = (raw as { units?: unknown } | null)?.units
  if (!Array.isArray(list)) return []
  const kept = parseKept(raw)
  const links = parseLinks(raw)
  return list.filter((u): u is WorkbenchUnit => !!u && typeof u === 'object'
    && typeof (u as WorkbenchUnit).id === 'string'
    && ((u as WorkbenchUnit).kind === 'summary' || (u as WorkbenchUnit).kind === 'interactive')
    && typeof (u as WorkbenchUnit).ref === 'string'
    && !((u as WorkbenchUnit).kind === 'interactive' && RETIRED_WORKBENCH_VIEWS.has((u as WorkbenchUnit).ref)))
    .map(u => (u.replaces === undefined || typeof u.replaces === 'string' ? u : { ...u, replaces: undefined }))
    .map(u => (u.inheritedPops === undefined || u.inheritedPops === true ? u : { ...u, inheritedPops: undefined }))
    .map(u => (typeof u.entry === 'string' && typeof u.section === 'string' ? u
      : { ...u, entry: undefined, section: undefined }))
    .map(u => ({ ...u, kept: u.ref === 'scratch' ? kept.get(u.id) : undefined, links: links.get(u.id) }))
}

// The route's `links` list by unit id, in file order (oldest first); a record missing a field is dropped.
function parseLinks(raw: unknown): Map<string, ThreadRef[]> {
  const list = (raw as { links?: unknown } | null)?.links
  const out = new Map<string, ThreadRef[]>()
  if (!Array.isArray(list)) return out
  for (const l of list as Record<string, unknown>[]) {
    if (!l || typeof l.unitId !== 'string' || typeof l.entryId !== 'string' || typeof l.section !== 'string') continue
    const have = out.get(l.unitId)
    const ref = { entry: l.entryId, section: l.section }
    if (have) have.push(ref); else out.set(l.unitId, [ref])
  }
  return out
}

// The route's `kept` list by unit id; a record that names neither a capture nor a reason is dropped.
function parseKept(raw: unknown): Map<string, KeptRecord> {
  const list = (raw as { kept?: unknown } | null)?.kept
  const out = new Map<string, KeptRecord>()
  if (!Array.isArray(list)) return out
  for (const k of list as Record<string, unknown>[]) {
    if (!k || typeof k.unitId !== 'string') continue
    // one record per thread the unit was kept for: a capture from any of them wins over a reason
    if (typeof k.captureId === 'string' && k.captureId) out.set(k.unitId, { captureId: k.captureId })
    else if (typeof k.reason === 'string' && k.reason && !out.get(k.unitId)?.captureId) out.set(k.unitId, { reason: k.reason })
  }
  return out
}

/** The units this canvas has not placed yet, oldest first. */
export function unplacedUnits(units: readonly WorkbenchUnit[], placed: unknown): WorkbenchUnit[] {
  const seen = new Set(Array.isArray(placed) ? placed.map(String) : [])
  return units.filter(u => !seen.has(u.id))
}

/** One step of placing: a new panel, or an open panel's plot swapped for a redraw. */
export type UnitPlacement = { unit: WorkbenchUnit; panelId: number | null }
/**
 * What to do with the units not placed yet: each becomes a new panel (`panelId` null) or swaps the open
 * panel showing the unit it `replaces` (followed back through the chain, since the panel shows whichever
 * unit last landed on it). A unit some other unit replaces is never placed: its redraw is. `placed` is
 * every id to record as placed, skipped ones included. `openPanels` maps a unit id to the panel showing it.
 */
export function planPlacement(units: readonly WorkbenchUnit[], placed: unknown,
                              openPanels: ReadonlyMap<string, number>): { steps: UnitPlacement[]; placed: string[] } {
  const todo = unplacedUnits(units, placed)
  const byId = new Map(units.map(u => [u.id, u]))
  const replaced = new Set(units.flatMap(u => (u.replaces ? [u.replaces] : [])))
  const open = new Map(openPanels)
  const steps: UnitPlacement[] = []
  for (const u of todo) {
    if (replaced.has(u.id)) continue
    let panelId: number | null = null
    const seen = new Set<string>()
    for (let r = u.replaces; r && !seen.has(r); r = byId.get(r)?.replaces) {
      seen.add(r)
      const id = open.get(r)
      if (id !== undefined) { panelId = id; open.delete(r); break }
    }
    if (panelId !== null) open.set(u.id, panelId)
    steps.push({ unit: u, panelId })
  }
  return { steps, placed: todo.map(u => u.id) }
}

/** The open panels that show an agent unit, by unit id. */
export function panelsByUnit(panels: readonly { id: number; state: Record<string, unknown> }[]): Map<string, number> {
  const m = new Map<string, number>()
  for (const p of panels) if (typeof p.state.unitId === 'string' && !m.has(p.state.unitId)) m.set(p.state.unitId, p.id)
  return m
}

/** The panel-state fields a unit sets, laid over the canvas's fresh-panel defaults. A summary unit
 *  names its spec; an interactive one its view (`kind`), over that view's own initial state. The
 *  `createdBy` stamp rides along so the panel shows Claude's ✦. The slot `title` becomes the panel's
 *  `heading` (its header): on a board the title is a caption above the slot, here there is none. */
export function unitPanelState(u: WorkbenchUnit, viewInitial?: Record<string, unknown>): Record<string, unknown> {
  const { title, ...st } = { ...(u.state ?? {}) } as Record<string, unknown>
  if (typeof title === 'string' && title) st.heading = title
  const stamp = { unitId: u.id, ...(u.createdBy === undefined ? {} : { createdBy: u.createdBy }) }
  if (u.kind === 'interactive') return { ...(viewInitial ?? {}), ...st, kind: u.ref, ...stamp }
  return { ...st, specId: typeof st.specId === 'string' && st.specId ? st.specId : u.ref, ...stamp }
}

/** A copy the USER makes of a panel (duplicate, show series, send to the Workbench) is theirs: it drops
 *  the agent unit it was placed from, so the agent's redraw lands on the original only. */
export function userCopy<T extends Record<string, unknown>>(state: T): T {
  const { unitId: _unit, ...rest } = state
  return rest as T
}

/** A panel's state after the agent's redraw (`replaces`, always the same plot: the server checks it):
 *  the new unit's settings over fresh defaults. When the redraw named no populations (the server then
 *  gave it the replaced unit's, `inheritedPops`) and its popType is the panel's, the panel keeps the
 *  populations it draws, the user's pick included. Its place and size are the layout's. */
export function redrawState(old: Record<string, unknown>, next: Record<string, unknown>,
                            defaults: Record<string, unknown>, inheritedPops = false): Record<string, unknown> {
  const keep = inheritedPops && Array.isArray(old.sel) && next.popType === old.popType
  return { ...defaults, ...next, ...(keep ? { sel: old.sel } : {}) }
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
  /** Indices (into the panels given) of the plots that go to the board. */
  sent: number[]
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
  const sent: number[] = []
  const kept = panels.filter((p, i) => {
    const view = typeof p.state.kind === 'string' ? p.state.kind : null
    if (view && !onBoard(view)) { skipped.push(view); return false }
    const ok = view !== null || (typeof p.state.specId === 'string' && !!p.state.specId)
    if (ok) sent.push(i)
    return ok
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
      const { heading, kind, unitId: _unit, ...st } = JSON.parse(JSON.stringify(p.state)) as Record<string, unknown>
      if (typeof heading === 'string' && heading) st.title = heading
      contents.push(typeof kind === 'string'
        ? { kind: 'interactive', ref: kind, state: st }
        : { kind: 'summary', ref: String(st.specId), state: st })
    })
  })
  const rest = Object.fromEntries(Object.entries(shared).filter(([k]) => !WORKBENCH_BOOKKEEPING.has(k)))
  return { cols, rows: rows.length, slotAreas, contents, shared: JSON.parse(JSON.stringify(rest)), skipped, sent }
}

/** The log line, toast summary and toast detail for Send to board (composables/useSendToBoard.ts).
 *  `noted`: how many sent plots carry open notes, which stay on the canvas (WORKBENCH_PLAN step 3). */
export function sendToBoardText(b: Pick<BoardFromCanvas, 'contents' | 'skipped'> & { noted?: number }, name: string):
    { log: string; summary: string; detail?: string } {
  const n = b.contents.length
  const plots = `${n} plot${n === 1 ? '' : 's'}`
  const left = b.skipped.length ? ` ${b.skipped.length} stay here: the board has no ${[...new Set(b.skipped)].join(' or ')} plot.` : ''
  if (!n) return { log: `No plots to send.${left}`, summary: 'No plots to send', detail: left.trim() || undefined }
  const noted = b.noted ?? 0
  const notes = noted ? ` ${noted} ha${noted === 1 ? 's' : 've'} open notes, kept here.` : ''
  return { log: `Sent ${plots} to the Analysis board "${name}".${left}${notes}`,
           summary: `Board "${name}" made`, detail: `${plots} · click to open${left}${notes}` }
}
