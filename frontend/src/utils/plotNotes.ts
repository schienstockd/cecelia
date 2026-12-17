// Notes on a canvas plot ("stickies", docs/todo/WORKBENCH_PLAN.md → Step 3): what a panel's badge shows,
// from the list `GET /api/blackboard/plot-notes` returns (api/src/blackboard_plot_notes.jl).
//
// A note anchors to a panel (`plotId` = its persist key, `<canvasKey>:<panelId>`) or to an agent unit
// (`unitId`): the agent may note a unit before any page placed it. A panel shows its own notes and those
// on the unit it shows, followed back through the unit's redraws (`replaces`), since a redraw hands the
// panel the new unit's id.

import { BLACKBOARD_STATUSES, type BlackboardStatus } from './blackboardApi'
import { parseAuthorStamp, type AuthorStamp } from './authorStamp'

export interface PlotNote {
  entryId: string
  text: string
  status: BlackboardStatus
  plotId?: string
  unitId?: string
  setUid?: string
  createdBy?: AuthorStamp
  createdAt?: string
}

/** Most characters a note may have (the server refuses more). */
export const PLOT_NOTE_MAX = 140

/** Parse the route's reply, dropping anything that is not a note. */
export function parsePlotNotes(raw: unknown): PlotNote[] {
  const list = (raw as { notes?: unknown } | null)?.notes
  if (!Array.isArray(list)) return []
  const str = (v: unknown) => (typeof v === 'string' && v ? v : undefined)
  return list.flatMap((r): PlotNote[] => {
    if (!r || typeof r !== 'object') return []
    const n = r as Record<string, unknown>
    if (typeof n.entryId !== 'string' || typeof n.text !== 'string') return []
    if (!BLACKBOARD_STATUSES.includes(n.status as BlackboardStatus)) return []
    return [{ entryId: n.entryId, text: n.text, status: n.status as BlackboardStatus,
              plotId: str(n.plotId), unitId: str(n.unitId), setUid: str(n.setUid),
              createdBy: parseAuthorStamp(n.createdBy), createdAt: str(n.createdAt) }]
  })
}

/** A unit and every unit it redraws, newest first (`replaces` maps a unit to the one it replaced). */
export function unitChain(unitId: string | undefined, replaces: Readonly<Record<string, string>>): string[] {
  const out: string[] = []
  for (let u = unitId; u && !out.includes(u); u = replaces[u]) out.push(u)
  return out
}

/** The notes a panel shows: on its plotId, or on its unit or one the unit redraws. Open first, then the
 *  rest, newest first within each (the route's order). */
export function notesForPanel(notes: readonly PlotNote[], plotId: string, chain: readonly string[]): PlotNote[] {
  const units = new Set(chain)
  const mine = notes.filter(n => n.plotId === plotId || (!!n.unitId && units.has(n.unitId)))
  return [...mine.filter(n => n.status === 'open'), ...mine.filter(n => n.status !== 'open')]
}

/** Is this note Claude's? */
export const isClaudeNote = (n: PlotNote): boolean => n.createdBy?.via === 'claude'

/** Text the add box would send: trimmed, empty or over the cap is nothing to send. */
export function noteToSend(text: string): string | null {
  const t = text.trim()
  return t && t.length <= PLOT_NOTE_MAX ? t : null
}

/** Which unit each of a canvas's panels shows, keyed by plotId (`<canvasKey>:<panelId>`). */
export function panelUnitIds(canvasKey: string, panels: readonly { id: number; state: Record<string, unknown> }[]): Record<string, string> {
  const out: Record<string, string> = {}
  for (const p of panels) {
    const u = p.state?.unitId
    if (typeof u === 'string' && u) out[`${canvasKey}:${p.id}`] = u
  }
  return out
}

/** The redraw links of a set of units: a unit's id → the unit it replaces. */
export function replacesOf(units: readonly { id: string; replaces?: string }[]): Record<string, string> {
  const out: Record<string, string> = {}
  for (const u of units) if (u.replaces) out[u.id] = u.replaces
  return out
}
