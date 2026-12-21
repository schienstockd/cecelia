// The Workbench's Rounds view (docs/todo/WORKBENCH_ROUNDS_PLAN.md → P1): the agent's units in the order it
// added them, one round per add call. A call stamps every unit it adds with one `at`
// (app/src/workbench_units.jl), so a round is the units sharing an `at`. Newest first; the newest two are
// open, older ones fold to one line and open on click. What the user opened, folded or hid is layout
// state, kept in the canvas's persisted `shared` bag beside the placed ids; nothing here is deleted.

import { keptFileKind } from './keptAnalysis'
import { formatWhen } from './formatWhen'
import type { WorkbenchUnit } from './workbenchUnits'

/** The `shared` key holding which view the Workbench shows: `canvas` (default) or `rounds`. */
export const VIEW_KEY = 'workbenchView'
/** The `shared` keys holding the rounds the user opened, folded and hid, by round key. */
export const OPENED_KEY = 'roundsOpened'
export const FOLDED_KEY = 'roundsFolded'
export const HIDDEN_KEY = 'roundsHidden'
export const ROUNDS_KEYS: readonly string[] = [VIEW_KEY, OPENED_KEY, FOLDED_KEY, HIDDEN_KEY]

export type WorkbenchView = 'canvas' | 'rounds'
export const workbenchView = (shared: Record<string, unknown>): WorkbenchView =>
  shared[VIEW_KEY] === 'rounds' ? 'rounds' : 'canvas'

export interface Round {
  /** The add call's `at` (ISO-8601 UTC); a unit with none goes in one round keyed ''. */
  key: string
  units: WorkbenchUnit[]
}

/** Rounds newest first; units inside a round in the order the call listed them. */
export function roundsOf(units: readonly WorkbenchUnit[]): Round[] {
  const by = new Map<string, WorkbenchUnit[]>()
  for (const u of units) {
    const k = typeof u.at === 'string' ? u.at : ''
    const list = by.get(k)
    if (list) list.push(u); else by.set(k, [u])
  }
  // ISO-8601 UTC sorts as text; the undated round goes last
  return [...by.entries()].map(([key, us]) => ({ key, units: us }))
    .sort((a, b) => (a.key === b.key ? 0 : !a.key ? 1 : !b.key ? -1 : a.key < b.key ? 1 : -1))
}

const asSet = (v: unknown) => new Set(Array.isArray(v) ? v.map(String) : [])

/** Is this round open? The newest two are, unless the user folded one; any other the user opened is. */
export function roundOpen(index: number, key: string, shared: Record<string, unknown>): boolean {
  if (asSet(shared[FOLDED_KEY]).has(key)) return false
  return index < 2 || asSet(shared[OPENED_KEY]).has(key)
}

/** The `shared` changes for opening or folding one round: one list gains the key, the other loses it. */
export function setRoundOpen(shared: Record<string, unknown>, key: string, open: boolean): Record<string, string[]> {
  const opened = asSet(shared[OPENED_KEY]), folded = asSet(shared[FOLDED_KEY])
  if (open) { opened.add(key); folded.delete(key) } else { folded.add(key); opened.delete(key) }
  return { [OPENED_KEY]: [...opened], [FOLDED_KEY]: [...folded] }
}

/** The rounds the user has not hidden. Hiding is layout: the units stay in the list and on the server. */
export const shownRounds = (rounds: readonly Round[], shared: Record<string, unknown>): Round[] => {
  const hidden = asSet(shared[HIDDEN_KEY])
  return rounds.filter(r => !hidden.has(r.key))
}

/** A unit's title: the heading the agent gave it, else its file name, else its view or spec. */
export function unitTitle(u: WorkbenchUnit): string {
  const st = u.state ?? {}
  if (typeof st.title === 'string' && st.title) return st.title
  if (typeof st.file === 'string' && st.file) return st.file.split('/').pop() ?? st.file
  return u.ref
}

/** A still figure: a scratch unit whose file is an image. Only these can be compared. */
export const isStill = (u: WorkbenchUnit): boolean =>
  u.kind === 'interactive' && u.ref === 'scratch' && typeof u.state?.file === 'string'
  && keptFileKind(u.state.file) === 'figure'

/** A round's time, as every "when" in the app reads (`formatWhen`). */
export function roundTime(key: string, now: Date = new Date()): string {
  if (!key) return 'Undated'
  const d = new Date(key)
  return Number.isNaN(d.getTime()) ? key : formatWhen(d, now.getTime())
}
