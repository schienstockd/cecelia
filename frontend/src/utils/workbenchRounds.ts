// The Workbench's Rounds view (docs/todo/WORKBENCH_ROUNDS_PLAN.md → P1): the agent's units in the order it
// added them, one round per add call. A call stamps every unit it adds with one `at`
// (app/src/workbench_units.jl), so a round is the units sharing an `at`. Newest first; the newest two are
// open, older ones fold to one line and open on click. What the user opened, folded or hid is layout
// state, kept in the canvas's persisted `shared` bag beside the placed ids; nothing here is deleted.

import { keptFileKind } from './keptAnalysis'
import { formatWhen } from './formatWhen'
import { splitEntrySections } from './blackboardMd'
import type { BlackboardStatus, SectionOutcome } from './blackboardApi'
import type { ThreadRef, WorkbenchUnit } from './workbenchUnits'

/** The `shared` key holding which view the Workbench shows: `canvas` (default) or `rounds`. */
export const VIEW_KEY = 'workbenchView'
/** The `shared` keys holding the rounds the user opened, folded and hid, by round key. */
export const OPENED_KEY = 'roundsOpened'
export const FOLDED_KEY = 'roundsFolded'
export const HIDDEN_KEY = 'roundsHidden'
/** The `shared` keys holding the threads the user opened or folded, by entry id. */
export const THREADS_OPENED_KEY = 'threadsOpened'
export const THREADS_FOLDED_KEY = 'threadsFolded'
/** Every `shared` key the Rounds view keeps. */
export const ROUNDS_KEYS: readonly string[] = [VIEW_KEY, OPENED_KEY, FOLDED_KEY, HIDDEN_KEY, THREADS_OPENED_KEY, THREADS_FOLDED_KEY]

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

// ── Threads (P2): a round answers one section of a Blackboard entry ────────────────────────────────
// An add that named an entry and a section (`add_to_canvas` entry + section, checked by the server) puts
// its round under that section; the question, verdict and outcome are the entry's own text and marks.
// Rounds naming no entry, or one since deleted, are loose.

/** What the view needs of an entry: the list's summary plus the live text. */
export interface ThreadEntry {
  entryId: string; title: string; status: BlackboardStatus; updatedAt: string; content: string
  sectionOutcomes?: Record<string, SectionOutcome>
  agentRun?: boolean                // a run record: a Bad mark needs a cause
}
export interface ThreadSection { id: string; md: string; rounds: Round[] }
export interface Thread {
  entry: ThreadEntry
  /** The text before the first section (what the thread is about). */
  intro: string
  /** In the entry's order; a section no round named has none ("no figures reached the Workbench"). */
  sections: ThreadSection[]
  /** Rounds naming a section the text no longer has (the user removed it). */
  stray: Round[]
  /** The newest round's `at`, else the entry's last change: what orders threads. */
  latest: string
}

const STATUS_RANK: Record<BlackboardStatus, number> = { open: 0, parked: 1, resolved: 2 }

/** A unit's thread: its own entry and section if that entry still exists, else its newest link whose
 *  entry does; null when neither does (a deleted entry is no thread). Mirrors `workbench_unit_thread`. */
export function unitThread(u: WorkbenchUnit, exists: (entry: string) => boolean): ThreadRef | null {
  if (u.entry && exists(u.entry)) return { entry: u.entry, section: u.section ?? '' }
  for (const l of [...(u.links ?? [])].reverse()) if (exists(l.entry)) return l
  return null
}

/** Every entry a unit may belong to (its own and its links'): the ones to load. */
export const unitEntryIds = (u: WorkbenchUnit): string[] =>
  [...(u.entry ? [u.entry] : []), ...(u.links ?? []).map(l => l.entry)]

/** The thread a round belongs to: its first unit's that has one (`unitThread`: its own entry, else a
 *  backfill's link). One add names one thread for all its units, and a backfill links them all alike. */
const entryOf = (r: Round, exists: (entry: string) => boolean): ThreadRef | null => {
  for (const u of r.units) {
    const t = unitThread(u, exists)
    if (t) return t
  }
  return null
}

/** Threads (open first, then parked, then resolved; newest activity first in each) and the loose rounds. */
export function threadsOf(units: readonly WorkbenchUnit[], entries: ReadonlyMap<string, ThreadEntry>):
    { threads: Thread[]; loose: Round[] } {
  const by = new Map<string, Thread>()
  const loose: Round[] = []
  for (const r of roundsOf(units)) {
    const ref = entryOf(r, e => entries.has(e))
    const e = ref ? entries.get(ref.entry) : undefined
    if (!ref || !e) { loose.push(r); continue }
    let th = by.get(e.entryId)
    if (!th) {
      const parts = splitEntrySections(e.content)
      const firstSec = parts.findIndex(p => p.kind === 'section')
      th = { entry: e, stray: [], latest: '',
             intro: parts.slice(0, firstSec < 0 ? parts.length : firstSec).map(p => p.md).join('\n\n').trim(),
             sections: parts.flatMap(p => (p.kind === 'section' ? [{ id: p.id, md: p.md, rounds: [] as Round[] }] : [])) }
      by.set(e.entryId, th)
    }
    const sec = th.sections.find(s => s.id === ref.section)
    if (sec) sec.rounds.push(r); else th.stray.push(r)
    if (r.key > th.latest) th.latest = r.key
  }
  const threads = [...by.values()]
  for (const th of threads) if (!th.latest) th.latest = th.entry.updatedAt
  threads.sort((a, b) => STATUS_RANK[a.entry.status] - STATUS_RANK[b.entry.status]
    || (a.latest === b.latest ? 0 : a.latest < b.latest ? 1 : -1))
  return { threads, loose }
}

/** An open thread is open; a parked or resolved one folds to its conclusion. The user's pick wins. */
export function threadOpen(th: Thread, shared: Record<string, unknown>): boolean {
  if (asSet(shared[THREADS_FOLDED_KEY]).has(th.entry.entryId)) return false
  return th.entry.status === 'open' || asSet(shared[THREADS_OPENED_KEY]).has(th.entry.entryId)
}
export function setThreadOpen(shared: Record<string, unknown>, entryId: string, open: boolean): Record<string, string[]> {
  const opened = asSet(shared[THREADS_OPENED_KEY]), folded = asSet(shared[THREADS_FOLDED_KEY])
  if (open) { opened.add(entryId); folded.delete(entryId) } else { folded.add(entryId); opened.delete(entryId) }
  return { [THREADS_OPENED_KEY]: [...opened], [THREADS_FOLDED_KEY]: [...folded] }
}

/** A folded thread's line: its last section's heading text (the conclusion so far), else its intro. */
export function threadConclusion(th: Thread): string {
  const last = th.sections.at(-1)
  const md = last ? last.md : th.intro
  const line = md.split('\n').find(l => l.trim()) ?? ''
  return line.replace(/^### [dms][0-9]{2,3} · /, '').replace(/^#+\s*/, '').trim()
}
