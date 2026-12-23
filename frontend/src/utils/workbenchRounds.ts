// The Workbench's Rounds view (docs/todo/WORKBENCH_ROUNDS_PLAN.md → P1): the agent's units in the order it
// added them, one round per add call. A call stamps every unit it adds with one `at`
// (app/src/workbench_units.jl), so a round is the units sharing an `at`. Newest first, one open at a time
// (an accordion): the newest, until the user opens another; a newer add opens itself again. The others
// fold to one line. What the user opened or hid is layout state, kept in the canvas's persisted `shared`
// bag beside the placed ids; nothing here is deleted.

import { keptFileKind } from './keptAnalysis'
import { formatWhen } from './formatWhen'
import { splitEntrySections } from './blackboardMd'
import type { BlackboardStatus, SectionOutcome } from './blackboardApi'
import type { ThreadRef, WorkbenchUnit } from './workbenchUnits'

/** The `shared` key holding which view the Workbench shows: `canvas` (default) or `rounds`. */
export const VIEW_KEY = 'workbenchView'
/** The `shared` keys holding the open row (`{ key, newest, closed? }`), the open thread (`{ entryId,
 *  newest, closed? }`) and the rounds the user hid (round keys). When each pick lapses: `Pick`. */
export const OPEN_ROW_KEY = 'roundsOpen'
export const OPEN_THREAD_KEY = 'threadOpen'
export const HIDDEN_KEY = 'roundsHidden'
/** Every `shared` key the Rounds view keeps, the retired ones included (an older canvas still has them). */
export const ROUNDS_KEYS: readonly string[] = [VIEW_KEY, OPEN_ROW_KEY, OPEN_THREAD_KEY, HIDDEN_KEY,
  'roundsOpened', 'roundsFolded', 'threadsOpened', 'threadsFolded']

export type WorkbenchView = 'canvas' | 'rounds'
export const workbenchView = (shared: Record<string, unknown>): WorkbenchView =>
  shared[VIEW_KEY] === 'rounds' ? 'rounds' : 'canvas'

/** Leave the Rounds view, for anything that acts on the canvas itself. A canvas already shown is untouched. */
export function showCanvasView(shared: Record<string, unknown>): void {
  if (workbenchView(shared) === 'rounds') shared[VIEW_KEY] = 'canvas'
}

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

/** A section's or an intro's first line, without its `### sNN · ` or `#` marks: what a fold line shows. */
export function headingText(md: string): string {
  const line = md.split('\n').find(l => l.trim()) ?? ''
  return line.replace(/^### [dms][0-9]{2,3} · /, '').replace(/^#+\s*/, '').trim()
}

/** A section's question and the rest: the heading with the quote right under it (the user's ask, as the
 *  agent and the backfill write it), then the verdict. Shown in that order around the figures. */
export function splitQuestion(md: string): [string, string] {
  const lines = md.split('\n')
  let i = 1
  while (i < lines.length && !lines[i]!.trim()) i++
  if (i < lines.length && lines[i]!.startsWith('>')) { while (i < lines.length && lines[i]!.startsWith('>')) i++ }
  else i = 1
  return [lines.slice(0, i).join('\n').trimEnd(), lines.slice(i).join('\n').trim()]
}

/** A folded thread's line: its last section's heading text (the conclusion so far), else its intro. */
export function threadConclusion(th: Thread): string {
  const last = th.sections.at(-1)
  return headingText(last ? last.md : th.intro)
}

// ── Rows: what folds (Decision 2) ──────────────────────────────────────────────────────────────────
// In a thread a row is one section with the rounds that answer it (the mock's question, figures and
// verdict); anywhere else it is one round. One row is open at a time across the whole view, and one
// thread: the accordion keeps the page to the round being looked at.

export interface RoundRow {
  /** A round's key, or `<entryId>#<sectionId>` for a section. */
  key: string
  /** Its newest round's `at`; '' for a section no figure reached. */
  when: string
  rounds: Round[]
  /** The fold line's text: the section's heading, else the figures' titles. */
  title: string
  section?: ThreadSection
}

export const sectionRowKey = (entryId: string, sectionId: string): string => `${entryId}#${sectionId}`

const roundRow = (r: Round): RoundRow => ({ key: r.key, when: r.key, rounds: [r], title: r.units.map(unitTitle).join(' · ') })

/** A thread's rows, newest section first, then its stray rounds. A section whose every round was hidden
 *  is gone with them; one no figure ever reached stays (its text says why). */
export function threadRows(th: Thread, shared: Record<string, unknown>): RoundRow[] {
  const rows = [...th.sections].reverse().flatMap((sec): RoundRow[] => {
    const rounds = shownRounds(sec.rounds, shared)
    if (sec.rounds.length && !rounds.length) return []
    return [{ key: sectionRowKey(th.entry.entryId, sec.id), when: rounds[0]?.key ?? '', rounds, title: headingText(sec.md), section: sec }]
  })
  return [...rows, ...shownRounds(th.stray, shared).map(roundRow)]
}

/** The loose rounds' rows. */
export const looseRows = (loose: readonly Round[], shared: Record<string, unknown>): RoundRow[] =>
  shownRounds(loose, shared).map(roundRow)

/** The row with the newest round, else undefined when none has one. */
export const newestRow = (rows: readonly RoundRow[]): RoundRow | undefined =>
  rows.reduce<RoundRow | undefined>((b, r) => (r.when && (!b || r.when > b.when) ? r : b), undefined)

/** The newest round that could open by default (in an open thread, or loose), hidden ones included: what
 *  a pick is made against. An add to a parked or resolved thread, or a hide, leaves it, so neither
 *  cancels the user's pick. */
export function newestOpenRound(threads: readonly Thread[], loose: readonly Round[]): string {
  const rounds = [...threads.filter(t => t.entry.status === 'open').flatMap(t => [...t.sections.flatMap(s => s.rounds), ...t.stray]), ...loose]
  return rounds.reduce((m, r) => (r.key > m ? r.key : m), '')
}

// A pick: the row or thread the user opened (null: folded), the newest round it was made against, and
// whether its thread was parked or resolved then. A pick made in an open thread lapses when the thread
// closes, so a resolve folds it to its conclusion (Decision 5); one made in a closed thread holds.
interface Pick { id: string | null; newest: string; closed: boolean }
const pickOf = (v: unknown, id: 'key' | 'entryId'): Pick | null => {
  if (!v || typeof v !== 'object') return null
  const o = v as Record<string, unknown>
  const got = o[id]
  return typeof o.newest === 'string' && (got === null || typeof got === 'string')
    ? { id: got, newest: o.newest, closed: o.closed === true } : null
}

/** The open row's key, or null when the user folded it. The user's pick holds until a newer round
 *  arrives (`newest` moves past the one it was made against; `newestOpenRound`, so a hide or an add to a
 *  closed thread never cancels it), or its open thread closes; then, and before any pick, the newest
 *  shown round's row among `candidates` (the rows of open threads and the loose rounds: a parked or
 *  resolved thread never opens by default). */
export function openRowKey(rows: readonly RoundRow[], newest: string, shared: Record<string, unknown>,
                           candidates: readonly RoundRow[] = rows): string | null {
  const pick = pickOf(shared[OPEN_ROW_KEY], 'key')
  if (pick && pick.newest >= newest && (pick.id === null
      || (rows.some(r => r.key === pick.id) && (pick.closed || candidates.some(r => r.key === pick.id))))) return pick.id
  return (newestRow(candidates) ?? candidates[0])?.key ?? null
}
/** `closed`: the row is in a parked or resolved thread. */
export const setOpenRow = (key: string | null, newest: string, closed = false): Record<string, unknown> =>
  ({ [OPEN_ROW_KEY]: { key, newest, ...(closed ? { closed } : {}) } })

/** The open thread's entry id, or null. The user's pick holds as a row's does; else the thread holding
 *  the open row, else the first open one (a parked or resolved thread folds to its conclusion). */
export function openThreadId(threads: readonly Thread[], rowKey: string | null, newest: string,
                             shared: Record<string, unknown>): string | null {
  const pick = pickOf(shared[OPEN_THREAD_KEY], 'entryId')
  if (pick && pick.newest >= newest && (pick.id === null
      || threads.some(t => t.entry.entryId === pick.id && (pick.closed || t.entry.status === 'open')))) return pick.id
  const holding = rowKey === null ? undefined : threads.find(t => t.entry.status === 'open'
    && (rowKey.startsWith(`${t.entry.entryId}#`) || t.stray.some(r => r.key === rowKey)))
  return (holding ?? threads.find(t => t.entry.status === 'open'))?.entry.entryId ?? null
}
/** Opening a thread opens its newest row too, so the thread does not open on a column of fold lines. */
export function setOpenThread(entryId: string | null, firstRow: string | null, newest: string, closed = false): Record<string, unknown> {
  return { [OPEN_THREAD_KEY]: { entryId, newest, ...(closed ? { closed } : {}) },
           ...(entryId && firstRow !== null ? setOpenRow(firstRow, newest, closed) : {}) }
}
