// Find leads (docs/todo/FIND_LEADS_PLAN.md): Claude looks through a set for differences nobody has asked about.
// The shapes and clients of `/api/leads/*` (api/src/leads.jl; the `leads` meta of an entry: api/src/leads/entry.jl).
// Every number here comes from the server's ledger: show it, don't compute another. View logic: utils/leads.ts.
import { getJson, postJson, tryApi } from './api'

export type LeadsBlock = 'aiOff' | 'noAgent' | 'noImages' | 'noDesign' | 'notConfirmed' | 'noReplicate'
  | 'tooFewReplicates' | 'running' | 'busy'
export type LeadsStage = 'finding' | 'judging' | 'checking' | 'asking' | 'writing'
export type LeadsEnd = 'done' | 'stopped' | 'failed' | 'interrupted'

/** What one replicate is: the design's attributes, how many, and the word for one and for many. */
export interface LeadsReplicate { attrs: string[]; name: string; n: number; one: string; many: string }
/** An open warning of the set. It never blocks a run. `images` empty = about the whole set. */
export interface LeadsWarning { source: string; code: string; text: string; action: string; images: string[] }
export interface LeadsRunning {
  runId: string; setUid: string; setName: string; stage: LeadsStage; stopping: boolean
  startedAt: string; seconds: number; count: number; turnId: string; model: string
}
/** An entry's counts, as its Blackboard list row has them. */
export interface LeadsCounts { runId: string; setUid: string; at: string; leads: number; maybes: number; undecided: number }
export interface LeadsStatus {
  canStart: boolean
  reason: LeadsBlock | null
  message: string
  replicate: LeadsReplicate
  group: { attrs: string[]; name: string; values: { value: string; n: number }[] }
  warnings: LeadsWarning[]
  /** the project's run, also when it is on another set */
  running: LeadsRunning | null
  count: number
  runs: number
  lastRun: { runId: string; state: LeadsEnd; startedAt: string; endedAt: string | null; count: number;
             entryId: string | null; error: string } | null
  lastEntry: (LeadsCounts & { entryId: string }) | null
}

export type LeadVerdict = 'lead' | 'maybe' | 'failed'
export type LeadDecisionValue = 'open' | 'claim' | 'dropped'
export type LeadDropReason = 'known' | 'artefact' | 'notInteresting'
export interface LeadDecision { value: LeadDecisionValue; reason?: LeadDropReason; note?: string; at?: string }
/** One finding. Its second side is always the higher one: `sides` = [lower, higher], `effect` >= 0. */
export interface LeadItem {
  id: string
  sentence: string
  why: string
  verdict: LeadVerdict
  measureLabel: string
  sides: [string, string]
  pairing: string
  values: { side: 1 | 2; replicate: string; value: number; n: number }[]
  percent: number | null
  nAgree: number
  nReplicates: number
  p: number | null
  pAdjusted: number | null
  replicatesLeftOut: string[]
  /** a side whose population is on some images only; absent on an entry from before it was recorded */
  fewerImages?: string[]
  notHeldBecause: string[]
  openQuestions: { source: string; at: string; text: string }[]
  /** the plot that shows these numbers, one entry of a board (`openLeadPlot`); null when none can, with why in `plotReason` */
  plot: Record<string, unknown> | null
  plotReason: string
  decision: LeadDecision
  /** the newest claim made from it; absent when there is none */
  claim?: { entryId: string; title: string }
}
/** The lead a board's plot was opened for, on the panel's saved state: what the claim box shows and sends as the claim's source. */
export interface PlotLead { entryId: string; leadId: string; verdict: 'lead' | 'maybe'; sentence: string; leads: number; maybes: number; count: number
  /** what the lead is about, as a claim's scope has it */
  measure: string; populations: string[]; groupAttrs: string[]
  /** the replicate it was counted by */
  attrs: string[] }
export interface LeadsMeta {
  runId: string
  setUid: string
  setName: string
  at: string
  seconds: number
  model: string
  replicate: LeadsReplicate
  count: number
  countRun: number
  runs: number
  distinct: number
  secondLook: { done: boolean; error: string }
  /** what the data lacked, a line each; both absent on an entry from before Claude was asked */
  couldNotTest?: string[]
  gapsAsked?: { done: boolean; error: string }
  /** what the run compared, a pair of populations or groups each; absent on an older entry */
  lookedAt?: { of: string; measures: string[] }[]
  note: string
  leads: LeadItem[]
  notHeld: LeadItem[]
}

/** The `leads` meta of an entry, or undefined when the entry isn't one. */
export function parseLeadsMeta(v: unknown): LeadsMeta | undefined {
  if (!v || typeof v !== 'object') return undefined
  const m = v as Partial<LeadsMeta>
  return Array.isArray(m.leads) && Array.isArray(m.notHeld) && !!m.replicate ? m as LeadsMeta : undefined
}
/** The counts on an entry's list row, or undefined. */
export function parseLeadsCounts(v: unknown): LeadsCounts | undefined {
  if (!v || typeof v !== 'object') return undefined
  const c = v as Partial<LeadsCounts>
  return typeof c.leads === 'number' && typeof c.maybes === 'number' && typeof c.undecided === 'number' ? c as LeadsCounts : undefined
}

/** Null when it can't be read (logged to the rail by utils/api.ts). */
export async function fetchLeadsStatus(projectUid: string, setUid: string, signal?: AbortSignal): Promise<LeadsStatus | null> {
  const r = await tryApi(getJson<LeadsStatus>('/api/leads/status', { query: { projectUid, setUid }, signal }))
  return r.ok ? r.data : null
}
/** The four below throw an `ApiError` with the server's reason. */
export const startLeads = (projectUid: string, setUid: string, model: string) =>
  postJson<{ runId: string; turnId: string; running: LeadsRunning }>('/api/leads/start', { projectUid, setUid, ...(model ? { model } : {}) })
export const stopLeads = (projectUid: string) => postJson<{ ok: boolean }>('/api/leads/stop', { projectUid })
/** `dropped` needs a reason; `open` undoes a decision. */
export const decideLead = (projectUid: string, entryId: string, leadId: string, d: Pick<LeadDecision, 'value' | 'reason' | 'note'>) =>
  postJson<{ ok: boolean; lead: LeadItem }>('/api/leads/decide', {
    projectUid, entryId, leadId, decision: d.value, ...(d.reason ? { reason: d.reason } : {}), ...(d.note ? { note: d.note } : {}) })
/** The board with a lead's own plot: the one an earlier click made while it still shows the lead's values, or a new one. */
export const openLeadPlot = (projectUid: string, entryId: string, leadId: string) =>
  postJson<{ ok: boolean; board: string; created: boolean }>('/api/leads/plot', { projectUid, entryId, leadId })
