// The claim recital from the Analysis board (docs/todo/IMAGE_ANALYSIS_RECITAL_PLAN.md → B6). A claim
// is stated from a summary plot: its scope comes from the plot, the checks run at once
// (`POST /api/claim/state`), and the result is a Blackboard entry whose `### sNN` sections are the
// findings. Re-checks (`/api/claim/check`) and the model review (`/api/claim/review`) act on that entry.
// Routes: api/src/routes/claim.jl, api/src/claim_review.jl.
import { postJsonOrNull } from './blackboardApi'
import type { SeriesTarget } from '../plots/types'
import type { QcFinding } from '../lib/qc'
import { parseCategoryLabels, parseReview, type ModelReview, type ReviewItem } from './modelReview'

export type ClaimStage = 'S0' | 'S1' | 'S2'
/** A claim check's finding: a `qc_finding` (the backend builds them so), with its stage, section id
 *  and evidence lifted out of `detail`. */
export interface ClaimFinding extends QcFinding {
  stage: ClaimStage | ''
  sectionId?: string
  evidence: Record<string, unknown>
}
/** One check as a fact: `ok` states what it confirmed, `warn` has findings (`detail.check` = id),
 *  `skipped` says why it didn't run. `tip` is what the check looks at. */
export type ClaimState = 'ok' | 'warn' | 'skipped'
export interface ClaimCheckLine { id: string; category: string; state: ClaimState; text: string; tip: string }
/** What a group of checks is about ("Images", "Same processing"), in reading order. */
export interface ClaimCategory { id: string; label: string; tip: string; state: ClaimState }
/** A model review point and the review — shared with the acquisition check (modelReview.ts). */
export type ClaimReviewItem = ReviewItem
export type ClaimReview = ModelReview
export interface ClaimResult {
  entryId: string
  round: number
  text: string
  findings: ClaimFinding[]
  checks: ClaimCheckLine[]
  categories: ClaimCategory[]
  categoryLabels: Record<string, string>   // every category id → its label, the review's ones included
  ran: string[]
  skipped: Record<string, string>
  review: ClaimReview | null
  closed: string[]
}

/** A board series as the claim checks name a population: segmentation + gate path (`B/qc`). */
export function claimPopRef(s: SeriesTarget): string {
  const p = s.pop.startsWith('/') ? s.pop : `/${s.pop}`
  return `${s.valueName}${p === '/' ? '' : p}`
}

/** The claim scope a summary plot shows, or null when it can't be one: a claim compares populations,
 *  or groups of images by the plot's compare attributes (`groupAttrs`: Panel A vs B), across a SET on
 *  one measure. */
export function claimScopeOf(o: { setUid?: string | null; series: SeriesTarget[]; measure?: string; groupAttrs?: string[] }):
  { setUid: string; populations: string[]; measure: string; groupAttrs: string[] } | null {
  if (!o.setUid || !o.measure || !o.series.length) return null
  const pops = [...new Set(o.series.map(claimPopRef))]
  return { setUid: o.setUid, populations: pops, measure: o.measure, groupAttrs: [...(o.groupAttrs ?? [])] }
}

/** Why a plot has no claim scope (`claimScopeOf` → null), as the greyed-out ✓'s tooltip: what to pick.
 *  '' when it has one. Same wording as the run-sheet (trainingDoc.ts → *Check the claim*). */
export function claimBlockedReason(o: { setUid?: string | null; series: SeriesTarget[]; measure?: string }): string {
  if (!o.setUid) return 'A claim needs a plot across a set'
  const missing = [!o.measure && 'a measure', !o.series.length && 'at least one population'].filter(Boolean)
  return missing.length ? `Pick ${missing.join(' and ')} to state a claim` : ''
}

/** The attribute most likely to name the animal, for the replicate picker's default: an exact
 *  mouse/animal/donor/subject/patient name, else the first one. '' when the set has none. */
export function defaultUnitAttr(attrs: string[]): string {
  const want = /^(mouse|mice|animal|donor|subject|patient|individual)(_?id)?$/i
  return attrs.find(a => want.test(a.trim())) ?? attrs[0] ?? ''
}

/** The replicate picker's first value: what the panel stored, else the set's design replicate (those of
 *  its attributes the set still has), else the attribute most likely to name the animal. */
export function claimUnitsDefault(stored: string[] | null, designReplicate: string[], attrs: string[]): string[] {
  if (stored) return stored
  const fromDesign = designReplicate.filter(a => attrs.includes(a))
  return fromDesign.length ? fromDesign : [defaultUnitAttr(attrs)].filter(Boolean)
}

/** A panel's stored replicate attributes: `claimUnits`, or the single `claimUnit` a panel kept before
 *  a replicate could combine attributes (Mouse × Location). */
export function claimUnitsOf(ui: { claimUnits?: string[]; claimUnit?: string }): string[] | null {
  if (Array.isArray(ui.claimUnits)) return ui.claimUnits
  return ui.claimUnit === undefined ? null : ui.claimUnit ? [ui.claimUnit] : []
}

function parseFinding(v: unknown): ClaimFinding | null {
  if (!v || typeof v !== 'object') return null
  const f = v as Record<string, unknown>
  const d = (f.detail ?? {}) as Record<string, unknown>
  const st = String(d.stage ?? '')
  return {
    level: f.level === 'warn' ? 'warn' : 'info',
    code: String(f.code ?? ''), short: String(f.short ?? ''), long: String(f.long ?? ''), detail: d,
    stage: (st === 'S0' || st === 'S1' || st === 'S2') ? st : '',
    ...(typeof f.sectionId === 'string' ? { sectionId: f.sectionId } : {}),
    evidence: (d.evidence && typeof d.evidence === 'object') ? d.evidence as Record<string, unknown> : {},
  }
}

function parseCheckLine(v: unknown): ClaimCheckLine | null {
  if (!v || typeof v !== 'object') return null
  const l = v as Record<string, unknown>
  return { id: String(l.id ?? ''), category: String(l.category ?? ''), state: parseState(l.state),
           text: String(l.text ?? ''), tip: String(l.tip ?? '') }
}

function parseState(v: unknown): ClaimState { return v === 'warn' || v === 'skipped' ? v : 'ok' }

function parseCategory(v: unknown): ClaimCategory | null {
  if (!v || typeof v !== 'object') return null
  const c = v as Record<string, unknown>
  return { id: String(c.id ?? ''), label: String(c.label ?? ''), tip: String(c.tip ?? ''), state: parseState(c.state) }
}

/** The findings under one check, warnings first. */
export function findingsOf(r: ClaimResult, checkId: string): ClaimFinding[] {
  return r.findings.filter(f => f.detail?.check === checkId)
    .sort((a, b) => (a.level === b.level ? 0 : a.level === 'warn' ? -1 : 1))
}

/** Open problems: the checks' warnings plus the review's observations and questions. */
export function openCount(r: ClaimResult | null): number {
  if (!r) return 0
  return r.findings.filter(f => f.level === 'warn').length + (r.review?.items.length ?? 0)
}

/** A `/api/claim/state` or `/api/claim/check` reply → `ClaimResult`; null when it isn't one. */
export function parseClaimResult(r: Record<string, unknown> | null): ClaimResult | null {
  if (!r || typeof r.entryId !== 'string') return null
  const findings = Array.isArray(r.findings) ? r.findings.map(parseFinding).filter((f): f is ClaimFinding => !!f) : []
  return {
    entryId: r.entryId, round: Number(r.round ?? 1), text: String(r.text ?? ''), findings,
    checks: Array.isArray(r.checks) ? r.checks.map(parseCheckLine).filter((l): l is ClaimCheckLine => !!l) : [],
    categories: Array.isArray(r.categories) ? r.categories.map(parseCategory).filter((c): c is ClaimCategory => !!c) : [],
    categoryLabels: parseCategoryLabels(r.categoryLabels),
    review: parseReview(r.review),
    ran: Array.isArray(r.ran) ? r.ran.map(String) : [],
    skipped: (r.skipped && typeof r.skipped === 'object') ? Object.fromEntries(
      Object.entries(r.skipped as Record<string, unknown>).map(([k, v]) => [k, String(v)])) : {},
    closed: Array.isArray(r.closed) ? r.closed.map(String) : [],
  }
}

/** POST /api/claim/state — state (no `entryId`) or restate a claim. */
export async function stateClaim(body: {
  projectUid: string; setUid: string; populations: string[]; measure: string; unitAttrs: string[]; groupAttrs?: string[]; text: string
  entryId?: string; source?: Record<string, unknown>
}, apiBase = ''): Promise<ClaimResult | null> {
  return parseClaimResult(await postJsonOrNull(`${apiBase}/api/claim/state`, body))
}

/** POST /api/claim/check — re-check against the current record (rewrites the entry only if it changed). */
export async function checkClaim(projectUid: string, entryId: string, apiBase = ''): Promise<ClaimResult | null> {
  return parseClaimResult(await postJsonOrNull(`${apiBase}/api/claim/check`, { projectUid, entryId }))
}

/** POST /api/claim/review — start the model review (a Kiwi turn) on `model`, the one the user picked
 *  for Kiwi; the turn id, or '' when it couldn't. */
export async function reviewClaim(projectUid: string, entryId: string, model: string, apiBase = ''): Promise<string> {
  const r = await postJsonOrNull(`${apiBase}/api/claim/review`, { projectUid, entryId, ...(model ? { model } : {}) })
  return typeof r?.turnId === 'string' ? r.turnId : ''
}
