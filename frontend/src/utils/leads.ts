// Find leads, what its popover, its toast and its Blackboard entry say — pure, from the shapes in utils/leadsApi.ts.
// A lead is something Claude noticed, a maybe could be chance: no line here may read as a proven finding.
// Views: components/FindLeadsButton.vue, components/blackboard/LeadsEntry.vue.
import type { LeadDecisionValue, LeadDropReason, LeadItem, PlotLead, LeadsBlock, LeadsEnd, LeadsMeta, LeadsRunning, LeadsStage, LeadsStatus } from './leadsApi'
import type { ScratchPlotSpec } from '../plots/scratchPlot'
import { wrapLabel } from '../plots/axisLabelFit'

const plural = (n: number, one: string, many = `${one}s`) => `${n} ${n === 1 ? one : many}`

/** "1 lead, 4 maybes" · "No leads" */
export function leadsCountText(leads: number, maybes: number): string {
  if (!leads && !maybes) return 'No leads'
  return [leads ? plural(leads, 'lead') : '', maybes ? plural(maybes, 'maybe') : ''].filter(Boolean).join(', ')
}

// ── The popover ────────────────────────────────────────────────────────────────────────────────────

/** Which state the popover is in. `elsewhere` = the project's run is on another set. */
export type LeadsView = 'running' | 'elsewhere' | 'blocked' | 'ready'
export function leadsView(st: LeadsStatus, setUid: string): LeadsView {
  if (st.running) return st.running.setUid === setUid ? 'running' : 'elsewhere'
  return st.canStart ? 'ready' : 'blocked'
}

/** What puts a block right: the button beside its line, or a few words where the fix is on the page itself. */
export type LeadsFix = { action: 'design' | 'kiwi'; label: string } | { action: null; label: string }
export function leadsFix(reason: LeadsBlock | null): LeadsFix | null {
  switch (reason) {
    case 'noDesign': case 'notConfirmed': case 'noReplicate': case 'tooFewReplicates':
      return { action: 'design', label: 'Open design' }
    case 'busy':     return { action: 'kiwi', label: 'Show Kiwi' }
    case 'noAgent':  return { action: null, label: 'Install it, then reopen this' }
    case 'noImages': return { action: null, label: 'Include images in the table' }
    case 'aiOff':    return { action: null, label: 'Turn it on in Preferences' }
    default:         return null
  }
}

/** The run's steps. `judging` is code between the two turns, so it reads as the second. */
const STEPS: { stages: LeadsStage[]; label: string }[] = [
  { stages: ['finding'], label: 'Look through the set' },
  { stages: ['judging', 'checking'], label: 'Check what else could explain them' },
  { stages: ['asking'], label: 'Ask what could not be tested' },
  { stages: ['writing'], label: 'Write the entry' },
]
export function leadsSteps(stage: LeadsStage): { label: string; state: 'done' | 'now' | 'todo' }[] {
  const at = STEPS.findIndex(s => s.stages.includes(stage))
  return STEPS.map((s, i) => ({ label: s.label, state: i < at ? 'done' : i === at ? 'now' : 'todo' }))
}

/** The groups a run can compare: "Panel: A (5), B (3)", or '' when the design has none. */
export function leadsGroupText(st: LeadsStatus): string {
  return st.group.values.length ? `${st.group.name}: ${st.group.values.map(v => `${v.value} (${v.n})`).join(', ')}` : ''
}

/** How the last run went, when it brought no entry; null when it finished. */
export function leadsLastProblem(st: LeadsStatus): { severity?: 'warn' | 'fail'; text: string; detail?: string } | null {
  const r = st.lastRun
  if (!r || r.state === 'done') return null
  if (r.state === 'failed') return { severity: 'fail', text: 'The last run failed: start it again', detail: r.error || undefined }
  if (r.state === 'interrupted') return { severity: 'warn', text: 'The last run was cut off: start it again' }
  return { text: 'The last run was stopped' }
}

/** The end of a run as a toast; null for one the user stopped. */
export function leadsToast(e: { state: LeadsEnd; setName: string; error: string; counts?: { leads: number; maybes: number } | null }):
  { severity: 'success' | 'error'; summary: string; detail: string } | null {
  if (e.state === 'done') {
    return { severity: 'success', summary: `Find leads: ${e.counts ? leadsCountText(e.counts.leads, e.counts.maybes).replace(/^N/, 'n') : 'finished'} · ${e.setName}`,
             detail: 'Click to open the entry.' }
  }
  return e.state === 'failed'
    ? { severity: 'error', summary: `Find leads failed · ${e.setName}`, detail: `${e.error || 'No reason given'}. Start it again from the set.` } : null
}

/** When the run began, on this browser's clock: the server says how long it has run, so the two clocks needn't agree. */
export const leadsStartedMs = (r: LeadsRunning, now: number): number => now - r.seconds * 1000

// ── The entry ──────────────────────────────────────────────────────────────────────────────────────

export const DROP_REASONS: { value: LeadDropReason; label: string; tip: string }[] = [
  { value: 'known', label: 'Already known', tip: 'True, but not news' },
  { value: 'artefact', label: 'Artefact', tip: 'It comes from the imaging or the analysis' },
  { value: 'notInteresting', label: 'Not interesting', tip: 'It may be true, but it doesn’t matter here' },
]
export const dropReasonLabel = (r?: LeadDropReason): string => DROP_REASONS.find(x => x.value === r)?.label ?? 'Dropped'

export type LeadsFilter = 'all' | LeadDecisionValue
/** The decision filter's chips, each with its count. */
export function leadsFilterOptions(items: LeadItem[]): { value: LeadsFilter; label: string; badge: number }[] {
  const n = (v: LeadDecisionValue) => items.filter(x => x.decision.value === v).length
  return [{ value: 'all', label: 'All', badge: items.length }, { value: 'open', label: 'To decide', badge: n('open') },
          { value: 'claim', label: 'Claims', badge: n('claim') }, { value: 'dropped', label: 'Dropped', badge: n('dropped') }]
}

/** Leads, then maybes, of what the filter lets through; a kind with none is left out. */
export function leadsSections(items: LeadItem[], filter: LeadsFilter): { verdict: 'lead' | 'maybe'; items: LeadItem[] }[] {
  const shown = items.filter(x => filter === 'all' || x.decision.value === filter)
  return (['lead', 'maybe'] as const).map(verdict => ({ verdict, items: shown.filter(x => x.verdict === verdict) })).filter(s => s.items.length)
}

export function pText(p: number | null): string {
  if (p === null || !Number.isFinite(p)) return 'p not computed'
  return p < 0.001 ? 'p < 0.001' : `p = ${Number(p.toPrecision(2))}`
}

/** The line under a finding: how much higher, how many replicates agree, the p that counts every comparison. */
export function leadNumbers(x: LeadItem, replicate: { many: string }): { percent: string; agree: string; p: string } {
  const one = Number.isFinite(x.percent) && x.percent !== null
  return {
    percent: one ? `${Number(x.percent!.toPrecision(2))} % higher` : '',
    agree: `${x.nAgree} of ${x.nReplicates} ${replicate.many} ${x.pairing === 'unpaired' ? 'on their group’s side' : 'agree'}`,
    p: x.pAdjusted === null ? '' : `adjusted ${pText(x.pAdjusted)}`,
  }
}

/** Why an item has no plot to open; '' when it has one. Some of the server's reasons already begin with "No plot". */
export function noPlotText(x: LeadItem): string {
  if (x.plot || !x.plotReason) return ''
  return /^No plot\b/.test(x.plotReason) ? x.plotReason : `No plot to open: ${x.plotReason}`
}

/** Beside an empty claim box: what the plot was opened for. Not the user's claim. */
export const plotLeadText = (l: PlotLead): string => `From a ${l.verdict}: ${l.sentence}`
/** "1 lead, 4 maybes from 69 comparisons and checks" */
export const plotLeadCount = (l: PlotLead): string =>
  `${leadsCountText(l.leads, l.maybes)} from ${plural(l.count, 'comparison or check', 'comparisons and checks')}`

/** "37 comparisons and checks (69 over 3 runs on this set) · sonnet · 2 min" */
export function leadsRunLine(m: LeadsMeta): string {
  return [`${plural(m.countRun, 'comparison or check', 'comparisons and checks')}${m.runs > 1 ? ` (${m.count} over ${m.runs} runs on this set)` : ''}`,
          m.model, `${Math.max(1, Math.round(m.seconds / 60))} min`].join(' · ')
}

/** One dot per replicate and side, the lower side first, a line between the two of a paired one. */
export function leadPlotSpec(x: LeadItem): ScratchPlotSpec {
  const left = new Set(x.replicatesLeftOut)
  // side by side in a small plot, names run into each other: on two lines, and in full where the short forms are alike
  const short = x.sides.map(s => wrapLabel(s, 13)), sides = new Set(short).size === short.length ? short : [...x.sides]
  const measure = wrapLabel(x.measureLabel, 22)
  const extra = (text: string) => 13 * (text.split('\n').length - 1)          // px, for each line after the first
  const data = x.values.filter(v => !left.has(v.replicate))
    .map(v => ({ side: sides[v.side - 1], replicate: v.replicate, value: v.value, tip: `${v.replicate}: ${Number(v.value.toPrecision(3))}` }))
  return {
    version: 1, data,
    marks: [
      ...(x.pairing === 'unpaired' ? [] : [{ mark: 'line', options: { x: 'side', y: 'value', z: 'replicate', strokeOpacity: 0.35 } }]),
      { mark: 'dot', options: { x: 'side', y: 'value', fill: 'side', r: 3.5, fillOpacity: 0.85, title: 'tip', tip: true } },
    ],
    marginLeft: 38 + extra(measure), marginRight: 8, marginBottom: 28 + Math.max(...sides.map(extra)),
    x: { domain: [...sides], label: null, padding: 0.5 },
    y: { label: measure, inset: 6, ticks: 4 },
    color: { domain: [...sides] },
  }
}
