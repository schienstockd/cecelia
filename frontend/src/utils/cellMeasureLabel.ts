// THE display label of a per-cell obs measure, `<ns>.cell.<measure>[#<suffix>]`
// (`flow.cell.edge_dist#regions.loc`, `live.cell.min_distance#flow.T_qc`, `live.cell.hmm.state.movement_3`).
//
// WHY. The `flow.`/`live.` namespace no longer means "flow-gated" vs "live": a per-cell annotation task
// banks under `live.` when its source populations are TRACKED, else `flow.` (`pop_namespace`,
// app/src/gating/popmanager/mixed_resolution.jl). The stored names stay as they are — the re-track drop,
// the picker filters, claim checks and run identity all read that prefix — so only the DISPLAY changes:
// the measure reads in words, the target / run name follows, and a tracked spatial measure carries a
// short `(tracked)` tag (the only place the distinction tells two otherwise identical rows apart).
// Speed / HMM / window measures are tracked by definition, so they carry no tag.
//
// DISPLAY ONLY: values in params, gates and plots stay the raw column; an unknown column reads raw.

/** Which picker family a cell measure belongs to (`measureGroups`). */
export type CellMeasureKind = 'spatial' | 'behaviour'

// `<ns>.cell.<measure>[#<suffix>]` — `ns` as Julia's `contact_col_regex` (`[A-Za-z]+`)
const CELL_COL = /^([A-Za-z]+)\.cell\.([^#]+)(?:#(.+))?$/
// a contact target is `<ns>.<pop path>` (`_contact_target`, contact_targets.jl) — the namespace is noise
const TARGET_NS = /^(?:flow|live)\./

interface Rule { kind: CellMeasureKind; label: string; joiner?: ' ' | ' · '; target?: boolean }

// measure (the part between `.cell.` and `#`) → its words. `joiner` ' ' reads as a phrase
// ("Distance to T"), the default ' · ' as name · run. `target`: the suffix is a contact target.
const RULES: Record<string, Rule> = {
  'contact':            { kind: 'spatial', label: 'Contact', target: true },
  'min_distance':       { kind: 'spatial', label: 'Distance to', joiner: ' ', target: true },
  'contact_id':         { kind: 'spatial', label: 'Contact ID', target: true },
  'approach':           { kind: 'spatial', label: 'Approach', target: true },
  'contained_by':       { kind: 'spatial', label: 'Enclosed by', joiner: ' ', target: true },
  'contains_n':         { kind: 'spatial', label: 'Contains', target: true },
  'edge_dist':          { kind: 'spatial', label: 'Edge distance' },
  'inside':             { kind: 'spatial', label: 'Inside' },
  'is.aggregate':       { kind: 'spatial', label: 'Aggregated' },
  'is.isolated':        { kind: 'spatial', label: 'Isolated' },
  'aggregate.id':       { kind: 'spatial', label: 'Aggregate ID' },
  'aggregate.event_id': { kind: 'spatial', label: 'Aggregate event ID' },
  'aggregate.frames':   { kind: 'spatial', label: 'Aggregate frames' },
  'aggregate.preceded': { kind: 'spatial', label: 'Aggregate preceded' },
  'speed':              { kind: 'behaviour', label: 'Speed' },
  'angle':              { kind: 'behaviour', label: 'Angle' },
  'window.speed':       { kind: 'behaviour', label: 'Window speed' },
  'window.displacement': { kind: 'behaviour', label: 'Window displacement' },
  'window.straightness': { kind: 'behaviour', label: 'Window straightness' },
}
// measures whose run name is a dotted tail rather than a `#` suffix (`hmm.state.<colName>`)
const TAIL_RULES: { prefix: string; label: string }[] = [
  { prefix: 'hmm.state.', label: 'HMM state' },
  { prefix: 'hmm.transitions.', label: 'HMM transitions' },
]

export interface CellMeasure {
  /** the display label, tag included */
  label: string
  kind: CellMeasureKind
  /** banked under `live.` — computed over tracked cells */
  tracked: boolean
}

/** A per-cell measure column read for display, or null when it is not one this rule knows. */
export function parseCellMeasure(col: string): CellMeasure | null {
  const m = CELL_COL.exec(col)
  if (!m) return null
  const [, ns, measure, suffix] = m as unknown as [string, string, string, string | undefined]
  const tracked = ns === 'live'
  const rule = RULES[measure]
  if (rule) {
    const run = suffix ? (rule.target ? suffix.replace(TARGET_NS, '') : suffix) : ''
    const base = run ? `${rule.label}${rule.joiner ?? ' · '}${run}` : rule.label
    // tracked only tells rows apart for spatial measures; behaviour is always tracked
    const label = tracked && rule.kind === 'spatial' ? `${base} (tracked)` : base
    return { label, kind: rule.kind, tracked }
  }
  if (suffix) return null
  for (const t of TAIL_RULES) {
    if (measure.startsWith(t.prefix) && measure.length > t.prefix.length)
      return { label: `${t.label} · ${measure.slice(t.prefix.length)}`, kind: 'behaviour', tracked }
  }
  return null
}

/** The display label of a column: a known cell measure in words, anything else unchanged. */
export const cellMeasureLabel = (col: string): string => parseCellMeasure(col)?.label ?? col

/** The picker family of a known cell measure, else null. */
export const cellMeasureKind = (col: string): CellMeasureKind | null => parseCellMeasure(col)?.kind ?? null

/** A tooltip for a labelled column: the raw stored name, or '' when the label already is it. */
export const rawNameTip = (col: string, label: string): string => (label !== col ? col : '')
