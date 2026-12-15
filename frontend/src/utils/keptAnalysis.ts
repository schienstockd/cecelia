// The Workbench's Kept analysis unit (docs/todo/WORKBENCH_PLAN.md → Units): one kept analysis run
// (`<project>/analyses/<name>/<run>/`, docs/CUSTOM_MODULES.md → *Kept analyses*) as its tables and
// figures. The run is listed by `GET /api/notebooks` (`keptAnalyses`); each file is served by
// `GET /api/analyses/file`, which reads only what the run's `_run.json` lists.

import { parseTable } from './attrTable'

/** A kept run as `GET /api/notebooks` lists it (`Cecelia.kept_analysis_runs`). */
export interface KeptRun {
  name: string; run: string; outDir: string; finished: boolean
  images?: string[]; files?: string[]; at?: string
  sha256?: string   // the code it ran (the run log's source stamp), when the log still has it
}

export type KeptFileKind = 'plot' | 'figure' | 'table' | 'other'

const FIGURE_EXT = new Set(['png', 'svg', 'jpg', 'jpeg', 'gif', 'webp'])
const TABLE_EXT = new Set(['csv', 'tsv'])

/** What a run's file is, by its extension: a figure is shown, a table previewed, anything else listed. */
export function keptFileKind(file: string): KeptFileKind {
  if (file.toLowerCase().endsWith('.plot.json')) return 'plot'   // a Plot spec (plots/scratchPlot.ts)
  const ext = file.split('.').pop()?.toLowerCase() ?? ''
  return FIGURE_EXT.has(ext) ? 'figure' : TABLE_EXT.has(ext) ? 'table' : 'other'
}

/** The run's files worth showing first: figures, then tables, then the rest, each in listed order. */
export function keptShownFiles(files: readonly string[]): string[] {
  const rank: Record<KeptFileKind, number> = { plot: 0, figure: 1, table: 2, other: 3 }
  return files.map((f, i) => ({ f, i })).sort((a, b) =>
    rank[keptFileKind(a.f)] - rank[keptFileKind(b.f)] || a.i - b.i).map(x => x.f)
}

/** The URL a run's file is served at. */
export const keptFileUrl = (projectUid: string, r: { name: string; run: string }, file: string): string =>
  `/api/analyses/file?${new URLSearchParams({ projectUid, name: r.name, run: r.run, file })}`

/**
 * The first `maxRows` data rows of a CSV / TSV, with its header — `parseTable` (utils/attrTable.ts, RFC
 * 4180) cut short for a preview. A row of missing values stays a row. `more` = rows past the cut.
 */
export function previewTable(text: string, sep: ',' | '\t' = ',', maxRows = 50):
    { header: string[]; rows: string[][]; more: number } {
  const t = parseTable(text, sep, true)
  if (!t) return { header: [], rows: [], more: 0 }
  return { header: t.header, rows: t.rows.slice(0, maxRows), more: Math.max(0, t.rows.length - maxRows) }
}

/** The URL a file in the agent's scratch is served at; `file` is relative to `<project>/scratch/`
 *  (`GET /api/scratch/file`, the Workbench's Scratch unit — docs/todo/SCRATCH_VIEWS_PLAN.md → S1).
 *  With `sha256` (the unit's), only that version is served: a file rewritten since is a 404. */
export const scratchFileUrl = (projectUid: string, file: string, sha256?: string): string =>
  `/api/scratch/file?${new URLSearchParams({ projectUid, file, ...(sha256 ? { sha256 } : {}) })}`
