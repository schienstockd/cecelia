// The Chain page's QC band: the cell count per image for each (QC column × value_name) of the selected
// run, through the canonical /api/plot_data (popType=labels, chartType=count) — one request per image
// (no set handle there), so `values` is the per-image count series and `total` their sum.
//
// One pass is columns × value_names × images requests, and during a live run every finished task
// schedules the next pass (ChainModule's `qcRun`, a `debouncedLatest`). So a superseded pass must STOP:
// every request carries the scheduler's `signal` (aborted once the next pass is due), and nothing is
// written once `isCurrent()` is false — not even `loading: false`, which would land on the newer
// pass's table.
import { isAbort, postJson, tryApi } from './api'

export interface QcCount { total?: number; values?: number[]; imageCount?: number; loading?: boolean }
export interface QcCell { key: string; valueName: string }

/** Run one QC pass. `update(key, f)` replaces the table entry for `key` with `f(previous)`. */
export async function runQcPass(projectUid: string, imageIds: readonly string[], cells: readonly QcCell[],
                                { isCurrent, signal, update }: {
                                  isCurrent: () => boolean; signal: AbortSignal
                                  update: (key: string, f: (prev: QcCount | undefined) => QcCount) => void
                                }): Promise<void> {
  for (const { key, valueName } of cells) {
    if (!isCurrent()) return                     // a newer pass owns the table now
    update(key, prev => ({ ...(prev ?? {}), loading: true }))
    let counts: number[]
    try {
      counts = await Promise.all(imageIds.map(async imageUid => {
        // quiet: re-runs as tasks complete during a live run; an image without the output yet counts 0
        const res = await tryApi(postJson<{ series?: { value?: number }[] } | null>('/api/plot_data', {
          projectUid, imageUid, popType: 'labels', chartType: 'count',
          series: [{ valueName, pop: '/labels' }],
        }, { quiet: true, signal }))
        if (!res.ok) return 0
        return (res.data?.series ?? []).reduce((a, s) => a + Number(s.value ?? 0), 0)
      }))
    } catch (e) {
      if (isAbort(e) || !isCurrent()) return     // superseded: the newer pass writes this cell
      update(key, () => ({ loading: false }))
      continue
    }
    if (!isCurrent()) return
    update(key, () => ({
      loading: false, imageCount: imageIds.length, values: counts, total: counts.reduce((a, b) => a + b, 0),
    }))
  }
}
