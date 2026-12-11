// Figure export for a FREE-FLOATING plot canvas (SummaryCanvas, ClusterPlots, GatingPlots): the
// Analysis board's PDF / SVG / CSV export, without the board's grid.
//
// The board measures each grid slot and asks each panel for its picture; a plot canvas already holds
// both answers for every plot — its workspace rect (canvasPanels store, what Share composites from)
// and its exporter (canvasPanelExports, what Share and `get_plot_image` call). So this only reads
// those two stores and hands the board's own writer (plots/figureExport.ts `writeFigure`) the same
// slots. A canvas taller than a sheet is split across pages between rows (`paginateCanvas`).
// No provenance record yet — the board builds its one from slot scopes a floating canvas does not have.

import { ref } from 'vue'
import { useCanvasPanelsStore } from '../stores/canvasPanels'
import { useCanvasPanelExportsStore } from '../stores/canvasPanelExports'
import { paginateCanvas, type CanvasPanelOut } from '../plots/pdf'
import { writeFigure } from '../plots/figureExport'
import { downloadBlob } from '../plots/export'
import { zipTextFiles } from '../utils/zip'
import { waitForPlotsIdle, FIGURE_EXPORT_TIMEOUT_MS } from '../utils/plotReady'
import { useLogStore } from '../stores/log'
import { safeNamePart as safe } from '../utils/batchMovie'

export type CanvasExportKind = 'pdf' | 'svg' | 'pdf+csv' | 'svg+csv' | 'csv'
export const CANVAS_EXPORT_KINDS: { value: CanvasExportKind; label: string }[] = [
  { value: 'pdf', label: 'PDF (raster)' }, { value: 'svg', label: 'SVG (vector)' },
  { value: 'pdf+csv', label: 'PDF + CSV' }, { value: 'svg+csv', label: 'SVG + CSV' }, { value: 'csv', label: 'CSV only' },
]

export interface UseCanvasFigureExportOpts {
  canvasKey: () => string
  panels: () => { id: number }[]
  /** page title, e.g. "Behaviour plots" — also the file name */
  title: () => string
  /** log source tag */
  source?: string
}

export function useCanvasFigureExport(opts: UseCanvasFigureExportOpts) {
  const geomStore = useCanvasPanelsStore()
  const exportStore = useCanvasPanelExportsStore()
  const log = useLogStore()
  const exporting = ref(false)

  async function exportFigure(kind: CanvasExportKind) {
    if (exporting.value) return
    const figure = kind.startsWith('pdf') ? 'pdf' : kind.startsWith('svg') ? 'svg' : null
    const wantCsv = kind.endsWith('csv')
    const source = opts.source ?? 'plots'
    exporting.value = true
    try {
      // a plot still fetching or drawing would land blank in the file (the board's lesson)
      if (!(await waitForPlotsIdle({ timeoutMs: FIGURE_EXPORT_TIMEOUT_MS })))
        log.warn('A plot was still loading — exported as it was.', { source })
      const key = opts.canvasKey()
      const out: CanvasPanelOut[] = []
      for (const p of opts.panels()) {
        const k = `${key}:${p.id}`
        const geom = geomStore.getGeom(k)
        const exporter = exportStore.get(k)
        if (!geom || !exporter) continue
        const extra = exportStore.getExtras(k)
        const png = figure ? await exporter() : null
        const svg = figure === 'svg' ? (await extra?.svg?.()) ?? null : null
        // the PDF carries each plot's data as an attachment (as the board does); CSV-only needs it too
        const csv = figure === 'pdf' || wantCsv ? (await extra?.csv?.()) ?? null : null
        out.push({ geom, slot: { png, svg, csv, name: extra?.name?.() || `plot_${p.id}` } })
      }
      if (!out.length) { log.info('No plots to export.', { source }); return }
      // reading order (rows, then left → right) for file names
      out.sort((a, b) => a.geom.y - b.geom.y || a.geom.x - b.geom.x)
      const title = opts.title()
      const stem = safe(title) || 'plots'
      const pages = figure ? paginateCanvas(out, title) : []
      if (figure && pages.length) {
        const n = await writeFigure(figure, pages, stem, { warn: m => log.warn(m, { source }) })
        log.info(`Exported ${out.length} plot${out.length === 1 ? '' : 's'} to ${figure.toUpperCase()} (${n} page${n === 1 ? '' : 's'}).`, { source })
      }
      if (wantCsv) {
        const files = out.filter(o => o.slot.csv).map((o, i) => ({ name: `${String(i + 1).padStart(2, '0')}_${safe(o.slot.name ?? 'plot')}.csv`, text: o.slot.csv! }))
        if (files.length) {
          downloadBlob(`${stem}_csvs.zip`, zipTextFiles(files))
          log.info(`Exported ${files.length} plot CSV${files.length === 1 ? '' : 's'} → ${stem}_csvs.zip.`, { source })
        } else log.info('No plot data to export.', { source })
      }
    } catch (e) {
      log.error(`Export failed: ${e instanceof Error ? e.message : String(e)}`, { source })
    } finally { exporting.value = false }
  }

  return { exporting, exportFigure }
}
