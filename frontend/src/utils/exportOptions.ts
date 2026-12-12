// The format lists the shared export control (components/ExportMenu.vue) offers — one wording everywhere.
import type { ExportOption } from '../components/ExportMenu.vue'

const FORMAT_LABEL: Record<string, string> = { csv: 'Data (CSV)', png: 'Image (PNG)', svg: 'Image (SVG)' }
/** A single plot's own export: its data, or its picture. */
export const PLOT_EXPORT_OPTIONS: ExportOption[] = ['csv', 'png', 'svg'].map(v => ({ value: v, label: FORMAT_LABEL[v] }))
/** The options for a view that declares its own formats (`exportFormats`), in its order. */
export function plotExportOptions(formats: string[]): ExportOption[] {
  return formats.map(f => ({ value: f, label: FORMAT_LABEL[f] ?? f }))
}
/** A board's or a plot canvas's export: the figure as laid out, its plots' data, or both in one pass. */
export const FIGURE_EXPORT_OPTIONS: ExportOption[] = [
  { value: 'pdf', label: 'PDF (raster)' }, { value: 'svg', label: 'SVG (vector)' },
  { value: 'pdf+csv', label: 'PDF + CSV' }, { value: 'svg+csv', label: 'SVG + CSV' }, { value: 'csv', label: 'CSV only' },
]
/** The Analysis board adds what only a board has: its parameters, legends and a Methods draft. */
export const BOARD_EXPORT_OPTIONS: ExportOption[] = [...FIGURE_EXPORT_OPTIONS,
  { value: 'params', label: 'Parameters (CSV)' }, { value: 'legends', label: 'Legends' }, { value: 'methods', label: 'Methods (draft)' }]
