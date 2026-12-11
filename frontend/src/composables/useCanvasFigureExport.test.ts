import { describe, it, expect, beforeEach, vi } from 'vitest'
import { setActivePinia, createPinia } from 'pinia'

const pdfCalls: { pages: { title: string; slots: { name?: string; csv?: string | null }[] }[]; filename: string }[] = []
vi.mock('../plots/pdf', async (orig) => ({
  ...(await orig<typeof import('../plots/pdf')>()),
  exportTabsToPdf: vi.fn(async (pages, filename) => { pdfCalls.push({ pages, filename }); return [] }),
}))
const blobs: string[] = []
vi.mock('../plots/export', async (orig) => ({
  ...(await orig<typeof import('../plots/export')>()),
  downloadBlob: vi.fn((name: string) => { blobs.push(name) }),
  downloadText: vi.fn((name: string) => { blobs.push(name) }),
}))
const logged: string[] = []
vi.mock('../stores/log', () => ({ useLogStore: () => ({
  info: (m: string) => logged.push(m), warn: (m: string) => logged.push(m), error: (m: string) => logged.push(`ERR ${m}`) }) }))
vi.mock('../utils/plotReady', () => ({ waitForPlotsIdle: vi.fn(async () => true), FIGURE_EXPORT_TIMEOUT_MS: 1 }))

import { useCanvasFigureExport } from './useCanvasFigureExport'
import { useCanvasPanelsStore } from '../stores/canvasPanels'
import { useCanvasPanelExportsStore } from '../stores/canvasPanelExports'

// a 3-column tiled canvas of `n` plots, registered the way SummaryPanel registers itself
function seed(key: string, n: number) {
  const geom = useCanvasPanelsStore(), ex = useCanvasPanelExportsStore()
  const panels: { id: number }[] = []
  for (let i = 0; i < n; i++) {
    const id = 100 + i
    panels.push({ id })
    geom.setGeom(`${key}:${id}`, { x: 8 + (i % 3) * 365, y: 8 + Math.floor(i / 3) * 328, w: 357, h: 320 })
    ex.register(`${key}:${id}`, async () => `data:image/png;base64,P${i}`,
      { csv: async () => `m,${i}`, name: () => `plot${i}` })
  }
  return panels
}

describe('useCanvasFigureExport', () => {
  beforeEach(() => { setActivePinia(createPinia()); pdfCalls.length = 0; blobs.length = 0 })

  it('writes the canvas as split PDF pages, each plot carrying its CSV, in reading order', async () => {
    const panels = seed('summary:behaviourAnalysis:S', 21).reverse()   // store order ≠ screen order
    const { exportFigure, exporting } = useCanvasFigureExport({ canvasKey: () => 'summary:behaviourAnalysis:S', panels: () => panels, title: () => 'Behaviour plots' })
    await exportFigure('pdf')
    expect(exporting.value).toBe(false)
    expect(logged.filter(m => m.startsWith('ERR'))).toEqual([])
    expect(pdfCalls).toHaveLength(1)
    const { pages, filename } = pdfCalls[0]
    expect(filename).toBe('Behaviour_plots.pdf')
    expect(pages.map(p => p.title)).toEqual(['Behaviour plots (1/2)', 'Behaviour plots (2/2)'])
    expect(pages[0].slots.slice(0, 3).map(s => s.name)).toEqual(['plot0', 'plot1', 'plot2'])
    expect(pages.flatMap(p => p.slots).every(s => !!s.csv)).toBe(true)
  })

  it('CSV only zips one file per plot and writes no figure', async () => {
    const panels = seed('k', 4)
    const { exportFigure } = useCanvasFigureExport({ canvasKey: () => 'k', panels: () => panels, title: () => 'Gating plots (flow)' })
    await exportFigure('csv')
    expect(pdfCalls).toHaveLength(0)
    expect(blobs).toEqual(['Gating_plots_flow_csvs.zip'])
  })

  it('skips a panel with no geometry or exporter instead of failing the export', async () => {
    const panels = [...seed('k', 2), { id: 999 }]
    const { exportFigure } = useCanvasFigureExport({ canvasKey: () => 'k', panels: () => panels, title: () => 'P' })
    await exportFigure('pdf')
    expect(pdfCalls[0].pages.flatMap(p => p.slots)).toHaveLength(2)
  })
})
