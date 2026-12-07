import { describe, it, expect, vi, beforeEach } from 'vitest'

const files: string[] = []
vi.mock('./export', async (orig) => ({
  ...(await orig<typeof import('./export')>()),
  downloadBlob: vi.fn((name: string) => { files.push(name) }),
  downloadText: vi.fn((name: string) => { files.push(name) }),
}))
vi.mock('./pdf', async (orig) => ({
  ...(await orig<typeof import('./pdf')>()),
  exportTabsToPdf: vi.fn(async (_p: unknown, name: string) => { files.push(name) }),
}))
import { writeFigure } from './figureExport'
import type { PdfPage } from './pdf'

const page = (title: string): PdfPage => ({ title, aspect: 1.4, slots: [{ rect: { x: 0, y: 0, w: 1, h: 1 }, png: null, svg: '<svg width="10" height="10"/>' }] })

describe('writeFigure — the board and plot-canvas export writer', () => {
  beforeEach(() => { files.length = 0 })
  it('PDF: one file named by the stem, all pages', async () => {
    expect(await writeFigure('pdf', [page('A'), page('B')], 'analysis')).toBe(2)
    expect(files).toEqual(['analysis.pdf'])
  })
  it('SVG: one page → `<title>.svg`; several → a numbered zip', async () => {
    await writeFigure('svg', [page('Behaviour plots')], 'x')
    await writeFigure('svg', [page('P (1/2)'), page('P (2/2)')], 'Behaviour_plots')
    expect(files).toEqual(['Behaviour_plots.svg', 'Behaviour_plots_svgs.zip'])
  })
  it('writes nothing for no pages', async () => {
    expect(await writeFigure('pdf', [], 's')).toBe(0)
    expect(files).toEqual([])
  })
})
