// The export PDF is built in a Web Worker: a canvas or board with lots of data attaches its plots' CSVs,
// and pdf-lib deflates those synchronously (~0.1 s per MB) — on the main thread that froze the whole GUI
// for a minute. Here, in a real browser, the page must keep ticking while a multi-MB PDF is built, and
// the bytes must still be a PDF carrying the CSV.
import { describe, expect, it } from 'vitest'
import { buildPdfInWorker, csvFitsPdf, type PdfPage } from './pdf'

// a 1×1 transparent PNG, so the slot has an image to embed
const PNG = 'data:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAQAAAC1HAwCAAAAC0lEQVR42mNkYAAAAAYAAjCB0C8AAAAASUVORK5CYII='

function bigCsv(rows: number): string {
  const out: string[] = ['x,y,population']
  for (let i = 0; i < rows; i++) out.push(`${(i * 7919) % 1000.123},${(i * 104729) % 997.5},pop_${i % 7}`)
  return out.join('\n')
}

describe('PDF export off the main thread', () => {
  it('the page keeps running while a PDF with many CSV attachments is built', async () => {
    // 16 plots, each just under the per-plot attachment cap (~0.9 MB): ~14 MB to deflate, seconds of work
    const slots = Array.from({ length: 16 }, (_, i) => {
      const csv = bigCsv(32_000 + i)
      expect(csvFitsPdf(csv)).toBe(true)
      return { rect: { x: (i % 4) / 4, y: Math.floor(i / 4) / 4, w: 0.25, h: 0.25 }, png: PNG, csv, name: `plot_${i}` }
    })
    const pages: PdfPage[] = [{ title: 'Plots', aspect: 1.4, slots }]
    let longest = 0, last = performance.now(), ticks = 0
    const timer = setInterval(() => { const t = performance.now(); longest = Math.max(longest, t - last); last = t; ticks++ }, 10)
    const t0 = performance.now()
    const { bytes, notEmbedded } = await buildPdfInWorker(pages, null)
    const took = performance.now() - t0
    clearInterval(timer)
    expect(notEmbedded).toEqual([])
    expect(new TextDecoder().decode(bytes.slice(0, 5))).toBe('%PDF-')
    expect(new TextDecoder('latin1').decode(bytes)).toContain('EmbeddedFile')
    // the build itself is long; no single stall of the page may be more than a sliver of it
    expect(took).toBeGreaterThan(500)
    expect(longest).toBeLessThan(250)
    expect(ticks).toBeGreaterThan(took / 50)
  }, 60_000)
})
