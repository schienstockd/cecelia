// The export PDF is built in a Web Worker: a canvas or board with lots of data attaches its plots' CSVs,
// and pdf-lib deflates those synchronously (~0.1 s per MB) — on the main thread that froze the whole GUI
// for a minute. Here, in a real browser, the page must keep ticking while a multi-MB PDF is built, and
// the bytes must still be a PDF carrying the CSV.
import { describe, expect, it } from 'vitest'
import { buildPdfInWorker, type PdfPage } from './pdf'

// a 1×1 transparent PNG, so the slot has an image to embed
const PNG = 'data:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAQAAAC1HAwCAAAAC0lEQVR42mNkYAAAAAYAAjCB0C8AAAAASUVORK5CYII='

function bigCsv(rows: number): string {
  const out: string[] = ['x,y,population']
  for (let i = 0; i < rows; i++) out.push(`${(i * 7919) % 1000.123},${(i * 104729) % 997.5},pop_${i % 7}`)
  return out.join('\n')
}

describe('PDF export off the main thread', () => {
  it('the page keeps running while a PDF with a large CSV attachment is built', async () => {
    const csv = bigCsv(600_000)   // ~15 MB of CSV: seconds of deflate
    const pages: PdfPage[] = [{ title: 'Plots', aspect: 1.4, slots: [{ rect: { x: 0, y: 0, w: 1, h: 1 }, png: PNG, csv, name: 'dots' }] }]
    let longest = 0, last = performance.now(), ticks = 0
    const timer = setInterval(() => { const t = performance.now(); longest = Math.max(longest, t - last); last = t; ticks++ }, 10)
    const t0 = performance.now()
    const bytes = await buildPdfInWorker(pages, null)
    const took = performance.now() - t0
    clearInterval(timer)
    expect(new TextDecoder().decode(bytes.slice(0, 5))).toBe('%PDF-')
    expect(new TextDecoder('latin1').decode(bytes)).toContain('EmbeddedFile')
    // the build itself is long; no single stall of the page may be more than a sliver of it
    expect(took).toBeGreaterThan(500)
    expect(longest).toBeLessThan(250)
    expect(ticks).toBeGreaterThan(took / 50)
  }, 60_000)
})
