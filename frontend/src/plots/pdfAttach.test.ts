import { describe, it, expect, vi } from 'vitest'

// the reported file: four gate scatters' per-cell CSVs made a 28 MB PDF around 2.4 MB of pictures
const saved: Blob[] = []
vi.mock('./export', async (orig) => ({
  ...(await orig<typeof import('./export')>()),
  downloadBlob: vi.fn((_name: string, blob: Blob) => { saved.push(blob) }),
}))
import { exportTabsToPdf, csvFitsPdf, PDF_ATTACH_MAX_BYTES } from './pdf'

const slot = (name: string, csv: string) => ({ rect: { x: 0, y: 0, w: 0.5, h: 1 }, png: null, csv, name })

describe('PDF data attachments', () => {
  it('counts UTF-8 bytes, not characters', () => {
    expect(csvFitsPdf('a'.repeat(PDF_ATTACH_MAX_BYTES))).toBe(true)
    expect(csvFitsPdf('µ'.repeat(PDF_ATTACH_MAX_BYTES / 2 + 1))).toBe(false)
  })
  it('embeds a summary-sized CSV and leaves a per-cell one out', async () => {
    const small = 'pop,mean\nA,1\n'
    // varied digits, as real per-cell values are — a repeated row would deflate to nothing
    let seed = 1
    const rnd = () => (seed = (seed * 16807) % 2147483647) / 2147483647
    const big = 'x,y,population\n' + Array.from({ length: 30000 }, () => `${rnd()},${rnd()},root`).join('\n')
    const skipped = await exportTabsToPdf([{ title: 'Gating', aspect: 1.4, slots: [slot('summary', small), slot('scatter', big)] }], 'g.pdf')
    expect(skipped).toEqual(['scatter'])
    const bytes = new Uint8Array(await saved[0].arrayBuffer())
    expect(big.length).toBeGreaterThan(PDF_ATTACH_MAX_BYTES)
    expect(bytes.length).toBeLessThan(20_000)       // embedded, the scatter alone deflates to ~500 kB
  })
})
