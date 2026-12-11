// Multipage PDF export — the main-thread entry. The layout and the pdf-lib build live in `pdfBuild.ts`
// (pure, DOM-free); `exportTabsToPdf` runs that build in a Web Worker (`pdf.worker.ts`) so the GUI stays
// live while a big export is written, then downloads the result. Where Worker is missing (unit tests)
// it builds in-thread.
import { downloadBlob } from './export'
import { buildPdfBytes, type BuiltPdf, type PdfPage } from './pdfBuild'
import type { ProvenanceRecord } from '../utils/boardProvenance'
import type { PdfWorkerReply } from './pdf.worker'

export * from './pdfBuild'

/** The PDF bytes, built in a Web Worker so the page stays live (in-thread where Worker is missing). */
export function buildPdfInWorker(pages: PdfPage[], provenance: ProvenanceRecord | null): Promise<BuiltPdf> {
  if (typeof Worker === 'undefined') return buildPdfBytes(pages, provenance)
  return new Promise((resolve, reject) => {
    const w = new Worker(new URL('./pdf.worker.ts', import.meta.url), { type: 'module' })
    const done = () => w.terminate()
    w.onmessage = (e: MessageEvent<PdfWorkerReply>) => {
      done()
      if (e.data.ok) resolve(e.data.pdf)
      else reject(new Error(e.data.error))
    }
    w.onerror = e => { done(); reject(new Error(e.message || 'PDF worker failed')) }
    // pages are plain data (PNG data URLs + CSV text): structured-cloned, no DOM objects
    w.postMessage({ pages, provenance })
  })
}

/** Build and download the PDF; returns the names of plots whose data was too large to embed. */
export async function exportTabsToPdf(pages: PdfPage[], filename = 'analysis.pdf', provenance?: ProvenanceRecord | null): Promise<string[]> {
  const { bytes, notEmbedded } = await buildPdfInWorker(pages, provenance ?? null)
  downloadBlob(filename, new Blob([bytes as unknown as BlobPart], { type: 'application/pdf' }))
  return notEmbedded
}
