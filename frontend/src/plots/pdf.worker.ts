// Builds an export PDF off the main thread. pdf-lib's PNG embed and its deflate of each CSV attachment
// are synchronous (~0.1 s per MB of CSV), so a canvas or board with lots of data froze the GUI for a
// minute when this ran in the page. The page posts the pages; this answers with the bytes (transferred).
import { buildPdfBytes, type BuiltPdf, type PdfPage } from './pdfBuild'
import type { ProvenanceRecord } from '../utils/boardProvenance'

export interface PdfWorkerRequest { pages: PdfPage[]; provenance: ProvenanceRecord | null }
export type PdfWorkerReply = { ok: true; pdf: BuiltPdf } | { ok: false; error: string }

self.onmessage = async (e: MessageEvent<PdfWorkerRequest>) => {
  try {
    const pdf = await buildPdfBytes(e.data.pages, e.data.provenance)
    ;(self as unknown as Worker).postMessage({ ok: true, pdf } satisfies PdfWorkerReply, [pdf.bytes.buffer])
  } catch (err) {
    ;(self as unknown as Worker).postMessage({ ok: false, error: err instanceof Error ? err.message : String(err) } satisfies PdfWorkerReply)
  }
}
