// Writing a board's provenance record into a PDF — split out of boardProvenance.ts with no runtime
// imports, so the PDF build can run in a Web Worker (plots/pdf.worker.ts). Reading it back stays there.
import type { ProvenanceRecord } from './boardProvenance'

export const PROVENANCE_SCHEMA = 'cecelia.board-provenance/1'
/** The PDF document-info key the record is stored under (a custom Info entry, JSON text). */
export const PDF_PROVENANCE_KEY = 'CeceliaProvenance'

// minimal structural view of the pdf-lib pieces used, so this stays importable without pdf-lib
interface PdfLibLike {
  PDFName: { of(name: string): unknown }
  PDFHexString: { fromText(text: string): unknown }
  PDFDict: unknown
}
interface PdfDocLike {
  setCreator(s: string): void
  setSubject(s: string): void
  setKeywords(k: string[]): void
  setAuthor(s: string): void
  context: { trailerInfo: { Info?: unknown }; lookup(ref: unknown, type?: unknown): unknown }
}

/**
 * Put the record into a pdf-lib document's info dictionary: the JSON under `CeceliaProvenance` (a
 * custom Info key — readable with any PDF library, e.g. pypdf `reader.metadata["/CeceliaProvenance"]`),
 * plus Creator = Cecelia + version, Author = the exporting profile, and a one-line Subject.
 */
export function applyPdfProvenance(doc: PdfDocLike, lib: PdfLibLike, rec: ProvenanceRecord): void {
  doc.setCreator(`Cecelia ${rec.ceceliaVersion}`.trim())
  if (rec.author.profile) doc.setAuthor(rec.author.profile)
  doc.setSubject(`Cecelia analysis boards — ${rec.project.name}, ${rec.images.length} image${rec.images.length === 1 ? '' : 's'}`)
  doc.setKeywords(['cecelia', PROVENANCE_SCHEMA])
  const info = doc.context.lookup(doc.context.trailerInfo.Info, lib.PDFDict) as { set(k: unknown, v: unknown): void }
  info.set(lib.PDFName.of(PDF_PROVENANCE_KEY), lib.PDFHexString.fromText(JSON.stringify(rec)))
}
