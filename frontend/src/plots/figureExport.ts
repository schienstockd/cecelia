// Writing a figure export to disk — the step the Analysis board (TabbedCanvas) and a floating plot canvas
// (useCanvasFigureExport) share once their pages are captured: PDF via `exportTabsToPdf`, or one vector
// SVG per page (`buildBoardSvgs`; one `.svg`, or a zip when there are several), with the size heads-up.
// One copy so the two exports cannot drift apart.

import { exportTabsToPdf, type PdfPage } from './pdf'
import { buildBoardSvgs } from './boardSvg'
import { downloadBlob, downloadText, svgSizeWarning } from './export'
import { zipTextFiles } from '../utils/zip'
import type { ProvenanceRecord } from '../utils/boardProvenance'
import { safeNamePart as safe } from '../utils/batchMovie'

export interface WriteFigureOpts {
  /** the PDF's document-info record (board export) */
  record?: ProvenanceRecord | null
  /** per-page SVG metadata (board export: the page's provenance JSON) */
  svgMetadata?: (i: number) => string | undefined
  /** where a heavy-SVG warning, or a too-large-to-embed note, goes */
  warn?: (message: string) => void
}
/** Write `pages` as `${stem}.pdf`, or as SVG: `<page title>.svg` for one page, `${stem}_svgs.zip` for
 *  several. Returns the number of pages written. */
export async function writeFigure(figure: 'pdf' | 'svg', pages: PdfPage[], stem: string, opts: WriteFigureOpts = {}): Promise<number> {
  if (!pages.length) return 0
  if (figure === 'pdf') {
    const notEmbedded = await exportTabsToPdf(pages, `${stem}.pdf`, opts.record ?? null)
    const n = notEmbedded.length
    if (n) opts.warn?.(`Data of ${n} plot${n === 1 ? '' : 's'} not embedded (too large) — export PDF + CSV for it.`)
    return pages.length
  }
  const svgs = buildBoardSvgs(pages, opts.svgMetadata)
  for (const b of svgs) { const w = svgSizeWarning(b.svg, `Page “${b.title}”`); if (w) opts.warn?.(w) }
  if (svgs.length === 1) downloadText(`${safe(svgs[0].title) || stem}.svg`, svgs[0].svg, 'image/svg+xml')
  else downloadBlob(`${stem}_svgs.zip`, zipTextFiles(svgs.map((b, i) => ({ name: `${String(i + 1).padStart(2, '0')}_${safe(b.title)}.svg`, text: b.svg }))))
  return svgs.length
}
