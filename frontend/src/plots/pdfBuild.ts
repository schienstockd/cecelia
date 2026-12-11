// The PDF's pure half: page layout (shared with the board SVG), canvas pagination, and the pdf-lib
// build. Imports nothing that touches the DOM or the app, because `pdf.worker.ts` runs `buildPdfBytes`
// off the main thread — deflating a big CSV attachment costs ~0.1 s per MB, so a board or canvas with
// lots of data froze the GUI for a minute when it ran here (`pdf.ts` = the main-thread entry).
import type { ProvenanceRecord } from '../utils/boardProvenance'
import { applyPdfProvenance } from '../utils/pdfProvenance'
import { safeNamePart as safe } from '../utils/safeName'

// pdf-lib is large and only needed when the user actually exports — dynamic-import it inside
// buildPdfBytes so it lands in its own chunk fetched on export, not the initial bundle.

// Multipage PDF of the Analysis board: ONE page per tab, laid out as that tab's grid (each slot image
// placed at its grid-area rectangle). Each summary plot's aggregated data can ride along as an embedded
// CSV attachment (pdf-lib `attach`), so the figure + re-plottable data are one file
// (docs/todo/ANALYSIS_CANVAS_PLAN.md, Phase E). Pure — the caller supplies captured slot PNGs + CSVs.

// Each slot carries a NORMALISED rect (0..1) measured from the on-screen board, so the PDF reproduces
// the real layout (spans, plates, row height, gaps) rather than a re-derived uniform grid. `svg` is the
// slot's VECTOR export (board→SVG path, plots/boardSvg.ts); `png` is the raster fallback / PDF image.
export interface PdfSlot { rect: { x: number; y: number; w: number; h: number }; png: string | null; svg?: string | null; csv?: string | null; name?: string; title?: string; letter?: string }
// `orientation` pins the sheet; omitted, it follows `aspect` (wide → landscape). A split canvas pins
// it so every page of one export is the same way up (a short last strip must not flip to landscape).
export interface PdfPage { title: string; aspect: number; slots: PdfSlot[]; orientation?: 'portrait' | 'landscape' }

// A4 in points (1pt = 1/72"): 210×297mm → 595.28 × 841.89. Each page picks the ORIENTATION that best
// fits its board (wide board → landscape, tall board → portrait) so the sheet stays true A4 either way.
// Tight margins — the board proportions (not padding) drive the spacing.
const A4_SHORT = 595.28, A4_LONG = 841.89, MARGIN = 16, TITLE_H = 18, PAD = 2, SLOT_TITLE_H = 14

// ── shared page layout (ONE geometry, two backends: PDF here + SVG in boardSvg.ts) ─────────────────
// Pure: turn each page's normalised slot rects into absolute TOP-ORIGIN point rects on its A4 sheet
// (orientation from aspect; board aspect-fit + centred; per-slot title strip reserved). Both exporters
// consume this so the PDF and the board SVG land pixel-identical. Top-origin (y grows down) matches SVG;
// the PDF builder converts to its bottom-left origin.
export interface LaidSlot {
  slot: PdfSlot
  x: number; yTop: number; w: number; h: number        // slot rect (top-origin, pt)
  capH: number; imgTop: number; imgH: number           // title strip height + image area (top-origin)
}
export interface LaidPage { title: string; pageW: number; pageH: number; titleSize: number; slots: LaidSlot[] }
export function layoutPages(pages: PdfPage[]): LaidPage[] {
  return pages.map(page => {
    const landscape = page.orientation ? page.orientation === 'landscape' : (page.aspect || 1) >= 1
    const pageW = landscape ? A4_LONG : A4_SHORT
    const pageH = landscape ? A4_SHORT : A4_LONG
    const availW = pageW - 2 * MARGIN
    const availH = pageH - 2 * MARGIN - TITLE_H
    const aspect = page.aspect || (availW / availH)
    let bw = availW, bh = bw / aspect
    if (bh > availH) { bh = availH; bw = bh * aspect }
    const boardLeft = MARGIN + (availW - bw) / 2
    const boardTop = MARGIN + TITLE_H + (availH - bh) / 2   // from the PAGE TOP
    const slots = page.slots.map(slot => {
      const x = boardLeft + slot.rect.x * bw + PAD
      const yTop = boardTop + slot.rect.y * bh + PAD
      const w = slot.rect.w * bw - 2 * PAD
      const h = slot.rect.h * bh - 2 * PAD
      const capH = slot.title ? SLOT_TITLE_H : 0
      return { slot, x, yTop, w, h, capH, imgTop: yTop + capH, imgH: h - capH }
    })
    return { title: page.title, pageW, pageH, titleSize: 11, slots }
  })
}

// The panel letter (A, B, C…): bold, top-left of the slot, on a paper-coloured box so it reads over a dark
// image tile. One box for both backends; the width is estimated (not measured) so PDF and SVG agree.
export const LETTER_SIZE = 12
export function letterBox(ls: LaidSlot, letter: string) {
  const h = LETTER_SIZE + 3, w = letter.length * LETTER_SIZE * 0.72 + 5
  return { x: ls.x, yTop: ls.yTop, w, h, tx: ls.x + 2.5, ty: ls.yTop + LETTER_SIZE }
}

// ── free-floating plot canvas → pages ──────────────────────────────────────────────────────────────
// A plot canvas (SummaryCanvas / ClusterPlots / GatingPlots) has no grid and no fixed size: plots sit
// wherever the user dragged or tiled them. Same page geometry as the board (layoutPages), but a tall
// canvas is SPLIT rather than shrunk until it fits one sheet: scale the canvas to the page WIDTH, then
// cut it into page-high strips, cutting only where no plot spans the line, so a plot is never sliced.
// A plot taller than a whole page gets a strip (page) of its own and shrinks to fit it.
// Orientation is the board's rule applied to the whole canvas (wide → landscape), pinned on every page.
// `geom` is the panel's workspace rect in CSS px (canvasPanels store). Pure.
export interface CanvasPanelOut { geom: { x: number; y: number; w: number; h: number }; slot: Omit<PdfSlot, 'rect'> }
export function paginateCanvas(panels: CanvasPanelOut[], title: string): PdfPage[] {
  const ps = panels.filter(p => p.geom.w > 0 && p.geom.h > 0)
  if (!ps.length) return []
  const x0 = Math.min(...ps.map(p => p.geom.x)), y0 = Math.min(...ps.map(p => p.geom.y))
  const W = Math.max(...ps.map(p => p.geom.x + p.geom.w)) - x0
  const H = Math.max(...ps.map(p => p.geom.y + p.geom.h)) - y0
  const orientation = W / H >= 1 ? 'landscape' : 'portrait'
  const pageW = orientation === 'landscape' ? A4_LONG : A4_SHORT
  const pageH = orientation === 'landscape' ? A4_SHORT : A4_LONG
  const availW = pageW - 2 * MARGIN, availH = pageH - 2 * MARGIN - TITLE_H
  const capPx = availH * W / availW            // canvas px that fit one page height at width-fit scale
  const top = (p: CanvasPanelOut) => p.geom.y - y0
  const bottom = (p: CanvasPanelOut) => p.geom.y + p.geom.h - y0
  // a line is a legal cut when no plot straddles it; plot bottoms are the only candidates worth trying
  const cuts = [...new Set(ps.map(bottom))].sort((a, b) => a - b)
    .filter(c => !ps.some(p => top(p) < c && c < bottom(p)))
  const bands: [number, number][] = []
  let start = 0
  while (start < H) {
    const fit = cuts.filter(c => c > start && c <= start + capPx)
    const end = fit.length ? fit[fit.length - 1] : cuts.find(c => c > start)!   // oversized plot → own page
    bands.push([start, end])
    // the next page starts at its first plot, not in the gap below the cut
    const next = ps.map(top).filter(t => t >= end)
    start = next.length ? Math.min(...next) : H
  }
  return bands.map(([a, b], i) => {
    const bandH = Math.max(capPx, b - a)       // full page height → one scale on every page, top-aligned
    const slots = ps.filter(p => top(p) >= a && bottom(p) <= b).map(p => ({ ...p.slot,
      rect: { x: (p.geom.x - x0) / W, y: (top(p) - a) / bandH, w: p.geom.w / W, h: p.geom.h / bandH } }))
    return { title: bands.length > 1 ? `${title} (${i + 1}/${bands.length})` : title, aspect: W / bandH, orientation, slots }
  })
}

function dataUrlToBytes(dataUrl: string): Uint8Array {
  const b64 = dataUrl.slice(dataUrl.indexOf(',') + 1)
  const bin = atob(b64)
  const out = new Uint8Array(bin.length)
  for (let i = 0; i < bin.length; i++) out[i] = bin.charCodeAt(i)
  return out
}


// A plot's data rides along only while it is summary-sized. A gate scatter's CSV is one row per cell —
// four of them made a 28 MB PDF of which the four pictures were 2.4 MB. That data is the separate
// CSV export's job (PDF + CSV zips it beside the figure); the PDF keeps the picture unchanged.
export const PDF_ATTACH_MAX_BYTES = 1024 * 1024
/** Does this CSV still ride along inside the PDF? (UTF-8 bytes, not string length) */
export const csvFitsPdf = (csv: string) => csv.length <= PDF_ATTACH_MAX_BYTES && new TextEncoder().encode(csv).length <= PDF_ATTACH_MAX_BYTES

/** The built PDF, and the names of plots whose data was too large to embed. */
export interface BuiltPdf { bytes: Uint8Array; notEmbedded: string[] }

// `provenance` (optional) goes into the document info (`applyPdfProvenance` — the board export's record).
export async function buildPdfBytes(pages: PdfPage[], provenance?: ProvenanceRecord | null): Promise<BuiltPdf> {
  const notEmbedded: string[] = []
  const lib = await import('pdf-lib')
  const { PDFDocument, StandardFonts, rgb } = lib
  const doc = await PDFDocument.create()
  if (provenance) applyPdfProvenance(doc, lib, provenance)
  const font = await doc.embedFont(StandardFonts.Helvetica)   // for centring slot titles (needs width metrics)
  const bold = await doc.embedFont(StandardFonts.HelveticaBold)   // panel letters
  for (const lp of layoutPages(pages)) {   // shared layout (identical to the board SVG)
    const p = doc.addPage([lp.pageW, lp.pageH])
    p.drawText(lp.title, { x: MARGIN, y: lp.pageH - MARGIN - 2, size: lp.titleSize })
    for (const ls of lp.slots) {
      const { slot } = ls
      // optional per-slot title (figure caption): a centred line at the top of the slot (top-origin →
      // convert to PDF's bottom-left origin). The image area shrinks below it.
      if (slot.title) {
        const size = 9
        const tw = font.widthOfTextAtSize(slot.title, size)
        p.drawText(slot.title, { x: ls.x + Math.max(0, (ls.w - tw) / 2), y: lp.pageH - ls.yTop - size, size, font })
      }
      if (slot.png) {
        try {
          const img = await doc.embedPng(dataUrlToBytes(slot.png))
          const s = Math.min(ls.w / img.width, ls.imgH / img.height)
          const iw = img.width * s, ih = img.height * s
          // centre the (aspect-preserved) image in its slot rect (below the title); PDF origin is bottom-left
          const x = ls.x + (ls.w - iw) / 2
          const y = lp.pageH - (ls.imgTop + (ls.imgH - ih) / 2) - ih
          p.drawImage(img, { x, y, width: iw, height: ih })
        } catch { /* skip an unembeddable image */ }
      }
      // panel letter last, so it sits over the plot (top-origin → PDF bottom-left origin)
      if (slot.letter) {
        const b = letterBox(ls, slot.letter)
        p.drawRectangle({ x: b.x, y: lp.pageH - b.yTop - b.h, width: b.w, height: b.h, color: rgb(1, 1, 1) })
        p.drawText(slot.letter, { x: b.tx, y: lp.pageH - b.ty, size: LETTER_SIZE, font: bold })
      }
      if (slot.csv && !csvFitsPdf(slot.csv)) notEmbedded.push(slot.name ?? 'plot')
      else if (slot.csv) {
        try {
          await doc.attach(new TextEncoder().encode(slot.csv), safe(`${lp.title}_${slot.name ?? 'plot'}.csv`),
            { mimeType: 'text/csv', description: `Data — ${slot.name ?? 'plot'} (${lp.title})` })
        } catch { /* attachment optional */ }
      }
    }
  }
  return { bytes: await doc.save(), notEmbedded }
}
