import { PAPER, PAPER_INK } from './fixedColours'
import { fitLongSide } from '../utils/viewer/viewerRequest'
import { escapeHtml } from '../utils/escapeHtml'
// Shared plot export helpers — one place for "serialise an SVG to an image URL" and the download
// plumbing, used by every canvas plot (PlotChart's summary charts + the bespoke cluster HMM panels).
// Keeping this in one module avoids the divergent re-implementation the codebase warns against: a
// plot that renders its own <svg> node exports it exactly like the generic renderer does.

// Serialise a rendered <svg> to a data URL. SVG = native serialisation (crisp, editable); PNG =
// rasterise onto a 2× canvas over a white ground (so a dark-theme plot still exports on white).
export async function svgToImageURL(svg: SVGSVGElement | null, type: 'png' | 'svg'): Promise<string | null> {
  if (!svg) return null
  const xml = new XMLSerializer().serializeToString(svg)
  const svgUrl = 'data:image/svg+xml;charset=utf-8,' + encodeURIComponent(xml)
  if (type === 'svg') return svgUrl
  const w = svg.width.baseVal.value || svg.clientWidth
  const h = svg.height.baseVal.value || svg.clientHeight
  return await rasterize(svgUrl, w, h)
}

const DPR = (typeof window !== 'undefined' ? window.devicePixelRatio || 1 : 1)
// SVG plots (heatmap, HMM, summary charts) rasterise crisply at any factor since they're vector, so
// DPR×2 (capped 4×) is plenty and keeps file sizes sane.
const EXPORT_SCALE = Math.min(4, 2 * DPR)
// Raster/WebGL composites (UMAP + gate scatter) have NO vector fallback — the point cloud is a
// bitmap. The canvas layers re-render at this scale, so push it higher for a crisp PNG.
const RASTER_SCALE = Math.min(8, 4 * DPR)

// rasterise an SVG data URL onto a hi-DPI canvas over a white ground → PNG data URL
async function rasterize(svgUrl: string, w: number, h: number): Promise<string | null> {
  const scale = EXPORT_SCALE
  return await new Promise<string | null>(resolve => {
    const img = new Image()
    img.onload = () => {
      const c = document.createElement('canvas')
      c.width = w * scale; c.height = h * scale
      const ctx = c.getContext('2d')
      if (!ctx) { resolve(null); return }
      ctx.fillStyle = PAPER; ctx.fillRect(0, 0, c.width, c.height)
      ctx.scale(scale, scale); ctx.drawImage(img, 0, 0)
      resolve(c.toDataURL('image/png'))
    }
    img.onerror = () => resolve(null)
    img.src = svgUrl
  })
}

// Which elements of an exported host are left out (GUI chrome, not content). Called with the LIVE
// element; returning true drops it and everything under it.
export type ExportExclude = (el: Element) => boolean

// The structural slice of `Element` the two helpers below touch — kept minimal so they test without a DOM.
interface PruneNode { readonly children: ArrayLike<PruneNode>; remove(): void }
interface AncestorNode { readonly parentElement: AncestorNode | null }

// Remove from `dst` (a deep clone of `src`) every node whose `src` counterpart `exclude` matches.
// Matches are collected first and removed after: removing during the walk would shift the parallel
// `children` indices the walk relies on.
export function pruneExcluded<N extends PruneNode>(src: N, dst: N, exclude: (el: N) => boolean): void {
  const drop: PruneNode[] = []
  const walk = (s: N, d: N) => {
    const sc = s.children, dc = d.children
    for (let i = 0; i < sc.length; i++) {
      if (exclude(sc[i] as N)) drop.push(dc[i])
      else walk(sc[i] as N, dc[i] as N)
    }
  }
  walk(src, dst)
  for (const n of drop) n.remove()
}

// True when `el` or an ancestor below `host` is excluded — a canvas inside excluded chrome (the
// overview minimap's tissue canvas) is skipped in the pixel pass too.
export function insideExcluded<N extends AncestorNode>(el: N, host: N, exclude: (el: N) => boolean): boolean {
  for (let a: N | null = el; a && a !== host; a = a.parentElement as N | null) if (exclude(a)) return true
  return false
}

// recursively copy COMPUTED styles from a live tree onto its clone (so a detached clone rasterises
// with the same look — scoped-CSS classes don't apply inside a serialised <foreignObject>).
function inlineComputedStyles(src: Element, dst: Element) {
  const cs = getComputedStyle(src)
  let s = ''
  for (let i = 0; i < cs.length; i++) { const k = cs[i]; s += `${k}:${cs.getPropertyValue(k)};` }
  // getComputedStyle().width/height are the CONTENT-box values. If the element is `box-sizing:border-box`
  // (e.g. the gate plot's .plot-capture + the montage cells), inlining that content width UNDER
  // border-box makes the clone TOTAL = content (padding eaten), shrinking it — and it compounds through
  // each nested padded element. The cloned HTML axis overlay then renders SMALLER than the composited
  // (live-rect) canvas → the gating-PDF "dots and axis on a different scale". Force content-box so
  // width + padding + border reconstruct the original box. (Appended last so it wins.)
  s += 'box-sizing:content-box;'
  dst.setAttribute('style', s)
  const sc = src.children, dc = dst.children
  for (let i = 0; i < sc.length; i++) inlineComputedStyles(sc[i], dc[i])
}

// Capture a whole host ELEMENT (plot <svg> + HTML overlay legend/title) to an image. Unlike
// `svgToImageURL` (svg only), this wraps a fully style-inlined clone in an SVG <foreignObject>, so the
// overlays are included. Used for the cluster HMM panels whose legend is an HTML overlay.
// `bg` = 'transparent' (or '') → no background fill (for compositing over already-drawn canvas pixels).
// `opts.blankCanvases` hides <canvas> in the clone (their pixels are composited separately — a canvas
// serialises blank inside foreignObject, and its CSS background would otherwise cover the composite).
// `opts.exclude` drops every element it matches (and its subtree) from the clone — GUI chrome over a
// canvas (a viewer's playback bar, its overview minimap) that must not land in the exported image.
export async function elementToImageURL(el: HTMLElement | null, type: 'png' | 'svg', bg: string,
                                        opts: { blankCanvases?: boolean; exclude?: ExportExclude } = {}): Promise<string | null> {
  if (!el) return null
  const w = el.clientWidth || el.offsetWidth, h = el.clientHeight || el.offsetHeight
  if (!w || !h) return null
  const clone = el.cloneNode(true) as HTMLElement
  inlineComputedStyles(el, clone)   // walks src/clone in parallel, so it runs BEFORE any pruning
  if (opts.exclude) pruneExcluded(el, clone, opts.exclude)
  const transparent = !bg || bg === 'transparent'
  if (transparent) clone.style.background = 'transparent'
  if (opts.blankCanvases) for (const cv of Array.from(clone.querySelectorAll('canvas'))) {
    (cv as HTMLElement).style.visibility = 'hidden'
    // the canvas's ancestors' (opaque) backgrounds would paint OVER the separately-composited canvas
    // pixels in plotHostToImageURL and hide them — clear them so pass-1 shows through. Non-ancestor
    // siblings (legend, labels) keep their backgrounds.
    for (let a = cv.parentElement; a && a !== clone; a = a.parentElement) {
      (a as HTMLElement).style.background = 'transparent'; (a as HTMLElement).style.backgroundColor = 'transparent'
    }
    clone.style.background = 'transparent'; clone.style.backgroundColor = 'transparent'
  }
  clone.setAttribute('xmlns', 'http://www.w3.org/1999/xhtml')
  const xml = new XMLSerializer().serializeToString(clone)
  const svg = `<svg xmlns="http://www.w3.org/2000/svg" width="${w}" height="${h}">` +
              (transparent ? '' : `<rect width="100%" height="100%" fill="${bg}"/>`) +
              `<foreignObject x="0" y="0" width="${w}" height="${h}">${xml}</foreignObject></svg>`
  const url = 'data:image/svg+xml;charset=utf-8,' + encodeURIComponent(svg)
  return type === 'svg' ? url : await rasterize(url, w, h)
}

export function loadImg(url: string): Promise<HTMLImageElement | null> {
  return new Promise(res => { const i = new Image(); i.onload = () => res(i); i.onerror = () => res(null); i.src = url })
}

/** A PNG data URL scaled so its long side is at most `maxSide` (never up), with its size — what an MCP
 *  "look at it" answer sends (`get_viewer_screenshot`, `get_plot_image`). */
export async function fitPngLongSide(png: string, maxSide?: number): Promise<{ png: string; width: number; height: number }> {
  const img = await loadImg(png)
  if (!img) throw new Error('image decode failed')
  const size = fitLongSide(img.naturalWidth, img.naturalHeight, maxSide)
  if (size.width === img.naturalWidth) return { png, ...size }
  const out = document.createElement('canvas')
  out.width = size.width; out.height = size.height
  out.getContext('2d')?.drawImage(img, 0, 0, size.width, size.height)
  return { png: out.toDataURL('image/png'), ...size }
}

// Capture a host that contains <canvas> layers (WebGL scatter + canvas2D overlays) PLUS HTML/SVG
// overlays (legend, ticks, axis labels) — the interactive plots (UMAP, gate plot). Canvas pixels
// can't be serialised via foreignObject, so we composite in two passes onto one hi-DPI canvas:
//   1. draw every <canvas> in the host at its offset (WebGL reads back via regl-scatterplot's
//      preserveDrawingBuffer; opts.hiRes swaps in a higher-res re-render for crisp output);
//   2. draw the HTML/SVG overlay layer on top (canvases blanked so they don't cover pass 1).
// Returns a PNG data URL (raster; SVG makes no sense for a rasterised point cloud).
// `opts.hiRes(cv, scale)` lets a caller supply a HIGHER-RESOLUTION replacement for a specific canvas
// (each canvas layer re-renders its content at `scale`× — the on-screen backing store
// is only CSS×DPR, so drawing the live canvas would upscale and pixelate). Resolver returns null →
// composite the live canvas as-is (canvas2D overlays with no hi-res path).
// `opts.exclude` leaves matching elements out of BOTH passes (see `elementToImageURL`).
export async function plotHostToImageURL(host: HTMLElement | null, bg: string,
  opts: { hiRes?: (cv: HTMLCanvasElement, scale: number) => Promise<CanvasImageSource | null>; scale?: number;
          exclude?: ExportExclude } = {}): Promise<string | null> {
  if (!host) return null
  const w = host.clientWidth || host.offsetWidth, h = host.clientHeight || host.offsetHeight
  if (!w || !h) return null
  // caller may force a higher scale (e.g. the flow/gate plot targets a fixed crisp resolution regardless
  // of its on-screen size); both the WebGL re-render and the vector overlay rasterise at this scale.
  const scale = opts.scale ?? RASTER_SCALE
  const c = document.createElement('canvas'); c.width = w * scale; c.height = h * scale
  const ctx = c.getContext('2d'); if (!ctx) return null
  ctx.scale(scale, scale)
  if (bg && bg !== 'transparent') { ctx.fillStyle = bg; ctx.fillRect(0, 0, w, h) }
  const hr = host.getBoundingClientRect()
  // getBoundingClientRect includes any ancestor CSS transform (the canvas ZOOM: scale()), but the
  // composite + HTML overlay are sized from clientWidth (UNtransformed). Divide rect deltas by that
  // scale so the canvas layers land in the same untransformed CSS-px space as the axis overlay — else a
  // zoomed board/module (scale ≠ 1) exports the dots/gate at a different scale than the axis ticks.
  const k = w ? hr.width / w : 1
  for (const cv of Array.from(host.querySelectorAll('canvas'))) {
    if (opts.exclude && insideExcluded<Element>(cv, host, opts.exclude)) continue
    const r = cv.getBoundingClientRect()
    const hi = opts.hiRes ? await opts.hiRes(cv, scale) : null
    try { ctx.drawImage(hi ?? cv, (r.left - hr.left) / k, (r.top - hr.top) / k, r.width / k, r.height / k) } catch { /* tainted/empty */ }
  }
  const overlayUrl = await elementToImageURL(host, 'svg', 'transparent', { blankCanvases: true, exclude: opts.exclude })
  if (overlayUrl) { const img = await loadImg(overlayUrl); if (img) ctx.drawImage(img, 0, 0, w, h) }
  return c.toDataURL('image/png')
}

// Export a WebGL/raster plot host (a regl point cloud + HTML/SVG overlays) at a CRISP FIXED
// resolution, regardless of its on-screen size. A raster plot drawn at its screen backing store
// exports soft on a small slot; instead we aim for a fixed ~`targetPx` long side (scale bounded
// 4–14×) and let the `hiRes` resolver re-render the point cloud at that scale — regl scales the point
// size with it, so the look stays constant but sharp. This is the ONE hi-res path shared by the gating
// scatter (GateScatterCell) and the cluster UMAP (ClusterMapView); don't reinvent the scale math per plot.
export function rasterExportScale(host: HTMLElement | null, targetPx = 2200): number | undefined {
  const px = host ? Math.max(host.clientWidth, host.clientHeight) : 0
  return px ? Math.min(14, Math.max(4, Math.ceil(targetPx / px))) : undefined
}
export async function rasterPlotToImageURL(host: HTMLElement | null, bg: string,
  hiRes: (cv: HTMLCanvasElement, scale: number) => Promise<CanvasImageSource | null>,
  targetPx = 2200): Promise<string | null> {
  return plotHostToImageURL(host, bg, { hiRes, scale: rasterExportScale(host, targetPx) })
}

// find the <svg> in a rendered node (Observable Plot returns a <figure> wrapper when it has a legend)
export function svgOf(node: Element | null): SVGSVGElement | null {
  if (!node) return null
  return node.tagName.toLowerCase() === 'svg'
    ? (node as unknown as SVGSVGElement)
    : node.querySelector('svg')
}

// trigger a browser download of a data URL (image export)
export function downloadDataUrl(name: string, url: string) {
  const a = document.createElement('a'); a.href = url; a.download = name; a.click()
}

// trigger a browser download of a Blob (CSV / text export)
export function downloadBlob(name: string, blob: Blob) {
  const url = URL.createObjectURL(blob)
  const a = document.createElement('a'); a.href = url; a.download = name; a.click()
  URL.revokeObjectURL(url)
}

// tidy CSV from rows of records (header = union of keys in first-appearance order)
export function rowsToCsv(rows: Record<string, unknown>[]): string {
  if (!rows.length) return ''
  const header: string[] = []
  for (const r of rows) for (const k of Object.keys(r)) if (!header.includes(k)) header.push(k)
  const esc = (v: unknown) => { const s = v == null ? '' : String(v); return /[",\n]/.test(s) ? `"${s.replace(/"/g, '""')}"` : s }
  return [header, ...rows.map(r => header.map(h => esc(r[h])))].map(row => row.join(',')).join('\n')
}

// ── TRUE-VECTOR SVG builders ─────────────────────────────────────────────────────────────────────
// Pure string builders for exporting the CANVAS dot plots (UMAP, gating scatter/pairs) as a real
// vector SVG — every dot a `<circle>` so the figure opens editable in Illustrator (recolour dots).
// Kept here (not per-component) so all dot plots emit identical vector output, and kept as pure string
// functions so they're unit-testable without mounting a component (docs/DEV.md → frontend test rule).
// The point cloud is grouped by colour: one `<g fill=…>` per cluster/population, so selecting a group
// in Illustrator and changing its fill recolours that whole group at once (the boss's ask).

// round to 1 dp — halves the byte count of a big point cloud and keeps Illustrator responsive; sub-px
// precision is invisible in a figure. `-0` normalises to `0`.
const r1 = (n: number) => { const v = Math.round(n * 10) / 10; return v === 0 ? 0 : v }
// XML-escape a text/attribute value (labels can contain & < > " ')
export const svgEsc = escapeHtml

// assemble a complete <svg> document from a body string (already-built element strings).
// The `xlink` namespace is declared unconditionally because `svgImage` emits `xlink:href` — see the
// measurement on that function. An undeclared prefix makes the whole document malformed, so this is not
// optional for the emitters that use it, and it costs 40 bytes for the ones that don't.
// `metadata` (optional) = machine-readable text put first in the document as
// `<metadata id="cecelia-provenance">` (CDATA, so JSON needs no entity escaping; a literal `]]>` is split
// across two sections). The board SVG export carries its provenance record here (utils/boardProvenance).
export function svgDoc(o: { width: number; height: number; background?: string; body: string; metadata?: string }): string {
  const bg = o.background && o.background !== 'transparent'
    ? `<rect width="100%" height="100%" fill="${o.background}"/>` : ''
  const meta = o.metadata
    ? `<metadata id="cecelia-provenance"><![CDATA[${o.metadata.replace(/]]>/g, ']]]]><![CDATA[>')}]]></metadata>` : ''
  return `<svg xmlns="http://www.w3.org/2000/svg" xmlns:xlink="http://www.w3.org/1999/xlink" ` +
         `width="${r1(o.width)}" height="${r1(o.height)}" ` +
         `viewBox="0 0 ${r1(o.width)} ${r1(o.height)}">${meta}${bg}${o.body}</svg>`
}

// one colour-bucket of points as a group of <circle>s. Group-level fill/opacity = the recolour hook:
// change the group's fill in Illustrator → the whole cluster recolours. Empty input → empty group ''.
export function svgCircles(pts: ArrayLike<[number, number]> | [number, number][],
                           o: { fill: string; opacity?: number; r?: number; label?: string }): string {
  if (!pts.length) return ''
  const rad = r1(o.r ?? 2)
  let body = ''
  for (let i = 0; i < pts.length; i++) { const p = pts[i]; body += `<circle cx="${r1(p[0])}" cy="${r1(p[1])}" r="${rad}"/>` }
  const op = o.opacity != null && o.opacity < 1 ? ` fill-opacity="${r1(o.opacity)}"` : ''
  const id = o.label ? ` data-group="${svgEsc(o.label)}"` : ''
  return `<g fill="${o.fill}"${op}${id}>${body}</g>`
}

// small vector primitives (axes, gates, contours, labels)
// a gate whose rule missed on this parent: the canvas's setLineDash(GATE_MISS_DASH), an SVG `dash`
export const GATE_MISS_DASH = [5, 4]
const DASH = ` stroke-dasharray="${GATE_MISS_DASH.join(' ')}"`
export function svgLine(x1: number, y1: number, x2: number, y2: number, o: { stroke: string; width?: number; dash?: boolean }): string {
  return `<line x1="${r1(x1)}" y1="${r1(y1)}" x2="${r1(x2)}" y2="${r1(y2)}" stroke="${o.stroke}" stroke-width="${r1(o.width ?? 1)}"${o.dash ? DASH : ''}/>`
}
export function svgPolygon(pts: [number, number][], o: { stroke?: string; fill?: string; width?: number; opacity?: number; dash?: boolean }): string {
  if (pts.length < 2) return ''
  const p = pts.map(q => `${r1(q[0])},${r1(q[1])}`).join(' ')
  const attrs = [`fill="${o.fill ?? 'none'}"`, o.stroke ? `stroke="${o.stroke}"` : '',
    o.stroke ? `stroke-width="${r1(o.width ?? 1)}"` : '', o.opacity != null && o.opacity < 1 ? `stroke-opacity="${r1(o.opacity)}"` : '',
    o.stroke && o.dash ? DASH.trim() : '']
  return `<polygon points="${p}" ${attrs.filter(Boolean).join(' ')}/>`
}
// `inner` clipped to the rect [x, y, w, h] — for marks that may run past a plot area (an open-ended
// gate, dots outside a zoomed view), as the canvas clips them. The id comes from ONE module-wide counter,
// so the clips of every plot stitched into one montage document stay distinct.
let clipSeq = 0
export function svgClip(rect: { x?: number; y?: number; w: number; h: number }, inner: string): string {
  if (!inner) return ''
  const id = `cc-clip-${++clipSeq}`
  return `<clipPath id="${id}"><rect x="${r1(rect.x ?? 0)}" y="${r1(rect.y ?? 0)}" ` +
         `width="${r1(rect.w)}" height="${r1(rect.h)}"/></clipPath><g clip-path="url(#${id})">${inner}</g>`
}
// `opacity` is the STROKE's, `fillOpacity` the fill's (a translucent area under a solid outline)
export function svgPath(d: string, o: { stroke?: string; fill?: string; width?: number; opacity?: number; fillOpacity?: number }): string {
  if (!d) return ''
  const attrs = [`fill="${o.fill ?? 'none'}"`, o.stroke ? `stroke="${o.stroke}"` : '',
    o.stroke ? `stroke-width="${r1(o.width ?? 1)}"` : '', o.opacity != null && o.opacity < 1 ? `stroke-opacity="${r1(o.opacity)}"` : '',
    o.fill && o.fillOpacity != null && o.fillOpacity < 1 ? `fill-opacity="${o.fillOpacity}"` : '',
    'stroke-linejoin="round"', 'stroke-linecap="round"']
  return `<path d="${d}" ${attrs.filter(Boolean).join(' ')}/>`
}
export function svgRect(x: number, y: number, w: number, h: number,
                        o: { fill?: string; stroke?: string; width?: number; rx?: number; opacity?: number }): string {
  const attrs = [`fill="${o.fill ?? 'none'}"`, o.stroke ? `stroke="${o.stroke}"` : '',
    o.stroke ? `stroke-width="${r1(o.width ?? 1)}"` : '', o.rx ? `rx="${r1(o.rx)}"` : '',
    o.opacity != null && o.opacity < 1 ? `fill-opacity="${r1(o.opacity)}"` : '']
  return `<rect x="${r1(x)}" y="${r1(y)}" width="${r1(w)}" height="${r1(h)}" ${attrs.filter(Boolean).join(' ')}/>`
}
export function svgText(x: number, y: number, s: string,
                        o: { fill: string; size?: number; anchor?: 'start' | 'middle' | 'end'; weight?: number | string; rotate?: number } = { fill: PAPER_INK }): string {
  const anchor = o.anchor ? ` text-anchor="${o.anchor}"` : ''
  const weight = o.weight ? ` font-weight="${o.weight}"` : ''
  const rot = o.rotate ? ` transform="rotate(${r1(o.rotate)} ${r1(x)} ${r1(y)})"` : ''
  return `<text x="${r1(x)}" y="${r1(y)}" fill="${o.fill}" font-family="system-ui, sans-serif" ` +
         `font-size="${r1(o.size ?? 11)}"${anchor}${weight}${rot}>${svgEsc(s)}</text>`
}
// embed a raster layer as an <image>. `fit='none'` (default) stretches to the rect — used for the gating
// density base, which exactly fills its plot area. `fit='meet'` aspect-fits (letterbox) — used for a
// board slot's raster fallback, matching the PDF's aspect-preserving image placement.
// `xlink:href`, NOT the SVG 2 `href` this used to emit. Plain `href` is honoured by every browser, so
// every convenient way to check said the export was fine — but **Inkscape 1.2.2 ignores it and drops the
// raster entirely**: measured on an 8-plane flow sheet, the same document rasterised to 13 KB of bare
// captions with `href` and 1.19 MB with `xlink:href`. Illustrator is the documented driving requirement
// for these exports (docs/PLOTS.md), so an attribute browsers accept and editors silently ignore is the
// worst failure shape available. It also silently cost the gating points-mode density base, whose raster
// layer goes through here.
//
// One spelling rather than both: the value is a base64 data URL, so emitting it twice DOUBLES the
// document — an 8-plane sheet goes 5.5 MB → 11 MB, past `SVG_SIZE_WARN_BYTES`. `xlink:href` is
// deprecated in SVG 2 but still honoured by every browser and every editor, so it is the spelling that
// works in both places for one copy of the bytes.
export function svgImage(dataUrl: string, x: number, y: number, w: number, h: number, fit: 'none' | 'meet' = 'none'): string {
  if (!dataUrl) return ''
  const par = fit === 'meet' ? 'xMidYMid meet' : 'none'
  return `<image x="${r1(x)}" y="${r1(y)}" width="${r1(w)}" height="${r1(h)}" ` +
         `preserveAspectRatio="${par}" xlink:href="${dataUrl}"/>`
}

// Nest a complete <svg> as a child positioned at (x,y,w,h) inside a parent SVG. SVG supports a nested
// <svg> carrying its own viewBox, which scales the inner content to the rect (letterboxed via
// preserveAspectRatio, matching the PDF's aspect-fit). Used to stitch each Analysis-board slot's plot
// SVG into ONE page SVG (plots/boardSvg.ts). We control the input (our svgDoc output, or Observable
// Plot's <svg>), so a light re-attribute of the root tag is safe. Default overflow (hidden) clips the
// inner content to the slot rect, so a plot can't bleed into its neighbours.
const NEST_CARRY = ['fill', 'fill-opacity', 'stroke', 'font-family', 'font-size', 'font-weight', 'text-anchor', 'style']
export function nestSvg(fullSvg: string, x: number, y: number, w: number, h: number,
                        o: { overflow?: 'visible' } = {}): string {
  if (!fullSvg) return ''
  const m = fullSvg.match(/<svg\b([^>]*)>/i)
  if (!m) return ''
  const attrs = m[1]
  let viewBox = (attrs.match(/viewBox\s*=\s*"([^"]*)"/i) ?? [])[1] ?? ''
  if (!viewBox) {   // no viewBox → derive one from the root width/height so scaling still works
    const wa = attrs.match(/\bwidth\s*=\s*"([\d.]+)/i), ha = attrs.match(/\bheight\s*=\s*"([\d.]+)/i)
    if (wa && ha) viewBox = `0 0 ${wa[1]} ${ha[1]}`
  }
  const inner = fullSvg.slice((m.index ?? 0) + m[0].length).replace(/<\/svg>\s*$/i, '')
  const vb = viewBox ? ` viewBox="${viewBox}"` : ''
  const ov = o.overflow ? ` overflow="${o.overflow}"` : ''
  // the root's INHERITED paint must survive the rewrite: Observable Plot puts `text-anchor="middle"`,
  // `fill="currentColor"`, the font and its theme `style` on the root, so dropping them left-anchored every
  // x tick label of a board SVG; a legend swatch's colour IS its root `fill`
  const paint = NEST_CARRY.map(a => { const v = attrs.match(new RegExp(`(?:^|\\s)${a}\\s*=\\s*"([^"]*)"`, 'i'))
    return v ? ` ${a}="${v[1]}"` : '' }).join('')
  return `<svg x="${r1(x)}" y="${r1(y)}" width="${r1(w)}" height="${r1(h)}"${vb}${ov}${paint} ` +
         `preserveAspectRatio="xMidYMid meet">${inner}</svg>`
}

// A true-vector SVG keeps EVERY point as its own element, so a big point cloud (e.g. a 100k+-cell UMAP)
// makes a heavy file that can be slow to open / edit in Illustrator. ~8 MB ≈ a few hundred thousand
// dots — past that, warn the user (non-blocking) so a "why is my export huge/slow" is never a surprise.
export const SVG_SIZE_WARN_BYTES = 8_000_000
// Returns a human warning if the generated SVG is large enough to be sluggish in Illustrator, else null.
// Uses byte size (not a point count) so it catches ANY massive element — a big UMAP, a dense gating
// overlay, a whole board — through one check.
export function svgSizeWarning(svg: string, label = 'This figure'): string | null {
  if (svg.length <= SVG_SIZE_WARN_BYTES) return null
  return `${label} is a ~${(svg.length / 1e6).toFixed(0)} MB vector SVG — a large point cloud keeps every ` +
    `dot as an editable element, so the file may be slow to open in Illustrator. For a quick view use ` +
    `PNG/PDF, or export a smaller selection.`
}

// trigger a browser download of a text string (SVG / CSV) — thin wrapper over downloadBlob
export function downloadText(name: string, text: string, mime = 'text/plain') {
  downloadBlob(name, new Blob([text], { type: mime }))
}

// ── HTML overlays → SVG (the legend / title a canvas plot floats over its <svg>) ─────────────────────
//
// A Plot chart's legend + title are absolute HTML over a bare <svg> (`plots/overlays.ts`), so they are not
// in the SVG an export serialises. The export snapshots them as laid out on screen — each text run and
// each swatch/ramp <svg> at its measured rect — and draws them into the exported SVG as vector elements.
// Measuring instead of re-laying-out means the wrap, the gaps and the reserved band are the browser's,
// and it stays one rule for any overlay a chart grows.

/** One measured piece of an overlay, in the plot host's CSS-px space. */
export type OverlayItem =
  | { kind: 'text'; x: number; y: number; h: number; text: string; size: number; weight?: string; fill: string }
  | { kind: 'svg'; x: number; y: number; w: number; h: number; markup: string; color: string }

/** The SVG body (no root) drawing measured overlay items. Text is vertically centred on its line box. */
export function overlaySvgBody(items: OverlayItem[]): string {
  let body = ''
  for (const it of items) {
    if (it.kind === 'text') {
      if (!it.text.trim()) continue
      // anchor stated: the plot's root <svg> carries text-anchor="middle", which a bare <text> inherits
      body += svgText(it.x, it.y + it.h / 2, it.text, { fill: it.fill, size: it.size, weight: it.weight, anchor: 'start' })
        .replace('<text ', '<text dominant-baseline="central" ')
    } else {
      // a continuous ramp is a canvas-made <image href> — Inkscape needs `xlink:href` (see svgImage); the
      // document svgDoc builds around this body declares the prefix
      const markup = it.markup.replace(/(<image\b[^>]*?\s)href=/g, '$1xlink:href=')
        // …and the screen's ink comes off the root (`legendOverlay` styles it), or it would beat `it.color`
        .replace(/(<svg\b[^>]*?\sstyle=")([^"]*)"/i, (_m, head: string, css: string) =>
          `${head}${css.replace(/(^|;)\s*color\s*:[^;]*/gi, '$1')}"`)
      // overflow visible: a ramp's end tick labels sit past its box, as they do on screen
      const nested = nestSvg(markup, it.x, it.y, it.w, it.h, { overflow: 'visible' })
      // a ramp's ticks and label are `currentColor` — give them the export's ink, not the screen's
      if (nested) body += `<g color="${it.color}" style="color:${it.color}">${nested}</g>`
    }
  }
  return body ? `<g class="cc-export-overlay">${body}</g>` : ''
}

/**
 * Measure the overlay nodes floated over `host` into `OverlayItem`s. `ink` overrides the text colour
 * (the light-theme export of a dark-theme plot); null keeps each text's on-screen colour.
 */
export function collectOverlayItems(host: HTMLElement, nodes: (Element | null)[], ink: string | null): OverlayItem[] {
  const hr = host.getBoundingClientRect()
  const k = host.clientWidth ? hr.width / host.clientWidth : 1     // ancestor CSS zoom (see plotHostToImageURL)
  const at = (r: DOMRect) => ({ x: (r.left - hr.left) / k, y: (r.top - hr.top) / k, w: r.width / k, h: r.height / k })
  const out: OverlayItem[] = []
  const walk = (el: Element) => {
    if (el.tagName.toLowerCase() === 'svg') {
      const r = at(el.getBoundingClientRect())
      if (r.w > 0 && r.h > 0) out.push({ kind: 'svg', ...r, markup: new XMLSerializer().serializeToString(el),
                                         color: ink ?? getComputedStyle(el).color })
      return
    }
    if (el.tagName.toLowerCase() === 'style') return
    for (const child of Array.from(el.childNodes)) {
      if (child.nodeType === 1) { walk(child as Element); continue }
      if (child.nodeType !== 3 || !child.textContent?.trim()) continue
      const range = document.createRange(); range.selectNodeContents(child)
      const r = at(range.getBoundingClientRect())
      const cs = getComputedStyle(el)
      out.push({ kind: 'text', x: r.x, y: r.y, h: r.h, text: child.textContent.trim(),
                 size: parseFloat(cs.fontSize) || 11, weight: Number(cs.fontWeight) >= 600 ? cs.fontWeight : undefined,
                 fill: ink ?? cs.color })
    }
  }
  for (const n of nodes) if (n) walk(n)
  return out
}

/** A copy of `svg` with the overlay items drawn on top (the input is not touched). */
export function svgWithOverlays(svg: SVGSVGElement, items: OverlayItem[]): SVGSVGElement {
  const out = svg.cloneNode(true) as SVGSVGElement
  const body = overlaySvgBody(items)
  if (!body) return out
  const doc = new DOMParser().parseFromString(
    svgDoc({ width: out.width.baseVal.value || 1, height: out.height.baseVal.value || 1, body }), 'image/svg+xml')
  for (const n of Array.from(doc.documentElement.childNodes)) out.appendChild(document.importNode(n, true))
  return out
}

/** Height of the caption band `svgWithCaption` adds under a chart, in SVG px. */
export const CAPTION_H = 16

/**
 * The chart with one caption line under it (a summary plot's n and how its points and test were made —
 * `plotCaption`), so every export of the plot carries it: the PDF, the board SVG, a downloaded image and
 * the MCP plot image all go through the panel's one `toImageURL`. The band is added below the chart, so
 * nothing in the chart moves. '' returns the chart unchanged.
 */
export function svgWithCaption(svg: SVGSVGElement, caption: string, ink = PAPER_INK): SVGSVGElement {
  if (!caption) return svg
  const out = svg.cloneNode(true) as SVGSVGElement
  const w = out.width.baseVal.value || Number(out.getAttribute('width')) || 1
  const h = out.height.baseVal.value || Number(out.getAttribute('height')) || 1
  out.setAttribute('height', String(h + CAPTION_H))
  const vb = out.viewBox?.baseVal
  if (vb && vb.width) out.setAttribute('viewBox', `${vb.x} ${vb.y} ${vb.width} ${vb.height + CAPTION_H}`)
  const doc = new DOMParser().parseFromString(svgDoc({ width: w, height: h + CAPTION_H,
    body: svgText(w / 2, h + CAPTION_H - 4, caption, { fill: ink, size: 10, anchor: 'middle' }) }), 'image/svg+xml')
  for (const n of Array.from(doc.documentElement.childNodes)) out.appendChild(document.importNode(n, true))
  return out
}

/** `svgWithCaption` for an SVG document held as text: the document nested above one caption band. */
export function svgTextWithCaption(svg: string, caption: string, ground = PAPER, ink = PAPER_INK): string {
  const root = caption ? svg.match(/<svg\b[^>]*>/i)?.[0] : undefined
  if (!root) return svg
  const vb = (root.match(/viewBox\s*=\s*"([^"]*)"/i)?.[1] ?? '').trim().split(/[\s,]+/).map(Number)
  const dim = (a: string, i: number) => Number(root.match(new RegExp(`\\b${a}\\s*=\\s*"([\\d.]+)`, 'i'))?.[1]) || vb[i] || 1
  const w = dim('width', 2), h = dim('height', 3)
  return svgDoc({ width: w, height: h + CAPTION_H, background: ground,
    body: nestSvg(svg, 0, 0, w, h) + svgText(w / 2, h + CAPTION_H - 4, caption, { fill: ink, size: 10, anchor: 'middle' }) })
}

/**
 * An exported image (PNG or SVG data URL) with one caption line under it, for the plots whose export is an
 * element capture or a canvas composite, not one <svg>. `width`: the exported element's CSS width, which
 * sizes the band on a hi-DPI PNG. '' returns the image unchanged.
 */
export async function imageUrlWithCaption(url: string | null, caption: string, width: number, ground = PAPER): Promise<string | null> {
  if (!url || !caption) return url
  if (url.startsWith('data:image/svg')) {
    const i = url.indexOf(',')
    return url.slice(0, i + 1) + encodeURIComponent(svgTextWithCaption(decodeURIComponent(url.slice(i + 1)), caption, ground))
  }
  const img = await loadImg(url)
  if (!img) return url
  const k = img.naturalWidth / Math.max(1, width)
  const c = document.createElement('canvas')
  c.width = img.naturalWidth; c.height = img.naturalHeight + Math.round(CAPTION_H * k)
  const ctx = c.getContext('2d')
  if (!ctx) return url
  ctx.fillStyle = ground; ctx.fillRect(0, 0, c.width, c.height)
  ctx.drawImage(img, 0, 0)
  ctx.fillStyle = PAPER_INK; ctx.textAlign = 'center'; ctx.font = `${10 * k}px system-ui, sans-serif`
  ctx.fillText(caption, c.width / 2, c.height - 4 * k)
  return c.toDataURL('image/png')
}

/**
 * Split a figure into its chart <svg> and the sibling overlays to snapshot around it. `chart` defaults to
 * the figure's last direct <svg> (a Plot `<figure>`); pass it when the chart sits inside a child — a
 * view's own caption list beside its plot host — and the child holding it is not an overlay.
 */
export function figureParts(fig: Element, chart?: Element | null): { chart: Element; overlays: Element[] } | null {
  const kids = Array.from(fig.children)
  const c = chart ?? kids.filter(k => k.tagName.toLowerCase() === 'svg').pop()
  if (!c) return null
  return { chart: c, overlays: kids.filter(k => k !== c && !k.contains(c)) }
}

/**
 * A figure (a Plot `<figure>` with an inline `legend: true`, or a view's caption key + plot host) as ONE
 * light-theme SVG: the chart nested at its rect, the legend/captions snapshotted in. `svgOf` on a figure
 * returned only its first <svg>, which dropped the legend — or WAS the legend ramp. An HTML swatch must be
 * an <svg> to survive: `collectOverlayItems` snapshots text and <svg>, not CSS backgrounds.
 */
export function figureToSvg(fig: Element, ink: string | null, background = PAPER,
                            chartEl?: Element | null): string | null {
  const parts = figureParts(fig, chartEl)
  if (!parts) return null
  const { chart, overlays } = parts
  const fr = fig.getBoundingClientRect()
  const w = (fig as HTMLElement).clientWidth || fr.width, h = (fig as HTMLElement).clientHeight || fr.height
  const k = w ? fr.width / w : 1
  const cr = chart.getBoundingClientRect()
  const body = nestSvg(new XMLSerializer().serializeToString(chart), (cr.left - fr.left) / k, (cr.top - fr.top) / k,
                       cr.width / k, cr.height / k, { overflow: 'visible' }) +
               overlaySvgBody(collectOverlayItems(fig as HTMLElement, overlays, ink))
  return svgDoc({ width: w, height: h, background, body })
}
