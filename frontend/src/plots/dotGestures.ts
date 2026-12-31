// Clicking and dragging over the dots of a plot: the one set of gestures for every chart whose dots can be picked
// (`PlotChart.vue`, `TrackDiagnosticsView.vue`). A click names one dot; a plain drag is a freeform lasso, Shift+drag a
// rectangle. What a dot IS stays with the caller: it stamps its circles (`stampCircles`) and reads them back.
import { pointInPoly } from '../utils/drawGeometry'

/** The class of a mark whose circles can be picked: give it to the mark as `className`. */
export const BRUSH_DOT_CLASS = 'cc-brush-dot'
const BRUSH_MIN_PX = 4   // a shorter drag selects nothing and clears nothing

/** A mark's `render` hook that stamps each circle with what row it is. Plot binds the row's INDEX to
 *  `__data__`, not the row, so a delegate can only read what was stamped. Runs after the default render. */
export function stampCircles(stamp: (circle: SVGCircleElement, row: number) => void) {
  return (index: number[], scales: unknown, values: unknown, dimensions: unknown,
          context: unknown, next: (...a: unknown[]) => SVGGElement | null) => {
    const g = next(index, scales, values, dimensions, context)
    g?.querySelectorAll('circle').forEach((c, i) => { if (i < index.length) stamp(c, index[i]) })
    return g
  }
}

export interface DotGestures {
  /** `additive`: Shift, Ctrl or ⌘ was held. */
  click: (dot: SVGCircleElement, additive: boolean) => void
  /** The dots inside a finished lasso or rectangle; none when it caught nothing. */
  drag: (dots: SVGCircleElement[]) => void
}

/** Listen on this svg. The listeners go with it: a redraw makes a new one. */
export function attachDotGestures(svg: SVGSVGElement, on: DotGestures): void {
  svg.addEventListener('click', e => {
    // the group's background, between dots, is not a circle
    const target = e.target as Element | null
    if (target?.tagName !== 'circle' || !target.parentElement?.classList?.contains(BRUSH_DOT_CLASS)) return
    on.click(target as SVGCircleElement, e.shiftKey || e.ctrlKey || e.metaKey)
  })
  // dots that can be picked look it: a pointer over them, a crosshair during a drag
  const style = document.createElement('style')
  style.textContent = `
    .cc-brush-dot { cursor: pointer; }
    svg.cc-brushing, svg.cc-brushing * { cursor: crosshair !important; }
    .cc-brush-rect,
    .cc-brush-lasso { fill: color-mix(in srgb, currentColor 15%, transparent);
                      stroke: currentColor; stroke-width: 1; stroke-dasharray: 3 3;
                      pointer-events: none; }
  `
  svg.prepend(style)

  // Freeform LASSO (plain drag) + axis-aligned RECT (shift+drag) — Option B bulk write side.
  // Lasso is the default gesture because a freeform loop is what "select this cluster" looks
  // like on a jitter cloud; the rect stays for axis-aligned pulls (e.g. "everything above y=X").
  //
  // COORDINATE SPACE: all hit-testing happens in CLIENT (screen) coordinates. Reason: Observable
  // Plot wraps each mark group in `<g transform="translate(margin.left, margin.top)">`, so a
  // circle's `cx`/`cy` attributes are in the GROUP's local space — not the svg root's. Mixing
  // those with mouse positions produced by `getScreenCTM().inverse()` (which land in the svg
  // root's space) misses every dot. Client coordinates are the one space both sides can share
  // without walking a CTM chain: mouse events already give clientX/clientY, and each circle's
  // `getBoundingClientRect()` puts it in the same frame. The visible overlay (rect / path) is
  // still drawn in svg-root space via inverse-CTM'd screen points, so the shape follows the
  // cursor regardless of the group transform.
  type Pt = { x: number; y: number }         // client-space (px in the viewport)
  type Svg = { x: number; y: number }        // svg-root user-space (for the overlay path)
  let brushMode: 'rect' | 'lasso' | null = null
  let brushStartClient: Pt | null = null
  let brushTravel = 0                        // farthest the drag got from its start, client px
  let brushRect: SVGRectElement | null = null
  let brushStartSvg: Svg | null = null       // for drawing the rect overlay
  let lassoPath: SVGPathElement | null = null
  let lassoClient: Pt[] = []                 // hit-test vertices (client coords)
  let lassoSvg: Svg[] = []                   // drawing vertices (svg-root coords)

  const toSvg = (e: MouseEvent): Svg | null => {
    const pt = svg.createSVGPoint()
    pt.x = e.clientX; pt.y = e.clientY
    const ctm = svg.getScreenCTM()?.inverse()
    if (!ctm) return null
    const p = pt.matrixTransform(ctm)
    return { x: p.x, y: p.y }
  }

  const trackTravel = (e: MouseEvent) => {
    if (brushStartClient)
      brushTravel = Math.max(brushTravel, Math.hypot(e.clientX - brushStartClient.x, e.clientY - brushStartClient.y))
  }

  svg.addEventListener('mousedown', (e) => {
    if (e.button !== 0) return
    if ((e.target as Element).closest('.cc-brush-dot circle')) {   // click on dot handles itself
      if (e.shiftKey) e.preventDefault()                           // Shift+click would select page text
      return
    }
    const s = toSvg(e); if (!s) return
    brushStartClient = { x: e.clientX, y: e.clientY }
    brushTravel = 0
    brushStartSvg = s
    brushMode = e.shiftKey ? 'rect' : 'lasso'
    if (brushMode === 'rect') {
      brushRect = document.createElementNS('http://www.w3.org/2000/svg', 'rect')
      brushRect.setAttribute('class', 'cc-brush-rect')
      brushRect.setAttribute('x', String(s.x)); brushRect.setAttribute('y', String(s.y))
      brushRect.setAttribute('width', '0');    brushRect.setAttribute('height', '0')
      svg.appendChild(brushRect)
    } else {
      lassoClient = [{ x: e.clientX, y: e.clientY }]
      lassoSvg = [s]
      lassoPath = document.createElementNS('http://www.w3.org/2000/svg', 'path')
      lassoPath.setAttribute('class', 'cc-brush-lasso')
      lassoPath.setAttribute('d', `M ${s.x} ${s.y}`)
      svg.appendChild(lassoPath)
    }
    svg.classList.add('cc-brushing')
    // on the window: a loop round dots at the edge goes past it, and ends where the button is let go
    window.addEventListener('mousemove', moveBrush); window.addEventListener('mouseup', finishBrush)
    e.preventDefault()
  })

  const moveBrush = (e: MouseEvent) => {
    if (!brushMode || !brushStartSvg) return
    trackTravel(e)
    const s = toSvg(e); if (!s) return
    if (brushMode === 'rect' && brushRect) {
      const x = Math.min(brushStartSvg.x, s.x), y = Math.min(brushStartSvg.y, s.y)
      const w = Math.abs(s.x - brushStartSvg.x), h = Math.abs(s.y - brushStartSvg.y)
      brushRect.setAttribute('x', String(x)); brushRect.setAttribute('y', String(y))
      brushRect.setAttribute('width', String(w)); brushRect.setAttribute('height', String(h))
    } else if (brushMode === 'lasso' && lassoPath) {
      // Skip points closer than ~2 client-px to the last vertex — a raw mousemove stream at
      // sub-pixel spacing produces thousands of vertices that make point-in-polygon slower and
      // add nothing to the shape. Threshold squared to avoid a sqrt per event.
      const last = lassoClient[lassoClient.length - 1]
      if ((e.clientX - last.x) ** 2 + (e.clientY - last.y) ** 2 < 4) return
      lassoClient.push({ x: e.clientX, y: e.clientY })
      lassoSvg.push(s)
      lassoPath.setAttribute('d', `M ${lassoSvg[0].x} ${lassoSvg[0].y} ` +
        lassoSvg.slice(1).map(q => `L ${q.x} ${q.y}`).join(' ') + ' Z')
    }
  }

  // `hit` takes CLIENT coords (see COORDINATE SPACE above): one `getBoundingClientRect()` per dot, once per drag
  const hits = (hit: (cx: number, cy: number) => boolean) =>
    on.drag([...svg.querySelectorAll<SVGCircleElement>('g.cc-brush-dot circle, .cc-brush-dot > circle')].filter(c => {
      const r = c.getBoundingClientRect()
      return hit(r.left + r.width / 2, r.top + r.height / 2)
    }))

  const finishBrush = (e: MouseEvent) => {
    window.removeEventListener('mousemove', moveBrush); window.removeEventListener('mouseup', finishBrush)
    if (!brushMode || !brushStartClient) return
    const mode = brushMode
    trackTravel(e)
    const drawn = brushTravel >= BRUSH_MIN_PX      // less is a click that slipped
    if (mode === 'rect' && brushRect) {
      const startC = brushStartClient
      const cx0 = Math.min(startC.x, e.clientX), cx1 = Math.max(startC.x, e.clientX)
      const cy0 = Math.min(startC.y, e.clientY), cy1 = Math.max(startC.y, e.clientY)
      brushRect.remove(); brushRect = null
      // Reset mode BEFORE reporting so a downstream re-render can't re-enter mid-teardown.
      brushMode = null; brushStartClient = null; brushStartSvg = null; svg.classList.remove('cc-brushing')
      if (drawn) hits((cx, cy) => cx >= cx0 && cx <= cx1 && cy >= cy0 && cy <= cy1)
    } else if (mode === 'lasso' && lassoPath) {
      const pts = lassoClient
      lassoPath.remove(); lassoPath = null; lassoClient = []; lassoSvg = []
      brushMode = null; brushStartClient = null; brushStartSvg = null; svg.classList.remove('cc-brushing')
      const poly = pts.map(q => [q.x, q.y] as [number, number])
      if (drawn) hits((cx, cy) => pointInPoly([cx, cy], poly))
    }
  }
}
