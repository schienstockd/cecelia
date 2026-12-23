import { ref, watch, onBeforeUnmount, inject, type InjectionKey, type Ref } from 'vue'
import { snapPosition } from '../utils/panelSnap'
import type { Rect } from '../utils/panelBounds'

/** The canvas's Snap toggle, provided by `useFloatingCanvas` from its persisted `shared` bag. */
export const CANVAS_SNAP_KEY: InjectionKey<() => boolean> = Symbol('canvasSnap')
/** The canvas's outer box (`.floating-canvas`, outside the zoom transform), provided by
 *  `useFloatingCanvas`. A maximised `CanvasPanel` teleports into it and fills its visible part. */
export const CANVAS_HOST_KEY: InjectionKey<Ref<HTMLElement | null>> = Symbol('canvasHost')
/** The canvas's minimise tray, provided by `useFloatingCanvas`. Panels are addressed by their
 *  `persistKey` (`${canvasKey}:${panelId}`); a panel reports its title, whether Claude added it, and
 *  how to close it (its host's own remove), so the tray can name, group and close it. */
export interface TrayPanelMeta { title: string; claude: boolean; close?: () => void }   // no close: not removable
export interface CanvasTray {
  isMinimised: (persistKey: string) => boolean
  setMinimised: (persistKey: string, on: boolean) => void
  setMeta: (persistKey: string, meta: TrayPanelMeta | null) => void
  items: Readonly<Ref<{ key: string; title: string; claude: boolean; closable: boolean; at: number }[]>>
  /** Close these panels (the closable ones); the last close can be undone until the next one or until it expires. */
  close: (persistKeys: string[]) => void
  undo: () => void
  /** How many plots the last close took, while it can still be undone. */
  undoable: Readonly<Ref<number>>
}
export const CANVAS_TRAY_KEY: InjectionKey<CanvasTray> = Symbol('canvasTray')
/** Marks a floating panel's root, so a dragged panel can find the others to snap to. */
export const SNAP_PANEL_ATTR = 'data-snap-panel'

/**
 * Tile/Cascade command from the workspace; `seq` bumps to force a re-apply.
 *
 * `cell` marks `w`/`h` as a GRID CELL — a box the panel must not exceed — rather than a size to
 * adopt. Tile sets it; Cascade does not, because a staggered window has no row below it to overflow
 * and clamping it would only make the plot smaller for no reason. It matters to panels that resize
 * themselves: see `CanvasPanel`'s `fitted` / `utils/tileGrid.ts`.
 */
export interface ArrangeCmd { x: number; y: number; w: number; h: number; seq: number; cell?: boolean }

/**
 * Shared drag-to-move + clamp-to-parent behaviour for free-floating canvas panels (the gating
 * plot panels, the population manager, and the upcoming summary / track plot panels). The panel
 * is positioned `absolute` within its `offsetParent`; `pos` is the `{x,y}` the caller binds to
 * `left`/`top`. Dragging is started from a handle via `startDrag` (mousedown). An optional
 * `arrange` getter lets the workspace tile/cascade: when its `seq` changes we set position (state)
 * and size (imperatively, since CSS `resize` otherwise owns the size).
 *
 * Extracted verbatim from the duplicated logic in GatePlotPanel + PopulationManager so every
 * floating panel behaves identically and there is one place to fix the clamp maths.
 *
 * NOT the same as the `components/FloatingPanel.vue` component — that is a top-level viewport window
 * (position: fixed, pointer-drag + resize handle + collapse + localStorage persistence). This drives
 * the zoomable-canvas panels (position: absolute, mouse-drag with zoom compensation + tile/cascade
 * arrange, size via CSS `resize`). Different coordinate system, event model, and feature set — a
 * deliberate split, not duplication to merge (see INVENTORY.md).
 */
export function useFloatingPanel(
  el: Ref<HTMLElement | null>,
  opts: {
    initial?: { x: number; y: number }
    margin?: number
    onActivate?: () => void
    arrange?: () => ArrangeCmd | null | undefined
    // current visual zoom of the canvas (CSS transform:scale). Positions (`pos`) are in UNSCALED CSS
    // px, but the mouse moves in screen px — so a screen delta moves the panel by delta/zoom in CSS
    // space. Default 1 (no zoom). See useCanvasZoom.
    zoom?: () => number
  } = {},
) {
  const margin = opts.margin ?? 24
  const pos = ref({ x: opts.initial?.x ?? 16, y: opts.initial?.y ?? 16 })
  // Snap (the canvas toggle): edges to the other panels' and the canvas's while dragging (utils/panelSnap)
  const snapOn = inject(CANVAS_SNAP_KEY, () => false)
  function snapped(x: number, y: number) {
    const node = el.value, par = node?.offsetParent as HTMLElement | null
    if (!node || !par || !snapOn()) return { x, y }
    const others: Rect[] = []
    for (const o of par.querySelectorAll<HTMLElement>(`[${SNAP_PANEL_ATTR}]`))
      if (o !== node && o.offsetParent === par)
        others.push({ x: o.offsetLeft, y: o.offsetTop, w: o.offsetWidth, h: o.offsetHeight })
    return snapPosition({ x, y, w: node.offsetWidth, h: node.offsetHeight }, others)
  }
  // drag tracked from the START mouse+pos so we can divide the screen-space delta by the zoom
  let dragging = false, sx = 0, sy = 0, spx = 0, spy = 0

  function clamp(x: number, y: number) {
    const node = el.value
    const par = node?.offsetParent as HTMLElement | null
    if (!node || !par) return { x, y }
    return {
      x: Math.min(Math.max(x, margin - node.offsetWidth), par.clientWidth - margin),
      y: Math.min(Math.max(y, 0), par.clientHeight - margin),
    }
  }
  function onMove(e: MouseEvent) {
    if (!dragging) return
    const z = opts.zoom?.() ?? 1
    const c = clamp(spx + (e.clientX - sx) / z, spy + (e.clientY - sy) / z)
    pos.value = snapped(c.x, c.y)
  }
  function endDrag() {
    dragging = false
    window.removeEventListener('mousemove', onMove)
    window.removeEventListener('mouseup', endDrag)
  }
  function startDrag(e: MouseEvent) {
    opts.onActivate?.()
    dragging = true
    sx = e.clientX; sy = e.clientY; spx = pos.value.x; spy = pos.value.y
    window.addEventListener('mousemove', onMove)
    window.addEventListener('mouseup', endDrag)
  }
  onBeforeUnmount(endDrag)

  if (opts.arrange) {
    watch(() => opts.arrange!()?.seq, () => {
      const a = opts.arrange!(); const node = el.value
      if (!a || !node) return
      pos.value = { x: a.x, y: a.y }
      node.style.width = a.w + 'px'
      node.style.height = a.h + 'px'
    })
  }

  return { pos, startDrag, endDrag, clamp }
}
