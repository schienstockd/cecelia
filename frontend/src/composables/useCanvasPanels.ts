import { computed, unref, watch, type Ref } from 'vue'
import { useCanvasPanelsStore, type PanelGeom } from '../stores/canvasPanels'
import type { ArrangeCmd } from './useFloatingPanel'
import { tileGrid, tileCell, fixedGrid, rowsLayout, completeRows, TILE_GAP } from '../utils/tileGrid'
import { contentBox } from './useCanvasWorkspace'
import { minimisePanel, unminimisePanel } from '../utils/canvasTray'

/** One panel on a canvas: a stable id, an optional Tile/Cascade command, and opaque per-panel
 *  state owned by the host (e.g. gating's displayed-parent/highlight; a summary plot's spec). */
/** How far a duplicated panel is offset from its source (px), so the copy doesn't hide it. */
const DUP_OFFSET = 30

// `minimised`: parked in the canvas's tray (FloatingCanvasHost) — still mounted, just hidden; Tile and
// Cascade lay out the others. Persisted with the canvas, so a reload doesn't spread them back out.
// `minimisedAt` orders the tray, most recent first; `overlapped` names the plots that already overlapped
// it then (a cascade), which don't count as having taken its spot when it comes back.
export interface CanvasItem<S> { id: number; arrange: ArrangeCmd | null; state: S; minimised?: boolean; minimisedAt?: number; overlapped?: number[] }
/** Closed panels as they were, for the tray's Undo (`snapshot` → close → `putBack`). */
export interface PanelSnapshot { items: { index: number; item: CanvasItem<unknown> }[]; geoms: Record<string, PanelGeom> }

/**
 * Workspace logic shared by every plot canvas (gating, summary, track-gating, the universal canvas):
 * an array of floating panels with add / remove / Tile / Cascade and a tracked active panel. The
 * panel CHROME is `CanvasPanel`; what's inside each panel and the per-panel `state` shape are the
 * host's concern. `canvasRef` is the workspace element (used to size the Tile grid).
 *
 * `key` identifies the canvas. It may be a plain string OR a reactive source (Ref / getter) — pass a
 * reactive key that embeds the active image (+ segmentation), e.g. `summary:{module}:{imageUid}` or
 * `gate:{popType}:{imageUid}:{valueName}`, and the canvas rebinds to THAT (image, …)'s own entry when
 * the selection changes. State is held in the `canvasPanels` store under the current key, so open
 * plots PERSIST across navigation AND per image, instead of being pruned to a single shared entry.
 */
export function useCanvasPanels<S>(
  canvasRef: Ref<HTMLElement | null>, makeState: () => S,
  key: string | Ref<string> | (() => string),
  // `squareCells`: this canvas's panels snap themselves to 1:1 (`CanvasPanel :square`), so Tile must
  // hand out SQUARE cells — a cell wider than it is tall makes them overflow their own row. Set by
  // the gating pages; see utils/tileGrid.ts for the arithmetic and the failure it fixes.
  //
  // `tileBox`: the box Tile lays its grid in. Pass the VIEWPORT-derived workspace size
  // (`useCanvasWorkspace`'s `workspaceBase`), not the live element: the workspace GROWS to hold the
  // grid Tile produced, so measuring it here would feed that height back in and Tile would lay out
  // differently the second time you pressed it. Falls back to measuring `canvasRef` when a host
  // hasn't been wired for growth.
  opts: { squareCells?: boolean; tileBox?: () => { w: number; h: number } } = {},
) {
  const store = useCanvasPanelsStore()
  const keyRef = computed(() => (typeof key === 'function' ? key() : unref(key)))
  // Ensure the entry for the CURRENT key exists; re-ensure when the key changes (image/segmentation
  // switch) so each gets its own panels. The store watcher persists; nothing is pruned across images.
  watch(keyRef, k => store.ensure(k), { immediate: true })
  const cur = () => store.ensure(keyRef.value)

  // Writable views over the CURRENT entry (re-evaluated when the key changes).
  const panels = computed<CanvasItem<S>[]>({
    get: () => cur().panels as unknown as CanvasItem<S>[],
    set: v => { cur().panels = v as unknown as CanvasItem<unknown>[] },
  })
  const activeId = computed<number>({ get: () => cur().activeId, set: v => { cur().activeId = v } })
  const shared = computed<Record<string, unknown>>({ get: () => cur().shared, set: v => { cur().shared = v } })

  function add(): number {
    const e = cur()
    const id = ++e.nextId
    e.panels.push({ id, arrange: null, state: makeState() })
    e.activeId = id
    return id
  }
  // Duplicate: new panels at the SOURCE's size — ONE path for every "spawn plots from this plot"
  // action. Seeds each copy's persisted geometry before it mounts (CanvasPanel restores position +
  // size from it), because a bare `add()` lands at the default size and the user has to resize the
  // copies to compare them. The host still copies the panel's `state` (its shape is the host's concern).
  //  • `count` 1 (Duplicate): the copy is nudged down-right so both stay visible.
  //  • `count` > 1 (Show series): the source and its copies form a grid of source-sized cells that
  //    starts at the source and wraps at the workspace edge (`fixedGrid` + Tile's `tileCell`), so the
  //    set sits side by side rather than piled at one offset. Other panels are left where they are.
  // A source with no saved geometry (never mounted) leaves the copies at the default placement.
  function duplicate(srcId: number): number
  function duplicate(srcId: number, count: number): number[]
  function duplicate(srcId: number, count?: number): number | number[] {
    const n = Math.max(1, count ?? 1)
    const ids = Array.from({ length: n }, () => add())
    const g = store.getGeom(`${keyRef.value}:${srcId}`)
    if (g) {
      const ox = g.x - TILE_GAP, oy = g.y - TILE_GAP   // grid origin: the source is cell 0
      const box = tileBoxNow()
      const grid = fixedGrid(n + 1, g.w, g.h, box ? box.w - ox : Infinity, TILE_GAP)
      ids.forEach((id, i) => {
        const at = n === 1 ? { x: g.x + DUP_OFFSET, y: g.y + DUP_OFFSET } : tileCell(i + 1, grid)
        store.setGeom(`${keyRef.value}:${id}`, n === 1 ? { ...g, ...at } : { ...g, x: ox + at.x, y: oy + at.y })
      })
    }
    return count === undefined ? ids[0] : ids
  }
  function remove(id: number) {
    const e = cur()
    e.panels = e.panels.filter(p => p.id !== id)
    if (e.activeId === id) e.activeId = e.panels.at(-1)?.id ?? 0
    store.delGeom(`${keyRef.value}:${id}`)        // drop the removed panel's persisted geometry
  }
  // Close every plot on THIS canvas — the "I opened fifteen and want to start over" reset, since
  // closing them one X at a time is the only alternative. Scoped to the current key, so the other
  // images'/segmentations' canvases keep their panels (each key is its own entry, see above).
  // Drops each panel's persisted geometry exactly as `remove` does — leaving it behind would place
  // the next panel that happens to reuse a freed id at the closed one's position.
  function removeAll() {
    const e = cur()
    for (const p of e.panels) store.delGeom(`${keyRef.value}:${p.id}`)
    e.panels = []
    e.activeId = 0
  }
  // the box Tile (and a series' wrap) lays out in — see `opts.tileBox`
  const tileBoxNow = () => opts.tileBox?.() ??
    (canvasRef.value ? { w: canvasRef.value.clientWidth, h: canvasRef.value.clientHeight } : null)
  // Cascade ("windowed"): stagger overlapping windows at a default size
  // Tile/Cascade lay out the panels that are SHOWN — a minimised one keeps its slot-less place in the tray
  function arrangeShown(e: { panels: CanvasItem<unknown>[] }, at: (i: number) => ArrangeCmd) {
    let i = 0
    e.panels = e.panels.map(p => (p.minimised ? p : { ...p, arrange: at(i++) }))
  }
  function arrangeCascade() {
    const e = cur()
    arrangeShown(e, i => ({ x: 16 + i * 34, y: 16 + i * 34, w: 460, h: 440, seq: ++e.arrangeSeq }))
  }
  // Tile (grid): fill the workspace with a near-square grid. `cols` (optional) pins the column
  // count — the UI's Columns knob (`CanvasArrangeButtons`) → escape hatch for the
  // narrow/unmeasured-viewport collapse to 1 column. Auto (undefined/0) keeps the default sqrt-shape.
  function arrangeGrid(cols?: number) {
    const e = cur()
    const n = e.panels.filter(p => !p.minimised).length
    const box = tileBoxNow()
    if (!box || !n) return
    const g = tileGrid(n, box.w, box.h,
      { mode: opts.squareCells ? 'square' : 'fill', cols: cols && cols > 0 ? cols : undefined })
    arrangeShown(e, i => ({ ...tileCell(i, g), w: g.w, h: g.h, cell: true, seq: ++e.arrangeSeq }))
  }
  // Rows asked for by id (MCP `arrange_plots`): each row splits the width, the panels not named go in
  // rows below (utils/tileGrid.ts `completeRows` / `rowsLayout`). Written as Tile writes, so it persists.
  function arrangeRows(asked: number[][]): { arranged: number; unknown: number[] } {
    const e = cur()
    const box = tileBoxNow()
    // a minimised panel joins the rows only when it is asked for by id — and then comes out of the tray
    const askedIds = new Set(asked.flat())
    const { rows, unknown } = completeRows(asked, e.panels.filter(p => !p.minimised || askedIds.has(p.id)).map(p => p.id))
    if (!box) return { arranged: 0, unknown }
    const cells = new Map(rowsLayout(rows, box.w, box.h).map(c => [c.id, c]))
    e.panels = e.panels.map(p => {
      const c = cells.get(p.id)
      if (!c) return p
      const { minimisedAt: _at, overlapped: _ov, ...rest } = p   // out of the tray: drop its tray notes
      return { ...rest, minimised: false, arrange: { x: c.x, y: c.y, w: c.w, h: c.h, cell: true, seq: ++e.arrangeSeq } }
    })
    return { arranged: cells.size, unknown }
  }
  const activePanel = computed(() => panels.value.find(p => p.id === activeId.value))
  // Into the tray and back: `utils/canvasTray.ts` (the one way back, shared with Kiwi's mark, a focus
  // restore and a redraw — to a clear spot if a plot was put on its own since).
  function setMinimised(id: number, on: boolean) {
    const e = cur(), geomOf = (q: number) => store.getGeom(`${keyRef.value}:${q}`)
    if (on) { minimisePanel(e, id, geomOf); return }
    unminimisePanel(e, id, geomOf, tileBoxNow()?.w ?? Infinity)
    if (e.panels.some(p => p.id === id)) activeId.value = id   // back from the tray = the one you're about to use
  }
  // The tray's Undo: what closing these panels would lose (the items, where they sat, their geometry) …
  function snapshot(ids: number[]): PanelSnapshot {
    const e = cur(), want = new Set(ids)
    const items = e.panels.map((item, index) => ({ index, item: JSON.parse(JSON.stringify(item)) as CanvasItem<unknown> }))
      .filter(x => want.has(x.item.id))
    const geoms: Record<string, PanelGeom> = {}
    for (const id of ids) { const g = store.getGeom(`${keyRef.value}:${id}`); if (g) geoms[id] = { ...g } }
    return { items, geoms }
  }
  // … and putting them back, each at its old place in the list. Ids are never reused, so none clash.
  function putBack(s: PanelSnapshot) {
    const e = cur()
    for (const [id, g] of Object.entries(s.geoms)) store.setGeom(`${keyRef.value}:${id}`, g)
    const panels = [...e.panels]
    for (const { index, item } of s.items)
      if (!panels.some(p => p.id === item.id)) panels.splice(Math.min(index, panels.length), 0, item)
    e.panels = panels
  }

  // Bounding box of the placed panels (max right/bottom over this canvas's persisted geometry), in
  // unscaled workspace px. Hosts feed it to `useCanvasZoom` so "Fit" fits the actual plots, not the
  // (zoom-dependent) workspace size — see useCanvasWorkspace.
  // Same object while the box is unchanged, so dragging a panel inside the canvas re-renders nothing
  // but that panel (see `contentBox`).
  const contentBounds = computed<{ w: number; h: number }>(prev => contentBox(store.geom, `${keyRef.value}:`, prev))

  return { panels, activeId, activePanel, shared, add, duplicate, remove, removeAll, arrangeGrid, arrangeCascade, arrangeRows, setMinimised, snapshot, putBack, keyRef, contentBounds }
}
