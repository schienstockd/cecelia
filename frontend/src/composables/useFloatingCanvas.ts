import { ref, computed, provide, reactive, type Ref } from 'vue'
import { CANVAS_SNAP_KEY, CANVAS_HOST_KEY, CANVAS_TRAY_KEY, type CanvasTray, type TrayPanelMeta } from './useFloatingPanel'
import { useCanvasPanels, type PanelSnapshot } from './useCanvasPanels'
import { useCanvasWorkspace } from './useCanvasWorkspace'
import { useCanvasZoom, CANVAS_ZOOM_KEY } from './useCanvasZoom'
import { useFlash } from './useFlash'

/** How long a close from the tray can be undone. */
const UNDO_MS = 10_000

/**
 * The wiring every free-floating plot canvas repeats: workspace shell + zoomable panels + a zoom
 * level provided to the panel components inside. Was hand-rolled three times (SummaryCanvas,
 * GatingPlots, ClusterPlots) with the same interlocking calls to `useCanvasPanels`,
 * `useCanvasZoom`, `useCanvasWorkspace` and `provide(CANVAS_ZOOM_KEY, …)`; the identical block was
 * a divergence risk (a fix landing on one host and not the other two — the plot-Share stuck bug
 * that shipped only on SummaryCanvas was that class of drift).
 *
 * Pair with `FloatingCanvasHost.vue` — the component owns the `.floating-canvas / -scroll /
 * -zoom` triple and binds `bindCanvas`/`bindZoom` as callback refs on its inner divs. Callback
 * refs (rather than Ref props) sidestep Vue's template auto-unwrap: a Ref passed as
 * `:canvas-ref="canvasEl"` arrives on the child as the unwrapped `HTMLElement | null`, breaking
 * the ref-forwarding chain.
 *
 * `provide` is called on the CALLER'S component instance (Vue provide reads `getCurrentInstance()`),
 * so the injection reaches the panel components the caller renders inside the slot — as it did
 * when each parent hand-rolled the provide.
 */
export function useFloatingCanvas<S>(
  canvasKey: string | Ref<string> | (() => string),
  makeState: () => S,
  opts: { squareCells?: boolean } = {},
) {
  const canvasEl = ref<HTMLElement | null>(null)
  const zoomEl = ref<HTMLElement | null>(null)
  // Vue's VNodeRef callback signature is `(ref: Element | ComponentPublicInstance | null, …)` — a
  // template `:ref="fn"` binding hands the mounted node (or a component instance for `:ref` on a
  // component). We only bind these on native `<div>`s, so it's always an Element; the wider input
  // type is what typechecks against the framework type.
  type BindTarget = Element | { $el?: unknown } | null
  const bindCanvas = (el: BindTarget) => { canvasEl.value = (el as HTMLElement | null) }
  const bindZoom = (el: BindTarget) => { zoomEl.value = (el as HTMLElement | null) }

  const canvas = useCanvasPanels<S>(zoomEl, makeState, canvasKey,
    // `workspace` is declared BELOW; the getter defers the read until Tile runs, so temporal-dead-zone
    // never bites. Same trick the three hand-rolled hosts already used inline.
    { squareCells: opts.squareCells, tileBox: () => workspace.workspaceBase.value })
  const zoomApi = useCanvasZoom(canvasEl,
    () => ({ w: canvas.contentBounds.value.w || null, h: canvas.contentBounds.value.h }))
  provide(CANVAS_ZOOM_KEY, zoomApi.zoom)
  // Snap: dragged panels snap to each other and the canvas edges. On unless turned off; per canvas,
  // persisted in its bag.
  const snap = computed<boolean>({ get: () => canvas.shared.value.snap !== false, set: v => { canvas.shared.value.snap = v } })
  provide(CANVAS_SNAP_KEY, () => snap.value)
  // Maximise: a panel fills the canvas's outer box (the scroll viewport's parent, unzoomed) — see CanvasPanel.
  provide(CANVAS_HOST_KEY, computed(() => canvasEl.value?.parentElement ?? null))
  // Minimise: the flag lives on the panel item (persisted, skipped by Tile/Cascade); the tray
  // (CanvasTray, in the host's toolbar) lists the minimised panels by what they report here.
  const metas = reactive(new Map<string, TrayPanelMeta>())
  const idOf = (persistKey: string) => {
    const pre = `${canvas.keyRef.value}:`
    return persistKey.startsWith(pre) ? Number(persistKey.slice(pre.length)) : NaN
  }
  // Undo for a close from the tray: one step, kept until the next close or UNDO_MS (the flash window).
  const undoSnap = ref<PanelSnapshot | null>(null)
  const undoFlash = useFlash(UNDO_MS)
  const undoable = computed(() => (undoFlash.isOn() && undoSnap.value ? undoSnap.value.items.length : 0))
  const tray: CanvasTray = {
    isMinimised: k => !!canvas.panels.value.find(p => p.id === idOf(k))?.minimised,
    setMinimised: (k, on) => { const id = idOf(k); if (!Number.isNaN(id)) canvas.setMinimised(id, on) },
    setMeta: (k, m) => { if (m === null) metas.delete(k); else metas.set(k, m) },
    items: computed(() => canvas.panels.value.filter(p => p.minimised).map(p => {
      const key = `${canvas.keyRef.value}:${p.id}`, m = metas.get(key)
      return { key, title: m?.title ?? `Plot ${p.id}`, claude: !!m?.claude, closable: !!m?.close, at: p.minimisedAt ?? 0 }
    })),
    close: keys => {
      keys = keys.filter(k => metas.get(k)?.close)
      const ids = keys.map(idOf).filter(id => !Number.isNaN(id))
      if (!ids.length) return
      const snap = canvas.snapshot(ids)
      // through the panel's own close (the host's remove, which also clears what it keeps per panel)
      for (const k of keys) metas.get(k)!.close!()
      undoSnap.value = snap
      undoFlash.flash()
    },
    undo: () => { if (undoable.value) canvas.putBack(undoSnap.value!); undoSnap.value = null },
    undoable,
  }
  provide(CANVAS_TRAY_KEY, tray)
  const workspace = useCanvasWorkspace(canvasEl, zoomApi.zoom, () => canvas.contentBounds.value)

  return {
    bindCanvas, bindZoom,
    workspaceStyle: workspace.workspaceStyle,
    hostStyle: workspace.hostStyle,
    workspaceBase: workspace.workspaceBase,
    // useCanvasPanels
    panels: canvas.panels,
    activeId: canvas.activeId,
    activePanel: canvas.activePanel,
    shared: canvas.shared,
    snap,
    add: canvas.add,
    duplicate: canvas.duplicate,
    remove: canvas.remove,
    removeAll: canvas.removeAll,
    arrangeGrid: canvas.arrangeGrid,
    arrangeRows: canvas.arrangeRows,
    arrangeCascade: canvas.arrangeCascade,
    setMinimised: canvas.setMinimised,
    contentBounds: canvas.contentBounds,
    // useCanvasZoom
    zoom: zoomApi.zoom,
    fitWidth: zoomApi.fitWidth,
    fitHeight: zoomApi.fitHeight,
    setZoom: zoomApi.setZoom,
    resetZoom: zoomApi.reset,
  }
}
