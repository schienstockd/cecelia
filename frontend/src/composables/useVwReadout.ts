/**
 * The viewer window's cursor readout (opt-in, 2D): where the pointer is, every channel's intensity, and
 * the cell and its drawn populations under it, in a box beside the pointer. Moved out of
 * `ViewerWindow.vue` (docs/todo/VIEWER_SPLIT_PLAN.md S5); the window hands in its view state as getters.
 */
import { ref, computed, watch, onScopeDispose, type Ref } from 'vue'
import { useSettingsStore } from '../stores/settings'
import { ApiError, postJson } from '../utils/api'
import { debouncedLatest } from '../utils/debouncedLatest'
import { placeBox } from '../utils/anchorPosition'
import { peekPoint, fmtPosition, labelPopIndex, readoutChannels, READOUT_CHANNEL_ROWS } from '../utils/viewer/cursorReadout'
import { drawnMaskVn } from '../utils/viewerLabels'
import type { OrbitCamera, ViewerMeta } from '../utils/volumeViewer'
import type { VwPopLayer } from '../components/viewerWindow/VwPopulationsSection.vue'

export interface VwReadoutDeps {
  projectUid: string
  imageUid: string
  meta: Ref<ViewerMeta | null>
  cam: Ref<OrbitCamera>
  mode: () => 'plane' | 'volume'
  canvas: () => HTMLCanvasElement | null
  canvasSize: () => { w: number; h: number }
  renderNX: () => number
  renderNY: () => number
  zPlane: () => number
  t: () => number
  valueName: () => string
  slabLevel: () => number
  /** a task preview's / live run's mask — the readout names no cell in either */
  previewVn: () => string
  liveVn: () => string
  labelName: () => string
  /** which picture of the mask is on screen: moves with a rewrite and with a hand edit */
  maskRev: () => string | number
  maskHidden: () => boolean
  popLayers: () => VwPopLayer[]
  popDrawn: (l: VwPopLayer, path: string) => boolean
  vlog: (level: 'info' | 'warn' | 'error', message: string, detail?: string) => void
}

export function useVwReadout(d: VwReadoutDeps) {
  const settings = useSettingsStore()
  // ── Cursor readout (opt-in, 2D) ──────────────────────────────────────────────────
  // Position, every channel's intensity, the cell and its deepest populations under the pointer, in a
  // box beside it. Position is computed here at once; intensities and the cell id come from
  // `/api/viewer/peek` once the pointer rests (`debouncedLatest`), and only show while they belong to the
  // pixel under the pointer. Populations come from the overlay payloads already drawn — no extra request.
  const hoverAt = ref<{ cx: number; cy: number } | null>(null)
  /** `vn`: the image version read, `rev`: the mask's — a swap or an edit under a resting pointer must refetch, not keep the old values */
  interface PeekKey { x: number; y: number; t: number; z: number; labels: string; vn: string; rev: string | number }
  const peeked = ref<{ key: PeekKey; values: number[]; label: number | null; note: string | null } | null>(null)
  const readoutOn = computed(() => settings.viewerCursorReadout && d.mode() === 'plane' && !!d.meta.value)
  /** The mask the readout names a cell in: the one drawn, never a preview / live store (no cell ids yet). */
  const readoutMaskVn = computed(() =>
    d.previewVn() || d.liveVn() ? '' : drawnMaskVn(d.labelName(), d.maskHidden()))
  const readoutPopIndex = computed(() => labelPopIndex(
    d.popLayers().filter(l => l.vn === readoutMaskVn.value)
      .flatMap(l => l.payload.pops.filter(p => d.popDrawn(l, p.path)))))   // the pops on screen, not hidden ones
  const hoverPoint = computed(() => {
    const h = hoverAt.value, m = d.meta.value, { w, h: ch } = d.canvasSize()
    if (!readoutOn.value || !h || !m || ch <= 0) return null
    const p = peekPoint(h.cx, h.cy, w, ch, d.cam.value, m, d.renderNX(), d.renderNY())
    if (!p.in) return null
    const z = Math.max(0, Math.min(m.nZ - 1, Math.round(d.zPlane())))
    const tt = Math.max(0, Math.round(d.t()))
    return { ...p, z, t: tt, key: { x: p.x, y: p.y, t: tt, z, labels: readoutMaskVn.value, vn: d.valueName(), rev: d.maskRev() } as PeekKey }
  })
  const samePeek = (a: PeekKey, b: PeekKey) =>
    a.x === b.x && a.y === b.y && a.t === b.t && a.z === b.z && a.labels === b.labels && a.vn === b.vn && a.rev === b.rev
  const peekRequest = debouncedLatest<{ key: PeekKey; lx: number; ly: number; level: number }>(
    async ({ key, lx, ly, level }, isCurrent, signal) => {
      const m = d.meta.value
      if (!m) return
      // quiet: fires on hover; a refused read shows no readout, and onError logs a backend with no reply
      let j: { values?: number[]; label?: number | null; labelNote?: string | null } | null
      try {
        j = await postJson('/api/viewer/peek', {
          projectUid: d.projectUid, imageUid: d.imageUid, valueName: key.vn, t: key.t, z: key.z, x: key.x, y: key.y,
          ...(key.labels ? { labels: key.labels, lx, ly, level, imageNX: m.nX, imageNY: m.nY } : {}),
        }, { quiet: true, signal })
      } catch (e) {
        if (e instanceof ApiError && e.status > 0) return
        throw e
      }
      if (!isCurrent() || !j) return
      peeked.value = { key, values: j.values ?? [], label: j.label ?? null, note: j.labelNote ?? null }
    },
    { wait: 150, onError: err => d.vlog('warn', 'Readout: ' + (err instanceof Error ? err.message : String(err))) },
  )
  onScopeDispose(() => peekRequest.cancel())          // the window closing stops a peek in flight
  watch(hoverPoint, p => {
    if (!p) { peekRequest.cancel(); return }
    if (peeked.value && samePeek(peeked.value.key, p.key)) return
    peekRequest.schedule({ key: p.key, lx: p.lx, ly: p.ly, level: d.slabLevel() })
  })
  function trackHover(e: PointerEvent) {
    const cv = d.canvas()
    if (!readoutOn.value || !cv) { hoverAt.value = null; return }
    const rect = cv.getBoundingClientRect()
    hoverAt.value = { cx: e.clientX - rect.left, cy: e.clientY - rect.top }
  }
  function onCanvasLeave() { hoverAt.value = null }
  /** The readout's lines, or null when there is nothing to show. */
  const readout = computed(() => {
    const p = hoverPoint.value, m = d.meta.value
    if (!p || !m) return null
    const got = peeked.value && samePeek(peeked.value.key, p.key) ? peeked.value : null
    const pops = got?.label ? readoutPopIndex.value.get(got.label) ?? [] : []
    const ch = got ? readoutChannels(got.values, m.channels) : null
    return {
      // what it is first, then what it reads, then where — the order a glance needs them in
      cell: !got || !p.key.labels ? null : got.note ? got.note : got.label ? `Cell ${got.label}` : 'Background',
      pops,
      channels: ch?.shown ?? null,
      rows: Math.min(READOUT_CHANNEL_ROWS, ch?.shown.length || 1),
      hidden: ch?.hidden ?? 0,
      position: fmtPosition(p, p.z, p.t, m),
    }
  })
  const readoutSize = ref({ width: 0, height: 0 })
  function measureReadout(el: unknown) {
    if (!(el instanceof HTMLElement)) return
    const { offsetWidth: width, offsetHeight: height } = el
    if (width !== readoutSize.value.width || height !== readoutSize.value.height) readoutSize.value = { width, height }
  }
  /** Beside the pointer, never over it: right of it, flipping left at the canvas edge. */
  const readoutStyle = computed(() => {
    const h = hoverAt.value, { w, h: ch } = d.canvasSize()
    if (!h) return undefined
    const p = placeBox({
      anchor: { left: h.cx, top: h.cy, width: 0, height: 0 }, box: readoutSize.value,
      viewport: { width: w, height: ch }, placement: 'right-start', gap: 16, margin: 4,
    })
    return { left: p.left + 'px', top: p.top + 'px' }
  })
  return { hoverAt, readout, readoutStyle, measureReadout, trackHover, onCanvasLeave }
}
