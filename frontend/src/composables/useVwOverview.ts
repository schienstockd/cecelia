/**
 * The viewer window's overview minimap (2D): the tissue thumbnail, the rectangle the view covers, and
 * click / drag on it to move the view there. Moved out of `ViewerWindow.vue`
 * (docs/todo/VIEWER_SPLIT_PLAN.md S5); it changes the view only through `cam` and the window's redraw.
 */
import { ref, computed, watch, shallowRef, type Ref } from 'vue'
import { useSettingsStore } from '../stores/settings'
import { getBuffer } from '../utils/api'
import { cameraViewL0 } from '../utils/viewerPick'
import { overviewNeedsLoad, overviewKey } from '../utils/viewer/overviewThumb'
import { slabUrl, slabView, MAX_CHANNELS, rotateQuarter, quarterTurns, type OrbitCamera, type ViewerMeta } from '../utils/volumeViewer'

export interface VwOverviewDeps {
  projectUid: string
  imageUid: string
  meta: Ref<ViewerMeta | null>
  /** written by a click on the minimap */
  cam: Ref<OrbitCamera>
  mode: Ref<'plane' | 'volume'>
  overviewShown: Ref<boolean>
  starting: Ref<string>
  valueName: Ref<string>
  cacheClearRev: Ref<string>
  /** the thumbnail's `<canvas>` — a template ref the window owns */
  overviewCanvas: Ref<HTMLCanvasElement | null>
  canvasSize: () => { w: number; h: number }
  zPlane: () => number
  useTiles: () => boolean
  redraw: () => void
  scheduleTilePump: () => void
  vlog: (level: 'info' | 'warn' | 'error', message: string, detail?: string) => void
}

export function useVwOverview(d: VwOverviewDeps) {
  const settings = useSettingsStore()
  const overviewRect = computed(() => {
    const m = d.meta.value, { w, h } = d.canvasSize()
    if (!m || h <= 0 || w <= 0) return null
    const v = cameraViewL0(d.cam.value, m, w, h)
    const nX = Math.max(m.nX, 1), nY = Math.max(m.nY, 1)
    return {
      x: Math.max(0, Math.min(1, v.x0 / nX)),
      y: Math.max(0, Math.min(1, v.y0 / nY)),
      w: Math.max(0, Math.min(1, (v.x1 - v.x0) / nX)),
      h: Math.max(0, Math.min(1, (v.y1 - v.y0) / nY)),
    }
  })
  /** Fixed height in CSS px; the width follows the image aspect so the fractional rect maps 1:1. */
  const OVERVIEW_H = 80
  const overviewSize = computed(() => {
    const m = d.meta.value
    if (!m) return { w: 0, h: 0 }
    const vx = m.voxelUm[0] || 1
    const vy = m.voxelUm[1] || 1
    const asp = (m.nX * vx) / Math.max(m.nY * vy, 1)
    return { w: Math.min(160, Math.round(OVERVIEW_H * asp)), h: OVERVIEW_H }
  })
  /**
   * Tissue thumbnail behind the minimap rect. Fetched ONCE per image version — the deepest pyramid level's
   * whole slab, all channels — and composited on the CPU using the same LUTs the shader uses. Small
   * enough to be cheap: for a 20k×17k slide with 5 levels, the deepest is ~635×528 × 24 ch × 2 B ≈
   * 16 MB, one-off, and the composite is ~350k pixels × 24 ch ≈ 8M multiplies (~10-30 ms). Redrawn on
   * every channel change (visibility, contrast, colour) because pushChannels calls `renderOverview`.
   */
  const overviewCanvas = d.overviewCanvas
  const overviewChans = shallowRef<(Uint16Array | Uint8Array)[] | null>(null)
  const overviewDims = ref<{ nX: number; nY: number } | null>(null)
  /** `overviewKey` of the thumbnail held or in flight; `''` = none, so the next trigger fetches. */
  let overviewLoadedKey = ''
  async function loadOverviewThumbnail() {
    const m = d.meta.value
    const key = overviewKey(d.valueName.value, d.cacheClearRev.value)
    if (!overviewNeedsLoad({ mode: d.mode.value, shown: d.overviewShown.value, starting: !!d.starting.value,
                             hasMeta: !!m, key, loadedKey: overviewLoadedKey }) || !m) return
    overviewLoadedKey = key
    // Another version's tissue must not sit under this one while the new thumbnail is on its way.
    overviewChans.value = null
    overviewDims.value = null
    // Deepest pyramid level for multi-level stores; for a single-level store `m.levels` is empty and
    // L0 = meta.nX/nY is the only choice (SRPabw: no thumbnail because
    // `levels.length === 0` bailed here). L0 is bigger, but still bounded — SRPabw is 441×420×2 B ×
    // 4 ch ≈ 1.5 MB and 350k pixels to composite.
    const lvl = m.levels && m.levels.length > 0
      ? m.levels[m.levels.length - 1]
      : { level: 0, nX: m.nX, nY: m.nY }
    const nch = Math.min(m.nC, MAX_CHANNELS)
    const enc = settings.viewerCompress ? 'zstd' : 'identity'
    try {
      const bufs = await Promise.all(Array.from({ length: nch }, async (_, c) => {
        const url = slabUrl({
          projectUid: d.projectUid, imageUid: d.imageUid, valueName: d.valueName.value, t: 0, c, enc, level: lvl.level,
          z: d.zPlane(),
          x: 0, xTo: lvl.nX - 1, y: 0, yTo: lvl.nY - 1,
          rev: d.cacheClearRev.value || undefined,
        })
        // quiet: the catch below logs it
        return slabView(await getBuffer(url, { quiet: true }), m.bytesPerVoxel)
      }))
      if (overviewLoadedKey !== key) return     // a newer version took over mid-flight
      overviewChans.value = bufs
      overviewDims.value = { nX: lvl.nX, nY: lvl.nY }
      renderOverview()
    } catch (e) {
      if (overviewLoadedKey === key) overviewLoadedKey = ''   // retry on the next trigger
      d.vlog('warn', 'Overview thumbnail unavailable', e instanceof Error ? e.message : String(e))
    }
  }
  // Fetch whenever the mini map can be seen without one: switching 3D → 2D, turning it on, a version
  // swap or cache clear. A no-op once the key matches.
  watch([d.mode, d.overviewShown, d.starting, d.meta, d.valueName, d.cacheClearRev], () => { void loadOverviewThumbnail() })
  // The canvas is `v-if`'d off when Overview toggles off, so its ref goes null. A fresh canvas mounts
  // blank when the user toggles back on — nothing repaints it until the next channel change, so the
  // thumbnail stays black. Watch the ref: whenever it mounts (null → element),
  // repaint. Cheap — one full pass per toggle.
  watch(overviewCanvas, cv => { if (cv) renderOverview() })
  function renderOverview() {
    const cv = overviewCanvas.value
    const dims = overviewDims.value
    const chans = overviewChans.value
    const m = d.meta.value
    if (!cv || !dims || !chans || !m) return
    const w = dims.nX, h = dims.nY
    if (cv.width !== w) cv.width = w
    if (cv.height !== h) cv.height = h
    const ctx = cv.getContext('2d')
    if (!ctx) return
    const img = ctx.createImageData(w, h)
    const px = img.data
    const nch = chans.length
    const specs = m.channels.slice(0, nch).map(ch => {
      const top = ch.lut[ch.lut.length - 1] ?? [1, 1, 1]
      return {
        visible: ch.visible, lo: ch.lo, span: Math.max(ch.hi - ch.lo, 1),
        r: top[0], g: top[1], b: top[2],
      }
    })
    const N = w * h
    for (let i = 0; i < N; i++) {
      let r = 0, g = 0, b = 0
      for (let c = 0; c < nch; c++) {
        const s = specs[c]
        if (!s.visible) continue
        const v = Math.max(0, Math.min(1, (chans[c][i] - s.lo) / s.span))
        r += v * s.r; g += v * s.g; b += v * s.b
      }
      const pi = i * 4
      px[pi] = Math.min(255, r * 255) | 0
      px[pi + 1] = Math.min(255, g * 255) | 0
      px[pi + 2] = Math.min(255, b * 255) | 0
      px[pi + 3] = 255
    }
    ctx.putImageData(img, 0, 0)
  }
  let overviewDragging = false
  function overviewNavigate(e: PointerEvent) {
    const m = d.meta.value
    const el = e.currentTarget as HTMLElement | null
    if (!m || !el) return
    const rect = el.getBoundingClientRect()
    const fx = Math.max(0, Math.min(1, (e.clientX - rect.left) / rect.width))
    const fy = Math.max(0, Math.min(1, (e.clientY - rect.top) / rect.height))
    const vx = m.voxelUm[0] || 1
    const vy = m.voxelUm[1] || 1
    const ex = m.nX * vx
    const ey = m.nY * vy
    // Center the camera on the clicked image point. Reverses the panY sign convention (see
    // computeViewportL0): positive panY looks at SMALLER image_y.
    // The pan for an unturned view, then turned with the screen (`rotateQuarter`) so a turned view
    // centres on the same point.
    d.cam.value = rotateQuarter({ ...d.cam.value, roll: 0, panX: fx * ex - ex / 2, panY: -(fy * ey - ey / 2) },
                                Math.round(quarterTurns(d.cam.value)))
    d.redraw()
    if (d.useTiles()) d.scheduleTilePump()
  }
  function onOverviewDown(e: PointerEvent) {
    overviewDragging = true
    ;(e.currentTarget as HTMLElement).setPointerCapture?.(e.pointerId)
    overviewNavigate(e)
    e.stopPropagation()          // do not bubble to the canvas pan/orbit handlers
  }
  function onOverviewMove(e: PointerEvent) {
    if (!overviewDragging) return
    overviewNavigate(e)
    e.stopPropagation()
  }
  function onOverviewUp(e: PointerEvent) {
    overviewDragging = false
    ;(e.currentTarget as HTMLElement).releasePointerCapture?.(e.pointerId)
  }
  return { overviewRect, overviewSize, overviewCanvas, loadOverviewThumbnail, renderOverview, onOverviewDown, onOverviewMove, onOverviewUp }
}
