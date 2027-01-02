// A viewer-shaped viewState snapshot built from the browser volume viewer's state.
//
// The offline movie renderer (`api/src/movie_render.jl` → `viewstate_to_render_args`) reads a fixed
// schema:
//   { camera: { center: [z,y,x], zoom, angles: [rx,ry,rz], perspective? },
//     dims:   { ndisplay, current_step: [t,z,...], point?: [t,z,...] },
//     layers: { [name]: { visible, colormap?, contrast_limits: [lo,hi] } } }
// This is the viewer's `capture_view_state` shape. Keeping it identical means an animation captured
// from the browser viewer and one captured from viewer render THROUGH THE SAME code path — no
// second renderer, no divergent overlay author. A keyframe is a keyframe.
//
// Two decisions worth stating:
//
// 1) **`colormap` is a picker NAME when we can reverse-lookup the top LUT stop, else the RAW HEX
//    (`#rrggbb`), else `null`.** The browser viewer stores channels as 2-stop black→hex ramps and
//    drops the colormap name. We rebuild it by taking each channel's top RGB and looking it up in
//    `viewerColormap.ts` (the picker's palette). If it doesn't match a picker entry we emit the
//    hex directly — the Julia offline renderer (`_as_lut`) accepts `#rrggbb` and builds a 2-stop
//    black→hex LUT, exact for a channel tint. That way a live palette pick round-trips even when
//    the picker's name and the server's `CMAP_RGB` disagree (`bop orange` is off by a hue, so
//    picker hex ≠ server hex, and name-only reverse would silently switch it). Emitting `null` for
//    every channel is what broke `seedConfigFromViewState` (batch/one-shot fill-from-view read no
//    channels → record fell back to the autosaved props, so a live colour change was invisible).
//
// 2) **3D `angles` are approximate.** OrbitCamera holds yaw + pitch in RADIANS; viewer expects
//    (rx, ry, rz) in DEGREES with its own axis convention. We emit `[pitch_deg, yaw_deg, 0]` as a
//    best-effort mapping. 2D animations (`ndisplay = 2`) don't read angles at all — the
//    renderer's 2D branch computes a crop from `center` + `zoom` — so this only affects animations
//    authored from the volume mode.

import { visibleExtentUm, lutFromHex, rotateQuarter, quarterTurns, type ViewerMeta, type OrbitCamera } from '../volumeViewer'
import { viewerColormapForHex, channelColourHex } from '../viewerColormap'
import { channelHexFrom, multiColourLut } from '../viewerProps'
import type { RecordedLens } from './channelLens'

export interface ViewerLayerState {
  visible: boolean
  contrast_limits?: [number, number]
  colormap: string | null
  /** The whole ramp, when `colormap` alone cannot stand for it (`multiColourLut`): it wins over the name.
   *  null = a plain colour; absent = a snapshot from before ramps were kept, which cannot say. */
  colormap_lut?: number[][] | null
}

export interface ViewerViewState {
  camera: {
    center: [number, number, number]        // [cz, cy, cx] in image L0 pixels
    zoom:   number                          // canvas_h_px / visible_image_h_pixels
    angles: [number, number, number]        // (rx, ry, rz) degrees; rz = screen roll (quarter turns), the only one in 2D
    perspective: number                     // 1 = the 3D view is perspective, 0 = orthographic (always 0 in 2D)
  }
  dims: {
    ndisplay: 2 | 3
    current_step: number[]                  // [t, z, y, x] — matches the viewer's order (T, Z, Y, X)
    point:        number[]                  // same as current_step but floats — kept because viewer does
    // The planes LOADED, [lo, hi] inclusive (`loadedPlanes`): the 2D plane, the ±n window, or the 3D
    // Depth crop. What a recording of this view draws — a 2D window is the max over it, a 3D one
    // that box only. Absent in snapshots from before it = the plane / the whole stack.
    zRange?:      [number, number]
  }
  layers: Record<string, ViewerLayerState>
  // Canvas size the zoom is written AGAINST. The renderer takes canvas_h/canvas_w as kwargs, so
  // zoom is meaningful only relative to some canvas — record it here to keep the snapshot
  // self-describing. A movie rendered at a different canvas can rescale; a snapshot without this
  // number is ambiguous.
  canvas: { width: number; height: number }
  /** The channel lens as the 2D view draws it (`channelLens.ts` → `lensForRecording`): canvas
   *  fractions + the lens channels by name. Absent = no lens. */
  lens?: RecordedLens
}

/** The z plane a 2D view shows (rounded, ≥ 0), or null for a 3D view / a state without one. The one
 *  reader of `current_step[1]` as "the viewer's z" — movie z defaults and the viewer look share it. */
export function viewPlaneZ(vs: { dims?: { ndisplay?: number; current_step?: number[] } } | null | undefined): number | null {
  if (!vs || vs.dims?.ndisplay === 3) return null
  const z = vs.dims?.current_step?.[1]
  return typeof z === 'number' && Number.isFinite(z) ? Math.max(0, Math.round(z)) : null
}

/** Empty state so subscribers can read a stable shape before the viewer publishes anything. Never
 *  emitted by the viewer itself — it goes straight from `null` to a populated snapshot. */
export const EMPTY_VIEW_STATE: ViewerViewState = {
  camera: { center: [0, 0, 0], zoom: 1, angles: [0, 0, 0], perspective: 0 },
  dims:   { ndisplay: 2, current_step: [0, 0], point: [0, 0] },
  layers: {},
  canvas: { width: 0, height: 0 },
}

const RAD_TO_DEG = 180 / Math.PI

export interface BuildViewStateInput {
  cam: OrbitCamera
  meta: ViewerMeta
  t: number
  zPlane: number
  /** `loadedPlanes` — the planes on screen, `[lo, hi]`. Omitted = not published. */
  zLoaded?: [number, number]
  ndisplay: 2 | 3
  canvasW: number
  canvasH: number
  /** VIEW_HALF_ANGLE from `volumeViewer.ts` — kept as an input rather than an import so this file
   *  is easy to test with hand-picked values. */
  viewHalfAngle: number
  /** The 3D projection toggle (`settings.viewerVolumeProjection === 'persp'`). Ignored in 2D, which is
   *  always orthographic. */
  perspective?: boolean
  /** The channel lens to record (2D only; ignored in 3D). */
  lens?: RecordedLens | null
}

/** Build a viewer-shaped view state from the browser viewer's current camera + meta + slider
 *  positions + canvas size. Pure → testable, no DOM / no store. */
export function buildViewState(input: BuildViewStateInput): ViewerViewState {
  const { cam, meta, t, zPlane, zLoaded, ndisplay, canvasW, canvasH, viewHalfAngle, perspective = false, lens } = input
  const umPerL0X = meta.voxelUm?.[0] || 1
  const umPerL0Y = meta.voxelUm?.[1] || 1

  // Camera → the viewer's (center, zoom). cx / cy = the image L0 pixel the camera looks at, matching
  // the docstring on ViewerViewState.camera.center below and on `FocusOnCellTarget`. Previously
  // written as `nX/2 - panXpx`, which was consistent with itself but INVERTED from the documented
  // meaning — a `buildFocusViewState({cx: 6})` then panned to `nX - 6` (the mirror), so a track at
  // the mid-left of the image landed the camera on the bottom-right corner.
  // Fixed as a pair with `applyViewStateToBrowser` so the round-trip is preserved.
  // The pan is in SCREEN axes, which a roll turns: un-turn it first, so `center` is the image pixel at
  // screen centre whatever the roll (the roll itself rides `angles[2]`).
  const flat = rotateQuarter(cam, -Math.round(quarterTurns(cam)))
  const panXpx = flat.panX / umPerL0X                     // image-pixel pan X
  const panYpx = -flat.panY / umPerL0Y                    // screen-up = negative image-Y
  const cx = (meta.nX || 1) / 2 + panXpx
  const cy = (meta.nY || 1) / 2 + panYpx
  const cz = ndisplay === 3
    ? Math.max(0, Math.floor((meta.nZ - 1) / 2))          // 3D: rotate around volume centre
    : zPlane                                              // 2D: the plane the user is on

  const visibleHeightUm = visibleExtentUm(cam.dist, 1, viewHalfAngle)[1]
  const visibleL0H = Math.max(1, visibleHeightUm / umPerL0Y)
  const zoom = Math.max(1e-6, canvasH / visibleL0H)

  // Angles. 2D → identity. 3D → best-effort orbit→viewer mapping (yaw around Y, pitch around X).
  // See file header — this is the approximate half of the shape.
  // angles[2] = the screen-plane roll (quarter turns, clockwise), in 2D and 3D alike.
  const rollDeg = Math.round(quarterTurns(cam)) % 4 * 90
  const angles: [number, number, number] = ndisplay === 3
    ? [cam.pitch * RAD_TO_DEG, cam.yaw * RAD_TO_DEG, rollDeg]
    : [0, 0, rollDeg]

  const layers: Record<string, ViewerLayerState> = {}
  for (const ch of meta.channels ?? []) {
    // LUT → hex → picker name, else the hex itself.
    const hex = channelHexFrom(ch.lut ?? []) || null
    const ramp = multiColourLut(ch.lut)   // null = plain, said so (`appliedChannelLut`)
    layers[ch.name] = {
      visible: !!ch.visible,
      contrast_limits: [Number(ch.lo), Number(ch.hi)],
      colormap: viewerColormapForHex(hex) ?? hex,
      colormap_lut: ramp,
    }
  }

  return {
    camera: { center: [cz, cy, cx], zoom, angles, perspective: ndisplay === 3 && perspective ? 1 : 0 },
    dims:   { ndisplay, current_step: [t, zPlane], point: [t, zPlane],
              ...(zLoaded ? { zRange: [zLoaded[0], zLoaded[1]] as [number, number] } : {}) },
    layers,
    canvas: { width: canvasW, height: canvasH },
    ...(ndisplay === 2 && lens ? { lens } : {}),
  }
}

/** Inverse of `buildViewState`: viewer-shape snapshot → what the browser viewer needs to APPLY it
 *  (orbit camera position, plane / t indices, ndisplay, per-channel contrast + visibility). Kept
 *  next to the forward direction so the two mappings can't drift; testable without the store. */
export interface AppliedViewState {
  cam: OrbitCamera
  t: number
  zPlane: number
  /** The snapshot's loaded planes (`dims.zRange`), or null when it does not carry them. */
  zRange: [number, number] | null
  ndisplay: 2 | 3
  /** `hex`: the colour the snapshot names for the channel (`channelColourHex`), or null = keep its LUT.
   *  `lut`: the snapshot's `colormap_lut`. Both are read through `appliedChannelLut`. */
  channels: Array<{ name: string; lo: number; hi: number; visible: boolean; hex: string | null; lut?: number[][] | null }>
}

/** The LUT a channel drawn in `current` takes from an applied view, or null to keep it: the view's ramp,
 *  else its colour. A view that names the colour already shown keeps the LUT, unless it says the colour
 *  is plain and a ramp is on screen (white→blue and plain blue go by the same hex). */
export function appliedChannelLut(src: { hex: string | null; lut?: number[][] | null }, current: number[][]): number[][] | null {
  if (src.lut) return src.lut.map(stop => [...stop])
  if (!src.hex) return null
  const same = src.hex === channelHexFrom(current).toLowerCase()
  return same && !(src.lut === null && multiColourLut(current)) ? null : lutFromHex(src.hex)
}

export interface ApplyViewStateInput {
  vs: ViewerViewState
  meta: ViewerMeta
  currentCam: OrbitCamera
  canvasH: number
  viewHalfAngle: number
}

export function applyViewStateToBrowser(input: ApplyViewStateInput): AppliedViewState {
  const { vs, meta, currentCam, canvasH, viewHalfAngle } = input
  const umPerL0X = meta.voxelUm?.[0] || 1
  const umPerL0Y = meta.voxelUm?.[1] || 1

  // The captured zoom was written against `vs.canvas.height`. If we apply into a different canvas,
  // the visible extent has to be sized so THIS canvas shows the same image span — same reasoning as
  // the recorder's crop derivation. Fall back to the CURRENT canvas if the snapshot omits one.
  const capturedH = vs.canvas?.height && vs.canvas.height > 0 ? vs.canvas.height : canvasH
  const visibleL0H = capturedH / Math.max(1e-6, vs.camera.zoom)   // image pixels visible in Y
  const visibleHeightUm = visibleL0H * umPerL0Y
  const dist = visibleHeightUm / (2 * Math.max(viewHalfAngle, 1e-6))

  // Camera centre → pan. Inverse of `cx = W/2 + panXpx` and `cy = H/2 + panYpx`, where cx / cy are
  // the image L0 pixel the camera looks at (see `buildViewState` above; the previous convention
  // stored the mirror around the image centre, which was inverted from the docstring). panXpx /
  // panYpx are the IMAGE-pixel pans (positive-right, positive-down). Then unscale by µm/px, and
  // flip Y (screen-up is negative image-Y in the viewer).
  const cy = Number(vs.camera.center[1] ?? 0)
  const cx = Number(vs.camera.center[2] ?? 0)
  const panXpx = cx - (meta.nX || 1) / 2
  const panYpx = cy - (meta.nY || 1) / 2
  const panX =   panXpx * umPerL0X
  const panY = -(panYpx * umPerL0Y)

  // 3D angles → yaw / pitch, and angles[2] → the roll. Inverse of the forward mapping ([pitch°, yaw°, roll°]).
  const angles = vs.camera.angles ?? [0, 0, 0]
  const pitchDeg = Number(angles[0] ?? 0)
  const yawDeg   = Number(angles[1] ?? 0)
  const rollQuarters = Math.round(Number(angles[2] ?? 0) / 90)
  const cam: OrbitCamera = rotateQuarter({
    ...currentCam,
    dist,
    panX, panY,
    roll: 0,
    yaw:   yawDeg   * (Math.PI / 180),
    pitch: pitchDeg * (Math.PI / 180),
  }, rollQuarters)

  const step = vs.dims?.current_step ?? []
  const t = Number(step[0] ?? 0)
  const zPlane = Number(step[1] ?? 0)
  const ndisplay: 2 | 3 = vs.dims?.ndisplay === 3 ? 3 : 2
  const zr = vs.dims?.zRange
  const zRange: [number, number] | null = Array.isArray(zr) && zr.length === 2 &&
    Number.isFinite(Number(zr[0])) && Number.isFinite(Number(zr[1])) ? [Number(zr[0]), Number(zr[1])] : null

  // Per-channel contrast, visibility and colour. `colormap` is a picker name or a hex (see file header);
  // `hex` is null when it names neither (absent, null, a perceptual map) — the caller keeps that
  // channel's LUT.
  const channels = meta.channels.map(ch => {
    const l = vs.layers?.[ch.name]
    if (!l) return { name: ch.name, lo: ch.lo, hi: ch.hi, visible: ch.visible, hex: null }
    const [lo, hi] = l.contrast_limits ?? [ch.lo, ch.hi]
    return {
      name: ch.name,
      lo: Number.isFinite(Number(lo)) ? Number(lo) : ch.lo,
      hi: Number.isFinite(Number(hi)) ? Number(hi) : ch.hi,
      visible: l.visible ?? ch.visible,
      hex: channelColourHex(l.colormap),
      lut: l.colormap_lut,
    }
  })

  return { cam, t, zPlane, zRange, ndisplay, channels }
}
