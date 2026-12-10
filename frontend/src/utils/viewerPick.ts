// Screen click → image pixel — the pick coordinate math for the WebGPU viewer's 2D plane view.
//
// The volume renderer draws the image centred on the world origin from `(-ext/2, -ext/2)` to
// `(+ext/2, +ext/2)` in µm on the plane axes, with the orthographic camera panned by `(cam.panX,
// cam.panY)` and zoomed by `cam.dist` (`visibleExtentUm(dist, aspect)`). Inverting that mapping is
// what turns a click into "which cell is under the pointer".
//
// Kept in a pure module so a unit test can pin the golden cases without a canvas or a GPU. Two
// silent failure modes to prevent:
//   1. Y axis: canvas grows downward, world y grows upward — an off-by-sign error puts the pick at
//      the mirrored row across the horizontal midline, which reads as "the segmentation is wrong"
//      rather than as a coord bug.
//   2. Voxel-um scale: an uncalibrated axis is 1 µm/px by the meta convention, so leaving the
//      divide out silently multiplies the answer by `voxelUm[axis]` for calibrated images and
//      leaves it alone for uncalibrated ones — half the images render two different bugs.
//
// See docs/todo/VIEWER_CONTROLS_SPLIT_PLAN.md → P8.

import { visibleExtentUm, projectWorld, extentUm, type OrbitCamera, type ViewerMeta, type Vec3 } from './volumeViewer'

/**
 * The 2D view's one screen ↔ world map, roll included — `tileNdc` (`shaders/tile_common.wgsl`) and the
 * orbit shaders' face-on `camera()`, inverted. Screen µm `(sx, sy)` are measured from the world origin
 * along the screen's right / up; at roll r those axes are right = (c, −s), up = (−s, −c) in world x/y,
 * so world = M·screen with M = [[c, −s], [−s, −c]] — and M is its own inverse, so the same matrix maps
 * back. Roll 0 is `wx = sx`, `wy = −sy`: the "screen up = −y world" convention.
 */
function rollMatrix(cam: OrbitCamera): [number, number] {
  const r = cam.roll ?? 0
  if (!r) return [1, 0]
  const c = Math.cos(r), s = Math.sin(r)
  // snap the cos/sin residue at quarter turns, so a rect edge maps to an exact rect edge
  const snap = (v: number) => (Math.abs(v) < 1e-12 ? 0 : v)
  return [snap(c), snap(s)]
}

/** Canvas CSS px → world µm (image centred on the origin), 2D / face-on. */
function screenToWorld(
  px: number, py: number, canvasW: number, canvasH: number, cam: OrbitCamera,
): [number, number] {
  const [visW, visH] = visibleExtentUm(cam.dist, Math.max(canvasW, 1) / Math.max(canvasH, 1))
  const ndcX = (2 * px) / Math.max(canvasW, 1) - 1
  const ndcY = 1 - (2 * py) / Math.max(canvasH, 1)
  const sx = cam.panX + ndcX * visW / 2
  const sy = cam.panY + ndcY * visH / 2
  const [c, s] = rollMatrix(cam)
  return [c * sx - s * sy, -s * sx - c * sy]
}

/** World µm → canvas CSS px — `screenToWorld` inverted. */
function worldToScreen(
  wx: number, wy: number, canvasW: number, canvasH: number, cam: OrbitCamera,
): [number, number] {
  const [visW, visH] = visibleExtentUm(cam.dist, Math.max(canvasW, 1) / Math.max(canvasH, 1))
  const [c, s] = rollMatrix(cam)
  const sx = c * wx - s * wy, sy = -s * wx - c * wy
  const ndcX = (sx - cam.panX) / Math.max(visW / 2, 1e-12)
  const ndcY = (sy - cam.panY) / Math.max(visH / 2, 1e-12)
  return [(ndcX + 1) / 2 * canvasW, (1 - ndcY) / 2 * canvasH]
}

export interface PickCoord {
  /** Image pixel column, 0-based, floored. */
  x: number
  /** Image pixel row, 0-based, floored. */
  y: number
  /** True when the click lands INSIDE the image extent. A click on the black margin around a
   *  zoomed-out image comes back with in=false so the caller can skip the server round trip. */
  in: boolean
}

/**
 * Canvas click at `(cx, cy)` → image pixel `(x, y)`. 2D plane view only.
 *
 * `cx`, `cy` are pointer coords RELATIVE to the canvas top-left (i.e. `e.offsetX/Y`, or
 * `clientX - rect.left`). `canvasW`, `canvasH` are the canvas CSS pixel dims. `voxelUm` is the meta's
 * `[vx, vy, vz]` — the `vz` half is ignored here (2D view is one plane).
 *
 * `nX`/`nY` override the axis lengths used for the final pixel-index step, so a caller looking at a
 * pyramid level N returns indices into THAT level's grid (physical extent is level-invariant, so it
 * stays taken from `meta`). Default = `meta.nX`/`meta.nY` (level 0). The pick endpoint must then read
 * the mask at the SAME level — else the click reads a neighbour of the cell that was visible.
 */
export function screenToImagePx(
  cx: number, cy: number,
  canvasW: number, canvasH: number,
  cam: OrbitCamera, meta: ViewerMeta,
  nX: number = meta.nX, nY: number = meta.nY,
): PickCoord {
  const extX = meta.nX * (meta.voxelUm[0] || 1)
  const extY = meta.nY * (meta.voxelUm[1] || 1)
  // Level-N voxel size: `ext / nLevel`. Reduces to `meta.voxelUm[..]` at level 0.
  const vxL = extX / Math.max(nX, 1)
  const vyL = extY / Math.max(nY, 1)
  // Invert the shader's projection (`screenToWorld`: `tileNdc` in `shaders/tile_common.wgsl` and the
  // volume shaders it mirrors, roll included). The shader is ground truth here: any picker that
  // disagrees is the one to fix — a picker off by the pan's sign highlighted the diagonally-opposite
  // cells on a PANNED image, and agreed with the shader only at fit-view.
  const [worldX, worldY] = screenToWorld(cx, cy, canvasW, canvasH, cam)
  const absX_um = worldX + extX / 2
  const absY_um = worldY + extY / 2
  const x = Math.floor(absX_um / vxL)
  const y = Math.floor(absY_um / vyL)
  const inside = x >= 0 && y >= 0 && x < nX && y < nY
  return { x, y, in: inside }
}

/** An axis-aligned rectangle in LEVEL-0 image pixels, `[x0, x1) × [y0, y1)`. Floats — callers round. */
export interface L0Rect { x0: number; y0: number; x1: number; y1: number }

/**
 * The rectangle of the image the 2D plane view shows, in L0 pixels — the forward half of
 * `screenToImagePx`, for the whole canvas at once. Not clamped to the image: a zoomed-out view
 * reports bounds past the edges and the caller clamps for its own purpose.
 *
 * The one derivation for "what is on screen": the tile fetcher's viewport, the overview minimap and
 * the task-preview region all read it.
 */
export function cameraViewL0(
  cam: OrbitCamera, meta: ViewerMeta, canvasW: number, canvasH: number,
): L0Rect {
  const w = Math.max(canvasW, 1), h = Math.max(canvasH, 1)
  const xs: number[] = [], ys: number[] = []
  for (const [px, py] of [[0, 0], [w, 0], [0, h], [w, h]]) {
    const [x, y] = screenToL0(px, py, cam, meta, w, h)
    xs.push(x); ys.push(y)
  }
  // Exact, not a bound: the roll is a quarter turn, so the canvas corners ARE the rect's corners.
  return { x0: Math.min(...xs), y0: Math.min(...ys), x1: Math.max(...xs), y1: Math.max(...ys) }
}

/** An L0 rectangle → canvas CSS pixels (`{x, y, w, h}` from the canvas top-left), for drawing an
 *  image-anchored box over the canvas. Under a quarter-turn roll the box's sides swap, still a rect. */
export function l0RectToScreen(
  r: L0Rect, cam: OrbitCamera, meta: ViewerMeta, canvasW: number, canvasH: number,
): { x: number; y: number; w: number; h: number } {
  const vx = meta.voxelUm[0] || 1, vy = meta.voxelUm[1] || 1
  const ex = meta.nX * vx, ey = meta.nY * vy
  const xs: number[] = [], ys: number[] = []
  for (const lx of [r.x0, r.x1]) for (const ly of [r.y0, r.y1]) {
    const [px, py] = worldToScreen(lx * vx - ex / 2, ly * vy - ey / 2, canvasW, canvasH, cam)
    xs.push(px); ys.push(py)
  }
  const x = Math.min(...xs), y = Math.min(...ys)
  return { x, y, w: Math.max(...xs) - x, h: Math.max(...ys) - y }
}

/** Canvas CSS pixels → L0 pixels (floats, unclamped). The inverse of `l0RectToScreen` for one point. */
export function screenToL0(
  px: number, py: number, cam: OrbitCamera, meta: ViewerMeta, canvasW: number, canvasH: number,
): [number, number] {
  const vx = meta.voxelUm[0] || 1, vy = meta.voxelUm[1] || 1
  const [wx, wy] = screenToWorld(px, py, canvasW, canvasH, cam)
  return [(wx + meta.nX * vx / 2) / vx, (wy + meta.nY * vy / 2) / vy]
}

/** An image box in L0 voxels, z included — inclusive bounds, so a one-voxel box has a size. */
export interface L0Box { x0: number; x1: number; y0: number; y1: number; z0: number; z1: number }

/** The box's twelve edges as corner-index pairs into `l0BoxCorners` (corner i = x bit 4, y bit 2, z bit 1). */
export const BOX_EDGES: [number, number][] = [
  [0, 1], [2, 3], [4, 5], [6, 7],   // along z
  [0, 2], [1, 3], [4, 6], [5, 7],   // along y
  [0, 4], [1, 5], [2, 6], [3, 7],   // along x
]

/**
 * An image box's eight corners on the canvas (CSS px from the top-left), in EITHER view, through the
 * shaders' own projection (`projectWorld`) — so a box drawn from them sits on the rendered volume
 * under rotation and perspective, not only pan and zoom. `zLoaded` is the slab on the GPU (the box the
 * renderer centres on the origin); `orthographic` is the projection in use — the plane view always
 * is. Null when a corner is behind the eye. Corner order: see `BOX_EDGES`.
 */
export function l0BoxCorners(
  b: L0Box, cam: OrbitCamera, meta: ViewerMeta, zLoaded: [number, number],
  orthographic: boolean, canvasW: number, canvasH: number,
): { x: number; y: number }[] | null {
  const v = [meta.voxelUm[0] || 1, meta.voxelUm[1] || 1, meta.voxelUm[2] || 1]
  const [ex, ey, ez] = extentUm(meta, zLoaded[1] - zLoaded[0] + 1)
  const centre: Vec3 = [ex / 2, ey / 2, Math.max(0, zLoaded[0]) * v[2] + ez / 2]
  const aspect = Math.max(canvasW, 1) / Math.max(canvasH, 1)
  const out: { x: number; y: number }[] = []
  for (const x of [b.x0, b.x1 + 1]) for (const y of [b.y0, b.y1 + 1]) for (const z of [b.z0, b.z1 + 1]) {
    const q = projectWorld([x * v[0] - centre[0], y * v[1] - centre[1], z * v[2] - centre[2]], cam, aspect, orthographic)
    if (!orthographic && q[2] <= 0) return null
    out.push({ x: (q[0] + 1) / 2 * canvasW, y: (1 - q[1]) / 2 * canvasH })
  }
  return out
}

/** The screen rectangle bounding a box's corners (`l0BoxCorners`). Face-on in the plane view it is
 *  `l0RectToScreen` exactly. */
export function l0BoxToScreen(
  b: L0Box, cam: OrbitCamera, meta: ViewerMeta, zLoaded: [number, number],
  orthographic: boolean, canvasW: number, canvasH: number,
): { x: number; y: number; w: number; h: number } | null {
  const c = l0BoxCorners(b, cam, meta, zLoaded, orthographic, canvasW, canvasH)
  if (!c) return null
  const xs = c.map(p => p.x), ys = c.map(p => p.y)
  const x = Math.min(...xs), y = Math.min(...ys)
  return { x, y, w: Math.max(...xs) - x, h: Math.max(...ys) - y }
}
