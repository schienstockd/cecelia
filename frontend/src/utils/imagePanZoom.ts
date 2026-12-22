// Pan / zoom maths for a still figure shown `object-fit: contain` in a box (components/ZoomableImage.vue).
//
// The view is a CSS transform on the <img> — `translate(tx, ty) scale(s)` with origin at the box's top-left
// — so s = 1 is the fitted figure and everything is in box pixels. Pure and DOM-free so the clamping rules
// are testable: zoom never goes below the fit, the figure never leaves a gap on an axis it overflows, and
// an axis it does not fill stays centred.

import { containBox } from '../plots/popPositions'

export interface PanZoom { s: number; tx: number; ty: number }
export interface Size { w: number; h: number }
export interface Rect { x: number; y: number; w: number; h: number }

export const FIT: PanZoom = { s: 1, tx: 0, ty: 0 }

/** Where `object-fit: contain` draws a `natural`-sized image inside `box`: `containBox`'s size, centred. */
export function containRect(box: Size, natural: Size): Rect {
  if (box.w <= 0 || box.h <= 0 || natural.w <= 0 || natural.h <= 0) return { x: 0, y: 0, w: box.w, h: box.h }
  const { w, h } = containBox(box.w, box.h, natural.w / natural.h)
  return { x: (box.w - w) / 2, y: (box.h - h) / 2, w, h }
}

/** The zoom at which one figure pixel is one screen pixel (≥ 1: a figure smaller than its box is never blown up by "1:1"). */
export function nativeScale(rect: Rect, natural: Size): number {
  return rect.w > 0 && natural.w > 0 ? Math.max(1, natural.w / rect.w) : 1
}

/** The most zoom allowed: 8 screen pixels per figure pixel, and never less than 8× the fit. */
export function maxScale(rect: Rect, natural: Size): number {
  return Math.max(8, nativeScale(rect, natural) * 8)
}

function clampAxis(t: number, s: number, start: number, span: number, box: number): number {
  const drawn = s * span
  if (drawn <= box) return (box - drawn) / 2 - s * start          // does not fill: centre it
  return Math.min(-s * start, Math.max(box - s * (start + span), t))   // fills: no gap at either edge
}

export function clampView(v: PanZoom, box: Size, rect: Rect, max = Infinity): PanZoom {
  const s = Math.min(max, Math.max(1, v.s))
  return { s, tx: clampAxis(v.tx, s, rect.x, rect.w, box.w), ty: clampAxis(v.ty, s, rect.y, rect.h, box.h) }
}

/** Zoom by `factor` keeping the box point (px, py) over the same spot of the figure. */
export function zoomAt(v: PanZoom, factor: number, px: number, py: number, box: Size, rect: Rect, max = Infinity): PanZoom {
  const s = Math.min(max, Math.max(1, v.s * factor))
  const k = s / v.s
  return clampView({ s, tx: px - (px - v.tx) * k, ty: py - (py - v.ty) * k }, box, rect, max)
}

/** Zoom to an absolute scale about (px, py). */
export const zoomTo = (v: PanZoom, s: number, px: number, py: number, box: Size, rect: Rect, max = Infinity) =>
  zoomAt(v, s / v.s, px, py, box, rect, max)

export const panBy = (v: PanZoom, dx: number, dy: number, box: Size, rect: Rect, max = Infinity) =>
  clampView({ s: v.s, tx: v.tx + dx, ty: v.ty + dy }, box, rect, max)

export const isFit = (v: PanZoom) => v.s <= 1.0001

/** One zoom shared by figures of different sizes (the Workbench's Compare): the zoom over the fit, and
 *  the point of the figure at the box's centre as fractions of its width and height. `PanZoom` is in one
 *  box's pixels, so each figure converts to and from this. */
export interface NormView { s: number; cx: number; cy: number }
export const NORM_FIT: NormView = { s: 1, cx: 0.5, cy: 0.5 }

export function toNorm(v: PanZoom, box: Size, rect: Rect): NormView {
  if (rect.w <= 0 || rect.h <= 0) return NORM_FIT
  // the figure point under box point p is (p - t) / s, in the fitted figure's box coordinates
  return { s: v.s, cx: ((box.w / 2 - v.tx) / v.s - rect.x) / rect.w, cy: ((box.h / 2 - v.ty) / v.s - rect.y) / rect.h }
}

/** The view that puts `n`'s point at the box's centre at `n`'s zoom, clamped for THIS figure: one held at
 *  its edge or its `max` stops there, without changing `n` for the others. */
export function fromNorm(n: NormView, box: Size, rect: Rect, max = Infinity): PanZoom {
  const s = Math.min(max, Math.max(1, n.s))
  return clampView({ s, tx: box.w / 2 - s * (rect.x + n.cx * rect.w), ty: box.h / 2 - s * (rect.y + n.cy * rect.h) },
                   box, rect, max)
}
