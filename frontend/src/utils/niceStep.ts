// The round number for an axis step or a slider step: 1, 2 or 5 × 10^k, the first at or above `x`.
// One rule for every place that picks one (the channel-lens radius slider), and `roundTicks`, the one
// loop that lays ticks at that step (track-scheme frames, the histogram count axis, a montage's colour bar).

/** 1, 2 or 5 × 10^k: the round number at or above `x` (1 for a non-positive or non-finite x). */
export function niceStep(x: number): number {
  if (!(x > 0) || !Number.isFinite(x)) return 1
  const p = 10 ** Math.floor(Math.log10(x)), f = x / p
  return (f <= 1 ? 1 : f <= 2 ? 2 : f <= 5 ? 5 : 10) * p
}

/** Ticks at a round interval (`niceStep`, at least `minStep`) inside `[lo, hi]`, at most about
 *  `target + 1`; labelled to the interval's decimals. A zero-width range gets its one value. */
export function roundTicks([lo, hi]: [number, number], target: number, minStep = 0):
    { pos: number; label: string }[] {
  const fmt = (v: number, d: number) => (Object.is(v, -0) ? 0 : v).toFixed(d)
  if (!(hi > lo)) return Number.isFinite(lo) ? [{ pos: lo, label: fmt(lo, lo % 1 === 0 ? 0 : 2) }] : []
  // a hair under: 0.4 − 0.1 is 0.30000000000000004, which would round 0.1 up to the next step, 0.2
  const step = Math.max(minStep, niceStep((hi - lo) / Math.max(1, target) * (1 - 1e-9)))
  const digits = Math.max(0, -Math.floor(Math.log10(step) + 1e-9))
  const out: { pos: number; label: string }[] = []
  for (let i = Math.ceil(lo / step - 1e-9); i * step <= hi + step * 1e-9; i++) {
    const pos = Number((i * step).toFixed(digits))    // 0.1 × 3 is 0.30000000000000004
    out.push({ pos, label: fmt(pos, digits) })
  }
  return out
}
