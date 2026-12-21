// RESULT-REVIEW: result-23335bba
// A channel hidden in one strip frame is not a per-frame contrast change: when every range a channel
// shows is the same, the board legend must not claim the range was set per frame.
import { it, expect } from 'vitest'
import { stripDisplayLine } from './panelLegend'

it('a channel hidden in one frame keeps "the same in every frame"', () => {
  const frame = (shgVisible: boolean) => ({ snapshot: { layers: {
    CD4: { contrast_limits: [0, 1000], visible: true },
    SHG: { contrast_limits: [0, 50], visible: shgVisible },
  } } })
  expect(stripDisplayLine([frame(true), frame(false)]))
    .toBe('Display ranges (linear): CD4 0–1000; SHG 0–50, the same in every frame.')
})
