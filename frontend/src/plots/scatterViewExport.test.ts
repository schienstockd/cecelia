// A view that draws gate-scatter cells must export itself. Without an `exportImage`, the board, Share and
// MCP `get_plot_image` snapshot it as it stands on screen, onto white: in a dark theme the axis names and
// the themed dots come out pale on white. What the exported image looks like is measured in a real browser
// (`PopPositionsView.browser.test.ts`).
import { describe, expect, it } from 'vitest'

const VIEWS = import.meta.glob('/src/components/plots/*View.vue', {
  query: '?raw', import: 'default', eager: true,
}) as Record<string, string>

const scatterViews = Object.entries(VIEWS).filter(([, src]) => /<(GateScatterCell|GateMontage)\b/.test(src))

describe('views that draw gate-scatter cells', () => {
  it('the glob found them', () => {
    expect(scatterViews.map(([p]) => p.split('/').pop())).toEqual(
      expect.arrayContaining(['GatingStrategyView.vue', 'PopPositionsView.vue']))
  })

  it('each exposes its own exportImage', () => {
    const missing = scatterViews.filter(([, src]) => !/defineExpose\(\{[^}]*\bexportImage\b/.test(src)).map(([p]) => p)
    expect(missing).toEqual([])
  })
})
