import { describe, it, expect } from 'vitest'

// COVERAGE ratchet for the plot registry (`useVisualPanel` → `list_open_plots`).
//
// Claude reaches a plot only by the plotId `list_open_plots` names. A plot that hands its id to a
// point-out consumer (`:plot-id=`) but never registers it can be pointed at in principle and never in
// practice: the agent can't learn the id, so it can't `mark_plot`, `get_plot_image` or note it. The gate
// scatter (`GatePlotPanel`) was exactly that — the main gating plot, invisible to the agent.
//
// Every component that binds `:plot-id=` either registers via `useVisualPanel` or only forwards the id
// to a child that does — named here with the child, so the list stays a deliberate act.
const FORWARDS: Record<string, string> = {
  'components/plots/GateMontage.vue': 'renderer inside GatePairsPanel / GatingStrategyView, which register',
  'components/plots/CardsPanelBase.vue': 'shell around CardsPanelInner, which registers',
  'components/plots/HmmStateCardsView.vue': 'hosts CardsPanelInner, which registers',
  'components/plots/MotifCardsView.vue': 'hosts CardsPanelBase → CardsPanelInner, which registers',
  'components/canvas/CanvasPanel.vue': 'chrome: the id goes to PlotNotesButton; the plot inside registers',
}

const RAW = import.meta.glob('/src/**/*.vue', { query: '?raw', import: 'default', eager: true }) as Record<string, string>
const sources = Object.entries(RAW).map(([path, text]) => ({ path: path.replace('/src/', ''), text }))
const binds = sources.filter(s => s.text.includes(':plot-id='))

describe('plot registry coverage', () => {
  it('the glob resolved', () => {
    expect(sources.length).toBeGreaterThan(100)
    expect(binds.length).toBeGreaterThan(0)
  })

  it('every component that binds a plot-id registers it or forwards it to one that does', () => {
    const unregistered = binds
      .filter(s => !s.text.includes('useVisualPanel(') && !(s.path in FORWARDS))
      .map(s => s.path)
    expect(unregistered).toEqual([])
  })

  it('the forwarder list stays honest — every entry still binds a plot-id and still registers nothing', () => {
    const stale = Object.keys(FORWARDS).filter(p => {
      const s = sources.find(x => x.path === p)
      return !s || !s.text.includes(':plot-id=') || s.text.includes('useVisualPanel(')
    })
    expect(stale).toEqual([])
  })

  it('the gate scatter registers under the family its point-out reads', () => {
    const s = sources.find(x => x.path === 'modules/gate/GatePlotPanel.vue')!
    expect(s.text).toContain("family: 'gate-scatter'")
  })
})
