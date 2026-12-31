import { describe, it, expect } from 'vitest'
import { BACKEND_CALL } from './api'

// COVERAGE guard for out-of-date clusters. A clustering re-run under the same name renumbers its clusters,
// so a population picked before it may hold other cells: every view that draws one says so (footer note,
// export caption, board legend — docs/PLOTS.md → `stalePops`), and every list of figures passes on a lens
// figure's out-of-date scores. A view added without it drew the wrong cells under the right name, silently.
//
// A file is asked for when it reads cells BY POPULATION (one of the routes that answer `stalePops`) or
// draws the populations a cluster page shows (`shownPops`).
const DRAWS_POPS = /\/api\/(plot_data|tracking\/(paths|diagnostics)|plots\/pop-positions)\b/
const TAKES_SHOWN = /\bshownPops\??:\s*(\{|ShownPop\b)/   // a component's prop
const LISTS_FIGURES = /['"`]\/api\/movies['"`?]/

const EXEMPT_MAX = 6
const EXEMPT: Record<string, string> = {
  'components/plots/CardsPanelInner.vue': 'the card grid; its host CardsPanelBase has the footer and says it',
  'utils/chainQcCounts.ts': 'cell counts per segmentation on the Chain page, never a population',
  'utils/viewer/showTracksInViewer.ts': 'finds a plot dot\'s tracks for the viewer; the plot it came from says it',
  'composables/useLensNames.ts': 'reads the lens names only',
  'composables/useMovieSuffixes.ts': 'reads the file suffixes in use only',
  'composables/useVwLensQuery.ts': 'the viewer\'s Lenses rows, which show `lens.stale` themselves',
}

const RAW = import.meta.glob('/src/**/*.{vue,ts}', { query: '?raw', import: 'default', eager: true }) as Record<string, string>
const sources = Object.entries(RAW).map(([path, text]) => ({ path: path.replace('/src/', ''), text }))
  .filter(s => !s.path.endsWith('.test.ts'))
  // a comment naming a route fetches nothing
  .map(s => ({ ...s, text: s.text.replace(/\/\*[\s\S]*?\*\//g, ' ').replace(/<!--[\s\S]*?-->/g, ' ').replace(/(^|[^:'"`])\/\/[^\n]*/g, '$1') }))
const inScope = (s: { path: string; text: string }) => (DRAWS_POPS.test(s.text) && BACKEND_CALL.test(s.text)) ||
  (s.path.endsWith('.vue') && TAKES_SHOWN.test(s.text))
const listsFigures = (t: string) => LISTS_FIGURES.test(t) && BACKEND_CALL.test(t)

describe('out-of-date clusters are said wherever they are drawn', () => {
  it('the scan finds the views it is about', () => {
    expect(sources.filter(s => inScope(s)).map(s => s.path)).toEqual(expect.arrayContaining([
      'components/plots/ClusterMapView.vue', 'components/plots/TrackPathsView.vue', 'modules/cluster/ClusterHeatmapPanel.vue']))
  })

  it('every view that draws cluster populations reads `stalePops`', () => {
    expect(sources.filter(s => inScope(s) && !/\bstalePops\b/.test(s.text) && !(s.path in EXEMPT)).map(s => s.path)).toEqual([])
  })

  it('every list of figures shows their notes (`figureNotes`)', () => {
    expect(sources.filter(s => listsFigures(s.text) && !/\bfigureNotes\b/.test(s.text) && !(s.path in EXEMPT)).map(s => s.path)).toEqual([])
  })

  it('the exemptions are still needed, and have not grown', () => {
    expect(Object.keys(EXEMPT).filter(p => { const s = sources.find(x => x.path === p); return !s || !(inScope(s) || listsFigures(s.text)) })).toEqual([])
    expect(Object.keys(EXEMPT).length).toBeLessThanOrEqual(EXEMPT_MAX)
  })
})
