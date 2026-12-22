// The screen of the poster "Which cells are these?" (user-docs/posters/gating.ts): the markers of four cell
// types in one section of human small intestine, markers whose staining is well above the background. Each is one or more clusters of the run `tissues`, named
// and merged on the source image (seven of them make "Epithelial").

import type { ShotCanvas, ShotSet } from './spec.ts'
import { HUBMAP_INTESTINE } from './fixtures.ts'

const CANVAS: ShotCanvas = {
  key: 'clust:clust',
  shared: { suffix: 'tissues', highlighted: ['Epithelial', 'CD20 B', 'CD38 plasma', 'Endothelial'].map(n => `/${n}`), scope: 'global',
    vis: { fontSize: 20, legend: false, title: '', labX: '', labY: '', rotateXLabel: false } },
  panels: [{ w: 640, h: 430, state: { kind: 'heatmap', heatmapScale: 'minmax', features: ['CYTOKERATIN', 'CD20', 'CD38', 'CD45', 'PECAM1'] } }],
}
const mark = (label: string) => `css:.panel:has(.panel-title-txt:text-is("Heatmap")) svg [aria-label="${label}"]`

export const POSTER_GATING_SHOTS: ShotSet = {
  id: 'poster-gating',
  page: 'posters/gating',
  themes: ['light'],
  column: 1600,
  fixture: { projects: { hubmap: HUBMAP_INTESTINE } },
  shots: [
    {
      id: 'p3-markers',
      project: 'hubmap',
      image: '2dR91B',
      scope: 'clustPops',
      route: '/clust-cells',
      canvas: CANVAS,
      windowWidth: 1500,
      height: 1100,
      actions: [{ waitFor: mark('cell') }],
      crop: ['y-axis tick label', 'x-axis tick label', 'cell'].map(mark),
    },
  ],
}
