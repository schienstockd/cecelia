// The screens of the poster "Who lives next to whom?" (user-docs/posters/spatial.ts): one section of human
// small intestine, its cell clusters, its four regions (k-means on a Delaunay graph) and each cell's distance
// to the edge of the lymphoid one, all as they were computed on the source image.

import type { Action, Shot, ShotCanvas, ShotSet } from './spec.ts'
import { HUBMAP_INTESTINE } from './fixtures.ts'

/** Each step waits for the page to settle: time for 170 000 cells' colours and the tiles to arrive. */
const wait: Action[] = Array.from({ length: 8 }, () => ({ hover: 'css:.vw-onimg [aria-label="Colour"]' }))

/** The whole section, every cell filled in the colour of `column` (the viewer's Colour pick). */
const section = (id: string, column: string): Shot => ({
  id,
  project: 'hubmap',
  image: '2dR91B',
  viewer: { channels: ['DAPI'], maskColour: 'colourBy', contrast: { DAPI: [0, 60000] } },
  windowWidth: 680,
  height: 800,
  width: 450,
  actions: [
    { setting: 'viewerLabelContour', value: 0 },
    { click: 'css:.vw-onimg [aria-label="Colour"]' }, { fill: 'css:.ss-filter', text: column }, { click: `css:.ss-item:text-is("${column}")` },
    // one level, so every tile of the section fits
    { select: 'css:.vw-bar-level', option: 'L3 — 1312×1541' },
    ...wait,
  ],
  crop: ['css:canvas'],
})

/** The regions' cell types, in type that reads on a wall. */
const MADE_OF: ShotCanvas = {
  key: 'clust:region',
  shared: { suffix: 'default', highlighted: [], scope: 'global', vis: { fontSize: 19, legend: true, title: '', labX: '', labY: '', rotateXLabel: false } },
  panels: [{ w: 730, h: 440, state: { kind: 'heatmap', heatmapScale: 'minmax', labels: true } }],
}

export const POSTER_SPATIAL_SHOTS: ShotSet = {
  id: 'poster-spatial',
  page: 'posters/spatial',
  themes: ['light'],
  column: 1600,
  fixture: { projects: { hubmap: HUBMAP_INTESTINE } },
  shots: [
    {
      id: 'p4-made-of',
      project: 'hubmap',
      image: '2dR91B',
      scope: 'clustRegions',
      route: '/regions',
      canvas: MADE_OF,
      windowWidth: 1300,
      height: 900,
      actions: [{ waitFor: 'css:.panel svg text:has-text("cells/Stromal")' }],
      // from the longest name to the scale and the region numbers: the panel's frame stays out
      crop: ['css:.panel .plot-host text:has-text("OLFM4 crypt")', 'css:.panel .plot-host text:text-is("3")', 'css:.panel .plot-host image'],
      expect: [{ anchor: 'css:.panel .plot-host text:has-text("Epithelial")', text: 'cells/Epithelial' }],
    },
    section('p4-regions', 'Region'),
    section('p4-edge', 'Edge distance · regions.loc'),
  ],
}
