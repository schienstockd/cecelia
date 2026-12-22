// The screens of the poster "How do they behave?" (user-docs/posters/behaviour.ts): one HMM run
// (`movement_3`, three states) and one track clustering (`movement`, its clusters named as three
// populations) on the four T cell movies, pooled, in the colours the app gives each state and population.

import { KIND_HUES } from '../posters/draw-behaviour.ts'
import type { Shot, ShotCanvas, ShotSet } from './spec.ts'
import { POSTER_TCELLS } from './poster-around.ts'

const STATE = 'live.cell.hmm.state.movement_3'
const TYPES = ['/qc/OTI', '/qc/non-OTI/gBT', '/qc/non-OTI/P14'].map(p => `live::Tcells${p}/_tracked`)
const KINDS = ['long migrating', 'slow', 'directed']
/** The plots' settings: no legend (the poster's key names the colours) and type that reads on A1. An
 *  x title of ' ' is left blank: at this size it would sit on the tick labels, so the card's words say it. */
const look = (o: Record<string, unknown> = {}) => ({
  jitter: 'sina', pointSize: 2, pointOpacity: 0.5, colorData: true, superplot: true, legend: false, logScale: false, grid: false,
  rotateXLabel: false, rotateXAngle: 45, rotate: false, facetBy: 'none', yMin: '', yMax: '', palette: 'standard', userColors: '',
  title: '', labX: '', labY: '', fontSize: 20, heatmapScale: 'minmax', heatmapValues: false, statsEnabled: false, statsTest: 'auto',
  statsShowNs: false, statsUseStars: false, statsUseLetters: false, statsPaired: false, ...o })

/** The plots on the set's Behaviour and Cluster tracks pages. */
const CANVASES: (ShotCanvas & { route: string; scope: string })[] = [
  { key: 'summary:behaviourAnalysis', route: '/behaviour', scope: 'behaviourAnalysis',
    shared: { compareMode: 'summarised', scope: 'local' },
    panels: [
      { w: 380, h: 530, state: { specId: 'track_measures', sel: TYPES, chartType: 'boxplot', measure: 'live.track.speed', vis: look({ labY: 'speed (µm/min)', pointOpacity: 0.35, fontSize: 22 }) } },
      { w: 390, h: 380, state: { specId: 'state_signature', sel: TYPES, groupBy: STATE, vis: look() } },
      { w: 390, h: 480, state: { specId: 'hmm_state_frequency', sel: TYPES, chartType: 'stacked100', measure: STATE, vis: look({ title: ' ', labY: 'share of time' }) } },
      { w: 390, h: 380, state: { specId: 'transition_matrix', sel: TYPES, measure: 'live.cell.hmm.transitions.movement_3', vis: look({ labX: ' ' }) } },
      // clusters 12 and 8 are in none of the three: grey. The colours go by the levels' order
      { w: 390, h: 480, state: { specId: 'track_cluster_frequency', sel: TYPES, chartType: 'stacked100', measure: 'clusters.movement',
          vis: look({ title: ' ', labY: 'share of tracks', palette: 'user', userColors: ['#9ca3af', '#9ca3af', KIND_HUES[2], KIND_HUES[0], KIND_HUES[1]].join() }) } },
      { w: 390, h: 380, state: { specId: 'population_over_time', popType: 'trackclust', sel: KINDS.map(k => `trackclust::Tcells/${k}`), vis: look({ labX: ' ', labY: 'share' }) } },
    ] },
  { key: 'clust:trackclust', route: '/clust-tracks', scope: 'clustTracks',
    shared: { suffix: 'movement', highlighted: KINDS.map(k => `/${k}`), scope: 'global', vis: look({ pointSize: 4, pointOpacity: 0.7 }) },
    panels: [
      { w: 460, h: 430, state: { kind: 'clusterMap', labels: false } },
      { w: 440, h: 340, state: { kind: 'heatmap', features: ['live.track.speed', 'live.track.straightness', 'live.track.duration'] } },
    ] },
]

/** A part of the plot titled `title` (Observable Plot names its marks and axes). */
const part = (title: string, what: string) => `css:.panel:has(.panel-title-txt:text-is("${title}")) ${what}`
const marks = (title: string, ...labels: string[]) => labels.map(l => part(title, `svg [aria-label="${l}"]`))
const ALL = 'css:.sel-table thead input[type="checkbox"]'
const X_NAMES = 'x-axis tick label'

const plotShot = (id: string, page: 0 | 1, crop: string[], more: Partial<Shot> = {}): Shot => ({
  id, project: 'tcells', image: 'TKufLV', scope: CANVASES[page].scope, route: CANVASES[page].route, canvas: CANVASES[page],
  windowWidth: 2200, height: 2300, crop,
  // every movie of the set: the first click clears the one in focus, the second ticks all
  actions: [{ click: ALL }, { click: ALL }, { waitFor: crop[0] }],
  ...more,
})

/** The tracks alone, seen from above through the whole stack; `on` colours them. */
const tracksShot = (id: string, windowWidth: number, height: number, more: Partial<Shot> & { viewer?: Shot['viewer'] }): Shot => ({
  id, project: 'tcells', image: 'TKufLV', crop: ['css:canvas'], windowWidth, height, ...more,
  viewer: { volume: true, outlines: false, mask: 'Tcells', time: 124, tail: 40, channels: ['P14-ubiTom', 'gBT-uGFP', 'OTI-CTV'],
            contrast: { 'P14-ubiTom': [175, 4000], 'gBT-uGFP': [230, 6000], 'OTI-CTV': [200, 7000] }, ...more.viewer },
})

export const POSTER_BEHAVIOUR_SHOTS: ShotSet = {
  id: 'poster-behaviour',
  page: 'posters/behaviour',
  themes: ['light'],
  column: 1600,
  fixture: { projects: { tcells: POSTER_TCELLS } },
  shots: [
    tracksShot('p5-tracks-states', 1000, 900, {
      viewer: { gated: true, ribbons: true, trackColour: 'cell', camera: { zoom: 2 } }, aspect: 2.7, width: 860,
      actions: [{ click: 'css:[aria-label="Colour"]' }, { click: 'css:.ss-item:has-text("HMM state")' }],
    }),
    tracksShot('p5-tracks-kinds', 1000, 900, {
      viewer: { trackColour: 'pop', camera: { zoom: 2 } }, aspect: 2.7, width: 860,
      actions: [{ click: 'text:Track-cluster ribbons' }],
    }),
    tracksShot('p5-tracks', 1100, 900, { width: 330, aspect: 0.9, inset: 30, viewer: { gated: true, ribbons: true, trackColour: 'pop', camera: { zoom: 2 } } }),
    plotShot('p5-speed', 0, marks('Track measures', 'y-axis tick label', 'y-axis label', 'dot', 'frame'),
      { masks: marks('Track measures', X_NAMES), beside: 'p5-tracks' }),
    plotShot('p5-state-meaning', 0, marks('State signature', 'y-axis tick label', 'x-axis tick label', 'cell')),
    plotShot('p5-state-share', 0, marks('HMM state frequency', 'y-axis tick label', 'y-axis label', 'bar'),
      { masks: marks('HMM state frequency', X_NAMES) }),
    plotShot('p5-state-next', 0, marks('Transition matrix', 'y-axis label', 'y-axis tick label', 'x-axis tick label', 'cell')),
    plotShot('p5-kind-share', 0, marks('Track cluster frequency', 'y-axis tick label', 'y-axis label', 'bar'),
      { masks: marks('Track cluster frequency', X_NAMES) }),
    plotShot('p5-kind-time', 0, marks('Populations over time', 'y-axis tick label', 'y-axis label', 'x-axis tick label', 'line')),
    plotShot('p5-kind-map', 1, [part('Cluster map', 'canvas')], { width: 330, inset: 3 }),
    plotShot('p5-kind-meaning', 1, marks('Heatmap', 'y-axis tick label', 'x-axis tick label', 'cell')),
  ],
}
