// The screens of the poster "Every page works the same way" (user-docs/posters/around.ts). Four movies
// of one set, so the image table reads as a set and every row is whole; the first is segmented, gated
// and tracked, and the one the viewer shows.

import { KIND_HUES } from '../posters/draw-behaviour.ts'
import type { FixtureGate, ShotSet } from './spec.ts'
import { BOARD, CONVERSATION } from './tcell-board.ts'
import { TCELL_TIMELAPSE, type FixtureProject } from './fixtures.ts'

const MOVIES = { TKufLV: 'M2 pos 1', dcLYob: 'M1 pos 2', jcRERt: 'M3 pos 1', VNvvA8: 'M3 pos 2' }

const CELL_TYPES = [{ id: 'oti', pop: '/qc/OTI' }, { id: 'gbt', pop: '/qc/non-OTI/gBT' }, { id: 'p14', pop: '/qc/non-OTI/P14' }]
const TRACKED = CELL_TYPES.map(c => `Tcells${c.pop}/_tracked`)

/** The four movies as posters show them; another poster's set names this same object to share the copy. */
export const POSTER_TCELLS: FixtureProject = {
  ...TCELL_TIMELAPSE,
  name: 'T cells',
  images: MOVIES,
  set: { name: 'T cell movies', recipe: 'intravital-timelapse' },
  attributes: true,
  history: ['importImages.omezarr', 'cleanupImages.driftCorrect', 'segment.cellposeMeasure', 'tracking.bayesian_track_measures', 'behaviour.hmm'],
  // every movie gets the first one's gates: the copied runs read them
  gates: Object.keys(MOVIES).flatMap(image => [
    ...(TCELL_TIMELAPSE.gates ?? []).map(g => ({ ...g, image }) as FixtureGate),
    // the track clusters, as the source's owner named them; not in the colours the app gives the movement states
    ...['long migrating', 'slow', 'directed'].map((name, i): [string, string] => [name, KIND_HUES[i]])
      .map(([name, colour]): FixtureGate => ({ image, segmentation: 'Tcells', name, popType: 'trackclust', fromSource: true, colour })),
  ]),
  conversation: CONVERSATION,
  board: BOARD,
  // as the whiteboard's From history builds it from one movie's runs: each cell type tracked on its own
  chains: [{
    name: 'From history',
    nodes: [
      { id: 'drift', fn: 'cleanupImages.driftCorrect', params: { driftChannel: ['gBT-uGFP'] } },
      { id: 'segment', fn: 'segment.cellposeMeasure', params: { valueName: 'driftCorrected', outputValueName: 'Tcells' } },
      { id: 'gate', fn: 'gate.manual_gate', params: { valueName: 'Tcells', popType: 'flow', requiredPops: '/qc/OTI, /qc/non-OTI/gBT, /qc/non-OTI/P14' } },
      ...CELL_TYPES.map(c => ({ id: c.id, fn: 'tracking.bayesian_track_measures', params: { valueName: 'Tcells', popsToTrack: c.pop } })),
      { id: 'hmm', fn: 'behaviour.hmm', params: { colName: 'movement', pops: TRACKED, modelMeasurements: ['live.cell.speed', 'live.cell.angle'], numStates: 3 } },
      { id: 'cluster', fn: 'clustTracks.cluster', params: { valueNameSuffix: 'movement', popsToCluster: TRACKED, clusterMeasures: ['live.track.speed', 'live.track.straightness'] } },
    ],
    edges: [{ from: 'drift', to: 'segment' }, { from: 'segment', to: 'gate' },
            ...CELL_TYPES.flatMap(c => [{ from: 'gate', to: c.id }, { from: c.id, to: 'hmm' }]), { from: 'hmm', to: 'cluster' }],
    positions: { __start__: { x: -75, y: 120 }, drift: { x: 0, y: 120 }, segment: { x: 205, y: 120 }, gate: { x: 415, y: 120 },
                 oti: { x: 605, y: 0 }, gbt: { x: 605, y: 120 }, p14: { x: 605, y: 240 }, hmm: { x: 820, y: 120 }, cluster: { x: 1030, y: 120 } },
  }],
}

export const POSTER_AROUND_SHOTS: ShotSet = {
  id: 'poster-around',
  page: 'posters/around',
  themes: ['light'],
  column: 1600,
  fixture: {
    projects: { tcells: POSTER_TCELLS },
  },
  shots: [
    {
      id: 'p1-page',
      project: 'tcells',
      image: 'TKufLV',
      scope: 'segment',
      route: '/segment',
      windowWidth: 1310,
      height: 742,
      stored: { 'cc.rightw.segment': '310' },
      actions: [{ fold: 'layout.plotsSection' }],
      crop: ['css:body'],
      masks: ['css:.result-line .cc-muted'],
      marks: ['nav:/segment', 'images.table', 'task.fun', 'task.run', 'css:.result-log', 'launcher.viewer'],
      expect: [{ anchor: 'task.run' }, { anchor: 'task.fun' }, { anchor: 'layout.resultLine', text: 'finished' }],
    },
    {
      id: 'p1-tasks',
      project: 'tcells',
      route: '/tasks-window',
      windowWidth: 960,
      width: 680,
      height: 600,
      stored: { 'cc-tasks-list-width': '760', 'cc.tasks.colw': '{"module":118,"task":170,"image":110,"elapsed":72}' },
      actions: [{ setting: 'tasksShowHistory', value: true }],
      expect: [{ anchor: 'css:body', text: 'Cellpose segment + measure' }],
      recorded: ['css:.tm-table'],
      crop: ['css:body'],
    },
    {
      id: 'p1-viewer',
      project: 'tcells',
      image: 'TKufLV',
      viewer: { volume: true, compact: true, lift: 0.12, top: 99.99, mask: 'Tcells', gated: true, ribbons: true, time: 124, tail: 30,
                maskColour: 'pops', trackColour: 'pop', camera: { zoom: 1.4 }, channels: ['P14-ubiTom', 'gBT-uGFP', 'OTI-CTV'],
                contrast: { 'P14-ubiTom': [175, 600], 'gBT-uGFP': [230, 1000], 'OTI-CTV': [200, 1349] } },
      crop: ['css:body'],
      overview: true,
      stable: ['0:20:40'],
      windowWidth: 720,
      width: 520,
      height: 780,
    },
    {
      id: 'p1-chain',
      project: 'tcells',
      route: '/chain',
      windowWidth: 1440,
      height: 800,
      // reloaded once: opened cold, the whiteboard can draw before the step names have loaded
      actions: [{ click: 'css:.wb-btn:has(.pi-refresh)' }, { waitFor: 'css:.vue-flow__node:has-text("Drift correction")' }],
      crop: ['css:.vue-flow__node[data-id="__start__"]', 'css:.vue-flow__node[data-id="oti"]', 'css:.vue-flow__node[data-id="p14"]', 'css:.vue-flow__node[data-id="cluster"]'],
    },
  ],
}
