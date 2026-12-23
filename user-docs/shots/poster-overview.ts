// The screens of the poster "One record in the middle" (user-docs/posters/overview.ts): one small crop per
// part of the app, all on the four T cell movies of poster-around.ts, none another poster's image.
// The Workbench panel is one that poster 6 shows inside its whole Workbench.

import type { Shot, ShotCanvas, ShotSet } from './spec.ts'
import { POSTER_TCELLS } from './poster-around.ts'
import { menuItem } from './poster-paper.ts'
import { CONVERSATION, EVERY_MOVIE, look, STRAIGHTNESS } from './tcell-board.ts'

/** A profile with AI on, for the parts that show it; the other posters' screens run without. */
const AI = 'poster-ai'
const T: Pick<Shot, 'project' | 'image'> = { project: 'tcells', image: 'TKufLV' }
const POPULATIONS = 'css:.mr-text h3:has-text("Populations")'
const node = (id: string) => `css:.vue-flow__node[data-id="${id}"]`

/** The gate that splits gBT from P14, on the movie the Viewer shows. */
const GATE: ShotCanvas = {
  key: 'gate:flow:{image}:Tcells',
  shared: { scope: 'global', hl: [], showManager: true },
  panels: [{ x: 8, y: 8, w: 250, h: 250, state: { kind: 'single', parent: '/qc/non-OTI', x: 'mean_intensity_1', y: 'mean_intensity_2', xt: 'linear', yt: 'linear', hl: [] } }],
}
const WORKBENCH: ShotCanvas = {
  key: 'summary:workbench',
  shared: { compareMode: 'summarised', scope: 'local', workbenchView: 'canvas' },
  panels: [{ x: 8, y: 8, w: 300, h: 170, state: { kind: 'scratch', specId: '', sel: [], file: `docshots/${CONVERSATION.rounds[1].figure}`,
    heading: 'Median speed', vis: look(), createdBy: { profile: 'default', via: 'claude' } } }],
}
const PLOT: ShotCanvas = {
  key: 'summary:behaviourAnalysis',
  shared: { compareMode: 'summarised', scope: 'local' },
  panels: [{ x: 8, y: 8, w: 420, h: 300, state: { ...STRAIGHTNESS, heading: 'Straightness' } }],
}

export const POSTER_OVERVIEW_SHOTS: ShotSet = {
  id: 'poster-overview',
  page: 'posters/overview',
  themes: ['light'],
  column: 1600,
  fixture: {
    projects: { tcells: POSTER_TCELLS },
    profiles: [{ name: AI, ai: true }],
  },
  shots: [
    { id: 'p8-page', ...T, scope: 'segment', route: '/segment', crop: ['css:.flow-recipe', 'nav:/manage-images', 'nav:/clust-tracks'], inset: 0 },
    {
      id: 'p8-tasks', project: 'tcells', route: '/tasks-window', windowWidth: 960, height: 600,
      stored: { 'cc-tasks-list-width': '760', 'cc.tasks.colw': '{"module":120,"task":176,"pool":40,"image":116}' },
      actions: [{ setting: 'tasksShowHistory', value: true }, { fill: 'css:.tm-search', text: 'M2 pos 1' }],
      recorded: ['css:.tm-table'],
      crop: ['css:.tm-table thead th:nth-child(2)', 'css:.tm-table tr:has-text("Convert to OME-ZARR") td:nth-child(4)'], inset: 0,
    },
    {
      id: 'p8-chain', project: 'tcells', route: '/chain', windowWidth: 1440, height: 800,
      actions: [{ click: 'css:.wb-btn:has(.pi-refresh)' }, { waitFor: 'css:.vue-flow__node:has-text("Drift correction")' }],
      crop: ['gate', 'gbt'].map(node),
    },
    {
      id: 'p8-viewer', ...T,
      viewer: { volume: true, lift: 0.12, top: 99.99, folded: true, mask: 'Tcells', gated: true, ribbons: true, time: 90, tail: 30,
                maskColour: 'pops', trackColour: 'pop', camera: { zoom: 2 }, channels: ['P14-ubiTom', 'gBT-uGFP', 'OTI-CTV'],
                contrast: { 'P14-ubiTom': [175, 600], 'gBT-uGFP': [230, 1000], 'OTI-CTV': [200, 1349] } },
      crop: ['css:canvas'], stable: ['0:15:00'], windowWidth: 820, height: 760, width: 420,
    },
    { id: 'p8-gate', ...T, scope: 'gate', route: '/gate', windowWidth: 1300, height: 1300, canvas: GATE, crop: ['css:.panel-body'], inset: 0 },
    { id: 'p8-pops', ...T, scope: 'gate', route: '/gate', windowWidth: 1300, height: 1300, canvas: GATE, beside: 'p8-gate', crop: ['popmanager.allToggles', 'popmanager.row@@4'], inset: 0 },
    { id: 'p8-plot', ...T, profile: AI, scope: 'behaviourAnalysis', route: '/behaviour', windowWidth: 1300, height: 1300, canvas: PLOT,
      actions: [...EVERY_MOVIE, { waitFor: 'css:.panel svg' }, { click: 'css:.panel .panel-btn' }], crop: ['css:.panel-foot button@@0', 'css:.panel-foot .claim-btn'], inset: -4 },
    { id: 'p8-images', ...T, scope: 'segment', route: '/segment', windowWidth: 1310, crop: ['css:.image-table thead th:nth-child(1)', 'css:.image-table tr:has-text("M3 pos 2") td:nth-child(4)'], inset: 0 },
    { id: 'p8-checks', ...T, scope: 'segment', route: '/segment', windowWidth: 1310, actions: [{ open: 'checks.toggle' }], crop: ['images.checks'], inset: 0 },
    {
      id: 'p8-methods', ...T, scope: 'analysis', route: '/analysis', windowWidth: 420, height: 1300,
      actions: [...EVERY_MOVIE, { click: 'board.export' }, { click: menuItem('Methods (draft)') }, { waitFor: 'css:.mr-text h3' }],
      stable: ['10 s'], crop: [POPULATIONS, `${POPULATIONS} + p`],
    },
    { id: 'p8-workbench', ...T, scope: 'workbench', route: '/workbench', windowWidth: 1180, height: 1500, canvas: WORKBENCH, crop: ['css:.panel'] },
    { id: 'p8-board', ...T, scope: 'analysis', route: '/analysis', windowWidth: 1500, height: 1300,
      actions: [...EVERY_MOVIE, { waitFor: 'css:.lc-slot svg [aria-label="bar"]' }], crop: ['css:.lc-slot:has([aria-label="bar"]) .panel-head', 'css:.lc-slot:has([aria-label="bar"]) svg:has([aria-label="bar"])'], inset: 0 },
    {
      id: 'p8-kiwi', ...T, profile: AI, scope: 'manageImages', route: '/manage-images', windowWidth: 1440, stored: { 'cc.kiwi.attach.colw': '{"kind":60,"label":200}' },
      actions: [{ panel: 'kiwi', w: 330, h: 640 }, { click: 'images.actions' }, { click: 'text:Add to Kiwi' }, { waitFor: 'kiwi.attached' },
                { fill: 'css:.kiwi-input', text: 'Were the four movies imaged the same way?' }],
      crop: ['kiwi.ask', 'css:.kiwi-input'], inset: -4,
    },
  ],
}
