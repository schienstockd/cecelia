// The screens of the poster "Fix it by hand" (user-docs/posters/correct.ts): a loop round the red dots of Track
// diagnostics, and one of them in the Viewer's Edit: a T cell's track that goes on in the next cell, with one earlier
// edit waiting for Update measures.

import type { Shot, ShotSet } from './spec.ts'
import { TCELL_TIMELAPSE } from './fixtures.ts'

/** *Track diagnostics* → *Step size* on the Track page, its red dots lassoed. */
const JUMPS: Pick<Shot, 'project' | 'image' | 'scope' | 'route' | 'canvas' | 'actions'> = {
  project: 'tcells',
  image: 'goHV4j',
  scope: 'tracking',
  route: '/track',
  canvas: { key: 'gate:track:{image}:Tcells', shared: { scope: 'global', hl: [] }, panels: [{ w: 420, h: 550, state: { kind: 'trackDiagnostics', parent: 'root', mode: 'steps', hl: [] } }] },
  actions: [{ waitFor: 'css:.tdv svg' }, { lasso: 'css:.tdv-host circle[r="3"]' }, { waitFor: 'css:.tdv-dot-on' }],
}

export const POSTER_CORRECT_SHOTS: ShotSet = {
  id: 'poster-correct',
  page: 'posters/correct',
  themes: ['light'],
  column: 1840,
  fixture: { projects: { tcells: { source: TCELL_TIMELAPSE.source, images: { goHV4j: 'M1 pos 3' }, name: 'T cells', results: true } } },
  shots: [
    {
      ...JUMPS,
      id: 'p9-edit',
      viewer: {
        channels: ['P14-ubiTom', 'gBT-uGFP', 'OTI-CTV'], mask: 'Tcells', plane: 5, folded: true, playback: false, windowHeight: 485,
        contrast: { 'P14-ubiTom': [150, 330], 'gBT-uGFP': [200, 700], 'OTI-CTV': [180, 800] },
        edit: { removed: 104, flag: 425 },
        camera: { x: 475, y: 328, zoom: 7 },
      },
      windowWidth: 1040,
      inset: 0,
      height: 1000,
      crop: ['viewer.editBar', 'viewer.editRow', 'css:canvas'],
      marks: ['css:.vw-edit-bar > .cc-btn@@1', 'css:.vw-track-jump', 'css:.vw-edit-row-in > .cc-btn@@4', 'viewer.trackFlags', 'css:.vw-edit-bar-end'],
      expect: [
        { anchor: 'viewer.editBar', text: 'Update measures' }, { anchor: 'viewer.editBar', text: 'Undo' },
        { anchor: 'viewer.editRow', text: 'Link' }, { anchor: 'viewer.editRow', text: 'Break here' }, { anchor: 'viewer.editRow', text: 'Remove track' },
        { anchor: 'viewer.trackFlags', text: 'Fine' }, { anchor: 'viewer.trackFlags', text: 'Next' },
      ],
    },
    {
      ...JUMPS,
      id: 'p9-steps',
      windowWidth: 1640,
      height: 1200,
      width: 420,
      inset: 0,
      crop: ['css:.tdv-host', 'css:.tdv-gestures'],
      expect: [{ anchor: 'css:.tdv-gestures', text: 'drag lassoes' }],
    },
  ],
}
