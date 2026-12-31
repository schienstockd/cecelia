// The screen of the poster "Fix it by hand" (user-docs/posters/correct.ts): the Viewer in Edit on a T cell that the
// segmentation cut in two, so that it has two tracks, with one earlier edit waiting for Update measures.

import type { ShotSet } from './spec.ts'
import { TCELL_TIMELAPSE } from './fixtures.ts'

export const POSTER_CORRECT_SHOTS: ShotSet = {
  id: 'poster-correct',
  page: 'posters/correct',
  themes: ['light'],
  column: 1840,
  fixture: { projects: { tcells: { source: TCELL_TIMELAPSE.source, images: { goHV4j: 'M1 pos 3' }, name: 'T cells', results: true } } },
  shots: [
    {
      id: 'p9-edit',
      project: 'tcells',
      image: 'goHV4j',
      viewer: {
        channels: ['P14-ubiTom', 'gBT-uGFP', 'OTI-CTV'], mask: 'Tcells', plane: 2, folded: true, playback: false, windowHeight: 485,
        contrast: { 'P14-ubiTom': [150, 330], 'gBT-uGFP': [200, 700], 'OTI-CTV': [180, 800] },
        edit: { removed: 104, flag: 614, on: 602 },
        camera: { x: 159, y: 236, zoom: 7 },
      },
      windowWidth: 1040,
      inset: 0,
      height: 1000,
      crop: ['viewer.editBar', 'viewer.editRow', 'css:canvas'],
      marks: ['css:.vw-edit-bar > .cc-btn@@1', 'css:.vw-track-future', 'css:.vw-edit-row-in > .cc-btn@@4', 'viewer.trackFlags', 'css:.vw-edit-bar-end'],
      expect: [
        { anchor: 'viewer.editBar', text: 'Update measures' }, { anchor: 'viewer.editBar', text: 'Undo' },
        { anchor: 'viewer.editRow', text: 'Link' }, { anchor: 'viewer.editRow', text: 'Break here' }, { anchor: 'viewer.editRow', text: 'Remove track' },
        { anchor: 'viewer.trackFlags', text: 'Fine' }, { anchor: 'viewer.trackFlags', text: 'Next' },
      ],
    },
  ],
}
