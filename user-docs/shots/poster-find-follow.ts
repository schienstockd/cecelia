// The screens of the poster "Find the cells, then follow them" (user-docs/posters/find-follow.ts): the
// first T cell movie's finished outlines, one of its cells through four frames, and its track check.

import type { Shot, ShotSet } from './spec.ts'
import { POSTER_TCELLS } from './poster-around.ts'

const LOOK = { channels: ['P14-ubiTom', 'gBT-uGFP', 'OTI-CTV'], mask: 'Tcells', folded: true,
               contrast: { 'P14-ubiTom': [150, 420], 'gBT-uGFP': [200, 700], 'OTI-CTV': [180, 800] } as Record<string, [number, number]> }

/** One T cell (level-0 px, a cell of track 253) in four frames, 10 s apart: the same field each time, the
 *  Viewer's spotlight on the cell. */
const FOLLOWED = [[31, 183, 290], [32, 174, 285], [33, 162, 283], [34, 152, 284]] as const
const followed = ([time, x, y]: readonly [number, number, number], i: number): Shot => ({
  id: `p2-frame${i + 1}`,
  project: 'tcells',
  image: 'TKufLV',
  viewer: { ...LOOK, plane: 5, time, lens: { x, y, r: 19, channels: [] }, camera: { x: 168, y: 285, zoom: 7 } },
  crop: ['css:canvas'],
  windowWidth: 760,
  width: 320,
  height: 620,
})

export const POSTER_FIND_FOLLOW_SHOTS: ShotSet = {
  id: 'poster-find-follow',
  page: 'posters/find-follow',
  themes: ['light'],
  column: 1600,
  fixture: { projects: { tcells: POSTER_TCELLS } },
  shots: [
    {
      id: 'p2-outlines',
      project: 'tcells',
      image: 'TKufLV',
      viewer: { ...LOOK, plane: 2, time: 68, camera: { x: 226, y: 330, zoom: 2.75 } },
      crop: ['css:canvas'],
      windowWidth: 900,
      width: 640,
      height: 860,
    },
    ...FOLLOWED.map(followed),
    {
      id: 'p2-check',
      project: 'tcells',
      image: 'TKufLV',
      scope: 'tracking',
      route: '/track',
      windowWidth: 1640,
      height: 1200,
      // a small panel, so its text reads on the wall
      canvas: { key: 'gate:track:{image}:Tcells', shared: { scope: 'global', hl: [] }, panels: [{ w: 379, h: 379, state: { kind: 'trackDiagnostics', parent: 'root', hl: [] } }] },
      actions: [{ waitFor: 'css:.tdv svg' }],
      expect: [{ anchor: 'css:.tdv', text: 'Whole field is drifting' }],
      crop: ['css:.panel:has(.tdv)'],
      width: 640,
    },
  ],
}
