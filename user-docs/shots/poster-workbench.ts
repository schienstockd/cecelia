// The screens of the poster "How does a question become a figure?" (user-docs/posters/workbench.ts): the
// conversation about the four T cell movies as rounds, the plots on the canvas, and the board they end on.

import { CONVERSATION, EVERY_MOVIE, look, SPEED, STATE_SHARE, STRAIGHTNESS } from './tcell-board.ts'
import type { Action, ShotCanvas, ShotSet } from './spec.ts'
import { POSTER_TCELLS } from './poster-around.ts'

const view = (name: string): Action => ({ click: `css:.sc-bar .chip:has-text("${name}")` })

const BY_CLAUDE = { createdBy: { profile: 'default', via: 'claude' } }
const big = (state: { vis: Record<string, unknown> }, heading: string, more: Record<string, unknown> = {}) =>
  ({ ...state, heading, vis: { ...state.vis, fontSize: 18 }, ...more })
const CANVAS: ShotCanvas = {
  key: 'summary:workbench',
  shared: { compareMode: 'summarised', scope: 'local', workbenchView: 'canvas' },
  panels: [
    big(SPEED, 'Speed'), big(STRAIGHTNESS, 'Straightness'), big(STATE_SHARE, 'Time in each movement state', BY_CLAUDE),
    { kind: 'scratch', specId: '', sel: [], file: `docshots/${CONVERSATION.rounds[1].figure}`, heading: CONVERSATION.rounds[1].title, vis: look(), ...BY_CLAUDE },
  ].map((state, i) => ({ x: 8 + (i % 2) * 468, y: 8 + Math.floor(i / 2) * 338, w: 460, h: 330, state })),
}
const nth = (selector: string, n: number) => Array.from({ length: n }, (_, i) => `css:${selector}@@${i}`)
const WORKBENCH = { project: 'tcells', image: 'TKufLV', scope: 'workbench', route: '/workbench', height: 1500 }

export const POSTER_WORKBENCH_SHOTS: ShotSet = {
  id: 'poster-workbench',
  page: 'posters/workbench',
  themes: ['light'],
  column: 1600,
  fixture: { projects: { tcells: POSTER_TCELLS } },
  shots: [
    {
      id: 'p6-rounds', ...WORKBENCH, windowWidth: 640,
      actions: [...EVERY_MOVIE, view('Rounds'), { waitFor: 'css:.wbr-thread img' }],
      crop: ['css:.wbr-thread'],
      expect: [{ anchor: 'css:.wbr-thread', text: CONVERSATION.rounds[2].question }],
    },
    {
      id: 'p6-pick', ...WORKBENCH, windowWidth: 1180,
      actions: [view('Canvas'), { setting: 'plotPickerPreviews', value: true }, { click: 'css:.plot-picker-btn' }, { click: 'css:.pp-kind:has-text("Make-up")' }],
      crop: ['css:.pp-kinds'], inset: 1,
    },
    {
      id: 'p6-canvas', ...WORKBENCH, windowWidth: 1180, width: 720, canvas: CANVAS,
      actions: [...EVERY_MOVIE, { waitFor: 'css:.sp-body svg [aria-label="bar"]' }],
      crop: nth('.panel', 4),
    },
    {
      id: 'p6-board', project: 'tcells', image: 'TKufLV', scope: 'analysis', route: '/analysis', windowWidth: 1500, height: 1300,
      actions: [...EVERY_MOVIE, { waitFor: 'css:.lc-slot svg [aria-label="bar"]' }],
      crop: nth('.lc-slot', 3),
    },
  ],
}
