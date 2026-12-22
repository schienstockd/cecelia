// The screens of the poster "What goes in the paper?" (user-docs/posters/paper.ts): the Export menu of the
// board poster-workbench.ts shows, the figure file it makes, and the two texts.

import type { Action, Shot, ShotSet } from './spec.ts'
import { POSTER_TCELLS } from './poster-around.ts'
import { EVERY_MOVIE } from './tcell-board.ts'

export const menuItem = (name: string) => `css:.cc-actions-menu [role="menuitem"]:has-text("${name}")`
const DRAWN: Action[] = [...EVERY_MOVIE, { waitFor: 'css:.lc-slot svg [aria-label="bar"]' }]
const TRACKING = 'css:.mr-text h3:has-text("Tracking and behaviour")'
const board = (id: string, windowWidth: number, crop: string[], actions: Action[], more: Partial<Shot> = {}): Shot =>
  ({ id, project: 'tcells', image: 'TKufLV', scope: 'analysis', route: '/analysis', windowWidth, height: 1300, crop, actions: [...DRAWN, ...actions], ...more })
const from = (name: string): Action[] => [{ click: 'board.export' }, { click: menuItem(name) }]

export const POSTER_PAPER_SHOTS: ShotSet = {
  id: 'poster-paper',
  page: 'posters/paper',
  themes: ['light'],
  column: 1600,
  fixture: { projects: { tcells: POSTER_TCELLS } },
  shots: [
    board('p7-menu', 1300, ['css:.cc-actions-menu', 'board.export'], [{ click: 'board.export' }],
      { inset: 0, marks: ['SVG (vector)', 'CSV only', 'Parameters (CSV)', 'Legends', 'Methods (draft)'].map(menuItem) }),
    board('p7-figure', 1500, ['css:svg'], [], { exported: 'SVG (vector)' }),
    board('p7-legend', 560, ['css:.bl-text h2', 'css:.bl-text p@@0', 'css:.bl-text p@@1', 'css:.bl-text p@@2'], from('Legends')),
    board('p7-methods', 640, [TRACKING, `${TRACKING} + p`], [...from('Methods (draft)'), { scroll: `${TRACKING} + p` }]),
  ],
}
