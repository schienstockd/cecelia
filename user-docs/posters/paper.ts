// Poster 7: what an analysis board gives you for the paper. The board's Export menu, then what each numbered
// entry makes, by where it goes in the paper; the chain page's RO-Crate as a note. Its drawings: draw-paper.ts.

import { assistance, crate, numbers, settings } from './draw-paper.ts'
import { menuItem } from '../shots/poster-paper.ts'
import type { Pin, Poster } from './shell.ts'

const PINS: Pin[] = ['SVG (vector)', 'Legends', 'Methods (draft)', 'CSV only', 'Parameters (CSV)'].map((name, i) => ({ n: i + 1, mark: menuItem(name), side: 'c', shift: 0.88 }))

export const PAPER: Poster = {
  id: 'paper',
  area: 'Analysis board',
  title: 'What goes in the *paper*?',
  sub: 'Your figures are on the analysis board. Its Export menu makes the rest from what you ran.',
  question: 'What can I take from Cecelia into my paper?',
  from: '0.2.15',
  gap: 40,
  rows: [
    { widths: [0.29, 1], gap: 130, blocks: [
      { kind: 'group', name: 'start', gap: 84, rows: [
        { widths: [1], share: 1.08, blocks: [{ kind: 'card', name: 'menu', title: 'Export, on your board', text: 'The arrow at its top right.', shot: 'p7-menu', pins: PINS }] },
        { widths: [1], share: 1, blocks: [{ kind: 'card', name: 'crate', title: 'Ran it as a chain?', text: '**RO-Crate**, on the chain page: one zip for Zenodo. No images in it.', draw: crate }] },
      ] },
      { kind: 'group', name: 'paper', gap: 44, rows: [
        { widths: [1], share: 1.6, blocks: [{ kind: 'group', name: 'figure', title: 'Figure', note: 'the plots and their legend', colour: 'step', rows: [
          { widths: [1.12, 1], blocks: [
            { kind: 'card', name: 'page', n: 1, title: 'SVG or PDF', text: 'Laid out as on the board. **SVG:** you can edit it in Illustrator. **PDF:** a picture.', shot: 'p7-figure' },
            { kind: 'card', name: 'legends', n: 2, title: 'Legends', text: 'For each panel: what it shows, the n, and the test. **Here n is movies:** four, from three mice.', shot: 'p7-legend' },
          ] },
        ] }] },
        { widths: [1], share: 1, blocks: [{ kind: 'group', name: 'methods', title: 'Methods', note: 'a draft, from what was run', colour: 'blue', rows: [
          { widths: [1.4, 1], blocks: [
            { kind: 'card', name: 'text', n: 3, title: 'Methods (draft)', text: 'Images, segmentation, gates, tracking and models. Its reference list comes with it: [7] is btrack, [9] the HMM package.', shot: 'p7-methods' },
            { kind: 'card', name: 'claude', title: 'What Claude did', text: 'In the same draft. Gates and steps, not plots. **Claude suggested it, you ran it?** It counts as yours.', draw: assistance },
          ] },
        ] }] },
        { widths: [1], share: 0.95, blocks: [{ kind: 'group', name: 'supplement', title: 'Supplement', note: 'tables', colour: 'yellow', rows: [
          { widths: [1, 1], blocks: [
            { kind: 'card', name: 'numbers', n: 4, title: 'CSV only', text: 'The numbers behind each plot, and the test if you ran one.', draw: numbers },
            { kind: 'card', name: 'settings', n: 5, title: 'Parameters (CSV)', text: 'Each step behind the board, and what you changed.', draw: settings },
          ] },
        ] }] },
      ] },
    ] },
  ],
  arrows: [
    { from: 'menu', side: 'r', to: 'figure/title', toSide: 'l', colour: 'step' },
    { from: 'menu', side: 'r', to: 'methods/title', toSide: 'l', colour: 'step' },
    { from: 'menu', side: 'r', to: 'supplement/title', toSide: 'l', colour: 'step' },
  ],
  checkOn: 'the figure',
  check: '**Does each legend fit its panel?** Read it beside the plot.  ·  **Is n movies or mice?** Two movies of one mouse are not two mice. Say which one you counted.',
  foot: 'Figure, texts and tables: exported by Cecelia, four two-photon movies of T cells in mice. Drawings: Claude’s list (an example), the zip. Movement states are Experimental in the app.',
}
