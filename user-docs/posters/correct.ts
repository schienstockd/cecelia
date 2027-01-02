// Poster 9: correcting a cell or a track by hand in the Viewer: how, which mistakes tracking gets over by itself
// and which are the reader's to fix. Its screen: user-docs/shots/poster-correct.ts; its drawings: draw-correct.ts.
// "Tracking often copes": the validation run of 2026-12-31 (one cell tracked twice, #3605), on made-up cells; 4 in 10 is one-frame
// cuts of real ones.

import { BLIP, BROKEN_OFF, HALF, LEAPT, MISSED, NOT_A_CELL, SKIPPED, SWAPPED, TWICE } from './draw-correct.ts'
import { MERGED, PIECED } from './draw-find-follow.ts'
import type { Block, Poster } from './shell.ts'

const fix = (name: string, title: string, text: string, draw: string[]): Block => ({ kind: 'card', name, title, text, draw })
const row = (...blocks: Block[]) => [{ widths: blocks.map(() => 1), blocks }]

export const CORRECT: Poster = {
  id: 'correct',
  from: '0.2.16',
  area: 'Segmentation and tracking',
  title: 'Fix it *by hand*',
  sub: 'For the few cells and tracks no setting gets right. Every fix is saved at once, and Undo takes it back.',
  question: 'How do I correct a cell or a track by hand?',
  rows: [
    { widths: [1.9, 1, 0.85], share: 0.01, blocks: [
      { kind: 'screen', name: 'screen', shot: 'p9-edit', pins: [
        { n: 1, mark: 'css:.vw-edit-bar > .cc-btn@@1', side: 'r' },
        { n: 2, mark: 'css:.vw-track-jump', side: 'b' },
        { n: 3, mark: 'css:.vw-edit-row-in > .cc-btn@@4', side: 'r', shift: 1 },
        { n: 4, mark: 'viewer.trackFlags', side: 'l' },
        { n: 5, mark: 'css:.vw-edit-bar-end', side: 'l', shift: 0.3 }] },
      { kind: 'steps', name: 'steps', steps: [
        { title: 'Open Edit', text: 'Tick one image. **Correct labels** on the Segment page, or **Correct tracks** on the Track page.' },
        { title: 'Click the cell', text: 'In **Tracks** that selects its track: solid behind it, dashed ahead.' },
        { title: 'Say what it should be', text: 'The row above the image has everything you can do to it.' },
        { title: 'Go through the list', text: '**Next** goes to the next track that looks wrong. Nothing wrong with it? **Fine**.' },
        { title: 'Update measures', text: 'Your fixes go into the mask, the tracks and the numbers. Undo ends here.' }] },
      { kind: 'card', name: 'jumps', title: 'All the jumps at once', text: '**Track diagnostics**, **Step size**. Lasso the red dots: those steps are red in the Viewer.', shot: 'p9-steps' }] },
    { widths: [1], blocks: [{ kind: 'group', name: 'cells', title: 'The outline is wrong: you fix it', colour: 'step',
      note: 'in Cells, one frame at a time. Start here: many wrong tracks come from a wrong outline', rows: row(
        fix('pieces', 'One cell in pieces', 'Click one, Shift+click the rest, **Merge**.', PIECED),
        fix('merged', 'Two cells in one', '**Split**: drag a line between them.', MERGED),
        fix('half', 'Wrong shape', 'Click it, then **Draw** round the cell.', HALF),
        fix('missed', 'No outline', '**Draw** round the cell.', MISSED),
        fix('not', 'Not a cell', 'Click it, **Delete**.', NOT_A_CELL)) }] },
    { widths: [2, 4], gap: 60, share: 1.12, blocks: [
      { kind: 'group', name: 'copes', title: 'Tracking often copes', note: 'check it did', colour: 'good', rows: row(
        fix('skipped', 'Missed, 1–3 frames', 'The track carries on across the gap.', SKIPPED),
        fix('blip', 'In pieces, 1–3 frames', 'The extra bit is dropped. In real movies about 4 in 10 tracks still broke.', BLIP)) },
      { kind: 'group', name: 'tracks', title: 'The track is wrong: you fix it', note: 'in Tracks, from the first wrong frame', colour: 'yellow', rows: row(
        fix('twice', 'In pieces for longer', '**Remove track** on the extra one. The cell goes on in it? **Break here**, then **Link**.', TWICE),
        fix('broken', 'The track breaks off', '**Link**, then click the cell it goes on with.', BROKEN_OFF),
        fix('swapped', 'Two cells swapped', '**Link** to the right cell, then **Give track**.', SWAPPED),
        fix('leapt', 'It jumps to another cell', '**Break here**: the rest is its own track.', LEAPT)) }] },
  ],
  arrows: [],
  checkOn: 'the movie',
  check: 'Press play and watch the cell you fixed.  ·  **Many cells in pieces?** Try a larger **Cell diameter** and track again, before mending them one by one.',
  foot: 'Screen: T cells in a mouse, a two-photon movie. The before and after pairs are drawings. Correcting by hand is Experimental in the app.',
}
