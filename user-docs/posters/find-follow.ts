// Poster 2: outlines and tracks, what goes wrong with them and which setting to change. Its screens:
// user-docs/shots/poster-find-follow.ts; its drawings: draw-find-follow.ts.

import { BROKEN, DIAMETER, DIMMED, DRIFTED, JUMPED, MERGED, NOTHING, PIECED, TINY } from './draw-find-follow.ts'
import type { Block, Poster } from './shell.ts'

const fix = (name: string, title: string, text: string, draw: string[]): Block => ({ kind: 'card', name, title, text, draw })
const four = (name: string, cards: [Block, Block, Block, Block]): Block => ({ kind: 'group', name, rows: [
  { widths: [1, 1], blocks: cards.slice(0, 2) }, { widths: [1, 1], blocks: cards.slice(2) }] })
const WIDTHS = [0.82, 0.84, 1.7]

export const FIND_FOLLOW: Poster = {
  id: 'find-follow',
  area: 'Segmentation and tracking',
  title: 'Find the cells, then *follow* them',
  sub: 'Everything after this is built on the outlines and the tracks. Get them right on one image first.',
  question: 'Are the outlines and tracks right, and what do I change?',
  rows: [
    { widths: [1], share: 0.86, blocks: [{ kind: 'group', name: 'find', title: '1 · Find the cells', note: 'segmentation: one outline per cell', colour: 'step', rows: [
      { widths: WIDTHS, gap: 130, blocks: [
        { kind: 'card', name: 'how', title: 'How do you want to find them?', lines: [
          '**By how they look.** Cellpose, one frame at a time. Start here.',
          '**By how they move.** Optical flow, for movies. It needs a trained model.',
          '**Already have them?** Import labels made somewhere else.',
          'Set the **Cell channels** and the **Cell diameter** first. The rest can wait.'], draw: DIAMETER },
        { kind: 'card', name: 'preview', title: 'Preview, and look', shot: 'p2-outlines',
          text: '**Preview** tries your settings on what the Viewer shows. Is there one outline round every cell?' },
        four('outlines', [
          fix('merged', 'Two cells in one outline', 'Try a smaller **Cell diameter**.', MERGED),
          fix('pieces', 'One cell in pieces', 'Try a larger **Cell diameter**.', PIECED),
          fix('dim', 'Dim cells are missing', 'Lower the **Cell probability threshold**.', DIMMED),
          fix('nothing', 'Outlines round nothing', 'Raise that threshold, or set a **Min cell size**.', NOTHING)]),
      ] },
    ] }] },
    { widths: [1], blocks: [{ kind: 'group', name: 'follow', title: '2 · Follow them', note: 'tracking: one track per cell', colour: 'yellow', rows: [
      { widths: WIDTHS, gap: 130, blocks: [
        { kind: 'group', name: 'same', rows: [
          { widths: [1], share: 0.7, blocks: [{ kind: 'card', name: 'same-words', title: 'Is it the same cell?',
            text: 'Each frame is outlined on its own. Tracking links the outlines from frame to frame. Follow all cells, or only a gated group.' }] },
          { widths: [1, 1], blocks: [{ kind: 'card', name: 'f1', title: 'A T cell', shot: 'p2-frame1' }, { kind: 'card', name: 'f2', title: '10 s later', shot: 'p2-frame2' }] },
          { widths: [1, 1], blocks: [{ kind: 'card', name: 'f3', title: '20 s', shot: 'p2-frame3' }, { kind: 'card', name: 'f4', title: '30 s', shot: 'p2-frame4' }] },
        ] },
        { kind: 'card', name: 'trust', title: 'Can I trust the tracks?', shot: 'p2-check',
          text: 'Track page, **+ Track…**: **Track diagnostics**.\n**All going one way?** Drift, or a real pull.\n**Two tracks, same path?** Counted twice.\n**Fast cells, short tracks?** They may leave early, or break.\n**Steep line?** They get far. **Flat?** They stay put.' },
        four('tracks', [
          fix('broken', 'One cell, many tracks', 'Raise the **Distance threshold** and **Theta dist**. Fast cells need shorter frame intervals.', BROKEN),
          fix('jumps', 'Jumps to the neighbour', 'Use a lower **Max speed**.', JUMPED),
          fix('tiny', 'Lots of tiny tracks', 'Raise the **Minimum duration**.', TINY),
          fix('drift', 'Everything drifts together', '**Drift correction**, segment, track again.', DRIFTED)]),
      ] },
    ] }] },
  ],
  arrows: [
    { from: 'how', side: 'r', to: 'preview', toSide: 'l', label: 'try it' },
    { from: 'preview', side: 'r', at: 0.3, to: 'outlines', toSide: 'l', toAt: '=', label: 'what’s|wrong?', colour: 'wrong' },
    { from: 'outlines', side: 'l', at: 0.72, to: 'preview', toSide: 'r', toAt: '=', label: 'change|a setting' },
    { from: 'preview', side: 'b', to: 'follow/title', toSide: 't', toAt: '=', label: 'looks right on a few images? run them all, then track', colour: 'good' },
    { from: 'same', side: 'r', to: 'trust', toSide: 'l', label: 'then|check', colour: 'yellow' },
    { from: 'trust', side: 'r', at: 0.3, to: 'tracks', toSide: 'l', toAt: '=', label: 'what’s|wrong?', colour: 'wrong' },
    { from: 'tracks', side: 'l', at: 0.72, to: 'trust', toSide: 'r', toAt: '=', label: 'change,|track|again', colour: 'yellow' },
    { from: 'broken', side: 't', at: 0.62, to: 'dim', toSide: 'b', toAt: '=', label: 'cells missing in some frames? go back', colour: 'wrong' },
  ],
  checkOn: 'the movie',
  check: 'Press play with outlines and tracks on.  ·  **Change the setting, not the cell:** a better setting helps every image.',
  foot: 'Screens: T cells in a mouse, a two-photon movie. Drawings: the before and after pairs, the cell diameter. Import labels is Experimental in the app.',
}
