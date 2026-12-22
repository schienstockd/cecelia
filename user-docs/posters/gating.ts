// Poster 3: gate the cells, or cluster them, and look at both on the image. Its drawings: draw-gating.ts.

import { compared, dipFollowed, everyImage, four, fromImage, further, groups, histogram, nested, round, slice } from './draw-gating.ts'
import type { Poster } from './shell.ts'

export const GATING: Poster = {
  id: 'gating',
  area: 'Gating and clustering',
  title: 'Which cells are *these*?',
  sub: 'Two ways to name your cells. Whichever you use, look at them on the image before you believe it.',
  question: 'How do I gate, and when do I cluster?',
  from: '0.2.15',
  rows: [
    { widths: [3, 1.06], gap: 130, blocks: [
      { kind: 'group', name: 'gate', title: 'Draw a gate', note: 'you know what you’re looking for', colour: 'step', gap: 72, rows: [
        { widths: [1, 1, 1], gap: 108, blocks: [
          { kind: 'card', name: 'round', title: 'Draw round them', text: 'Rectangle or polygon, round one group.', draw: round },
          { kind: 'card', name: 'four', title: 'Four groups at once', text: 'Quadrant. Two markers, each on or off.', draw: four },
          { kind: 'card', name: 'slice', title: 'Split with a line', text: 'Slice. For groups that lie at a slant.', draw: slice },
        ] },
        { widths: [1, 1, 1], gap: 108, blocks: [
          { kind: 'card', name: 'histogram', title: 'Cut a histogram', text: 'Bisector. One marker, on or off.', draw: histogram },
          { kind: 'card', name: 'dip', title: 'Let the cut follow the dip', text: 'It looks for the dip inside the shaded part.', draw: dipFollowed, apart: true },
          { kind: 'card', name: 'nested', title: 'A gate inside a gate', text: 'Debris out first, then narrow down.', draw: nested },
        ] },
        { widths: [1, 1, 1], gap: 108, blocks: [
          { kind: 'card', name: 'image', title: 'Start from the image', text: 'Pick cells you know. Find them on the plot.', draw: fromImage },
          { kind: 'card', name: 'every', title: 'Same gate, every image', text: 'Copy it to the others, then look at each one.', draw: everyImage },
          { kind: 'card', name: 'hold', title: 'Does my gate hold?', text: 'Overlay another image on yours (grey).', draw: compared, apart: true },
        ] },
      ] },
      { kind: 'group', name: 'cluster', title: 'Let them cluster', note: 'many markers', colour: 'yellow', gap: 72, rows: [
        { widths: [1], blocks: [{ kind: 'card', name: 'groups', title: 'Group similar cells', text: 'Write down what you expect. Then run Leiden.', draw: groups }] },
        { widths: [1], blocks: [{ kind: 'card', name: 'say', title: 'Say what each one is', text: 'Which markers are high? Same twice? Merge.', shot: 'p3-markers' }] },
        { widths: [1], blocks: [{ kind: 'card', name: 'further', title: 'Split one further', text: 'Cluster just that group again, on its own.', draw: further }] },
      ] },
    ] },
  ],
  arrows: [
    { from: 'round', side: 'r', to: 'four', toSide: 'l', label: 'or', colour: 'step', or: true },
    { from: 'four', side: 'r', to: 'slice', toSide: 'l', label: 'or', colour: 'step', or: true },
    { from: 'round', side: 'b', to: 'histogram', toSide: 't', label: 'or, with one marker', colour: 'step', or: true },
    { from: 'histogram', side: 'r', to: 'dip', toSide: 'l', label: 'images|differ?', colour: 'step' },
    { from: 'slice', side: 'b', to: 'nested', toSide: 't', label: 'then narrow down', colour: 'step' },
    { from: 'histogram', side: 'b', to: 'image', toSide: 't', label: 'or', colour: 'step', or: true },
    { from: 'dip', side: 'b', to: 'every', toSide: 't', label: 'any gate: now every image', colour: 'step' },
    { from: 'every', side: 'r', to: 'hold', toSide: 'l', label: 'then', colour: 'step' },
    { from: 'nested', side: 'r', to: 'groups', toSide: 'l', toAt: 0.8, label: 'gated|only' },
    { from: 'groups', side: 'b', to: 'say', toSide: 't', label: 'what are they?', colour: 'yellow' },
    { from: 'say', side: 'b', at: 0.25, to: 'further', toSide: 't', toAt: '=', label: 'one still mixed?', colour: 'yellow' },
    { from: 'further', side: 't', at: 0.68, to: 'say', toSide: 'b', toAt: '=', label: 'name the parts', colour: 'yellow' },
  ],
  check: 'Are the cells where that type should be?  ·  **Beside a bright cell?** Its signal can spill into the neighbour.  ·  **High in every marker?** Probably bad staining, not a cell type.',
  foot: 'Drawings: made-up cells. Screen: human intestine, HuBMAP HBM666.MCZF.973, Stanford TMC, doi:10.35079/HBM666.MCZF.973.',
}
