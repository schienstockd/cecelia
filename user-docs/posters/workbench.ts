// Poster 6: from a question to a figure. Two ways to get plots on the Workbench, by talking to Claude Code
// (Rounds) or by hand (Canvas); what holds goes to an analysis board. All screens: poster-workbench.ts.

import { dots, talk, verdicts } from './draw-workbench.ts'
import type { Poster } from './shell.ts'

export const WORKBENCH: Poster = {
  id: 'workbench',
  area: 'Workbench and analysis board',
  title: 'How does a question become a *figure*?',
  sub: 'Work it through on the Workbench, with Claude Code or on your own. The final figures go on the analysis board.',
  question: 'Where do I try things out, and where does the final figure go?',
  from: '0.2.15',
  gap: 78,
  rows: [
    { widths: [1], share: 1, blocks: [
      { kind: 'group', name: 'rounds-view', title: 'Ask Claude Code', note: 'Workbench, Rounds: your conversation, kept with its plots', colour: 'step', rows: [
        { widths: [1.4, 1.25, 0.85], gap: 150, blocks: [
          { kind: 'card', name: 'talk', title: 'You talk, in the terminal', draw: talk },
          { kind: 'card', name: 'rounds', title: 'Each question becomes a round', text: 'Newest on top.', shot: 'p6-rounds' },
          { kind: 'group', name: 'verdict', gap: 84, rows: [
            { widths: [1], share: 2.1, blocks: [{ kind: 'card', name: 'mark', title: 'Good, bad or unsure?', text: 'Claude suggests ✦, **you decide**.', draw: verdicts }] },
            { widths: [1], blocks: [{ kind: 'card', name: 'resolved', title: 'Set it to Resolved', text: 'Plots and answers stay. The next conversation starts from there.' }] },
          ] },
        ] },
      ] },
    ] },
    { widths: [1.05, 1], share: 1.06, gap: 150, blocks: [
      { kind: 'group', name: 'canvas-view', title: 'Add plots yourself', note: 'Workbench, Canvas: no Claude needed', colour: 'blue', rows: [
        { widths: [0.62, 1.63], gap: 84, blocks: [
          { kind: 'card', name: 'pick', title: '+ Plot…', text: 'Or on any page: **Send to the Workbench**.', shot: 'p6-pick' },
          { kind: 'card', name: 'canvas', title: 'Lay them side by side', text: 'Yours and Claude’s (✦), on one canvas.', shot: 'p6-canvas' },
        ] },
      ] },
      { kind: 'group', name: 'board', title: 'Show it', note: 'Analysis board: the final figures', colour: 'yellow', rows: [
        { widths: [2.45, 1], gap: 100, blocks: [
          { kind: 'card', name: 'figure', title: 'Lay it out like the page', text: 'Only what answers the question. **Export** adds its legend and a methods draft: see the poster “What goes in the paper?”', shot: 'p6-board' },
          { kind: 'card', name: 'before', title: 'A cell or a mouse?', text: 'Say what a dot is.', draw: dots },
        ] },
      ] },
    ] },
  ],
  arrows: [
    { from: 'talk', side: 'r', to: 'rounds', toSide: 'l', label: 'Claude|draws|the plots', colour: 'step' },
    { from: 'rounds', side: 'r', at: 0.3, to: 'mark', toSide: 'l', toAt: '=', label: 'what does|it tell|you?', colour: 'step' },
    { from: 'mark', side: 'b', to: 'resolved', toSide: 't', label: 'all answered', colour: 'step' },
    { from: 'rounds', side: 'b', at: 0.08, to: 'canvas-view/title', toSide: 't', toAt: '=', label: 'its plots are on the Canvas too, marked ✦', colour: 'step' },
    { from: 'pick', side: 'r', to: 'canvas', toSide: 'l', colour: 'blue' },
    { from: 'canvas', side: 'r', to: 'figure', toSide: 'l', label: 'it holds:|Send to|board', colour: 'blue' },
    { from: 'figure', side: 'r', to: 'before', toSide: 'l', label: 'check', colour: 'yellow' },
  ],
  checkOn: 'the figure',
  check: '**Pooled?** The movie with the most cells counts most.  ·  **A small gap?** Two movies of one cell type can differ more.  ·  **A picture Claude drew itself?** It can’t go on a board: ask for a real plot.',
  foot: 'Screens: T cells in mice, four two-photon movies. Drawings: the talk, the three answers, the cells and mice. The Workbench and movement states are Experimental in the app.',
}
