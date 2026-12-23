// Poster A: the parts of the app and how they connect, around the project's record. Every arrow and
// "Where:" line follows user-docs/README.md. Its screens: user-docs/shots/poster-overview.ts.

import type { Poster } from './shell.ts'

export const OVERVIEW: Poster = {
  id: 'overview',
  area: 'The parts of the app and how they connect',
  title: 'One *record* in the middle',
  sub: 'Everything else writes to it, reads it, checks it or talks about it.\nRead an arrow as a sentence: “a chain starts tasks for a set”.',
  question: 'How do the parts of the app connect?',
  from: '0.2.15',
  top: 318,
  gap: 60,
  legend: [
    { label: 'what the app does for you', colour: 'plain' },
    { label: 'a check: it says what to do, it never blocks', colour: 'pink' },
    { label: '**Kiwi**, in the app. AI is off until you turn it on', colour: 'good', dash: true },
    { label: '**Claude Code**, in your terminal. ✦ = made by Claude', colour: 'claude', dash: true },
  ],
  rows: [
    { widths: [520, 1230, 480, 480], gap: 134, blocks: [
      { kind: 'group', name: 'run', gap: 66, rows: [
        { widths: [1], share: 1.2, blocks: [{ kind: 'card', name: 'page', kicker: 'Run · a step', colour: 'plain', title: 'A page', beside: true, shot: 'p8-page',
          text: 'Pick images, set it up, press Run.', lines: ['Where: **the sidebar**. Green dot: it has run.'] }] },
        { widths: [1], share: 1.1, blocks: [{ kind: 'card', name: 'tasks', kicker: 'Run · every run', colour: 'plain', title: 'Tasks', shot: 'p8-tasks',
          text: 'Every run on every image, with its log.\nWhere: **the checklist**, top right.' }] },
        { widths: [1], share: 1.2, blocks: [{ kind: 'card', name: 'chain', kicker: 'Run · many images', colour: 'plain', title: 'Chain', shot: 'p8-chain',
          text: 'The steps you settled on, over a whole set.\nWhere: **Chains**, top of the sidebar.' }] },
        { widths: [1], fit: true, blocks: [{ kind: 'card', name: 'custom', kicker: 'Extend', colour: 'plain', title: 'Custom module, plugin',
          text: 'Your own step, on a page and in chains. A plugin shares several.\nWhere: **Settings**.' }] },
      ] },
      { kind: 'group', name: 'middle', gap: 92, rows: [
        { widths: [450, 720], gap: 60, share: 1.02, blocks: [
          { kind: 'card', name: 'viewer', kicker: 'See', colour: 'blue', title: 'Viewer', text: 'The image in 2D or 3D, with its cells, tracks and populations.', shot: 'p8-viewer' },
          { kind: 'card', name: 'plot', kicker: 'See · gate · summarise', colour: 'blue', title: 'Plot', text: 'Draw a gate or cluster: you get a population.\nSelect cells here: they light up in the Viewer.', shot: 'p8-gate' },
        ] },
        { widths: [1], share: 1.32, blocks: [{ kind: 'group', name: 'record', frame: true, title: 'The record', note: 'your project on disk, and how every number was made', rows: [
          { widths: [640, 500], blocks: [
            { kind: 'nest', name: 'holds', levels: [
              { title: 'Project', note: 'one study' },
              { title: 'Set', note: 'processed together, with its design' },
              { title: 'Image', note: 'and its versions, raw kept' },
              { title: 'Segmentation', note: 'a cell table' },
              { title: 'Population', note: 'cells or tracks, from a gate or a cluster' },
            ] },
            { kind: 'card', name: 'images', title: 'The images of a set', shot: 'p8-images' },
          ] },
          { widths: [1], fit: true, blocks: [{ kind: 'nest', name: 'stamp', levels: [{ title: 'Every run stamps', note: 'settings · version · who · when · inputs · what it replaced' }] }] },
        ] }] },
        { widths: [430, 430, 310], share: 0.62, blocks: [
          { kind: 'card', name: 'checks', kicker: 'Check', colour: 'pink', title: 'Checks', text: 'QC also says when a result is out of date: “gate moved, re-run”.\nWhere: beside the set.', shot: 'p8-checks' },
          { kind: 'card', name: 'methods', kicker: 'Write up', colour: 'plain', title: 'Methods (draft)', text: 'Written from what ran.\nWhere: the board, **Export**.', shot: 'p8-methods' },
          { kind: 'card', name: 'notebooks', kicker: 'Your own code', colour: 'yellow', title: 'Notebooks', text: 'Julia (Pluto), for what a board can’t do.\nWhere: top of the sidebar.' },
        ] },
      ] },
      { kind: 'group', name: 'right', gap: 170, rows: [
        { widths: [1], share: 1.28, blocks: [{ kind: 'group', name: 'keep', gap: 66, rows: [
          { widths: [1], blocks: [{ kind: 'card', name: 'workbench', kicker: 'Keep · while you work', colour: 'yellow', title: 'Workbench', text: 'One set: plots, figures, runs.', shot: 'p8-workbench' }] },
          { widths: [1], blocks: [{ kind: 'card', name: 'board', kicker: 'Keep · for the figure', colour: 'yellow', title: 'Analysis board', text: 'Plots from any page, laid out. Exports PDF, SVG, CSV.', shot: 'p8-board' }] },
        ] }] },
        { widths: [1], blocks: [{ kind: 'group', name: 'judge', gap: 66, rows: [
          { widths: [1], blocks: [{ kind: 'card', name: 'claim', kicker: 'Check a result', colour: 'pink', title: 'Claim', text: 'One sentence, checked for images, processing, replicates and units.\nWhere: under a summary plot.', shot: 'p8-plot' }] },
          { widths: [1], fit: true, blocks: [{ kind: 'card', name: 'blackboard', kicker: 'Think it through', colour: 'yellow', title: 'Blackboard', text: 'Open questions, claims, saved replies.\nWhere: top of the sidebar.' }] },
        ] }] },
      ] },
      { kind: 'group', name: 'talk', gap: 66, rows: [
        { widths: [1], fit: true, blocks: [{ kind: 'card', name: 'log', kicker: 'Write it down', colour: 'plain', title: 'Lab log',
          text: 'A dated diary: you, Claude, and a summary of what ran.\nWhere: **the book**, top right.' }] },
        { widths: [1], fit: true, blocks: [{ kind: 'card', name: 'code', kicker: 'AI · terminal (drawing)', colour: 'claude', title: 'Claude Code',
          text: 'Works it through with you. Marks cells, adds ✦ gates, chains, boards, notebooks. You keep or delete.',
          term: '{dim $} claude\n{#b4532f ✦} gate proposed  T/fast\n{#b4532f ✦} board added    speed' }] },
        { widths: [1], blocks: [{ kind: 'card', name: 'kiwi', kicker: 'AI · in the app', colour: 'good', title: 'Kiwi', shot: 'p8-kiwi',
          text: 'Press **@** on a plot, a population or the Viewer, and ask. It links each claim to the data it read, and can’t change anything.\nWhere: **Ask Kiwi**, top right.' }] },
        { widths: [1], fit: true, blocks: [{ kind: 'card', name: 'where', aside: true, title: 'Where do I write it?', list: [
          ['one image', 'its note, in the image table'], ['what and why', 'Lab log'], ['open question', 'Blackboard'], ['what ran', 'nowhere: it is recorded']] }] },
      ] },
    ] },
  ],
  arrows: [
    { from: 'page', side: 'b', at: 0.2, to: 'tasks', toSide: 't', toAt: '=', label: 'starts a task', colour: 'plain' },
    { from: 'chain', side: 't', at: 0.2, to: 'tasks', toSide: 'b', toAt: '=', label: 'starts tasks for a set', colour: 'plain' },
    { from: 'custom', side: 't', at: 0.2, to: 'chain', toSide: 'b', toAt: '=', label: 'adds a step to', colour: 'plain' },
    { from: 'tasks', side: 'r', at: 0.72, to: 'record', toSide: 'l', toAt: '=', label: 'write|into', colour: 'plain' },
    { from: 'record', side: 't', at: 0.18, to: 'viewer', toSide: 'b', toAt: '=', label: 'is shown in', colour: 'plain' },
    { from: 'record', side: 't', at: 0.5, to: 'plot', toSide: 'b', toAt: '=', label: 'is plotted in', colour: 'plain' },
    { from: 'plot', side: 'b', at: 0.6, to: 'record', toSide: 't', toAt: '=', label: 'its gates write to', colour: 'plain' },
    { from: 'plot', side: 'l', at: 0.4, to: 'viewer', toSide: 'r', toAt: '=', colour: 'plain' },
    { from: 'viewer', side: 'r', at: 0.5, to: 'plot', toSide: 'l', toAt: '=', colour: 'plain' },
    { from: 'plot', side: 'r', at: 0.3, to: 'workbench', toSide: 'l', toAt: '=', label: 'is sent|to', colour: 'plain' },
    { from: 'plot', side: 'r', at: 0.8, to: 'claim', toSide: 'l', toAt: 0.2, via: 2010, label: 'states a', colour: 'plain' },
    { from: 'workbench', side: 'b', at: 0.2, to: 'board', toSide: 't', toAt: '=', label: 'sends what holds to', colour: 'plain' },
    { from: 'claim', side: 'l', at: 0.45, to: 'record', toSide: 'r', toAt: '=', label: 'checked|against', colour: 'pink' },
    { from: 'claim', side: 'b', at: 0.2, to: 'blackboard', toSide: 't', toAt: '=', label: 'lands on', colour: 'plain' },
    { from: 'checks', side: 't', to: 'record', toSide: 'b', toAt: '=', label: 'look over', colour: 'pink' },
    { from: 'record', side: 'b', at: 0.5, to: 'methods', toSide: 't', toAt: '=', label: 'is written up in', colour: 'plain' },
    { from: 'record', side: 'b', at: 0.87, to: 'notebooks', toSide: 't', toAt: '=', label: 'is read by', colour: 'plain' },
    { from: 'code', side: 't', at: 0.2, to: 'log', toSide: 'b', toAt: '=', label: 'writes a line in', colour: 'claude', dash: true },
    { from: 'code', side: 'l', at: 0.6, to: 'record', toSide: 'r', toAt: 0.56, via: 2610, labelOn: 'end', label: 'adds ✦ to', colour: 'claude', dash: true },
    { from: 'kiwi', side: 't', at: 0.2, to: 'code', toSide: 'b', toAt: '=', label: 'starts', colour: 'good', dash: true },
    { from: 'kiwi', side: 'l', at: 0.27, to: 'record', toSide: 'r', toAt: '=', label: 'reads', colour: 'good', dash: true },
    { from: 'kiwi', side: 'l', at: 0.6, to: 'blackboard', toSide: 'r', toAt: 0.5, via: 2594, label: 'saves a reply to', colour: 'good', dash: true },
  ],
  check: 'The record says what ran and how, not whether it is right. Open the Viewer and look at a few images.',
  foot: 'Screens: T cells in mice, two-photon movies. Claude Code is a drawing. Experimental: Workbench, Notebooks, Kiwi, custom modules, plugins, movement states.',
}
