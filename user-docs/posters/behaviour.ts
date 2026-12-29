// Poster 5: movement states or track clusters. Its screens: user-docs/shots/poster-behaviour.ts; its
// drawing: draw-behaviour.ts. A state and a cluster keep the colour the app gives them on every card.

import { KIND_HUES, STATE_HUES, stateCount, switchOrDiffer, typicalCells } from './draw-behaviour.ts'
import type { Poster } from './shell.ts'

const STATES = ['1 slower', '2 straight on', '3 fast, turning'].map((label, i) => ({ colour: STATE_HUES[i], label }))
const KINDS = ['long migrating', 'slow', 'directed'].map((label, i) => ({ colour: KIND_HUES[i], label }))
const TYPES = [{ colour: '#C98510', label: 'OT-I' }, { colour: '#B729C4', label: 'gBT' }, { colour: '#637510', label: 'P14' }]
/** The room for an arrow between two rows, and between two cards of a method. */
const ROWS = 66, CARDS = 112

export const BEHAVIOUR: Poster = {
  id: 'behaviour',
  area: 'Behaviour',
  title: 'How do they *behave*?',
  sub: 'The same tracks, asked two questions: what is this cell doing now, and what kind of mover is it?',
  question: 'Movement states or track clusters?',
  rows: [{ widths: [1, 0.66, 1], gap: 128, blocks: [
    { kind: 'group', name: 'states', title: 'Movement states', note: 'what is it doing right now?', colour: 'step', gap: ROWS, rows: [
      { widths: [1], share: 1.12, blocks: [
        { kind: 'card', name: 'states-tracks', title: 'The colour changes along the track', text: 'A **hidden Markov model** (HMM) gives every step a state.', key: STATES, shot: 'p5-tracks-states' }] },
      { widths: [1, 1], gap: CARDS, blocks: [
        { kind: 'card', name: 'count', title: 'How many states?', text: 'Try a few. Stop where the curve flattens.', draw: [stateCount()] },
        { kind: 'card', name: 'state-meaning', title: 'What does each mean?', text: 'Yellow is high, dark is low. Read it, then name it.', shot: 'p5-state-meaning' }] },
      { widths: [1, 1], gap: CARDS, blocks: [
        { kind: 'card', name: 'state-share', title: 'Who does what?', text: 'Time in each state. Left to right: OT-I, gBT, P14.', shot: 'p5-state-share' },
        { kind: 'card', name: 'state-next', title: 'What comes next?', text: 'Row: the state now. Column: the state one step later.', shot: 'p5-state-next' }] },
    ] },
    { kind: 'group', name: 'tracks', title: 'The tracks', gap: ROWS, rows: [
      { widths: [1], share: 1.12, blocks: [
        { kind: 'card', name: 'start', title: 'Start here', text: 'Speed, straightness, turning: is there a difference at all?', key: TYPES, shot: 'p5-tracks' }] },
      { widths: [1], blocks: [
        { kind: 'card', name: 'which', title: 'Which one do I use?', lines: [
          '**States** if cells switch: stop, turn, go.', '**Clusters** if cells differ from each other.', '**Both** is fine. They answer different questions.'], draw: [switchOrDiffer()] }] },
      { widths: [1], blocks: [
        { kind: 'card', name: 'typical', title: 'Meet a typical one', text: 'Cards show you a real cell for each state and each cluster.', draw: [typicalCells()] }] },
    ] },
    { kind: 'group', name: 'kinds', title: 'Track clusters', note: 'what kind of mover is it?', colour: 'yellow', gap: ROWS, rows: [
      { widths: [1], share: 1.12, blocks: [
        { kind: 'card', name: 'kinds-tracks', title: 'One colour per track', text: '**Clustering** (Leiden) puts tracks that move alike together.', key: KINDS, shot: 'p5-tracks-kinds' }] },
      { widths: [1, 1], gap: CARDS, blocks: [
        { kind: 'card', name: 'kind-map', title: 'Which tracks are alike?', text: 'A UMAP. A dot is a whole track.', shot: 'p5-kind-map' },
        { kind: 'card', name: 'kind-meaning', title: 'What is each like?', text: 'Read it, then name them. Clusters can share a name.', shot: 'p5-kind-meaning' }] },
      { widths: [1, 1], gap: CARDS, blocks: [
        { kind: 'card', name: 'kind-time', title: 'Does it change?', text: 'Share of the three kinds, minute by minute.', shot: 'p5-kind-time' },
        { kind: 'card', name: 'kind-share', title: 'Who does what?', text: 'OT-I, gBT, P14. Grey: tracks in none of the three.', shot: 'p5-kind-share' }] },
    ] },
  ] }],
  arrows: [
    { from: 'start', side: 'l', to: 'states-tracks', toSide: 'r', label: 'step|by step' },
    { from: 'start', side: 'r', to: 'kinds-tracks', toSide: 'l', label: 'whole|track', colour: 'yellow' },
    { from: 'start', side: 'b', to: 'which', toSide: 't', label: 'how to choose', colour: 'plain' },
    { from: 'states-tracks', side: 'b', at: 0.22, to: 'count', toSide: 't', toAt: '=', label: 'first' },
    { from: 'count', side: 'r', to: 'state-meaning', toSide: 'l', label: 'name|them' },
    { from: 'state-meaning', side: 'b', to: 'state-next', toSide: 't', label: 'then ask' },
    { from: 'state-meaning', side: 'b', to: 'state-share', toSide: 't' },
    { from: 'state-next', side: 'r', to: 'typical', toSide: 'l', label: 'show|me one' },
    { from: 'kinds-tracks', side: 'b', at: 0.22, to: 'kind-map', toSide: 't', toAt: '=', label: 'first', colour: 'yellow' },
    { from: 'kind-map', side: 'r', to: 'kind-meaning', toSide: 'l', label: 'name|them', colour: 'yellow' },
    { from: 'kind-meaning', side: 'b', to: 'kind-share', toSide: 't', label: 'then ask', colour: 'yellow' },
    { from: 'kind-meaning', side: 'b', to: 'kind-time', toSide: 't', colour: 'yellow' },
    { from: 'kind-time', side: 'l', to: 'typical', toSide: 'r', label: 'show|me one', colour: 'yellow' },
  ],
  checkOn: 'the movie',
  check: 'Colour the tracks by state or cluster, press play, and see if you agree with the name.\n**Check the tracking first:** broken tracks and drift turn into “behaviour” too.',
  foot: 'Screens: T cells in mice, two-photon. Drawings: “How many states?”, “Which one do I use?”, “Meet a typical one”. States and cell cards are Experimental in the app.',
}
