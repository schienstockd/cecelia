// Poster 8: Find leads, from the confirmed design to a checked claim. Screens: poster-leads.ts, on a made-up study; the
// four checks are a drawing. The words say samples, not mice: the study's are mice, a reader's can be anything.

import { checks } from './draw-leads.ts'
import type { Poster } from './shell.ts'

export const LEADS: Poster = {
  id: 'leads',
  area: 'Find leads',
  title: 'Did I *miss* something?',
  sub: 'Claude asks, Cecelia computes, four checks stop most of it, and you decide.',
  question: 'Is there something in my data I haven’t thought of?',
  from: '0.2.16',
  gap: 96,
  ordered: true,
  rows: [
    { widths: [1, 1, 1.02], gap: 84, share: 0.8, blocks: [
      { kind: 'card', name: 'design', n: 1, title: 'Confirm the design', colour: 'step', kicker: 'Checks → Design', text: 'It sets what is **compared** and what counts as **n**.', shot: 'p10-design' },
      { kind: 'card', name: 'start', n: 2, title: 'Light bulb, then Start', colour: 'step', kicker: 'Beside the checks', text: 'It needs at least 3 samples a group: mice, patients, wells.', shot: 'p10-start' },
      { kind: 'card', name: 'checks', title: 'Every answer is checked', colour: 'plain', kicker: 'While you carry on working', draw: [checks] },
    ] },
    { widths: [1.02, 1.1, 1], gap: 84, share: 1.2, blocks: [
      { kind: 'card', name: 'lead', n: 3, title: 'Read what is left', colour: 'pink', kicker: 'On the Blackboard', text: 'A line is one sample, here a mouse. Below: what **did not hold up**, and what your data **couldn’t test**.', shot: 'p10-lead' },
      { kind: 'group', name: 'decide', gap: 34, rows: [
        { widths: [1], share: 2.6, blocks: [{ kind: 'card', name: 'claim', n: 4, title: 'Claim it, in your words', colour: 'good', kicker: 'Interesting?', text: 'Its plot opens with the claim box.', shot: 'p10-claim', also: 'p10-claim-box' }] },
        { widths: [1], share: 1, blocks: [{ kind: 'card', name: 'drop', title: 'Drop it, and say why', colour: 'wrong', kicker: 'Not?', text: 'Later runs won’t bring it again.', shot: 'p10-drop' }] },
      ] },
      { kind: 'card', name: 'checked', n: 5, title: 'See what is still open', colour: 'good', kicker: 'Your claim, checked', text: 'Rules, no AI. A warning says what to do next.', shot: 'p10-checked' },
    ] },
  ],
  arrows: [
    { from: 'design', side: 'r', to: 'start', toSide: 'l', toAt: '=', colour: 'step' },
    { from: 'start', side: 'r', to: 'checks', toSide: 'l', toAt: '=', colour: 'step' },
    { from: 'checks', side: 'b', at: 0.3, to: 'lead', toSide: 't', toAt: 0.5, label: 'a few minutes later', colour: 'pink' },
    { from: 'lead', side: 'r', at: 0.3, to: 'claim', toSide: 'l', toAt: '=', colour: 'good' },
    { from: 'lead', side: 'r', at: 0.88, to: 'drop', toSide: 'l', toAt: '=', colour: 'wrong' },
    { from: 'claim', side: 'r', to: 'checked', toSide: 'l', toAt: '=', colour: 'good' },
  ],
  check: 'A lead is **not a result**: it was found and checked on the same ones.',
  checkOn: 'new samples',
  foot: 'Made up: the study, picked because it gives a lead, and what Claude asks and writes. Cecelia computed every check. The four checks are a drawing.',
}
