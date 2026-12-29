// The drawing of the poster "Did I miss something?" (leads.ts): what each check lets through. The counts are the made-up study's
// own, from its run's ledger (scripts/docshots/leads_study.jl): of 24 comparisons, 8 hold without any one mouse, and 2 of those
// also go the same way in almost every mouse. Both hold at the same size and depth; one is still a difference by chance.

import { chart, HUE, say } from './drawings.ts'

const LEFT = 3, WIDE = 100, MID = LEFT + WIDE / 2, WORDS = LEFT + WIDE + 8

const balls = (n: number, y: number, per: number, r = 2.8) => Array.from({ length: n }, (_, i) => {
  const row = Math.floor(i / per), here = Math.min(per, n - row * per)
  return `<circle cx="${MID + (i % per - (here - 1) / 2) * 6.6}" cy="${y - 3.4 - row * 6}" r="${r}" fill="${HUE.grey}"/>`
}).join('')

/** A sieve whose mesh is at `y`, narrower by `inset` on each side. */
const mesh = (y: number, inset: number, colour: string) => {
  const l = LEFT + inset, r = LEFT + WIDE - inset
  return `<path d="M${l - 2.2},${y - 14}L${l},${y}M${r + 2.2},${y - 14}L${r},${y}" stroke="${colour}" stroke-width="2" stroke-linecap="round"/>` +
    `<path d="M${l},${y + 0.8}H${r}" stroke="${colour}" stroke-width="2" stroke-dasharray="4 2.2"/>`
}
const asks = (y: number, colour: string, question: string, then: string) =>
  say(WORDS, y - 8, question, colour, 'start', 750, 8.5) + say(WORDS, y + 1.5, then, HUE.dim, 'start', 400, 7.4)

const [ONE, SAME, ELSE] = [58, 88, 118]
export const sieve = chart(226, 160,
  `<path d="M${LEFT},5L${LEFT + 6},33H${LEFT + WIDE - 6}L${LEFT + WIDE},5" fill="#fbfaf5" stroke="${HUE.ink}" stroke-width="1.8" stroke-linejoin="round"/>` + balls(24, 31.5, 12) +
  mesh(ONE, 6, HUE.blue) + balls(8, ONE, 8) + mesh(SAME, 18, HUE.pink) + balls(2, SAME, 2) + mesh(ELSE, 30, '#5a45b0') + balls(2, ELSE, 2) +
  `<path d="M${LEFT + 32},131Q${LEFT + 34},153 ${LEFT + 44},153H${LEFT + WIDE - 44}Q${LEFT + WIDE - 34},153 ${LEFT + WIDE - 32},131" fill="#f1f5dc" stroke="${HUE.green}" stroke-width="1.8" stroke-linecap="round"/>` +
  `<circle cx="${MID - 7}" cy="145" r="5.4" fill="${HUE.green}"/><circle cx="${MID + 7}" cy="145" r="4.6" fill="#fff" stroke="${HUE.green}" stroke-width="1.5" stroke-dasharray="2 1.5"/>`,
  asks(27, HUE.ink, '24 comparisons', 'Claude asks, Cecelia computes') +
  asks(ONE, HUE.blue, 'Carried by one mouse?', '8 hold without any one') +
  asks(SAME, HUE.pink, 'In almost every mouse?', '2 go the same way') +
  asks(ELSE, '#5a45b0', 'Size, depth or chance?', '2 hold, one may be chance') +
  asks(149, HUE.green, '1 lead, 1 maybe', 'None is a normal answer'))
