// The drawing of the poster "Did I miss something?" (leads.ts): what each check throws out, as the question a person would ask,
// with a picture of what it catches. The counts are the made-up study's own, from its run's ledger (scripts/docshots/leads_study.jl):
// of 24 comparisons, 8 keep at least half their size without any one mouse, and 2 of those go the same way in almost every mouse. Both hold
// among cells of the same size and depth; one is still a difference by chance.

import { chart, HUE, line, say } from './drawings.ts'

const LEFT = 3, WIDE = 84, MID = LEFT + WIDE / 2, PIC = LEFT + WIDE + 12, WORDS = PIC + 46
const OUT = HUE.red

const balls = (n: number, y: number, per: number) => Array.from({ length: n }, (_, i) => {
  const row = Math.floor(i / per), here = Math.min(per, n - row * per)
  return `<circle cx="${MID + (i % per - (here - 1) / 2) * 5.8}" cy="${y - 3.2 - row * 5.6}" r="2.5" fill="${HUE.grey}"/>`
}).join('')

/** A sieve whose mesh is at `y`, narrower by `inset` on each side. */
const mesh = (y: number, inset: number) => {
  const l = LEFT + inset, r = LEFT + WIDE - inset
  return `<path d="M${l - 2.2},${y - 14}L${l},${y}M${r + 2.2},${y - 14}L${r},${y}" stroke="${HUE.ink}" stroke-width="1.8" stroke-linecap="round"/>` +
    `<path d="M${l},${y + 0.8}H${r}" stroke="${HUE.ink}" stroke-width="1.8" stroke-dasharray="4 2.2"/>`
}

/** Mice as lines from one group to the other, as in a lead's plot; `out` = what the check catches. Heights 0–1. */
const mice = (y: number, lines: { from: number; to: number; out?: boolean }[]) => lines.map(({ from, to, out }) => {
  const c = out ? OUT : HUE.grey, [a, b] = [from, to].map(v => y + 3 - v * 18)
  return line([PIC + 5, a], [PIC + 31, b], c, 1.6) + `<circle cx="${PIC + 5}" cy="${a}" r="2" fill="${c}"/><circle cx="${PIC + 31}" cy="${b}" r="2" fill="${c}"/>`
}).join('')

const asks = (y: number, question: string, ...then: string[]) =>
  say(WORDS, y - 8, question, HUE.ink, 'start', 750, 8.5) + then.map((t, i) => say(WORDS, y + 1.5 + i * 9, t, HUE.dim, 'start', 400, 7.4)).join('')

const [ONE, SAME, ELSE] = [58, 89, 120]
export const sieve = chart(290, 164,
  `<path d="M${LEFT},5L${LEFT + 6},33H${LEFT + WIDE - 6}L${LEFT + WIDE},5" fill="#fbfaf5" stroke="${HUE.ink}" stroke-width="1.8" stroke-linejoin="round"/>` + balls(24, 31.5, 12) +
  mesh(ONE, 6) + balls(8, ONE, 8) + mesh(SAME, 16) + balls(2, SAME, 2) + mesh(ELSE, 26) + balls(2, ELSE, 2) +
  mice(ONE, [{ from: 0, to: 0.03 }, { from: 0.16, to: 0.13 }, { from: 0.3, to: 0.32 }, { from: 0.2, to: 1, out: true }]) +
  mice(SAME, [{ from: 0.05, to: 0.6 }, { from: 0.35, to: 0.95 }, { from: 0.95, to: 0.3, out: true }, { from: 0.6, to: 0, out: true }]) +
  `<circle cx="${PIC + 7}" cy="${ELSE - 4}" r="4" fill="${HUE.blue}"/><circle cx="${PIC + 26}" cy="${ELSE - 6}" r="9" fill="${HUE.orange}"/>` +
  `<path d="M${MID - 18},133Q${MID - 16},156 ${MID - 7},156H${MID + 7}Q${MID + 16},156 ${MID + 18},133" fill="#f1f5dc" stroke="${HUE.green}" stroke-width="1.8" stroke-linecap="round"/>` +
  `<circle cx="${MID - 6.5}" cy="148" r="5" fill="${HUE.green}"/><circle cx="${MID + 6.5}" cy="148" r="4.3" fill="#fff" stroke="${HUE.green}" stroke-width="1.5" stroke-dasharray="2 1.5"/>`,
  asks(27, '24 comparisons', 'Claude asks, Cecelia computes') +
  asks(ONE, 'Is it just one odd mouse?', '16 out: little left without that mouse') +
  asks(SAME, 'Do the mice agree?', '6 out: up in some mice, down in others') +
  asks(ELSE, 'Is it just bigger or deeper cells?', '0 out: holds at equal size and depth') +
  asks(150, '1 lead, 1 maybe', 'The maybe could be luck.', 'No lead is a normal answer.'))
