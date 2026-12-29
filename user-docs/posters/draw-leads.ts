// The drawing of the poster "Did I miss something?" (leads.ts): what every answer is checked for, in the words of someone with any
// images, each check beside a picture of what it stops. The checks are app/src/leads.jl's (`LeadCheckKind`); the last is its correction
// for the number of comparisons (`lead_verdicts`), which alone separates a lead from a maybe.

import { chart, HUE, line, ring, say, type Point } from './drawings.ts'

const LINE = 9, PIC = 30, WORDS = 76
const OFF = HUE.red, KEPT = HUE.green
const ROW = 27.5, row = (i: number) => 15 + i * ROW

const dot = ([x, y]: Point, r: number, c: string) => `<circle cx="${x}" cy="${y}" r="${r}" fill="${c}"/>`

/** Samples as lines from one group to the other, as in a lead's plot; `off` = what the check stops. Heights 0–1. */
const samples = (y: number, lines: { from: number; to: number; off?: boolean }[]) => lines.map(({ from, to, off }) => {
  const c = off ? OFF : HUE.grey, a: Point = [PIC + 5, y + 8 - from * 17], b: Point = [PIC + 31, y + 8 - to * 17]
  return line(a, b, c, 1.6) + dot(a, 2, c) + dot(b, 2, c)
}).join('')

/** Many questions, one of which stands out. */
const many = (y: number) => Array.from({ length: 24 }, (_, i) => dot([PIC + 2 + (i % 8) * 4.6, y - 5 + Math.floor(i / 8) * 5.2], i === 13 ? 2.6 : 1.5, i === 13 ? OFF : '#c9c4ba')).join('')

/** A check on the way down: a tick in the line. */
const gate = (y: number) => ring([LINE, y], 5.4, KEPT, 1.6, '', '#fff') + line([LINE - 2.4, y + 0.2], [LINE - 0.6, y + 2.2], KEPT, 1.6) + line([LINE - 0.6, y + 2.2], [LINE + 2.7, y - 2.2], KEPT, 1.6)

const words = (y: number, first: string, then: string) => say(WORDS, y - 1, first, HUE.ink, 'start', 750, 8.5) + say(WORDS, y + 8.5, then, HUE.dim, 'start', 400, 7.4)

const END = row(5)
export const checks = chart(270, 164,
  line([LINE, row(0)], [LINE, END - 9], KEPT, 1.8) + `<path d="M${LINE},${END - 5}l-4,-6.5h8Z" fill="${KEPT}"/>` + dot([LINE, row(0)], 3.4, HUE.ink) +
  [1, 2, 3, 4].map(i => gate(row(i))).join('') + dot([LINE, END + 1.5], 5.4, KEPT) +
  samples(row(1), [{ from: 0.05, to: 0.6 }, { from: 0.35, to: 0.95 }, { from: 0.95, to: 0.3, off: true }, { from: 0.6, to: 0, off: true }]) +
  samples(row(2), [{ from: 0, to: 0.03 }, { from: 0.16, to: 0.13 }, { from: 0.3, to: 0.32 }, { from: 0.2, to: 1, off: true }]) +
  dot([PIC + 7, row(3) + 1.5], 4, HUE.grey) + dot([PIC + 26, row(3)], 9, OFF) + many(row(4)),
  words(row(0), 'Claude asks many questions', 'Cecelia computes every answer') +
  words(row(1), 'Do your samples agree?', 'If not: up in some, down in others') +
  words(row(2), 'Does it hold without any one of them?', 'If not: one odd sample made it') +
  words(row(3), 'Does it hold at equal size and depth?', 'If not: it was just bigger or deeper cells') +
  words(row(4), 'Is it more than luck, after so many?', 'If not: at best a maybe') +
  words(END, 'Four times yes: a lead', 'None is a normal answer'))
