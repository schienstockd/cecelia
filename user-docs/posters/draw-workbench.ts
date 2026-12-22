// The drawings of poster 6 (workbench.ts): the talk that made the rounds, as in a
// terminal, and made-up values, the same two groups drawn twice.

import { chart, HUE, line, say, seeded } from './drawings.ts'

const r = seeded(14), g = () => r() + r() + r() - 1.5
const MICE = [[96, 80, 88], [70, 92, 78]], X = [62, 142], INK = [HUE.blue, HUE.orange]
const axes = (y: number, body: string) => `<g transform="translate(0,${y})"><path d="M24,8V122H190" fill="none" stroke="${HUE.line}" stroke-width="1.4"/>${body}</g>`
const name = (y: number, t: string) => say(107, y, t, HUE.ink, 'middle', 600, 20)
const cells = MICE.map((mice, k) => mice.flatMap(m => Array.from({ length: 34 }, () =>
  `<circle cx="${(X[k] + g() * 17).toFixed(1)}" cy="${(m + g() * 24).toFixed(1)}" r="2.6" fill="${INK[k]}" opacity=".75"/>`)).join('')).join('')
const mice = MICE.map((m, k) => m.map((y, i) => `<circle cx="${X[k] - 12 + i * 12}" cy="${y}" r="7" fill="${INK[k]}"/>`).join('') +
  line([X[k] - 24, m.reduce((a, b) => a + b) / 3], [X[k] + 24, m.reduce((a, b) => a + b) / 3], HUE.ink, 3)).join('')
/** One above the other: a dot a cell, 102 in each group; a dot a mouse, three. */
export const dots = [chart(200, 340, axes(0, cells) + axes(184, mice), name(146, '102 cells each') + name(330, '3 mice each'))]

/** The talk behind the rounds: what you typed (the round's own title), and what Claude answered and drew. */
const TALK: [string, string[]][] = [
  ['Do they all move at the same speed?', ['About the same: 18, 17 and 16 µm/min.']],
  ['Is it the same in all four movies?', ['Yes. The movies differ more than the', 'cell types do.']],
  ['Could the label hide a difference?', ['A brighter cell is no slower. But each type has', 'its own label, so these movies cannot rule it out.']]]
const YOU = '#5a45b0', at = [38, 118, 222]
export const talk = [chart(560, 322,
  `<rect x="1" y="1" width="558" height="320" rx="7" fill="#fbfaf7" stroke="#d9d6cb" stroke-width="1.4"/>`,
  TALK.map(([ask, answer], i) => say(20, at[i], `› ${ask}`, YOU, 'start', 700, 22) + answer.map((l, k) => say(20, at[i] + 28 + k * 25, (k ? '   ' : '● ') + l, HUE.ink, 'start', 400, 19)).join('') +
    say(542, at[i] + 28, i < 2 ? '+ 1 plot' : '', '#00805d', 'end', 700, 18)).join('') + say(542, at[2], '+ 1 plot', '#00805d', 'end', 700, 18))]

/** The three answers, each with what you do next; the app's own words. */
const VERDICTS: [string, string, string, string][] = [
  ['Good', '#00694c', '#d9ede5', 'It holds. Go on.'], ['Bad', '#a63a00', '#f6dfd3', 'Say why.'], ['Unsure', '#7d5200', '#f5e6c8', 'Ask the next question.']]
export const verdicts = [chart(330, 150, VERDICTS.map(([, ink, fill], i) =>
  `<rect x="4" y="${8 + i * 48}" width="82" height="32" rx="6" fill="${fill}" stroke="${ink}" stroke-width="1.2"/>`).join(''),
  VERDICTS.map(([word, ink, , next], i) => say(45, 30 + i * 48, word, ink, 'middle', 700, 18) + say(102, 30 + i * 48, next, HUE.ink, 'start', 400, 19)).join(''))]
