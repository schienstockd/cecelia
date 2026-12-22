// The drawings of poster 7 (paper.ts): the first lines of the two exported tables, how Claude's part is
// listed, and what is in the RO-Crate zip. The tables' words are the files' own.

import { chart, HUE, line, say } from './drawings.ts'

const RULE = '#d9d6cb', HEAD = '#eeebe3', CLAUDE = '#5a45b0'

/** A spreadsheet's first rows: `cols` = where each column starts, the first row is the header. */
function sheet(w: number, cols: number[], rows: string[][], size = 13): string[] {
  const h = 27, H = rows.length * h
  const grid = rows.map((_, i) => line([0, (i + 1) * h], [w, (i + 1) * h], RULE, 1)).join('') + cols.slice(1).map(x => line([x - 9, 0], [x - 9, H], RULE, 1)).join('')
  return [chart(w, H + 2, `<rect y="0" width="${w}" height="${h}" fill="${HEAD}"/>${grid}<rect x=".7" y=".7" width="${w - 1.4}" height="${H - 0.7}" fill="none" stroke="${HUE.line}" stroke-width="1.2"/>`,
    rows.map((r, i) => r.map((t, k) => say(cols[k], (i + 0.68) * h, t, HUE.ink, 'start', i ? 400 : 700, size)).join('')).join(''))]
}

export const numbers = sheet(520, [9, 88, 151, 332], [
  ['image', 'Mouse', 'pop', 'live.track.straightness'],
  ['M2 pos 1', '2', '/qc/OTI/_tracked', '0.5698'],
  ['M2 pos 1', '2', '/qc/non-OTI/gBT/_tracked', '0.5686'],
  ['M2 pos 1', '2', '/qc/non-OTI/P14/_tracked', '0.5755'],
])

export const settings = sheet(520, [9, 215], [
  ['step', 'changed_from_default'],
  ['Drift correction', 'driftChannel=gBT-uGFP'],
  ['Bayesian track + measures', 'maxLost=1; maxSearchRadius=10; …'],
  ['HMM (states + transitions)', 'colName=movement_3; numStates=3; …'],
])

/** The lines of the Methods' AI assistance section, as the app writes them. */
const ITEMS = [['Step ', 'Drift correction', ': started by', 'Claude (claude-opus-5-5).'], ['', 'OTI', ' — cell gate: gate drawn by', 'Claude (claude-opus-5-5), then edited by hand.']]
export const assistance = [chart(430, 142, `<rect x="1" y="1" width="428" height="140" rx="7" fill="#fbfaf7" stroke="${RULE}" stroke-width="1.4"/>`,
  say(16, 27, 'AI assistance', HUE.ink, 'start', 700, 18) + ITEMS.map(([pre, what, how, who], i) => {
    const y = 55 + i * 49
    return say(16, y, `•  ${pre}<tspan font-style="italic">${what}</tspan>${how}`, HUE.ink, 'start', 400, 17) + say(30, y + 21, who, CLAUDE, 'start', 700, 17)
  }).join(''))]

const FILES = [['methods.md', 'the methods text'], ['parameters.csv', 'the settings'], ['chain_template.json', 'the steps, to run again'], ['ro-crate-metadata.json', 'what is what, for the archive']]
export const crate = [chart(280, 206, FILES.map((_, i) => `<path d="M4,${6 + i * 51}h16l8,8v26h-24z" fill="#fbfaf7" stroke="${HUE.dim}" stroke-width="1.6"/>`).join(''),
  FILES.map(([n, what], i) => say(40, 19 + i * 51, n, HUE.ink, 'start', 700, 15) + say(40, 38 + i * 51, what, HUE.dim, 'start', 400, 14)).join(''))]
