// What every poster is made of: the page, its blocks and the arrows between them. A poster file
// (around.ts) holds words, shot ids and arrows, and no CSS; a poster that needs a new element adds it
// here, so all of them change together. The look: docs/todo/POSTERS_PLAN.md → The look.
//
// Built into a page by scripts/docshots/posters.mjs. Pure: no file access; of the app, only pure utils.

import { escapeHtml } from '../../frontend/src/utils/escapeHtml.ts'

/** An A1 landscape page in CSS px. Printed at 841 × 594 mm. */
export const PAGE = { width: 3200, height: 2263 }

/** The arrows' colours (Okabe-Ito, darkened where the plain one is too light for text on cream). */
export const INK = { step: '#5a45b0', good: '#00805d', wrong: '#D55E00', blue: '#0072B2', pink: '#b0578c', yellow: '#a87400', claude: '#b4532f', plain: '#2a2a2a' } as const

/** What compose recorded about a poster's image (user-docs/posters/img/captures.json): the version
 *  (`0.3.0+` = on main, after that release) and commit it was captured at, and where its marked controls sit (x, y, width, height as fractions). */
export interface Capture { version: string; commit: string; capturedAt: string; width: number; height: number; marks: Record<string, number[]> }

/** A numbered pin on a screen, against a marked control (`Shot.marks`): just outside its `side`, or on it (`c`);
 *  `shift` = how far along, 0–1. */
export interface Pin { n: number; mark: string; side: 'l' | 'r' | 't' | 'b' | 'c'; shift?: number }

export type Side = 'l' | 'r' | 't' | 'b'
/** An arrow from one block's side to another's, by `name` (`steps/3` = the third step of block `steps`).
 *  `at` = how far along the side, 0–1; `=` lands straight across from where it started. `|` breaks a label. */
export interface Arrow {
  from: string; side: Side; at?: number; to: string; toSide: Side; toAt?: number | '='
  label?: string; colour?: keyof typeof INK
  /** Dotted, no head: the two are alternatives. */
  or?: boolean
  /** Dashed and thicker: another kind of arrow, which `Poster.legend` names. */
  dash?: boolean
  /** Out to this x (page px) and back: a loop beside the blocks (`Poster.lanes` makes the room). From a top or
   *  bottom side it is a y: a loop above them (`Poster.top` makes the room) or below. */
  via?: number
  /** With `via`: the label lies along its last stretch, not beside the turn. */
  labelOn?: 'end'
  /** Blocks that join this arrow from the same side as `from`: several lead to one. */
  join?: string[]
}

/** Text takes `**bold**`; a new line is a new line. */
export type Block =
  | { kind: 'card'; name: string; title: string; text?: string; lines?: string[]; shot?: string
      /** Its number, before the title: the one a pin elsewhere on the poster carries, or its place in the order (`ordered`). */
      n?: number
      /** A second picture right of `shot`, in its own frame, at the same scale: two windows open together. */
      also?: string
      /** Numbers on the picture, as on a `screen` but smaller: they stand beside rows. */
      pins?: Pin[]
      /** The picture left of the words, at the card's full height. */
      beside?: boolean
      /** Schematics (drawings.ts), instead of a screen: one, or two with an arrow from the first to the second. */
      draw?: string[]
      /** Two drawings to compare, not a step from one to the other: no arrow. */
      apart?: boolean
      /** What the colours in the picture mean, under the words. */
      key?: { colour: string; label: string }[]
      /** A few words above the title: what kind of thing it is, or when it runs. With `colour`, for a poster whose cards are of several kinds. */
      kicker?: string
      /** A bar along its top edge, and its kicker. */
      colour?: keyof typeof INK
      /** A remark beside the story, not a step in it: a dashed edge. */
      aside?: boolean
      /** Rows of a name (or a date) and what belongs to it. */
      list?: [string, string][]
      /** What a terminal shows, as text (`terminal`). */
      term?: string
      /** Counts as bars, to one scale. */
      bars?: { label: string; n: number; colour: string }[]
      /** Numbers to read across a room, side by side. */
      numbers?: { label: string; value: string; of?: string; text: string }[] }
  /** Rows of blocks that belong together, under their own heading. An arrow to `name/title` ends on the heading. */
  | { kind: 'group'; name: string; title?: string; note?: string; colour?: keyof typeof INK; rows: Row[]; gap?: number
      /** On a white sheet with an outline: the one thing the rest of the poster is about. */
      frame?: boolean }
  /** Boxes inside each other, the first outermost: what holds what. One level is a strip. */
  | { kind: 'nest'; name: string; levels: { title: string; note?: string }[] }
  | { kind: 'screen'; name: string; shot: string; pins?: Pin[] }
  | { kind: 'steps'; name: string; steps: { title: string; text: string }[]; tip?: { name: string; text: string } }

/** Blocks side by side; `widths` are their shares. The first row that holds a `screen` is as high as it. */
export interface Row { widths: number[]; blocks: Block[]; gap?: number
  /** Its share of the height, against the other rows' (1). */
  share?: number
  /** As high as its words, not a share of the height: the rows of a group then stand apart evenly. */
  fit?: boolean }

/** One line of the arrow legend: an arrow drawn as `colour` and `dash` say, and what such an arrow means. */
export interface LegendItem { label: string; colour: keyof typeof INK; dash?: boolean }

/** The Posters page's groups, in its order. */
export const POSTER_GROUPS = { using: 'Using Cecelia', built: 'How it is built' } as const

export interface Poster {
  id: string
  /** Its group on the Posters page (`using`). */
  group?: keyof typeof POSTER_GROUPS
  area: string
  /** `*word*` is highlighted. */
  title: string
  sub: string
  /** What someone asks who needs this poster, in their words: its line on the Posters page. */
  question: string
  /** The first version that ships what it shows (`0.3.0`). Until then it is left out of the site and the release zip (release.ts). */
  from?: string
  rows: Row[]
  /** Room between the rows, page px (84). */
  gap?: number
  /** Room left and right of the blocks for arrows that go round them (`Arrow.via`), page px. */
  lanes?: number
  /** Where the blocks start, page px from the top (250): lower, to leave room for an arrow above them. */
  top?: number
  /** The same below them, page px from the bottom (78). */
  bottom?: number
  arrows: Arrow[]
  /** The cards' numbers are the order they are done in, not pins on a picture. */
  ordered?: boolean
  /** What the kinds of arrow mean, top right: for a poster that has more than one kind. Four lines fit. */
  legend?: LegendItem[]
  /** The strip a poster ends on: how to see on the image whether it is right. None on one that is not about using the app. */
  check?: string
  /** What to check on, in the strip's first words (`the image`). */
  checkOn?: 'the image' | 'the movie' | 'the figure' | 'new samples'
  /** For one with no screens to date it: the day its text was last checked (`23 Dec 2026`). `foot` dates its numbers. */
  asOf?: string
  /** Credits and what the screens show, before the version stamp. */
  foot?: string
}

export const rich = (s: string): string => escapeHtml(s).replace(/\*\*([^*]+)\*\*/g, '<b>$1</b>').replace(/\n/g, '<br>')

/** A terminal's colours, by what the consoles' swatches (share/console_palette.json) become on a light ground
 *  (frontend/src/style.css, the light theme). */
export const TERM: Record<string, string> = { red: '#941328', amber: '#935a0f', olive: '#5e5838', blue: '#0a44c7', cyan: '#06718d', green: '#17745d', purple: '#6a4bd0', dim: '#635d57' }

/** Terminal text: `{amber 12 open}` is coloured (`TERM`, or a `#hex` for a mark that is no word), `**bold**` bold. Any other brace is itself. */
export const terminal = (s: string): string => escapeHtml(s).replace(/\*\*([^*\n]+)\*\*/g, '<b>$1</b>')
  .replace(/\{(#[0-9a-fA-F]{6}|[a-z]+) ([^{}\n]*)\}/g, (all, c, t) => (c[0] === '#' || c in TERM ? `<span style="color:${TERM[c] ?? c}">${t}</span>` : all))

const CSS = `
@page{margin:0}
:root{--bg:#f7f6f0;--text:#2a2a2a;--dim:#5c5751;--border:#d9d6cb;--step:${INK.step}}
*{box-sizing:border-box}
html{background:var(--bg);-webkit-print-color-adjust:exact;print-color-adjust:exact}
body{margin:0;width:${PAGE.width}px;height:${PAGE.height}px;background:var(--bg);color:var(--text);font:30px/1.3 'Noto Sans',system-ui,'Segoe UI',Roboto,sans-serif;position:relative;overflow:hidden}
header{position:absolute;left:44px;top:28px}
.area{font-size:27px;font-weight:650;letter-spacing:.05em;color:var(--dim);text-transform:uppercase}
h1{margin:6px 0 0;font-size:88px;line-height:1.05;letter-spacing:-.03em;font-weight:800}
h1 em{font-style:normal;background:linear-gradient(transparent 62%,rgba(197,222,102,.8) 62%)}
.sub{font-size:34px;color:var(--dim);margin-top:10px}
main{position:absolute;left:44px;right:44px;top:250px;bottom:78px;display:flex;flex-direction:column;gap:84px}
.row{display:grid;min-height:0;flex:1}.row.tall{flex:none}
.card{background:#fff;border:1.5px solid var(--border);border-radius:14px;padding:18px 22px;display:flex;flex-direction:column;min-width:0;min-height:0;box-shadow:0 8px 28px -16px rgba(40,30,10,.25)}
.card h2{margin:0;font-size:38px;letter-spacing:-.01em;line-height:1.15}
.card p{margin:6px 0 0;font-size:30px;line-height:1.3;color:var(--dim)}.card p.line{margin-top:12px}
p b,.steps b{color:var(--text)}
.card.beside{flex-direction:row;gap:26px}.card.beside>div{flex:1;min-width:0}.card.beside img{height:100%;width:auto}
main.lanes{left:calc(44px + var(--lane));right:calc(44px + var(--lane))}
.group{display:flex;flex-direction:column;min-width:0;min-height:0}
.group>h2{margin:0 0 14px;font-size:50px;letter-spacing:-.02em;line-height:1.1;display:flex;align-items:baseline;gap:20px;border-bottom:5px solid var(--c);padding-bottom:10px}
.group>h2 span{font-size:30px;font-weight:400;color:var(--dim);letter-spacing:0}
.group>.rows{flex:1;min-height:0;display:flex;flex-direction:column}
.group.frame{background:#fff;border:4px solid var(--text);border-radius:18px;padding:22px 26px 26px}
.nest{display:flex;flex-direction:column;min-width:0;min-height:0}
.nest .lv{flex:1;min-height:0;display:flex;flex-direction:column;gap:12px;background:#fff;border:2px solid var(--border);border-radius:14px;padding:12px 18px 14px;font-size:30px;line-height:1.25;color:var(--dim)}
.nest .lv.even{background:#f1f5dc;border-color:#d6e0a0}.nest .lv b{color:var(--text);font-size:34px}
.key{display:flex;flex-wrap:wrap;gap:4px 24px;margin-top:8px;font-size:30px;color:var(--dim)}.key>span{display:flex;align-items:center;gap:10px}.key i{width:26px;height:26px;border-radius:6px}
.draw{flex:1;min-height:0;margin-top:14px;display:grid;grid-auto-flow:column;grid-auto-columns:minmax(0,1fr);gap:56px;position:relative}
.draw svg{width:100%;height:100%;min-height:0;display:block;border-radius:8px}
.draw.two:after{content:'';position:absolute;left:50%;top:50%;width:40px;height:32px;transform:translate(-50%,-50%);background:var(--text);clip-path:polygon(0 36%,52% 36%,52% 0,100% 50%,52% 100%,52% 64%,0 64%)}
.card img{border:1px solid var(--border);border-radius:8px;display:block}
.pic{flex:1;min-height:0;margin-top:14px;display:flex;align-items:center;justify-content:center}
.pic img{max-width:100%;max-height:100%;object-fit:contain}
.pic.pair{gap:26px}.pic.pair img{min-width:0;height:auto}
.pic.pins>div{position:relative;height:100%;max-width:100%}.pic.pins img{width:100%;height:100%;max-height:none;object-fit:fill}
h2 .n{width:42px;height:42px;font-size:28px;margin-right:12px;vertical-align:3px}
.pic.pins .pin{width:38px;height:38px;font-size:27px;box-shadow:0 0 0 3px #fff}
.row.fit{flex:none}.group>.rows.fit{justify-content:space-between}
.card.bar{border-top:9px solid var(--c)}.kicker{font-size:27px;font-weight:650;letter-spacing:.04em;line-height:1.2;text-transform:uppercase;color:var(--c,var(--dim))}
.card.aside{border:3px dashed #8a847c;box-shadow:none}
.list{display:grid;grid-template-columns:max-content 1fr;gap:9px 22px;margin-top:12px;font-size:28px;line-height:1.24;color:var(--dim)}.list b{color:var(--text)}
.term{margin:12px 0 0;background:#f7f6f4;color:#1d1b19;border:1.5px solid #d6d0c9;border-radius:10px;padding:12px 15px;font:27px/1.27 'DejaVu Sans Mono',ui-monospace,monospace;white-space:pre;overflow:hidden}
.bars{display:grid;grid-template-columns:max-content 1fr max-content;gap:8px 14px;align-items:center;margin-top:12px;font-size:28px;line-height:1.2;color:var(--dim)}.bars i{height:22px;border-radius:4px;min-width:4px}.bars b{color:var(--text);text-align:right}
.numbers{display:flex;justify-content:space-between;gap:34px;margin-top:16px;font-size:28px;line-height:1.24;color:var(--dim)}.numbers h3{margin:0;font-size:28px;color:var(--text)}.numbers strong{display:block;font-size:56px;line-height:1.1;letter-spacing:-.02em;color:var(--text)}.numbers small{font-size:32px;letter-spacing:0;color:var(--dim)}
.screen{position:relative;align-self:start}.screen img{width:100%;display:block;border:2px solid var(--text);border-radius:14px}
.n{display:inline-flex;width:58px;height:58px;border-radius:50%;background:var(--step);color:#fff;font-weight:800;font-size:34px;align-items:center;justify-content:center;flex:none}
.pin{position:absolute;transform:translate(-50%,-50%);box-shadow:0 0 0 6px #fff,0 6px 16px rgba(0,0,0,.35)}
.steps{display:flex;flex-direction:column;justify-content:space-between;min-width:0;padding-right:60px}
.st{display:flex;gap:20px;align-items:flex-start}.st h2{margin:0;font-size:40px;line-height:1.15}.st p{margin:4px 0 0;line-height:1.28;color:var(--dim)}
.tip{background:#f1f5dc;border:1.5px solid #d6e0a0;border-radius:14px;padding:14px 24px;line-height:1.35}
main>.tip{margin-top:min(0px,30px - var(--gap,84px))}
footer{position:absolute;left:44px;right:44px;bottom:18px;font-size:27px;line-height:1.2;color:var(--dim);display:flex;justify-content:space-between;gap:40px}footer span:last-child{white-space:nowrap}
.legend{position:absolute;right:44px;top:34px;display:grid;gap:6px;font-size:29px;line-height:1.3;color:var(--dim)}.legend>span{display:flex;align-items:center;gap:18px}.legend svg{width:104px;height:26px;flex:none}
#arrows{position:absolute;inset:0;width:${PAGE.width}px;height:${PAGE.height}px;pointer-events:none;overflow:visible}
#arrows text{font-size:28px;font-style:italic;font-weight:600;paint-order:stroke;stroke:var(--bg);stroke-width:9px;stroke-linejoin:round}
`

/** A pin's reach from its centre, page px: half its size, its white ring and a gap. */
const PIN = 40

/** A pin's centre: where on the image (fractions), and how far out from there (page px). */
export function pinAt(p: Pin, box: number[]): { x: number; y: number; dx: number; dy: number } {
  const [x, y, w, h] = box, along = p.shift ?? 0.5
  if (p.side === 'l') return { x, y: y + along * h, dx: -PIN, dy: 0 }
  if (p.side === 'r') return { x: x + w, y: y + along * h, dx: PIN, dy: 0 }
  if (p.side === 'c') return { x: x + along * w, y: y + h / 2, dx: 0, dy: 0 }
  return { x: x + along * w, y: p.side === 't' ? y : y + h, dx: 0, dy: p.side === 't' ? -PIN : PIN }
}

const rowHtml = (r: Row, img: (shot: string) => { src: string; cap: Capture }, gap: number): string =>
  `<div class="row${r.blocks.some(b => b.kind === 'screen') ? ' tall' : ''}${r.fit ? ' fit' : ''}" style="grid-template-columns:${
    r.widths.map(w => `minmax(0,${w}fr)`).join(' ')};gap:${r.gap ?? gap}px${r.share ? `;flex-grow:${r.share}` : ''}">${r.blocks.map(b => blockHtml(b, img)).join('')}</div>`

const pinsHtml = (shot: string, cap: Capture, pins: Pin[] = []): string => pins.map(p => {
  const box = cap.marks[p.mark]
  if (!box) throw new Error(`${shot} marks no "${p.mark}" (Shot.marks), so pin ${p.n} has no place`)
  const { x, y, dx, dy } = pinAt(p, box)
  return `<span class="n pin" style="left:calc(${(x * 100).toFixed(2)}% + ${dx}px);top:calc(${(y * 100).toFixed(2)}% + ${dy}px)">${p.n}</span>`
}).join('')

/** What a card says in rows, terminal text, bars and numbers, in that order. */
function dataHtml(b: Extract<Block, { kind: 'card' }>): string {
  const most = Math.max(...(b.bars ?? []).map(x => x.n), 1)
  return (b.list ? `<div class="list">${b.list.map(([k, v]) => `<b>${rich(k)}</b><span>${rich(v)}</span>`).join('')}</div>` : '') +
    (b.term !== undefined ? `<pre class="term">${terminal(b.term)}</pre>` : '') +
    (b.bars ? `<div class="bars">${b.bars.map(x => `<span>${rich(x.label)}</span><i style="width:${(x.n / most * 100).toFixed(1)}%;background:${escapeHtml(x.colour)}"></i><b>${x.n}</b>`).join('')}</div>` : '') +
    (b.numbers ? `<div class="numbers">${b.numbers.map(x => `<div><h3>${rich(x.label)}</h3><strong>${rich(x.value)}${x.of ? ` <small>${rich(x.of)}</small>` : ''}</strong>${rich(x.text)}</div>`).join('')}</div>` : '')
}

function blockHtml(b: Block, img: (shot: string) => { src: string; cap: Capture }): string {
  const attr = `data-name="${escapeHtml(b.name)}"`
  if (b.kind === 'screen') {
    const { src, cap } = img(b.shot)
    return `<div class="screen" ${attr}><img src="${src}">${pinsHtml(b.shot, cap, b.pins)}</div>`
  }
  if (b.kind === 'group') {
    const head = b.title ? `<h2 data-name="${escapeHtml(b.name)}/title">${rich(b.title)}${b.note ? `<span>${rich(b.note)}</span>` : ''}</h2>` : ''
    return `<div class="group${b.frame ? ' frame' : ''}" ${attr} style="--c:${INK[b.colour ?? 'plain']}">${head}<div class="rows${b.rows.every(r => r.fit) ? ' fit' : ''}" style="gap:${b.gap ?? 22}px">${b.rows.map(r => rowHtml(r, img, 22)).join('')}</div></div>`
  }
  if (b.kind === 'nest') {
    const box = (i: number): string => b.levels[i] ? `<div class="lv${i % 2 ? ' even' : ''}"><div><b>${rich(b.levels[i].title)}</b>${b.levels[i].note ? ` ${rich(b.levels[i].note)}` : ''}</div>${box(i + 1)}</div>` : ''
    return `<div class="nest" ${attr}>${box(0)}</div>`
  }
  if (b.kind === 'steps') {
    const tip = b.tip ? `<div class="tip" data-name="${escapeHtml(b.tip.name)}">${rich(b.tip.text)}</div>` : ''
    return `<div class="steps" ${attr}>${b.steps.map((s, i) =>
      `<div class="st" data-name="${escapeHtml(b.name)}/${i + 1}"><span class="n">${i + 1}</span><div><h2>${rich(s.title)}</h2><p>${rich(s.text)}</p></div></div>`).join('')}${tip}</div>`
  }
  const kind = `${b.colour ? ' bar' : ''}${b.aside ? ' aside' : ''}`, card = `${attr}${b.colour ? ` style="--c:${INK[b.colour]}"` : ''}`
  const words = `${b.kicker ? `<div class="kicker">${rich(b.kicker)}</div>` : ''}<h2>${b.n ? `<span class="n">${b.n}</span>` : ''}${rich(b.title)}</h2>${b.text ? `<p>${rich(b.text)}</p>` : ''}${dataHtml(b)}${(b.lines ?? []).map(l => `<p class="line">${rich(l)}</p>`).join('')}${
    b.key ? `<div class="key">${b.key.map(k => `<span><i style="background:${escapeHtml(k.colour)}"></i><span>${rich(k.label)}</span></span>`).join('')}</div>` : ''}`
  if (b.draw) return `<div class="card${kind}" ${card}>${words}<div class="draw${b.draw.length === 2 && !b.apart ? ' two' : ''}">${b.draw.join('')}</div></div>`
  if (!b.shot) return `<div class="card${kind}" ${card}>${words}</div>`
  const { src, cap } = img(b.shot), pic = `<img src="${src}">`
  if (b.also) {
    const two = [img(b.shot), img(b.also)].map(i => `<img src="${i.src}" style="flex:${i.cap.width} 1 0">`).join('')
    return `<div class="card${kind}" ${card}>${words}<div class="pic pair">${two}</div></div>`
  }
  if (b.pins) return `<div class="card${kind}" ${card}>${words}<div class="pic pins"><div style="aspect-ratio:${cap.width}/${cap.height}">${pic}${pinsHtml(b.shot, cap, b.pins)}</div></div></div>`
  return b.beside ? `<div class="card beside${kind}" ${card}>${pic}<div>${words}</div></div>` : `<div class="card${kind}" ${card}>${words}<div class="pic">${pic}</div></div>`
}

/** An arrow's line: dashed, dotted (`or`) or plain. Sent into the page with drawArrows. */
const LINE = { width: 6, dash: { 'stroke-width': 9, 'stroke-dasharray': '22 10' }, or: { 'stroke-dasharray': '2 12', 'stroke-linecap': 'round' } }

const legendHtml = (items: LegendItem[]): string => `<div class="legend">${items.map(l => {
  const c = INK[l.colour], dash = l.dash ? LINE.dash : {}
  const line = Object.entries({ 'stroke-width': LINE.width, ...dash }).map(([k, v]) => `${k}="${v}"`).join(' ')
  return `<span><svg viewBox="0 0 104 26"><path d="M0,13H86" fill="none" stroke="${c}" ${line}/><path d="M104,13L84,1V25Z" fill="${c}"/></svg><span>${rich(l.label)}</span></span>`
}).join('')}</div>`

/** Every block, those inside groups too. */
export const posterBlocks = (rows: Row[]): Block[] => rows.flatMap(r => r.blocks).flatMap(b => (b.kind === 'group' ? [b, ...posterBlocks(b.rows)] : [b]))

/** The names an arrow can join. */
export const blockNames = (p: Poster): string[] => [...posterBlocks(p.rows).flatMap(b => b.kind === 'steps'
  ? [b.name, ...b.steps.map((_, i) => `${b.name}/${i + 1}`), ...(b.tip ? [b.tip.name] : [])] : b.kind === 'group' && b.title ? [b.name, `${b.name}/title`] : [b.name]), ...(p.check ? ['check'] : [])]

/** The shots a poster shows. */
export const posterShots = (p: Poster): string[] => [...new Set(posterBlocks(p.rows).flatMap(b => ('shot' in b && b.shot ? [b.shot, ...('also' in b && b.also ? [b.also] : [])] : [])))]

/** "Cecelia 0.3.0 · screens from 22 Dec 2026 (abc123)": the oldest capture, never the build's own version.
 *  A poster with no screens has its `Poster.asOf` day instead. */
export function captureStamp(caps: Capture[], asOf?: string): string {
  if (!caps.length) return asOf ? `Cecelia · text checked ${asOf}` : 'Cecelia'
  const c = [...caps].sort((a, b) => a.capturedAt.localeCompare(b.capturedAt))[0]
  return `Cecelia ${c.version.replace(/^(.*)\+$/, 'after $1')} · screens from ${c.capturedAt} (${c.commit})`
}

/** The title's `*word*`: as `<em>`, or without its stars. */
export const markedTitle = (s: string): string => escapeHtml(s).replace(/\*([^*]+)\*/g, '<em>$1</em>')
export const plainTitle = (s: string): string => s.replace(/\*/g, '')

/** The poster as one HTML page. `images` maps a shot id to its file's address and capture record. */
export function posterHtml(p: Poster, images: Record<string, { src: string; cap: Capture }>): string {
  const img = (shot: string) => {
    if (!images[shot]) throw new Error(`poster ${p.id} shows "${shot}", which has no image: pixi run doc-shots, then doc-images`)
    return images[shot]
  }
  const rows = p.rows.map(r => rowHtml(r, img, 44)).join('')
  return `<!DOCTYPE html><html lang="en"><head><meta charset="utf-8"><title>${escapeHtml(plainTitle(p.title))}</title><style>${CSS}</style></head><body>
<header><div class="area">Cecelia · ${escapeHtml(p.area)}</div><h1>${markedTitle(p.title)}</h1><div class="sub">${rich(p.sub)}</div></header>${p.legend ? legendHtml(p.legend) : ''}
<main${p.lanes ? ` class="lanes"` : ''} style="--lane:${p.lanes ?? 0}px${p.top ? `;top:${p.top}px` : ''}${p.bottom ? `;bottom:${p.bottom}px` : ''}${p.gap ? `;gap:${p.gap}px;--gap:${p.gap}px` : ''}">${rows}${p.check ? `<div class="tip" data-name="check"><b>Check it on ${p.checkOn ?? 'the image'}.</b> ${rich(p.check)}</div>` : ''}</main>
<footer><span>${rich(p.foot ?? '')}</span><span>${escapeHtml(captureStamp(posterShots(p).map(s => img(s).cap), p.asOf))}</span></footer>
<script>window.drawPoster=()=>{document.getElementById('arrows')?.remove();return (${drawArrows.toString()})(${JSON.stringify(p.arrows)},${JSON.stringify(INK)},${JSON.stringify(LINE)}).concat((${layoutProblems.toString()})())};addEventListener('load',window.drawPoster)</script></body></html>`
}

/** Runs in the page, once it is laid out: draws the arrows and returns the labels that sit on a block
 *  or run off the page. Self-contained: its source is sent into the page. */
export function drawArrows(arrows: Arrow[], ink: Record<string, string>, look: typeof LINE): string[] {
  const NS = 'http://www.w3.org/2000/svg', problems: string[] = []
  const svg = document.createElementNS(NS, 'svg')
  svg.id = 'arrows'
  document.body.append(svg)
  const add = (n: string, a: Record<string, string | number>, text?: string) => {
    const e = document.createElementNS(NS, n)
    for (const k in a) e.setAttribute(k, String(a[k]))
    if (text) e.textContent = text
    svg.append(e)
    return e
  }
  const out: Record<string, number[]> = { l: [-1, 0], r: [1, 0], t: [0, -1], b: [0, 1] }
  const at = (b: DOMRect, s: string, f: number) => s === 'l' ? [b.left, b.top + f * b.height] : s === 'r' ? [b.right, b.top + f * b.height]
    : s === 't' ? [b.left + f * b.width, b.top] : [b.left + f * b.width, b.bottom]
  const box = (name: string, side: string) => {
    const e = document.querySelector(`[data-name="${name}"]`)
    // from step to step an arrow runs between the numbers, not the words beside them
    return e ? (e.classList.contains('st') && (side === 't' || side === 'b') ? e.querySelector('.n')! : e).getBoundingClientRect() : null
  }
  for (const r of arrows) {
    const from = box(r.from, r.side), to = box(r.to, r.toSide)
    if (!from || !to) { problems.push(`arrow ${r.from} → ${r.to}: no such block`); continue }
    const upright = r.side === 't' || r.side === 'b', gap = 4, head = 20, colour = ink[r.colour ?? 'step']
    const a = at(from, r.side, r.at ?? 0.5), z = at(to, r.toSide, r.toAt === '=' ? 0 : r.toAt ?? 0.5)
    if (r.toAt === '=') z[upright ? 0 : 1] = a[upright ? 0 : 1]
    // `=` runs straight on, whether or not the block is still there
    const [lo, hi] = upright ? [to.left, to.right] : [to.top, to.bottom], end = z[upright ? 0 : 1]
    if (end < lo + 8 || end > hi - 8) problems.push(`arrow ${r.from} → ${r.to} misses ${r.to} by its ${upright ? 'left or right' : 'top or bottom'} edge`)
    const n = out[r.toSide]
    const [ax, ay] = [a[0] + out[r.side][0] * gap, a[1] + out[r.side][1] * gap], [zx, zy] = [z[0] + n[0] * gap, z[1] + n[1] * gap]
    const pts = [[ax, ay]]
    if (r.via) pts.push(...(upright ? [[ax, r.via], [zx, r.via]] : [[r.via, ay], [r.via, zy]]))
    else if (upright && Math.abs(ax - zx) > 2) pts.push([ax, (ay + zy) / 2], [zx, (ay + zy) / 2])
    else if (!upright && Math.abs(ay - zy) > 2) pts.push([(ax + zx) / 2, ay], [(ax + zx) / 2, zy])
    pts.push(r.or ? [zx, zy] : [zx + n[0] * head * 0.8, zy + n[1] * head * 0.8])
    const bend = r.via && upright ? r.via : (ay + zy) / 2, joins = (r.join ?? []).map(name => {
      const b = box(name, r.side)
      if (!b) { problems.push(`arrow ${name} → ${r.to}: no such block`); return [] }
      const q = at(b, r.side, 0.5)
      return [[q[0] + out[r.side][0] * gap, q[1] + out[r.side][1] * gap], [q[0], bend], [ax, bend]]
    }).filter(j => j.length)
    // an arrow goes round the blocks, never over one
    for (const c of document.querySelectorAll('.card,.tip,.screen,.st,.nest')) {
      const name = c.getAttribute('data-name')!, b = c.getBoundingClientRect()
      if ((name === r.from || name === r.to) && c.classList.contains('st')) continue
      const hit = pts.slice(1).some((q, i) => {
        const p = pts[i]
        return Math.min(p[0], q[0]) < b.right - 2 && Math.max(p[0], q[0]) > b.left + 2 && Math.min(p[1], q[1]) < b.bottom - 2 && Math.max(p[1], q[1]) > b.top + 2
      })
      if (hit) problems.push(`arrow ${r.from} → ${r.to} crosses ${name}`)
    }
    add('path', { d: 'M' + pts.map(p => p.join()).join('L'), fill: 'none', stroke: colour, 'stroke-width': look.width, 'stroke-linejoin': 'round',
      ...(r.or ? look.or : r.dash ? look.dash : {}) })
    for (const j of joins) add('path', { d: 'M' + j.map(p => p.join()).join('L'), fill: 'none', stroke: colour, 'stroke-width': look.width, 'stroke-linejoin': 'round', ...(r.dash ? look.dash : {}) })
    if (!r.or) {
      const s = head * 0.62, p = [-n[1], n[0]]
      add('path', { d: `M${zx},${zy}L${zx + n[0] * head + p[0] * s},${zy + n[1] * head + p[1] * s}L${zx + n[0] * head - p[0] * s},${zy + n[1] * head - p[1] * s}Z`, fill: colour })
    }
    if (!r.label) continue
    const texts: Element[] = [], lines = r.label.split('|')
    if (r.via && upright) texts.push(add('text', { x: (ax + zx) / 2, y: r.via - 14, 'text-anchor': 'middle', fill: colour }, lines.join(' ')))
    else if (r.via && r.labelOn !== 'end') {
      const x = r.via < document.body.clientWidth / 2 ? r.via - 14 : r.via + 32   // on the page's side of its line
      texts.push(add('text', { x, y: (ay + zy) / 2, 'text-anchor': 'middle', fill: colour, transform: `rotate(-90 ${x} ${(ay + zy) / 2})` }, lines.join(' ')))
    }
    else if (upright) texts.push(add('text', { x: Math.max(ax, zx) + 18, y: (joins.length ? (bend + zy) / 2 : bend) + 9, fill: colour }, lines.join(' ')))
    else lines.forEach((l, i) => texts.push(add('text', { x: ((r.via ?? ax) + zx) / 2, y: (r.via ? zy : (ay + zy) / 2) - 20 - (lines.length - 1 - i) * 31, 'text-anchor': 'middle', fill: colour }, l)))
    for (const t of texts) {
      const q = t.getBoundingClientRect()
      if (q.right > document.body.clientWidth - 4 || q.left < 4 || q.top < 4 || q.bottom > document.body.clientHeight - 4) problems.push(`label "${r.label}" runs off the page`)
      for (const c of document.querySelectorAll('.card,.tip,.screen,.st,.nest,header>*,.legend,footer')) {
        const words = document.createRange()   // the header's own boxes are as wide as its widest line
        words.selectNodeContents(c)
        const b = (c.parentElement!.tagName === 'HEADER' ? words : c).getBoundingClientRect()
        if (q.left < b.right - 2 && q.right > b.left + 2 && q.top + 5 < b.bottom && q.bottom - 7 > b.top) problems.push(`label "${r.label}" sits on ${c.getAttribute('data-name') ?? 'the header, legend or footer'}`)
      }
    }
  }
  return problems
}

/** Runs in the page: text too small to read, words or pictures that do not fit their block. */
export function layoutProblems(): string[] {
  const out: string[] = [], main = document.querySelector('main')!.getBoundingClientRect()
  for (const e of document.querySelectorAll('.card,.tip,.steps,.screen,.nest,.nest .lv')) {
    const r = e.getBoundingClientRect(), name = e.getAttribute('data-name') ?? `the box "${e.querySelector('b')?.textContent}"`
    if (e.scrollHeight > e.clientHeight + 3 || e.scrollWidth > e.clientWidth + 3) {
      if (!e.classList.contains('screen')) out.push(`${name} does not fit its box`)   // a pin may stand over a screen's edge
    }
    if (r.bottom > main.bottom + 2 || r.right > main.right + 2) out.push(`${name} runs off the page`)
  }
  for (const e of document.querySelectorAll('.term')) if (e.scrollWidth > e.clientWidth + 1) out.push(`${e.closest('.card')!.getAttribute('data-name')}: a line of its terminal text is cut`)
  for (const e of document.querySelectorAll('header *,.legend *,main *,footer *'))
    if (!e.closest('.draw') && [...e.childNodes].some(n => n.nodeType === 3 && n.textContent!.trim()) && parseFloat(getComputedStyle(e).fontSize) < 27)
      out.push(`text under 27 px: "${e.textContent!.trim().slice(0, 40)}"`)
  // a drawing's words are set in its own units: what counts is their size on the page
  for (const t of document.querySelectorAll<SVGTextElement>('.draw text')) {
    const px = parseFloat(getComputedStyle(t).fontSize) * Math.hypot(t.getScreenCTM()?.a ?? 1, t.getScreenCTM()?.b ?? 0)   // turned words too
    if (px < 24) out.push(`text in a drawing under 24 px: "${t.textContent}" (${Math.round(px)})`)
  }
  const legend = document.querySelector('.legend')?.getBoundingClientRect()
  if (legend && (legend.bottom > main.top || [...document.querySelectorAll('header>*')].some(e => {
    const r = document.createRange(); r.selectNodeContents(e)   // its words: the title's own box is as wide as the widest line
    const t = r.getBoundingClientRect()
    return t.right > legend.left - 20 && t.bottom > legend.top
  }))) out.push('the legend runs into the title or the blocks')
  for (const e of document.querySelectorAll('footer span')) if (e.getBoundingClientRect().height > 40) out.push(`the footer takes more than one line: "${e.textContent!.slice(0, 40)}"`)
  for (const i of document.querySelectorAll<HTMLImageElement>('.pic.pins img')) if (Math.abs(i.clientWidth / i.clientHeight / (i.naturalWidth / i.naturalHeight) - 1) > 0.02) out.push(`${i.closest('.card')!.getAttribute('data-name')}: its card is too narrow for its picture`)
  for (const i of document.querySelectorAll('img')) if (!i.naturalWidth) out.push(`image did not load: ${i.getAttribute('src')!.slice(0, 60)}`)
  return [...new Set(out)]
}
