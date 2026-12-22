// What every poster is made of: the page, its blocks and the arrows between them. A poster file
// (around.ts) holds words, shot ids and arrows, and no CSS; a poster that needs a new element adds it
// here, so all of them change together. The look: docs/todo/POSTERS_PLAN.md → The look.
//
// Built into a page by scripts/docshots/posters.mjs. Pure: no file access; of the app, only pure utils.

import { escapeHtml } from '../../frontend/src/utils/escapeHtml.ts'

/** An A1 landscape page in CSS px. Printed at 841 × 594 mm. */
export const PAGE = { width: 3200, height: 2263 }

/** The arrows' colours (Okabe-Ito, darkened where the plain one is too light for text on cream). */
export const INK = { step: '#5a45b0', good: '#00805d', wrong: '#D55E00', blue: '#0072B2', pink: '#b0578c', yellow: '#a87400', plain: '#2a2a2a' } as const

/** What compose recorded about a poster's image (user-docs/posters/img/captures.json): the version and
 *  commit it was captured at, and where its marked controls sit (x, y, width, height as fractions). */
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
  /** Out to this x (page px) and back: a loop beside the blocks. */
  via?: number
}

/** Text takes `**bold**`; a new line is a new line. */
export type Block =
  | { kind: 'card'; name: string; title: string; text?: string; lines?: string[]; shot?: string
      /** The picture left of the words, at the card's full height. */
      beside?: boolean }
  | { kind: 'screen'; name: string; shot: string; pins?: Pin[] }
  | { kind: 'steps'; name: string; steps: { title: string; text: string }[]; tip?: { name: string; text: string } }

/** Blocks side by side; `widths` are their shares. The first row that holds a `screen` is as high as it. */
export interface Row { widths: number[]; blocks: Block[]; gap?: number }

export interface Poster {
  id: string
  area: string
  /** `*word*` is highlighted. */
  title: string
  sub: string
  rows: Row[]
  arrows: Arrow[]
  /** The strip every poster ends on: how to see on the image whether it is right. */
  check: string
  /** Credits and what the screens show, before the version stamp. */
  foot?: string
}

export const rich = (s: string): string => escapeHtml(s).replace(/\*\*([^*]+)\*\*/g, '<b>$1</b>').replace(/\n/g, '<br>')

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
.card img{border:1px solid var(--border);border-radius:8px;display:block}
.pic{flex:1;min-height:0;margin-top:14px;display:flex;align-items:center;justify-content:center}
.pic img{max-width:100%;max-height:100%;object-fit:contain}
.screen{position:relative;align-self:start}.screen img{width:100%;display:block;border:2px solid var(--text);border-radius:14px}
.n{display:inline-flex;width:58px;height:58px;border-radius:50%;background:var(--step);color:#fff;font-weight:800;font-size:34px;align-items:center;justify-content:center;flex:none}
.pin{position:absolute;transform:translate(-50%,-50%);box-shadow:0 0 0 6px #fff,0 6px 16px rgba(0,0,0,.35)}
.steps{display:flex;flex-direction:column;justify-content:space-between;min-width:0;padding-right:60px}
.st{display:flex;gap:20px;align-items:flex-start}.st h2{margin:0;font-size:40px;line-height:1.15}.st p{margin:4px 0 0;line-height:1.28;color:var(--dim)}
.tip{background:#f1f5dc;border:1.5px solid #d6e0a0;border-radius:14px;padding:14px 24px;line-height:1.35}
main>.tip{margin-top:-54px}
footer{position:absolute;left:44px;right:44px;bottom:18px;font-size:27px;line-height:1.2;color:var(--dim);display:flex;justify-content:space-between}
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

function blockHtml(b: Block, img: (shot: string) => { src: string; cap: Capture }): string {
  const attr = `data-name="${escapeHtml(b.name)}"`
  if (b.kind === 'screen') {
    const { src, cap } = img(b.shot)
    const pins = (b.pins ?? []).map(p => {
      const box = cap.marks[p.mark]
      if (!box) throw new Error(`${b.shot} marks no "${p.mark}" (Shot.marks), so pin ${p.n} has no place`)
      const { x, y, dx, dy } = pinAt(p, box)
      return `<span class="n pin" style="left:calc(${(x * 100).toFixed(2)}% + ${dx}px);top:calc(${(y * 100).toFixed(2)}% + ${dy}px)">${p.n}</span>`
    })
    return `<div class="screen" ${attr}><img src="${src}">${pins.join('')}</div>`
  }
  if (b.kind === 'steps') {
    const tip = b.tip ? `<div class="tip" data-name="${escapeHtml(b.tip.name)}">${rich(b.tip.text)}</div>` : ''
    return `<div class="steps" ${attr}>${b.steps.map((s, i) =>
      `<div class="st" data-name="${escapeHtml(b.name)}/${i + 1}"><span class="n">${i + 1}</span><div><h2>${rich(s.title)}</h2><p>${rich(s.text)}</p></div></div>`).join('')}${tip}</div>`
  }
  const words = `<h2>${rich(b.title)}</h2>${b.text ? `<p>${rich(b.text)}</p>` : ''}${(b.lines ?? []).map(l => `<p class="line">${rich(l)}</p>`).join('')}`
  if (!b.shot) return `<div class="card" ${attr}>${words}</div>`
  const pic = `<img src="${img(b.shot).src}">`
  return b.beside ? `<div class="card beside" ${attr}>${pic}<div>${words}</div></div>` : `<div class="card" ${attr}>${words}<div class="pic">${pic}</div></div>`
}

/** The shots a poster shows. */
export const posterShots = (p: Poster): string[] => [...new Set(p.rows.flatMap(r => r.blocks).flatMap(b => ('shot' in b && b.shot ? [b.shot] : [])))]

/** "Cecelia 0.3.0 · screens from 22 Dec 2026 (abc123)": the oldest capture, never the build's own version. */
export function captureStamp(caps: Capture[]): string {
  if (!caps.length) return 'Cecelia'
  const c = [...caps].sort((a, b) => a.capturedAt.localeCompare(b.capturedAt))[0]
  return `Cecelia ${c.version} · screens from ${c.capturedAt} (${c.commit})`
}

/** The poster as one HTML page. `images` maps a shot id to its file's address and capture record. */
export function posterHtml(p: Poster, images: Record<string, { src: string; cap: Capture }>): string {
  const img = (shot: string) => {
    if (!images[shot]) throw new Error(`poster ${p.id} shows "${shot}", which has no image: pixi run doc-shots, then doc-images`)
    return images[shot]
  }
  const rows = p.rows.map(r => `<div class="row${r.blocks.some(b => b.kind === 'screen') ? ' tall' : ''}" style="grid-template-columns:${
    r.widths.map(w => `minmax(0,${w}fr)`).join(' ')};gap:${r.gap ?? 44}px">${r.blocks.map(b => blockHtml(b, img)).join('')}</div>`).join('')
  const title = escapeHtml(p.title).replace(/\*([^*]+)\*/g, '<em>$1</em>')
  return `<!DOCTYPE html><html lang="en"><head><meta charset="utf-8"><title>${escapeHtml(p.title.replace(/\*/g, ''))}</title><style>${CSS}</style></head><body>
<header><div class="area">Cecelia · ${escapeHtml(p.area)}</div><h1>${title}</h1><div class="sub">${rich(p.sub)}</div></header>
<main>${rows}<div class="tip" data-name="check"><b>Check it on the image.</b> ${rich(p.check)}</div></main>
<footer><span>${rich(p.foot ?? '')}</span><span>${escapeHtml(captureStamp(posterShots(p).map(s => img(s).cap)))}</span></footer>
<script>window.drawPoster=()=>{document.getElementById('arrows')?.remove();return (${drawArrows.toString()})(${JSON.stringify(p.arrows)},${JSON.stringify(INK)}).concat((${layoutProblems.toString()})())};addEventListener('load',window.drawPoster)</script></body></html>`
}

/** Runs in the page, once it is laid out: draws the arrows and returns the labels that sit on a block
 *  or run off the page. Self-contained: its source is sent into the page. */
export function drawArrows(arrows: Arrow[], ink: Record<string, string>): string[] {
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
    const n = out[r.toSide]
    const [ax, ay] = [a[0] + out[r.side][0] * gap, a[1] + out[r.side][1] * gap], [zx, zy] = [z[0] + n[0] * gap, z[1] + n[1] * gap]
    const pts = [[ax, ay]]
    if (r.via) pts.push([r.via, ay], [r.via, zy])
    else if (upright && Math.abs(ax - zx) > 2) pts.push([ax, (ay + zy) / 2], [zx, (ay + zy) / 2])
    else if (!upright && Math.abs(ay - zy) > 2) pts.push([(ax + zx) / 2, ay], [(ax + zx) / 2, zy])
    pts.push(r.or ? [zx, zy] : [zx + n[0] * head * 0.8, zy + n[1] * head * 0.8])
    // an arrow goes round the blocks, never over one
    for (const c of document.querySelectorAll('.card,.tip,.screen,.st')) {
      const name = c.getAttribute('data-name')!, b = c.getBoundingClientRect()
      if ((name === r.from || name === r.to) && c.classList.contains('st')) continue
      const hit = pts.slice(1).some((q, i) => {
        const p = pts[i]
        return Math.min(p[0], q[0]) < b.right - 2 && Math.max(p[0], q[0]) > b.left + 2 && Math.min(p[1], q[1]) < b.bottom - 2 && Math.max(p[1], q[1]) > b.top + 2
      })
      if (hit) problems.push(`arrow ${r.from} → ${r.to} crosses ${name}`)
    }
    add('path', { d: 'M' + pts.map(p => p.join()).join('L'), fill: 'none', stroke: colour, 'stroke-width': 6, 'stroke-linejoin': 'round',
      ...(r.or ? { 'stroke-dasharray': '2 12', 'stroke-linecap': 'round' } : {}) })
    if (!r.or) {
      const s = head * 0.62, p = [-n[1], n[0]]
      add('path', { d: `M${zx},${zy}L${zx + n[0] * head + p[0] * s},${zy + n[1] * head + p[1] * s}L${zx + n[0] * head - p[0] * s},${zy + n[1] * head - p[1] * s}Z`, fill: colour })
    }
    if (!r.label) continue
    const texts: Element[] = [], lines = r.label.split('|')
    if (r.via) texts.push(add('text', { x: r.via + 32, y: (ay + zy) / 2, 'text-anchor': 'middle', fill: colour, transform: `rotate(-90 ${r.via + 32} ${(ay + zy) / 2})` }, lines.join(' ')))
    else if (upright) texts.push(add('text', { x: Math.max(ax, zx) + 18, y: (ay + zy) / 2 + 9, fill: colour }, lines.join(' ')))
    else lines.forEach((l, i) => texts.push(add('text', { x: (ax + zx) / 2, y: (ay + zy) / 2 - 20 - (lines.length - 1 - i) * 31, 'text-anchor': 'middle', fill: colour }, l)))
    for (const t of texts) {
      const q = t.getBoundingClientRect()
      if (q.right > document.body.clientWidth - 4 || q.left < 4) problems.push(`label "${r.label}" runs off the page`)
      for (const c of document.querySelectorAll('.card,.tip,.screen,.st')) {
        const b = c.getBoundingClientRect()
        if (q.left < b.right - 2 && q.right > b.left + 2 && q.top + 5 < b.bottom && q.bottom - 7 > b.top) problems.push(`label "${r.label}" sits on ${c.getAttribute('data-name')}`)
      }
    }
  }
  return problems
}

/** Runs in the page: text too small to read, words or pictures that do not fit their block. */
export function layoutProblems(): string[] {
  const out: string[] = [], main = document.querySelector('main')!.getBoundingClientRect()
  for (const e of document.querySelectorAll('.card,.tip,.steps,.screen')) {
    const r = e.getBoundingClientRect(), name = e.getAttribute('data-name')
    if (e.scrollHeight > e.clientHeight + 3 || e.scrollWidth > e.clientWidth + 3) {
      if (!e.classList.contains('screen')) out.push(`${name} does not fit its box`)   // a pin may stand over a screen's edge
    }
    if (r.bottom > main.bottom + 2 || r.right > main.right + 2) out.push(`${name} runs off the page`)
  }
  for (const e of document.querySelectorAll('header *,main *,footer *'))
    if ([...e.childNodes].some(n => n.nodeType === 3 && n.textContent!.trim()) && parseFloat(getComputedStyle(e).fontSize) < 27)
      out.push(`text under 27 px: "${e.textContent!.trim().slice(0, 40)}"`)
  for (const i of document.querySelectorAll('img')) if (!i.naturalWidth) out.push(`image did not load: ${i.getAttribute('src')!.slice(0, 60)}`)
  return [...new Set(out)]
}
