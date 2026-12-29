// The posters (user-docs/posters): each shows only committed screens of its own shot set, its arrows and
// pins point at blocks and controls that exist, and no screen in it cuts a control (figure.ts).
import { describe, expect, it } from 'vitest'
import { POSTERS } from '../../../user-docs/posters/index.ts'
import { blockNames, captureStamp, INK, pinAt, posterHtml, posterShots, rich, TERM, terminal, type Capture, type Poster } from '../../../user-docs/posters/shell.ts'
import STYLE from '../style.css?raw'
import { schemeTokens, tokenHex } from './cssTokens'
import CAPTURES from '../../../user-docs/posters/img/captures.json'
import { SHOT_SETS } from '../../../user-docs/shots/index.ts'
import { imageDir, imageStem, isPoster, setImages } from '../../../user-docs/shots/spec.ts'
import { cutControls, insideFigure, type Control } from '../../../user-docs/shots/figure.ts'

const FILES = Object.keys(import.meta.glob('../../../user-docs/posters/img/*.{png,jpg}')).map(p => p.split('/').pop()!)
const caps = CAPTURES as unknown as Record<string, Capture>
const sets = SHOT_SETS.filter(isPoster)
const cap = (over: Partial<Capture> = {}): Capture => ({ version: '1.0.0', commit: 'abc', capturedAt: '2026-01-02', width: 10, height: 10, marks: {}, ...over })

describe('posters', () => {
  it('each that shows a screen has a shot set of its own page, and the image folder holds exactly those sets\' images', () => {
    expect(sets.map(s => s.page).sort()).toEqual(POSTERS.filter(p => posterShots(p).length).map(p => `posters/${p.id}`).sort())
    for (const p of POSTERS) if (!posterShots(p).length) expect(p.asOf, `${p.id} has no screens to date it`).toBeTruthy()
    for (const s of sets) expect(imageDir(s)).toBe('user-docs/posters/img')
    expect([...FILES].sort()).toEqual(sets.flatMap(setImages).sort())
    expect(Object.keys(caps).sort()).toEqual(FILES.map(imageStem).sort())
  })

  it('shows only its own shots, and every arrow joins blocks it has', () => {
    for (const p of POSTERS) {
      const own = sets.find(s => s.page === `posters/${p.id}`)?.shots.map(s => s.id) ?? []
      expect(posterShots(p).filter(s => !own.includes(s)), p.id).toEqual([])
      const names = blockNames(p)
      expect(p.arrows.flatMap(a => [a.from, a.to, ...(a.join ?? [])]).filter(n => !names.includes(n)), p.id).toEqual([])
    }
  })

  // poster 7: a number on a menu entry stands for the card that shows what the entry makes
  // poster 8: the cards are numbered in the order they are done
  it('a number on a card\'s picture has a card with that number, and the other way round', () => {
    const numbered = POSTERS.filter(p => JSON.stringify(p.rows).includes('"n":') && !JSON.stringify(p.rows).includes('"steps"'))
    expect(numbered.map(p => p.id)).toContain('paper')
    for (const p of numbered) {
      const html = posterHtml(p, Object.fromEntries(posterShots(p).map(s => [s, { src: `${s}.png`, cap: caps[s] }])))
      const pins = [...html.matchAll(/class="n pin"[^>]*>(\d+)</g)].map(m => m[1]).sort()
      const cards = [...html.matchAll(/<h2><span class="n">(\d+)</g)].map(m => m[1])
      if (p.ordered) expect([cards, pins], p.id).toEqual([cards.map((_, i) => String(i + 1)), []])
      else expect(cards.sort(), p.id).toEqual(pins)
    }
  })

  // posterHtml throws for a pin on a control its screen does not mark, or a screen with no image
  it('every pin has a marked control, and the page carries the version its screens were captured at', () => {
    for (const p of POSTERS) {
      const html = posterHtml(p, Object.fromEntries(posterShots(p).map(s => [s, { src: `${s}.png`, cap: caps[s] }])))
      expect(html).toContain(captureStamp(posterShots(p).slice(0, 1).map(s => caps[s]), p.asOf))
    }
    const bad: Poster = { id: 'b', area: 'a', title: 't', sub: 's', question: 'q', check: 'c', arrows: [],
      rows: [{ widths: [1], blocks: [{ kind: 'screen', name: 'x', shot: 's', pins: [{ n: 1, mark: 'gone', side: 'l' }] }] }] }
    expect(() => posterHtml(bad, { s: { src: 's.png', cap: cap() } })).toThrow('marks no "gone"')
    expect(() => posterHtml(bad, {})).toThrow('has no image')
  })

  it('stamps the oldest capture, so one retaken screen does not make the poster look new', () => {
    expect(captureStamp([cap({ version: '2.0.0', capturedAt: '2026-05-01' }), cap()])).toBe('Cecelia 1.0.0 · screens from 2026-01-02 (abc)')
    // taken on main past the release: the stamp must not say the release has it
    expect(captureStamp([cap({ version: '1.0.0+' })])).toBe('Cecelia after 1.0.0 · screens from 2026-01-02 (abc)')
  })

  it('puts a pin outside the side it names, on the control for c', () => {
    const box = [0.2, 0.4, 0.1, 0.2]
    const l = pinAt({ n: 1, mark: 'm', side: 'l' }, box), r = pinAt({ n: 1, mark: 'm', side: 'r' }, box), c = pinAt({ n: 1, mark: 'm', side: 'c' }, box)
    expect([l.x, l.y]).toEqual([0.2, 0.5]); expect(l.dx).toBeLessThan(0)
    expect(r.x).toBeCloseTo(0.3); expect(r.dx).toBeGreaterThan(0)
    expect(c).toMatchObject({ x: 0.25, y: 0.5, dx: 0, dy: 0 })
  })

  it('counts blocks inside groups: their shots are the poster\'s, their names and headings take arrows', () => {
    const p: Poster = { id: 'g', area: 'a', title: 't', sub: 's', question: 'q', check: 'c', arrows: [], rows: [{ widths: [1], blocks: [
      { kind: 'group', name: 'g', title: 'G', rows: [{ widths: [1, 1], blocks: [
        { kind: 'card', name: 'one', title: 'One', shot: 's1' }, { kind: 'card', name: 'two', title: 'Two', draw: ['<svg id="d"/>', '<svg/>'] }] }] }] }] }
    expect(posterShots(p)).toEqual(['s1'])
    expect(blockNames(p)).toEqual(['g', 'g/title', 'one', 'two', 'check'])
    const html = posterHtml(p, { s1: { src: 's1.png', cap: cap() } })
    expect(html).toContain('data-name="g/title"')
    expect(html).toContain('<div class="draw two"><svg id="d"/><svg/></div>')
  })

  it('shows a card\'s second picture in its own frame, both at one scale', () => {
    const p: Poster = { id: 'g', area: 'a', title: 't', sub: 's', question: 'q', check: 'c', arrows: [], rows: [{ widths: [1], blocks: [
      { kind: 'card', name: 'one', title: 'One', shot: 's1', also: 's2' }] }] }
    expect(posterShots(p)).toEqual(['s1', 's2'])
    const html = posterHtml(p, { s1: { src: 's1.png', cap: { ...cap(), width: 400 } }, s2: { src: 's2.png', cap: { ...cap(), width: 900 } } })
    expect(html).toContain('<div class="pic pair"><img src="s1.png" style="flex:400 1 0"><img src="s2.png" style="flex:900 1 0"></div>')
  })

  it('nests boxes: each level inside the one before, the outermost first', () => {
    const p: Poster = { id: 'n', area: 'a', title: 't', sub: 's', question: 'q', check: 'c', arrows: [],
      rows: [{ widths: [1], blocks: [{ kind: 'nest', name: 'holds', levels: [{ title: 'Set', note: 'its images' }, { title: 'Image' }] }] }] }
    const nest = posterHtml(p, {}).match(/<div class="nest"[\s\S]*?<\/main>/)![0]
    expect(nest).toMatch(/<b>Set<\/b> its images<\/div><div class="lv even"><div><b>Image<\/b>/)   // still open where the next one starts
    expect(blockNames(p)).toContain('holds')
  })

  it('draws the legend\'s arrows as the poster\'s own: the same colour and dashes', () => {
    const p: Poster = { id: 'l', area: 'a', title: 't', sub: 's', question: 'q', check: 'c', rows: [], arrows: [],
      legend: [{ label: '**Claude** changes code', colour: 'claude', dash: true }, { label: 'a script', colour: 'plain' }] }
    const lines = posterHtml(p, {}).match(/<div class="legend">[\s\S]*?<\/div>/)![0].split('</svg>')
    expect(lines[0]).toContain(`stroke="${INK.claude}" stroke-width="9" stroke-dasharray="22 10"`)
    expect(lines[1]).toContain('<b>Claude</b> changes code')
    expect(lines[1]).toContain(`stroke="${INK.plain}" stroke-width="6"/>`)
    expect(posterHtml({ ...p, legend: undefined }, {})).not.toContain('<div class="legend">')
  })

  it('has the app\'s light-theme inks for a terminal\'s colours', () => {
    const t = schemeTokens(STYLE, 'light')
    const of = { red: '--cc-sev-fail', amber: '--cc-ink-amber', olive: '--cc-stage-analysis', blue: '--cc-active', cyan: '--cc-ink-cyan', green: '--cc-sev-ok', purple: '--cc-accent', dim: '--cc-text-dim' }
    expect(TERM).toEqual(Object.fromEntries(Object.entries(of).map(([k, v]) => [k, tokenHex(t, v)])))
  })

  it('colours terminal text by name, and leaves any other brace as it is', () => {
    expect(terminal('{amber 3 open} **x** {props} {nope a} <b>')).toBe('<span style="color:#935a0f">3 open</span> <b>x</b> {props} {nope a} &lt;b&gt;')
  })

  it('escapes text and takes bold', () => {
    expect(rich('a < b **c**\nd')).toBe('a &lt; b <b>c</b><br>d')
  })
})

describe('a poster cuts no control', () => {
  const crop = { x0: 100, y0: 100, w: 200, h: 100 }
  const c = (name: string, x: number, y: number, clipped = false): Control => ({ name, x, y, width: 40, height: 20, clipped })

  it('names a control the crop edge runs through and one the page itself clips', () => {
    expect(cutControls([c('whole', 120, 120), c('edge', 280, 120), c('low', 120, 190), c('scrolled', 120, 150, true)], crop))
      .toEqual(['edge (cut by the crop)', 'low (cut by the crop)', 'scrolled (cut off on the page)'])
  })

  it('leaves out one outside the crop and one flush with its edge', () => {
    expect(cutControls([c('outside', 400, 120, true), c('flush', 261, 120), c('touching', 299, 120)], crop)).toEqual([])
  })

  it('insideFigure wants the whole box', () => {
    expect(insideFigure(c('a', 100, 100), crop)).toBe(true)
    expect(insideFigure(c('a', 280, 100), crop)).toBe(false)
  })
})
