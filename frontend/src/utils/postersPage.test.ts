// The site's Posters page (user-docs/posters/page.ts, user-docs/movies): what it shows and links, and
// which posters wait for a release (user-docs/posters/release.ts).
import { describe, expect, it } from 'vitest'
import INDEX from '../../../site/index.html?raw'
import HELP from '../components/HelpMenu.vue?raw'
import { MOVIES } from '../../../user-docs/movies/index.ts'
import { POSTERS } from '../../../user-docs/posters/index.ts'
import { linked, posterPageHtml, postersIndexHtml, rebase, siteParts } from '../../../user-docs/posters/page.ts'
import { compareVersions, postersOut } from '../../../user-docs/posters/release.ts'
import type { Capture, Poster } from '../../../user-docs/posters/shell.ts'
import { CECELIA_POSTERS_URL } from '../lib/links'

const FILES = Object.keys(import.meta.glob('../../../user-docs/movies/*.{mp4,jpg}')).map(p => p.split('/').pop()!)
const cap: Capture = { version: '1.0.0', commit: 'abc', capturedAt: '2026-01-02', width: 10, height: 10, marks: {} }
const poster = (over: Partial<Poster> = {}): Poster =>
  ({ id: 'made-up', area: 'a', title: 'A *made-up* one', sub: 'Sub.', question: 'Why & how?', check: 'c', arrows: [], rows: [], ...over })
const site = siteParts(INDEX)
const metaOf = (html: string, name: string) => html.match(new RegExp(`<meta (?:property|name)="${name}" content="([^"]*)">`))?.[1]
const section = (html: string, id: string) => html.match(new RegExp(`<section id="${id}">[\\s\\S]*?</section>`))?.[0] ?? ''
const tiles = (html: string) => html.match(/<article[\s\S]*?<\/article>/g) ?? []
const hrefs = (html: string) => [...html.matchAll(/<a [^>]*href="([^"]*)"/g)].map(m => m[1])
const words = (html: string) => html.replace(/<[^>]*>/g, '')
/** Where the header and footer lead, for a page at `at`. */
const shared = (html: string, at: string) => [/<header[\s\S]*?<\/header>/, /<footer[\s\S]*?<\/footer>/]
  .flatMap(re => [...html.match(re)![0].matchAll(/(?:href|src)="([^"]*)"/g)]).map(m => new URL(m[1], at).href)

describe('which posters are out', () => {
  // the order semver.org §11 gives, with this repo's `rc9`/`rc10` tags counted as numbers
  it('orders versions, prereleases included', () => {
    const order = ['0.2.9', 'v0.2.14', '0.3.0-alpha', '0.3.0-alpha.1', '0.3.0-alpha.beta', 'v0.3.0-rc1', '0.3.0-rc9', 'v0.3.0-rc10', '0.3.0', '0.3.1', '0.10.0', 'v1.0.0']
    for (let i = 0; i < order.length; i++) for (let j = 0; j < order.length; j++)
      expect(Math.sign(compareVersions(order[i], order[j])!), `${order[i]} against ${order[j]}`).toBe(Math.sign(i - j))
    expect(compareVersions('0.3.0-rc.1', 'v0.3.0-rc1+build.5')).toBe(0)
  })

  it('cannot compare what is not a version', () => {
    for (const bad of ['', 'dev', '0.3', 'latest', '0.3.0 beta']) {
      expect(compareVersions(bad, '0.3.0'), bad).toBeNull()
      expect(compareVersions('0.3.0', bad), bad).toBeNull()
    }
  })

  it('holds a poster back until the version that ships it, and when that is not known', () => {
    const always = poster({ id: 'always' }), later = poster({ id: 'later', from: '0.3.0' }), all = [always, later]
    for (const v of ['0.3.0', 'v0.3.0', '0.3.1', '1.0.0-rc1']) expect(postersOut(all, v), v).toEqual(all)
    for (const v of ['v0.2.14', 'v0.3.0-rc1', '', 'dev']) expect(postersOut(all, v), v).toEqual([always])
    expect(postersOut([poster({ from: 'next' })], '9.0.0')).toEqual([])
    expect(postersOut([poster({ from: '' })], '9.0.0')).toEqual([])
  })

  it('every poster that waits names a version that can come', () => {
    for (const p of POSTERS) if (p.from !== undefined) expect(compareVersions(p.from, '0.0.0'), p.id).toBeGreaterThan(0)
  })
})

describe('the Posters page', () => {
  const page = postersIndexHtml(site, POSTERS, MOVIES, () => [cap])

  it('has a tile per poster: picture, title, question, both sizes', () => {
    const found = [...tiles(section(page, 'group-using')), ...tiles(section(page, 'group-built'))]
    expect(found.length).toBe(POSTERS.length)
    found.forEach((t, i) => {
      const p = POSTERS[i]
      expect(t).toContain(`<img src="${p.id}/thumb.jpg" alt=""`)
      expect(t).toContain(`<h3><a href="${p.id}/">${p.title.replace(/\*/g, '')}</a></h3>`)
      expect(words(t)).toContain(p.question)
      expect(hrefs(t).filter(h => h.endsWith('.pdf'))).toEqual([`${p.id}/${p.id}-a1.pdf`, `${p.id}/${p.id}-a3.pdf`])
    })
  })

  it('shows every movie above the posters, not loaded until played, with its credit', () => {
    expect([...FILES].sort()).toEqual(MOVIES.flatMap(m => [`${m.id}.jpg`, `${m.id}.mp4`]).sort())
    expect(page.indexOf('id="movies"')).toBeLessThan(page.indexOf('id="group-using"'))
    const found = tiles(section(page, 'movies'))
    expect(found.length).toBe(MOVIES.length)
    found.forEach((t, i) => {
      expect(t).toContain(`<video controls playsinline preload="none" poster="movies/${MOVIES[i].id}.jpg"`)
      expect(MOVIES[i].credit).not.toBe('')
      expect(words(t)).toContain(MOVIES[i].credit.replace(/https?:\/\//g, ''))
    })
    expect(hrefs(section(page, 'movies'))).toContain('https://doi.org/10.35079/HBM666.MCZF.973')
  })

  it('puts each poster under its group, and shows no group without one', () => {
    const using = poster({ id: 'one' }), built = poster({ id: 'two', group: 'built' })
    const of = (posters: Poster[]) => ['using', 'built'].map(g =>
      tiles(section(postersIndexHtml(site, posters, [], () => [cap]), `group-${g}`)).map(t => t.match(/<h3><a href="([^"]*)"/)![1]))
    expect(of([built, using])).toEqual([['one/'], ['two/']])
    expect(of([built])).toEqual([[], ['two/']])
    expect(section(postersIndexHtml(site, [using], [], () => [cap]), 'group-built')).toBe('')
  })

  // the main page's styles come along, and one of its sections is `built`
  it('gives no section an id the main page styles', () => {
    const ids = [...postersIndexHtml(site, POSTERS, MOVIES, () => [cap]).matchAll(/<section id="([^"]*)"/g)].map(m => m[1])
    expect(ids.length).toBeGreaterThan(2)
    expect(ids.filter(id => new RegExp(`#${id}\\b`).test(site.css))).toEqual([])
  })

  it('links a movie to its posters, and to none that is held back', () => {
    const one = MOVIES[0], [first, second] = one.posters
    const held = poster({ id: second, from: '0.3.0' }), out = poster({ id: first })
    const links = (release: string) => hrefs(section(postersIndexHtml(site, postersOut([out, held], release), [one], () => [cap]), 'movies')).filter(h => h.endsWith('/'))
    expect(links('0.2.14')).toEqual([`${first}/`])
    expect(links('0.3.0')).toEqual([`${first}/`, `${second}/`])
  })

  it('still stands when every poster is held back', () => {
    const empty = postersIndexHtml(site, [], MOVIES, () => [])
    expect(tiles(section(empty, 'movies')).length).toBe(MOVIES.length)
    expect(section(empty, 'group-using')).toBe('')
    expect(metaOf(empty, 'og:image')).toBeUndefined()
  })
})

describe('a poster\'s own page', () => {
  const html = posterPageHtml(site, poster({ foot: 'Tissue: doi:10.1/AB.2. Drawn.' }), [cap])

  it('previews as the poster, by absolute address', () => {
    expect(metaOf(html, 'og:url')).toBe('https://schienstockd.github.io/cecelia/posters/made-up/')
    expect(metaOf(html, 'og:image')).toBe('https://schienstockd.github.io/cecelia/posters/made-up/preview.jpg')
    expect(metaOf(html, 'twitter:image')).toBe(metaOf(html, 'og:image'))
    expect(metaOf(html, 'twitter:card')).toBe('summary_large_image')
    expect(metaOf(html, 'og:description')).toBe('Why &amp; how? Sub.')
  })

  it('has the picture with a text for it, both sizes, its credit and the version of its screens', () => {
    expect(html).toContain('<img src="poster.jpg" alt="Poster: A made-up one. Sub."')
    expect(hrefs(html).filter(h => h.endsWith('.pdf'))).toEqual(['made-up-a1.pdf', 'made-up-a3.pdf'])
    expect(html).toContain('<a href="https://doi.org/10.1/AB.2">doi:10.1/AB.2</a>. Drawn.')
    expect(html).toContain('Cecelia 1.0.0 · screens from 2026-01-02')
  })
})

describe('what the pages share with the main one', () => {
  it('moves the header and footer links up to where the main page is', () => {
    const main = shared(INDEX, 'https://x.test/site/')
    expect(main.length).toBeGreaterThan(10)
    expect(shared(posterPageHtml(site, poster(), [cap]), 'https://x.test/site/posters/made-up/')).toEqual(main)
    expect(shared(postersIndexHtml(site, [], [], () => []), 'https://x.test/site/posters/')).toEqual(main)
    expect(rebase('<a href="https://a.b">x</a><a href="mailto:a@b">', '../')).toBe('<a href="https://a.b">x</a><a href="mailto:a@b">')
  })

  it('says what is missing when the main page loses a part they use', () => {
    expect(() => siteParts(INDEX.replace('<header class="top">', '<header>'))).toThrow('no header')
  })

  it('is linked from the main page and the app', () => {
    expect(hrefs(INDEX.match(/<nav[\s\S]*?<\/nav>/)![0])).toContain('posters/')
    expect(hrefs(section(INDEX, 'posters'))).toEqual(['posters/'])
    expect(postersIndexHtml(site, [], MOVIES, () => [])).toContain(`<link rel="canonical" href="${CECELIA_POSTERS_URL}">`)
    expect(HELP).toContain(':href="CECELIA_POSTERS_URL"')
  })

  it('links an address without the punctuation after it', () => {
    expect(linked('(https://a.b/c.d), x <b>')).toBe('(<a href="https://a.b/c.d">a.b/c.d</a>), x &lt;b&gt;')
  })
})
