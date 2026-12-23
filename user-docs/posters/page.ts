// The site's Posters page (posters/) and one page per poster (posters/<id>/), as HTML. They wear the main
// page's own styles, header and footer, read out of site/index.html, so there is one look to change.
//
// Built by scripts/docshots/site.mjs, which makes the files these pages point at. Pure: no file access.

import { escapeHtml } from '../../frontend/src/utils/escapeHtml.ts'
import type { Movie } from '../movies/index.ts'
import { CECELIA_SITE_URL } from '../../frontend/src/lib/links.ts'
import { captureStamp, markedTitle, plainTitle, POSTER_GROUPS, type Capture, type Poster } from './shell.ts'

/** The pictures made of each poster, px: on its tile, on its own page, and in a link preview (the 1.91:1 that
 *  services crop to, with the whole poster inside it). */
export const PICTURES = { thumb: { width: 1000, height: 707 }, poster: { width: 2400, height: 1697 }, preview: { width: 1200, height: 630 } } as const

/** The parts of site/index.html the other pages share. */
export interface SiteParts { css: string; header: string; footer: string }

export function siteParts(index: string): SiteParts {
  const one = (what: string, re: RegExp) => {
    const m = index.match(re)
    if (!m) throw new Error(`site/index.html has no ${what}: the posters pages take it from there`)
    return m[0]
  }
  const css = [...index.matchAll(/<style>([\s\S]*?)<\/style>/g)].map(m => m[1]).join('\n')
  if (!css) throw new Error('site/index.html has no <style>: the posters pages take it from there')
  return { css, header: one('header', /<header class="top">[\s\S]*?<\/header>/), footer: one('footer', /<footer>[\s\S]*?<\/footer>/) }
}

/** The main page's own links, as seen from a page below it (`up` = `../`). */
export const rebase = (html: string, up: string): string =>
  html.replace(/\b(href|src)="(?![a-z][a-z0-9+.-]*:|\/)([^"]*)"/gi, (_, attr, to) => `${attr}="${up}${to}"`)

/** Text with its web addresses and `doi:…` as links. */
export const linked = (s: string): string => escapeHtml(s).replace(/(https?:\/\/|doi:)[^\s)<]*[^\s)<.,;]/g, u =>
  `<a href="${u.replace(/^doi:/, 'https://doi.org/')}">${u.replace(/^https?:\/\//, '')}</a>`)

/** What these pages add to the main page's styles. */
const CSS = `
.posters section{padding:56px 0}.posters section:first-child{padding-top:52px}
.posters h1{font-size:clamp(34px,4vw,52px);margin:10px 0 14px;text-wrap:balance}
.posters h1 em{font-style:normal;background:linear-gradient(transparent 62%,color-mix(in srgb,var(--lime) 75%,transparent) 62%)}
.posters .lede{margin-bottom:0}.posters h2{margin-bottom:24px}
.tiles{display:grid;grid-template-columns:1fr 1fr;gap:24px}
.tile{display:flex;flex-direction:column;gap:10px;padding:14px 14px 18px}
.tile h3{font-size:21px;margin:4px 0 0}.tile h3 a{font-size:inherit;color:var(--ink)}
.tile p+p{margin:0}.tile .small{font-size:14.5px;overflow-wrap:anywhere}.tile .small a{font-size:inherit}
.tile video,.tile .shot img,.sheet img{display:block;width:100%;height:auto;border-radius:8px}
.tile video{background:#000}.tile .shot img,.sheet img{border:1px solid var(--line)}
.dl{display:flex;flex-wrap:wrap;gap:10px;margin-top:auto;padding-top:4px}.tile .dl .btn{padding:7px 15px;font-size:15px}
.sheet{display:block;margin:28px 0 20px}.sheet+.dl+p{margin-top:18px;font-size:15px;color:var(--dim)}
@media (max-width:760px){.tiles{grid-template-columns:1fr}.posters section{padding:40px 0}}
@media (max-width:480px){.wrap{padding:0 18px}header.top .wrap{gap:12px}}
`

interface Page { title: string; description: string; path: string; preview: string | null; previewAlt: string; body: string }

function pageHtml(site: SiteParts, p: Page): string {
  const up = '../'.repeat(p.path.split('/').filter(Boolean).length)
  const meta = (attr: string, name: string, content: string) => `<meta ${attr}="${name}" content="${escapeHtml(content)}">`
  const header = rebase(site.header, up).replace(`href="${up}posters/"`, `href="${up}posters/" aria-current="page"`)
  return `<!DOCTYPE html>
<html lang="en">
<head>
<meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>${escapeHtml(p.title)}</title>
${[meta('name', 'description', p.description), meta('property', 'og:type', 'website'), meta('property', 'og:url', CECELIA_SITE_URL + p.path),
    meta('property', 'og:title', p.title), meta('property', 'og:description', p.description),
    ...(p.preview ? [meta('property', 'og:image', CECELIA_SITE_URL + p.preview), meta('property', 'og:image:width', String(PICTURES.preview.width)),
      meta('property', 'og:image:height', String(PICTURES.preview.height)), meta('property', 'og:image:alt', p.previewAlt),
      meta('name', 'twitter:image', CECELIA_SITE_URL + p.preview)] : []),
    meta('name', 'twitter:card', p.preview ? 'summary_large_image' : 'summary'), meta('name', 'twitter:title', p.title),
    meta('name', 'twitter:description', p.description)].join('\n')}
<link rel="canonical" href="${CECELIA_SITE_URL}${p.path}">
<link rel="icon" href="${up}assets/feijoa.svg" type="image/svg+xml">
<style>${site.css}${CSS}</style>
</head>
<body class="posters">
<a class="skip" href="#main">Skip to content</a>
${header}
<main id="main">
${p.body}
</main>
${rebase(site.footer, up)}
</body>
</html>
`
}

const downloads = (p: Poster, dir: string): string => `<p class="dl">${['A1', 'A3'].map(size =>
  `<a class="btn" href="${dir}${p.id}-${size.toLowerCase()}.pdf" aria-label="${escapeHtml(`${plainTitle(p.title)}: ${size} PDF`)}">${size} PDF</a>`).join('')}</p>`

const posterAlt = (p: Poster): string => `Poster: ${plainTitle(p.title)}. ${p.sub}`

const tile = (p: Poster, caps: Capture[]): string => `<article class="bcard tile">
<a class="shot" href="${p.id}/" tabindex="-1" aria-hidden="true"><img src="${p.id}/thumb.jpg" alt="" width="${PICTURES.thumb.width}" height="${PICTURES.thumb.height}" loading="lazy"></a>
<h3><a href="${p.id}/">${escapeHtml(plainTitle(p.title))}</a></h3>
<p>${escapeHtml(p.question)}</p>
<p class="small">${escapeHtml(captureStamp(caps, p.asOf))}</p>
${downloads(p, `${p.id}/`)}
</article>`

function movieTile(m: Movie, shown: Poster[]): string {
  const own = shown.filter(p => m.posters.includes(p.id))
  return `<article class="bcard tile">
<video controls playsinline preload="none" poster="movies/${m.id}.jpg" width="1280" height="720" aria-label="${escapeHtml(`${m.title}. ${m.alt}`)}">
<source src="movies/${m.id}.mp4" type="video/mp4"><a href="movies/${m.id}.mp4">${escapeHtml(m.title)} (MP4)</a></video>
<h3>${escapeHtml(m.title)}</h3>
<p>${escapeHtml(m.length)}, no sound.${own.length ? ` ${own.length > 1 ? 'Posters' : 'Poster'}: ${own.map(p => `<a href="${p.id}/">${escapeHtml(plainTitle(p.title))}</a>`).join(' · ')}` : ''}</p>
<p class="small">${linked(m.credit)}</p>
</article>`
}

/** posters/index.html: the movies, then a tile per poster, by group. `caps` = each poster's screens' records. */
export function postersIndexHtml(site: SiteParts, posters: Poster[], movies: Movie[], caps: (p: Poster) => Capture[]): string {
  const group = (id: keyof typeof POSTER_GROUPS, own: Poster[]): string => own.length ? `<section id="group-${id}"><div class="wrap"><h2>${POSTER_GROUPS[id]}</h2><div class="tiles">
${own.map(p => tile(p, caps(p))).join('\n')}
</div></div></section>` : ''
  const first = posters.at(0)   // none when every poster waits for a release
  return pageHtml(site, {
    title: 'Posters and short movies | Cecelia',
    description: 'How to do things in Cecelia: short movies, and posters to print in A1 or A3.',
    path: 'posters/',
    preview: first ? `posters/${first.id}/preview.jpg` : null,
    previewAlt: first ? posterAlt(first) : '',
    body: `<section><div class="wrap">
<p class="eyebrow">Posters and short movies</p>
<h1>How to do things in Cecelia</h1>
<p class="lede">Each movie shows one path from image to result. Each poster helps to choose the next step: A1 for the wall, A3 for the desk.</p>
</div></section>
<section id="movies"><div class="wrap"><h2>See it done</h2><div class="tiles">
${movies.map(m => movieTile(m, posters)).join('\n')}
</div></div></section>
${(Object.keys(POSTER_GROUPS) as (keyof typeof POSTER_GROUPS)[]).map(g => group(g, posters.filter(p => (p.group ?? 'using') === g))).filter(Boolean).join('\n')}`,
  })
}

/** posters/<id>/index.html. */
export function posterPageHtml(site: SiteParts, p: Poster, caps: Capture[]): string {
  const { width, height } = PICTURES.poster
  return pageHtml(site, {
    title: `${plainTitle(p.title)} | Cecelia poster`,
    description: `${p.question} ${p.sub}`,
    path: `posters/${p.id}/`,
    preview: `posters/${p.id}/preview.jpg`,
    previewAlt: posterAlt(p),
    body: `<section><div class="wrap">
<p class="eyebrow"><a href="../">← All posters</a></p>
<h1>${markedTitle(p.title)}</h1>
<p class="lede">${escapeHtml(p.question)}</p>
<a class="sheet" href="poster.jpg" aria-label="Open the picture on its own, to zoom in"><img src="poster.jpg" alt="${escapeHtml(posterAlt(p))}" width="${width}" height="${height}"></a>
${downloads(p, '')}
<p>${p.foot ? `${linked(p.foot)}<br>` : ''}${escapeHtml(captureStamp(caps, p.asOf))}</p>
</div></section>`,
  })
}
