#!/usr/bin/env node
//
// Build the posters (user-docs/posters) from their committed images: an A1 and an A3 PDF and a PNG each.
//
//     pixi run doc-posters [-- --only around] [--out DIR] [--html] [--release 0.3.0] [--pdf-only]
//
// Fails a poster whose words do not fit their box, whose arrow label sits on a card, whose text is
// under the smallest size, or whose image is missing (shell.ts → layoutProblems, drawArrows). The version printed on it is
// the one its screens were captured at (user-docs/posters/img/captures.json), not the build's.
// `--release` leaves out what that version does not ship (`Poster.from`); without it every poster is built.
//
// Output (default `docshots-out/posters/`, git-ignored): <id>-a1.pdf, <id>-a3.pdf, <id>.png.
// The site's Posters page builds on `buildPosters` (site.mjs).

import { existsSync, mkdirSync, readFileSync, readdirSync, rmSync, writeFileSync } from 'node:fs'
import { join, resolve } from 'node:path'
import { pathToFileURL } from 'node:url'
import { chromium, findChromium, repo } from '../lib/chromium.mjs'

const dir = join(repo, 'user-docs', 'posters')
const { POSTERS } = await import(pathToFileURL(join(dir, 'index.ts')).href)
const { PAGE, posterHtml, posterShots } = await import(pathToFileURL(join(dir, 'shell.ts')).href)
const { postersOut } = await import(pathToFileURL(join(dir, 'release.ts')).href)

const capsFile = join(dir, 'img', 'captures.json')
const caps = existsSync(capsFile) ? JSON.parse(readFileSync(capsFile, 'utf-8')) : {}

/** The records of the screens a poster shows. */
export const posterCaps = p => posterShots(p).map(s => caps[s])

/** Build `posters` into `out`; true when none has a layout problem. `each(page, poster)` runs on every
 *  finished one, in a page of the same browser. */
export async function buildPosters(posters, out, { html = false, png = true, each } = {}) {
  mkdirSync(out, { recursive: true })
  const files = readdirSync(join(dir, 'img'))
  const browser = await chromium.launch({ executablePath: findChromium(), headless: true })
  let failed = 0
  try {
    for (const p of posters) {
      const images = {}
      for (const s of posterShots(p)) {
        // a poster's shots are light only, and light has no suffix (spec.ts → shotFile)
        const f = files.find(x => x === `${s}.png` || x === `${s}.jpg`)
        if (f && caps[s]) images[s] = { src: pathToFileURL(join(dir, 'img', f)).href, cap: caps[s] }
      }
      const file = join(out, `${p.id}.html`)
      writeFileSync(file, posterHtml(p, images), 'utf-8')
      const page = await browser.newPage({ viewport: PAGE })
      const errors = []
      page.on('pageerror', e => errors.push(e.message))
      await page.goto(pathToFileURL(file).href, { waitUntil: 'load' })
      const problems = [...errors, ...await page.evaluate(() => window.drawPoster())]
      if (png) await page.screenshot({ path: join(out, `${p.id}.png`) })
      for (const [name, w, h] of [['a1', 841, 594], ['a3', 420, 297]])
        await page.pdf({ path: join(out, `${p.id}-${name}.pdf`), width: `${w}mm`, height: `${h}mm`, printBackground: true, pageRanges: '1', scale: (w / 25.4 * 96) / PAGE.width })
      if (each) await each(page, p)
      await page.close()
      if (!html) rmSync(file)
      for (const x of problems) console.error(`  ✗ ${p.id}: ${x}`)
      failed += problems.length ? 1 : 0
      if (!problems.length) console.log(`✓ ${p.id} → ${join(out, p.id)}{-a1.pdf,-a3.pdf${png ? ',.png' : ''}}`)
    }
  } finally {
    await browser.close()
  }
  return !failed
}

/** The posters `release` shows, naming on stderr the ones left out. */
export function shownPosters(release) {
  const shown = postersOut(POSTERS, release)
  for (const p of POSTERS) if (!shown.includes(p)) console.error(`  ${p.id} left out: it needs ${p.from}, this is ${release || 'an unknown version'}`)
  return shown
}

if (process.argv[1] && import.meta.url === pathToFileURL(process.argv[1]).href) {
  const a = { out: join(repo, 'docshots-out', 'posters'), only: '', html: false, png: true, release: null }
  for (let argv = process.argv.slice(2), i = 0; i < argv.length; i++) {
    if (argv[i] === '--html') a.html = true
    else if (argv[i] === '--pdf-only') a.png = false
    else if (argv[i] === '--out') a.out = resolve(argv[++i])
    else if (argv[i] === '--only') a.only = argv[++i]
    else if (argv[i] === '--release') a.release = argv[++i] ?? ''
    else throw new Error(`unknown argument ${argv[i]}`)
  }
  const todo = (a.release === null ? POSTERS : shownPosters(a.release)).filter(p => !a.only || p.id === a.only)
  if (a.only && !todo.length) throw new Error(`no poster "${a.only}" (posters: ${POSTERS.map(p => p.id).join(', ')})`)
  if (!await buildPosters(todo, a.out, a)) process.exitCode = 1
}
