#!/usr/bin/env node
//
// Build the whole public site (site/README.md): the main page with its images, and the Posters page with the
// short movies, one page per poster, their PDFs, pictures and link previews.
//
//     pixi run doc-site -- --release "$(gh release view --json tagName -q .tagName)" [--out DIR]
//
// `--release` = the latest published version. A poster that shows something newer (`Poster.from`) is left out, and
// so is every such poster when the version is empty or missing. `--all` shows them, for looking at locally.
//
// Output (default `docshots-out/site/`, git-ignored, replaced on every build). `.github/workflows/pages.yml` publishes it.

import { copyFileSync, mkdirSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs'
import { join, resolve } from 'node:path'
import { pathToFileURL } from 'node:url'
import { repo } from '../lib/chromium.mjs'
import { buildPosters, posterCaps, shownPosters } from './posters.mjs'

const load = (...path) => import(pathToFileURL(join(repo, 'user-docs', ...path)).href)
const { POSTERS } = await load('posters', 'index.ts')
const { PICTURES, postersIndexHtml, posterPageHtml, siteParts } = await load('posters', 'page.ts')
const { MOVIES } = await load('movies', 'index.ts')

/** Files the main page shows, from where they are kept. */
const ASSETS = ['user-docs/images/readme-lens.jpg', 'user-docs/images/readme-viewer.jpg', 'frontend/public/feijoa.svg']

const a = { out: join(repo, 'docshots-out', 'site'), release: '', all: false }
for (let argv = process.argv.slice(2), i = 0; i < argv.length; i++) {
  if (argv[i] === '--all') a.all = true
  else if (argv[i] === '--out') a.out = resolve(argv[++i])
  else if (argv[i] === '--release') a.release = argv[++i] ?? ''
  else throw new Error(`unknown argument ${argv[i]}`)
}

const posters = a.all ? POSTERS : shownPosters(a.release)
const root = join(a.out, 'posters')
// only what a build writes: --out may be a folder that holds something else
for (const d of [root, join(a.out, 'assets')]) rmSync(d, { recursive: true, force: true })
for (const d of [join(a.out, 'assets'), join(root, 'movies')]) mkdirSync(d, { recursive: true })
// what Chromium opens stays in the repo: a snap one cannot read /tmp, wherever --out is
mkdirSync(join(repo, 'docshots-out'), { recursive: true })
const work = mkdtempSync(join(repo, 'docshots-out', 'site-build-'))

const index = readFileSync(join(repo, 'site', 'index.html'), 'utf-8')
writeFileSync(join(a.out, 'index.html'), index, 'utf-8')
for (const f of ASSETS) copyFileSync(join(repo, f), join(a.out, 'assets', f.split('/').pop()))
for (const m of MOVIES) for (const ext of ['mp4', 'jpg']) copyFileSync(join(repo, 'user-docs', 'movies', `${m.id}.${ext}`), join(root, 'movies', `${m.id}.${ext}`))

/** The poster's PNG at each size the pages use: the whole poster on its own paper colour, never cropped. */
async function pictures(page, p) {
  const file = join(work, `${p.id}-picture.html`)
  writeFileSync(file, `<!DOCTYPE html><style>body{margin:0;background:#f7f6f0}img{display:block;width:100vw;height:100vh;object-fit:contain}</style><img src="${p.id}.png">`, 'utf-8')
  await page.goto(pathToFileURL(file).href, { waitUntil: 'load' })
  for (const [name, size] of Object.entries(PICTURES)) {
    await page.setViewportSize(size)
    await page.screenshot({ path: join(root, p.id, `${name}.jpg`), type: 'jpeg', quality: 85 })
  }
}

const site = siteParts(index)
for (const p of posters) mkdirSync(join(root, p.id), { recursive: true })
let ok = false
try {
  ok = await buildPosters(posters, work, { each: pictures })
  for (const p of posters) for (const size of ['a1', 'a3']) copyFileSync(join(work, `${p.id}-${size}.pdf`), join(root, p.id, `${p.id}-${size}.pdf`))
} finally {
  rmSync(work, { recursive: true, force: true })
}
for (const p of posters) writeFileSync(join(root, p.id, 'index.html'), posterPageHtml(site, p, posterCaps(p)), 'utf-8')
writeFileSync(join(root, 'index.html'), postersIndexHtml(site, posters, MOVIES, posterCaps), 'utf-8')
if (ok) console.log(`✓ site → ${a.out} (${posters.length} of ${POSTERS.length} posters, ${MOVIES.length} movies)`)
else process.exitCode = 1
