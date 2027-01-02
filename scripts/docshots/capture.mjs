#!/usr/bin/env node
//
// Capture the user docs' screenshots from a running, ISOLATED Cecelia.
//
//     pixi run doc-shots -- --base http://127.0.0.1:5223 --config-dir <dir> [--only <shot or set id>] [--out DIR]
//
// Each shot (user-docs/shots → `Shot`) runs in a FRESH browser context — in one long session,
// state leaked between pages (screenshots plan, first pass) — once per colour scheme its set names
// (`themes`), at 2× scale: sign in, open the shot's project, focus its image, push its route, run its actions, wait for the page's
// own loading state, then record the box of every anchor it names and screenshot the viewport.
// The crop and the pointer are NOT baked in: compose.mjs (`pixi run doc-images`) draws them from the
// recorded boxes, so the look can change without recapturing.
//
// The run FAILS a shot (and exits non-zero) when:
//   - an anchor it names is missing or invisible (a renamed control, a panel that never opened);
//   - an `expect` label is not in its anchor's text (the page cites a label the app no longer shows);
//     an expect may cite a fixture fact (`{{project.image.<gate>.count}}`), so the number on the page is
//     the number in the pixels;
//   - the cropped area shows a relative time, a date or "ago" that no mask covers (it goes stale on the
//     next capture; the review of the first drafts found "77d" and "12h" baked into the pixels);
//   - a viewer shot's state, read back after it was set, is not the one asked for: another image, plane,
//     channels, outlines or gated populations (each shot starts a fresh context, but the viewer keeps
//     some settings per image, and a click that toggles instead of sets leaves the last shot's state);
//   - it asks for cell-track ribbons and the image has tracks whose population is gone (orphan_tracks.mjs);
//   - the page's colour scheme, read back when the screenshot is taken, is not the one asked for (a
//     profile's own scheme adopted on a reload would otherwise slip one dark shot into a light set).
//
// Output per shot and scheme: <out>/<file> (spec.ts → shotFile: `<id>.png` light, `<id>.dark.png`) and
// the same name with .json (viewport, scale, boxes in CSS px, scheme, commit, time), and per shot set <out>/<set>.facts.json: the fixture's measured numbers.
// Isolated instance only: shots click through the app and opening a project writes. Refuses 8080/5173.
//
// Setting one up: an empty CECELIA_DEV_DIR whose custom.toml already names a projects folder inside it
//     [dirs]
//     projects = "<that dir>/projects"
// then `CECELIA_DEV_DIR=<that dir> CECELIA_PORT_SLOT=5 pixi run dev` (frontend :5223). Without the
// [dirs] entry the first-run screen proposes ~/cecelia-projects — outside the isolated dir.
// Then `pixi run doc-fixture` (fixture.mjs) copies the shot sets' lab images and creates their
// profiles; a shot names those by key, and runs as its `profile` (default: `default`).

import { existsSync, mkdirSync, readFileSync, writeFileSync } from 'node:fs'
import { join, resolve } from 'node:path'
import { pathToFileURL } from 'node:url'
import { chromium, findChromium, mainCommit, repo, screenVersion } from '../lib/chromium.mjs'
import { launchViewerBrowser } from '../lib/hidden_display.mjs'
import { closeDialogs, land, openProject, openViewerWindow, refuseSlotZero, selectProfile, settle, signIn, vue } from '../lib/app_page.mjs'
import { orphanTracksProblem } from './orphan_tracks.mjs'

const dir = join(repo, 'user-docs', 'shots')
const { SHOT_SETS } = await import(pathToFileURL(join(dir, 'index.ts')).href)
const { checkShotSets, fillFacts, FIXTURE_RECORD, isPicture, isPoster, shotFile, shotPicked, shotThemes } = await import(pathToFileURL(join(dir, 'spec.ts')).href)
const { isScreenshotChrome, SCREENSHOT_KEEP } = await import(pathToFileURL(join(repo, 'frontend', 'src', 'utils', 'viewerScreenshot.ts')).href)
const { anchorSelector } = await import(pathToFileURL(join(repo, 'frontend', 'src', 'utils', 'guideAnchor.ts')).href)

const VIEWPORT = { width: 1440, height: 900 }
const SCALE = 2
// Freeze motion and hide what changes on every run: the console rail's last line and unread badge.
const FREEZE = `*,*::before,*::after{animation:none!important;transition:none!important;caret-color:transparent!important}
.console-bar .bar-last,.console-bar .unread-badge{visibility:hidden!important}
.doc-mask,.doc-mask *{color:transparent!important;text-shadow:none!important}`
// Text that goes stale between captures: "12h", "77d", "3 min ago", ISO dates, clock times.
const VOLATILE = /\b\d+\s?(?:s|m|h|d|w|mo|y|min|sec|hrs?)\b|\bago\b|\b\d{4}-\d{2}-\d{2}\b|\b\d{1,2}:\d{2}\b/

function parseArgs(argv) {
  const a = { out: join(repo, 'docshots-out', 'shots'), only: '' }
  for (let i = 0; i < argv.length; i++) {
    const k = argv[i]
    if (k === '--allow-default-ports') { a.allowDefaultPorts = true; continue }
    if (!k.startsWith('--')) throw new Error(`unexpected argument ${k}`)
    a[k.slice(2).replace(/-(\w)/g, (_, c) => c.toUpperCase())] = argv[++i]
  }
  if (!a.base || !a.configDir) throw new Error('need --base URL and --config-dir DIR')
  return a
}

/** Anchor → [Playwright selector, nth]. Same scheme as the guides (`anchorSelector`), plus css: and @@n. */
function selector(anchor) {
  const [a, n] = anchor.split('@@')
  if (a.startsWith('text:')) return [`text=${a.slice(5)}`, Number(n ?? 0)]
  return [a.startsWith('css:') ? a.slice(4) : anchorSelector(a), Number(n ?? 0)]
}
const loc = (page, anchor) => { const [s, n] = selector(anchor); return page.locator(s).nth(n) }

// ── the pop-out viewer ───────────────────────────────────────────────────────────────────────────
// WebGPU draws only in a HEADED Chromium (`viewerArgs`, scripts/lib/chromium.mjs): a shot with `viewer`
// therefore runs in its own headed browser, on a hidden display (`launchViewerBrowser`,
// scripts/lib/hidden_display.mjs). CECELIA_SHOW_VIEWER=1 shows the window, to watch a shot.

/** A partial view for the viewer window showing this image, through the route MCP `set_viewer_view`
 *  uses (the window answers it); the reply is the view as it landed, with the lens. */
const viewRequest = (page, projectUid, imageUid, view) => page.evaluate(async b => {
  const res = await fetch('/api/viewer/view', { method: 'POST', headers: { 'Content-Type': 'application/json' }, body: JSON.stringify(b) })
  return res.json().catch(() => ({}))
}, { projectUid, imageUid, view })

/** Open `image` in the pop-out viewer and bring it to a known state, by the recipe that worked: pause,
 *  a plane with cells, reset view, contrast reset then auto (retried: auto on not-yet-loaded zeros
 *  saturates white), 2 px outlines, Segmentation on. */
async function viewerReady(page, base, projectUid, imageUid, v, problems) {
  await openViewerWindow(page, base, projectUid, imageUid)
  // no lens: the last shot's pin is saved with the image (restored once it is read), and its chip covers
  // the controls; a shot that wants one pins it once the view is set
  await page.locator('[aria-label="View mode"]').waitFor({ state: 'attached', timeout: 90000 })
  await viewRequest(page, projectUid, imageUid, { lens: false })
  // the view, set: one z plane (2D), or the whole stack (3D, which has no plane to pick). Choosing a
  // segment is idempotent. The image is read before the controls exist ("Reading image…").
  await page.locator('[aria-label="View mode"]').getByText(v.volume ? '3D' : '2D', { exact: true }).click({ timeout: 90000 })
  // the mode, as its switch shows it (a single-plane image has no z plane slider to wait for)
  await page.locator('[aria-label="View mode"] .chip.on', { hasText: v.volume ? '3D' : '2D' }).waitFor({ state: 'attached', timeout: 90000 })
  // folded by an earlier shot (`playback: false`), as the profile keeps it: no sliders to set
  const foldedBar = page.locator('[aria-label="Show the playback bar"]')
  if (await foldedBar.count()) await foldedBar.first().click()
  if (v.plane !== undefined) await page.locator('input[aria-label="z plane"]').waitFor({ state: 'attached', timeout: 90000 })
  // in THIS page: a setting written on the main page and navigated away from is not saved yet, and the
  // viewer would read the last shot's value
  await vue(page, (g, o) => {
    const s = g.$pinia._s.get('settings')
    s.viewerLabelContour = o.contour
    // the mask's colour, set every shot (kept in the browser: the last shot's choice would carry)
    s.viewerMaskColour = o.maskColour
    if (o.tail) s.viewerTailLength = o.tail
    // Auto's top percentile (kept in the browser, which each shot starts fresh)
    if (o.top) s.viewerAutoContrastPercent = o.top
    // a track drawn in full, whichever planes it crosses (the default reach is a cell's few planes)
    if (o.tracks) s.viewerTrackZTol = 1000
    // the dots' size is kept per set: the image's set, as the project lists it
    if (o.pointSize && o.setUid) s.setPointSize(o.setUid, o.pointSize)
    // the tracks' colour is kept per set too
    if (o.trackColour && o.setUid) s.setTrackColorMode(o.setUid, o.trackColour)
  }, { contour: v.outlines === false ? 0 : 2, maskColour: v.maskColour ?? 'id', tail: v.tail, tracks: !!v.tracks?.length, top: v.top, pointSize: v.pointSize, trackColour: v.trackColour,
       setUid: v.pointSize || v.trackColour ? (await page.evaluate(async q => (await (await fetch(`/api/images?projectUid=${q.p}`)).json())
         .images?.find(i => i.uid === q.i)?.setUid, { p: projectUid, i: imageUid })) : null })
  await page.waitForTimeout(1500)
  const pause = page.locator('[aria-label="Pause"]')
  if (await pause.count()) await pause.first().click()
  if (v.plane !== undefined) await page.evaluate(p => {
    const inp = document.querySelector('input[aria-label="z plane"]')
    inp.value = String(p); inp.dispatchEvent(new Event('input', { bubbles: true })); inp.dispatchEvent(new Event('change', { bubbles: true }))
  }, v.plane)
  await page.locator('[aria-label="Reset view"]').click()
  if (v.zoom) {
    // wheel steps at a point given as a fraction of the canvas, so the crop shows cells one by one
    const box = await page.locator('canvas').first().boundingBox()
    const [fx, fy] = v.at ?? [0.5, 0.5]
    await page.mouse.move(box.x + fx * box.width, box.y + fy * box.height)
    for (let i = 0; i < v.zoom; i++) { await page.mouse.wheel(0, -240); await page.waitForTimeout(250) }
    await page.waitForLoadState('networkidle', { timeout: 20000 }).catch(() => {})
  }
  // How it looks folds in a narrow window: open it for the channels, fold it again for the picture
  const lookFolded = page.locator('[aria-label="Show how the image looks"]')
  const refold = (await lookFolded.count()) > 0
  if (refold) await lookFolded.first().click()
  const onImageShow = page.locator('[aria-label="Show what is on the image"]')
  if (await onImageShow.count()) await onImageShow.first().click()
  if (!(await page.locator('[aria-label="Auto contrast every channel"]').isVisible()))
    await page.getByText('Channels', { exact: true }).first().click()
  // the Channels section's ⋯ menu holds reset and expand / compact; an item reads what it will do
  const channelMenu = async item => {
    await page.locator('[aria-label="More channel actions"]').click()
    const it = page.locator('.cc-actions-menu [role="menuitem"]', { hasText: item })
    const there = (await it.count()) > 0
    if (there) await it.first().click()
    else await page.keyboard.press('Escape')
    await page.waitForTimeout(300)
    return there
  }
  // the channel cards expanded: Auto is judged by their range readouts, and the lift moves their sliders
  const recompact = await channelMenu('Expand every channel')
  if (v.channels) {
    // exactly these channels on: the rest switched off (AF over everything washes the picture out)
    // only the Channels section's switches: the Segmentation section has "Show <label set>" ones too
    const rows = await page.evaluate(() => {
      const sec = document.querySelector('[aria-label="Auto contrast every channel"]')?.closest('.collapsible-section')
      return [...(sec?.querySelectorAll('input[aria-label^="Show "]') ?? [])]
        .map(el => ({ name: el.getAttribute('aria-label').slice(5), on: el.checked }))
    })
    const missing = v.channels.filter(n => !rows.some(r => r.name === n))
    if (missing.length) throw new Error(`viewer: no channel named ${missing.join(', ')} (has ${rows.map(r => r.name).join(', ')})`)
    for (const r of rows) if (r.on !== v.channels.includes(r.name)) {
      // CcToggle's checkbox is visually hidden under its styled label: click it in the page
      await page.locator('.collapsible-section', { has: page.locator('[aria-label="Auto contrast every channel"]') })
        .locator(`input[aria-label="Show ${r.name}"]`).evaluate(el => el.click())
      await page.waitForTimeout(300)
    }
  }
  // Reset first: the last shot's contrast persists, and Auto is judged against the full range
  if (!(await channelMenu('Reset contrast to full range'))) problems.push('viewer: no "Reset contrast to full range" in the channel menu')
  await page.waitForTimeout(1000)
  // Auto has taken when the channels' range readouts ("0–65.5k") are no longer all the full bit range;
  // pressed before the plane's data is in, it does nothing (dark) or works on zeros (white).
  const ranges = () => page.evaluate(() => [...document.querySelectorAll('span,div')]
    .filter(e => e.children.length === 0 && /^\d[\d.]*k?\s*[–-]\s*\d[\d.]*k?$/.test(e.textContent.trim())).map(e => e.textContent.trim()))
  const full = (await ranges()).join('|')
  let ok = false
  for (let k = 0; k < 8 && !ok; k++) {
    await page.waitForLoadState('networkidle', { timeout: 20000 }).catch(() => {})
    await page.waitForTimeout(2500)
    await page.locator('[aria-label="Auto contrast every channel"]').click()
    await page.waitForTimeout(1500)
    const now = await ranges()
    ok = now.length > 0 && now.join('|') !== full
  }
  if (!ok) problems.push(`viewer: auto contrast did not take (channel ranges still ${full})`)
  if (v.lift) {
    // each shown channel's floor raised by `lift` of its window, through its contrast slider (a card shows
    // the slider expanded only): the 3D view's max over every plane lifts the background above Auto's floor
    const n = await page.evaluate(lift => {
      let n = 0
      for (const card of document.querySelectorAll('.vw-ch')) {
        if (!card.querySelector('input[aria-label^="Show "]')?.checked) continue
        const c = card.querySelector('.rs')?.__vueParentComponent
        if (!c) continue
        c.emit('update:lo', Math.round(c.props.lo + lift * (c.props.hi - c.props.lo))); n++
      }
      return n
    }, v.lift)
    if (!n) problems.push('viewer: no channel contrast slider to lift')
    await page.waitForTimeout(1000)
  }
  // On the image: the mask, each segmentation's tracks and the gated populations, each SET (not
  // toggled: all persist). A segmentation not in use folds away under "n more".
  const seg = v.mask ?? 'cells'
  const want = v.outlines !== false
  const onImage = async (label, on) => {
    const b = page.locator(`[aria-label="${label}"]`).first()
    if (!(await b.count()) && on) await page.getByText(/^\d+ more$/).first().click()
    if (!(await b.count())) { if (on) throw new Error(`viewer: no "${label}" on the image`); return }
    if ((await b.getAttribute('aria-pressed')) !== String(on)) await b.click()
  }
  if (want) await onImage(`Mask of ${seg}`, true)
  // outlines off: no segmentation's mask, not only the named one's
  else for (const l of await page.locator('[aria-label^="Mask of "]').evaluateAll(els => els.map(e => e.getAttribute('aria-label'))))
    await onImage(l, false)
  for (const t of v.tracks ?? []) await onImage(`Tracks of ${t}`, true)
  const gated = page.locator('label', { hasText: /^\s*Gated\s*$/ }).locator('input').first()
  if (await gated.count() && (await gated.isChecked()) !== !!v.gated) await gated.evaluate(el => el.click())
  const clusters = page.locator('label', { hasText: /^\s*Cell clusters\s*$/ }).locator('input').first()
  if (v.clusters && !(await clusters.count())) throw new Error('viewer: no "Cell clusters" on the image')
  if (await clusters.count() && (await clusters.isChecked()) !== !!v.clusters) await clusters.evaluate(el => el.click())
  const ribbons = page.locator('label', { hasText: /^\s*Cell-track ribbons\s*$/ }).locator('input').first()
  if (v.ribbons && !(await ribbons.count())) throw new Error('viewer: no "Cell-track ribbons" on the image')
  if (await ribbons.count() && (await ribbons.isChecked()) !== !!v.ribbons) await ribbons.evaluate(el => el.click())
  // step the plane away and back: reloads the image and label slices, so a mask turned on before its
  // data arrived is drawn (outlines were missing on some runs without it)
  if (v.plane !== undefined) for (const z of [v.plane + 1, v.plane]) {
    await page.evaluate(p => {
      const inp = document.querySelector('input[aria-label="z plane"]')
      inp.value = String(p); inp.dispatchEvent(new Event('input', { bubbles: true })); inp.dispatchEvent(new Event('change', { bubbles: true }))
    }, z)
    await page.waitForLoadState('networkidle', { timeout: 30000 }).catch(() => {})
    await page.waitForTimeout(1500)
  }
  if (v.time !== undefined) {
    // paused again: switching to 2D or a plane can start playback, which moves the timepoint on
    const pause = page.locator('[aria-label="Pause"]')
    if (await pause.count()) await pause.first().click()
    await page.evaluate(t => {
      const inp = document.querySelector('input[aria-label="Timepoint"]')
      inp.value = String(t); inp.dispatchEvent(new Event('input', { bubbles: true })); inp.dispatchEvent(new Event('change', { bubbles: true }))
    }, v.time)
    await page.waitForLoadState('networkidle', { timeout: 30000 }).catch(() => {})
  }
  await page.waitForTimeout(3000)
  // read the state back: what the caption describes is what was set, not what the last shot left
  const got = await page.evaluate(([seg, tracks]) => {
    const sec = document.querySelector('[aria-label="Auto contrast every channel"]')?.closest('.collapsible-section')
    const gated = [...document.querySelectorAll('label')].find(l => /^\s*Gated\s*$/.test(l.textContent))?.querySelector('input')
    const ribbons = [...document.querySelectorAll('label')].find(l => /^\s*Cell-track ribbons\s*$/.test(l.textContent))?.querySelector('input')
    const clusters = [...document.querySelectorAll('label')].find(l => /^\s*Cell clusters\s*$/.test(l.textContent))?.querySelector('input')
    return {
      clusters: clusters ? clusters.checked : null,
      plane: Number(document.querySelector('input[aria-label="z plane"]')?.value),
      channels: [...(sec?.querySelectorAll('input[aria-label^="Show "]') ?? [])].filter(e => e.checked).map(e => e.getAttribute('aria-label').slice(5)),
      mask: document.querySelector(`[aria-label="Mask of ${seg}"]`)?.getAttribute('aria-pressed') === 'true',
      tracks: tracks.filter(t => document.querySelector(`[aria-label="Tracks of ${t}"]`)?.getAttribute('aria-pressed') === 'true'),
      time: Number(document.querySelector('input[aria-label="Timepoint"]')?.value),
      gated: gated ? gated.checked : null,
      ribbons: ribbons ? ribbons.checked : null,
      volume: document.querySelector('[aria-label="View mode"] .chip.on')?.textContent.trim() === '3D',
      text: document.body.innerText,
    }
  }, [seg, v.tracks ?? []])
  if (v.plane !== undefined && got.plane !== v.plane) problems.push(`viewer: on plane ${got.plane}, not ${v.plane}`)
  if (v.channels && [...got.channels].sort().join() !== [...v.channels].sort().join())
    problems.push(`viewer: channels on are ${got.channels.join(', ')}, not ${v.channels.join(', ')}`)
  if (v.tracks && got.tracks.length !== v.tracks.length) problems.push(`viewer: tracks of ${v.tracks.filter(t => !got.tracks.includes(t)).join(', ')} not drawn`)
  if (v.time !== undefined && got.time !== v.time) problems.push(`viewer: at timepoint ${got.time}, not ${v.time}`)
  if (got.mask !== (v.outlines !== false)) problems.push(`viewer: outlines ${got.mask ? 'on' : 'off'}, asked ${v.outlines !== false ? 'on' : 'off'}`)
  if (got.gated === null ? !!v.gated : got.gated !== !!v.gated) problems.push(`viewer: gated populations ${got.gated ? 'shown' : 'hidden'}, asked ${v.gated ? 'shown' : 'hidden'}`)
  if (!!got.clusters !== !!v.clusters) problems.push(`viewer: cell clusters ${got.clusters ? 'shown' : 'hidden'}, asked ${v.clusters ? 'shown' : 'hidden'}`)
  if (!!got.ribbons !== !!v.ribbons) problems.push(`viewer: cell-track ribbons ${got.ribbons ? 'shown' : 'hidden'}, asked ${v.ribbons ? 'shown' : 'hidden'}`)
  // the switch is on whether or not a population owns the tracks
  const orphaned = v.ribbons ? await orphanTracksProblem(page, projectUid, imageUid) : null
  if (orphaned) problems.push(orphaned)
  if (got.volume !== !!v.volume) problems.push(`viewer: in ${got.volume ? '3D' : '2D'}, asked ${v.volume ? '3D' : '2D'}`)
  if (v.name && !got.text.includes(v.name)) problems.push(`viewer: does not show image "${v.name}"`)
  if (recompact || v.compact) await channelMenu('Compact every channel')
  // folded last: a folded box's switches are not on the page, so the state is read back before
  if (refold || v.folded) await page.locator('[aria-label="Fold how the image looks"]').first().click()
  const onImageFold = page.locator('[aria-label="Fold what is on the image"]')
  if (v.folded && await onImageFold.count()) await onImageFold.first().click()
  await page.waitForTimeout(1500)
  const playbackBar = page.locator('[aria-label="Collapse the playback bar"]')
  if (v.playback === false && await playbackBar.count()) await playbackBar.first().click()
  // the window as the picture has it: setting up needs the panels at a height a short one doesn't have
  if (v.windowHeight) await page.setViewportSize({ width: page.viewportSize().width, height: v.windowHeight })
  if (v.edit) await editTracks(page, v.edit)
  if (v.lens || v.camera || v.contrast) {
    // last, once every control has been clicked (the lens's chip sits over the side panel); set through
    // the route MCP set_viewer_view uses, so a shot and an agent place them the same way. The reply
    // is the lens as drawn.
    const view = { ...(v.camera ? { camera: { ...(v.camera.x !== undefined ? { center: [0, v.camera.y, v.camera.x] } : {}), zoom: v.camera.zoom } } : {}),
                   ...(v.contrast ? { layers: Object.fromEntries(Object.entries(v.contrast).map(([ch, cl]) => [ch, { contrast_limits: cl }])) } : {}),
                   ...(v.lens ? { lens: v.lens } : {}) }
    const r = await viewRequest(page, projectUid, imageUid, view)
    if (r?.error || r?.reason) problems.push(`viewer: view not set (${r.error ?? r.reason})`)
    else if (r?.unknown?.length) problems.push(`viewer: no channel ${r.unknown.join(', ')} to set the contrast of`)
    else if (v.lens && !r.lens) problems.push('viewer: no lens pinned')
    else if (v.lens && [...r.lens.channels].sort().join() !== [...v.lens.channels].sort().join())
      problems.push(`viewer: lens shows ${r.lens.channels.join(', ') || 'no channel'}, not ${v.lens.channels.join(', ') || 'none (a spotlight)'}`)
    await page.waitForLoadState('networkidle', { timeout: 30000 }).catch(() => {})
  }
  await page.waitForTimeout(1500)
}

/** Edit → Tracks on a flagged track (`Shot.viewer.edit`), as *Correct tracks* and Next bring a person there. */
async function editTracks(page, e) {
  const flags = loc(page, 'viewer.trackFlags'), bar = loc(page, 'viewer.editBar')
  const open = async track => {
    await vue(page, (g, t) => g.$router.replace({ query: { ...g.$route.query, edit: `tracks-${t}`, track: String(t) } }), track)
    await flags.getByText(/to check| of /).waitFor({ timeout: 30000 })
    await page.locator('.vw-edit-what b', { hasText: `Track ${track}` }).waitFor({ timeout: 30000 })
  }
  await open(e.flag)
  if (!(await bar.getByText('Update measures').count())) {
    await open(e.removed)
    await loc(page, 'viewer.editRow').getByText('Remove track', { exact: true }).click({ timeout: 10000 })
    await bar.getByText('Update measures').waitFor({ timeout: 30000 })
  }
  const total = Number((await flags.innerText()).match(/(\d+)(?: to check|$)/m)?.[1] ?? 0) || 500
  const there = `Track ${e.flag} jumps here`
  let at = false
  for (let i = 0; i < total && !at; i++) {
    await flags.locator('[aria-label="Previous"]').click({ timeout: 10000 })
    await page.waitForTimeout(80)
    at = (await page.locator('.vw-edit-hint').innerText().catch(() => '')).includes(there)
  }
  if (!at) throw new Error(`viewer: no flag that track ${e.flag} jumps`)
  await page.waitForLoadState('networkidle', { timeout: 30000 }).catch(() => {})
}

async function runAction(page, act) {
  if ('click' in act) await loc(page, act.click).click({ timeout: 10000 })
  else if ('fill' in act) await loc(page, act.fill).fill(act.text, { timeout: 10000 })
  else if ('hover' in act) await loc(page, act.hover).hover({ timeout: 10000 })
  else if ('press' in act) await page.keyboard.press(act.press)
  else if ('select' in act) await loc(page, act.select).selectOption({ label: act.option }, { timeout: 10000 })
  else if ('waitFor' in act) await loc(page, act.waitFor).waitFor({ state: 'visible', timeout: 15000 })
  else if ('lasso' in act) {
    const dots = page.locator(selector(act.lasso)[0])
    await dots.first().waitFor({ state: 'visible', timeout: 15000 })
    const b = await dots.evaluateAll(els => {
      const r = els.map(e => e.getBoundingClientRect())
      return [Math.min(...r.map(x => x.left)), Math.min(...r.map(x => x.top)), Math.max(...r.map(x => x.right)), Math.max(...r.map(x => x.bottom))]
    })
    const [l, t, r, d] = [b[0] - 2, b[1] - 4, b[2] + 4, b[3] + 2]
    await page.mouse.move(l, t)
    await page.mouse.down()
    for (const [x, y] of [[r, t], [r, d], [l, d], [l, t]]) await page.mouse.move(x, y, { steps: 8 })
    await page.mouse.up()
  }
  else if ('unpress' in act) {
    const t = loc(page, act.unpress)
    if (/\bcc-btn-on\b/.test((await t.getAttribute('class', { timeout: 10000 })) ?? '')) await t.click({ timeout: 10000 })
  }
  else if ('fold' in act) {
    const t = loc(page, act.fold)
    if (await t.locator('.cs-body').first().isVisible()) await t.locator('.cs-toggle').first().click({ timeout: 10000 })
  }
  else if ('open' in act) {
    const t = loc(page, act.open)
    if ((await t.getAttribute('aria-expanded', { timeout: 10000 })) !== 'true') await t.click({ timeout: 10000 })
  }
  else if ('setting' in act) await vue(page, (g, o) => {
    const s = g.$pinia._s.get('settings')
    if (!(o.setting in s)) throw new Error(`no setting ${o.setting}`)
    s[o.setting] = o.value
  }, act)
  else if ('scroll' in act) await loc(page, act.scroll).evaluate(el => el.scrollIntoView({ block: 'end' }))
  else if ('panel' in act) await page.evaluate(a => {
    // FloatingPanel's own key and shape (components/FloatingPanel.vue → load)
    localStorage.setItem(`cc.floating.${a.panel}`, JSON.stringify({ x: 260, y: a.y ?? 70, w: a.w, h: a.h, collapsed: false, maximised: false }))
  }, act)
  await settle(page, 30000)
}

/** Put a shot's plot panels on their canvas, in the store the page reads (stores/canvasPanels.ts). Plots
 *  Claude added to that canvas count as placed, so the page does not add them over the shot's own. */
async function layCanvas(page, canvas, image) {
  const placed = await vue(page, async (g, key) => {
    const [kind, name] = key.split(':'), set = g.$pinia._s.get('project').sets[0].uid
    if (kind !== 'summary') return []
    const q = new URLSearchParams({ projectUid: g.$pinia._s.get('project').loadedProjectUid, setUid: set, page: name })
    return ((await (await fetch(`/api/canvas/units?${q}`)).json()).units ?? []).map(u => u.id)
  }, canvas.key)
  await vue(page, (g, cv) => {
    const store = g.$pinia._s.get('canvasPanels')
    const key = cv.key.includes('{image}') ? cv.key.replace('{image}', cv.image) : `${cv.key}:${g.$pinia._s.get('project').sets[0].uid}`
    const GAP = 16, ROW = 1550, TOOLBAR = 80   // a panel with a toolbar stands taller than its own height
    store.drop(key)
    let x = GAP, y = GAP, rowH = 0
    const panels = cv.panels.map((p, i) => {
      if (x + p.w > ROW) { x = GAP; y += rowH + TOOLBAR + GAP; rowH = 0 }
      store.setGeom(`${key}:${i + 1}`, { x: p.x ?? x, y: p.y ?? y, w: p.w, h: p.h })
      x += p.w + GAP; rowH = Math.max(rowH, p.h)
      return { id: i + 1, arrange: null, state: p.state }
    })
    store.entries[key] = { panels, activeId: 0, nextId: panels.length, arrangeSeq: 0,
      shared: { compareAttr: '', compareAttr2: '', attrOrder: {}, sel: [], designApplied: true, defaultsSeeded: true, showManager: false, vis: cv.panels[0].state.vis, agentPlaced: cv.placed, ...cv.shared } }
  }, { ...canvas, image, placed })
}

/** Export the open board through its menu and show the file it made, an SVG, on its own. */
async function showExported(page, item) {
  await page.evaluate(() => {
    const make = URL.createObjectURL
    URL.createObjectURL = b => { if (b instanceof Blob && b.type.startsWith('image/svg')) window.__exported = b; return make.call(URL, b) }
  })
  await loc(page, 'board.export').click({ timeout: 10000 })
  await page.getByRole('menuitem', { name: item, exact: true }).click({ timeout: 10000 })
  await page.waitForFunction(() => window.__exported, null, { timeout: 60000 })
  const svg = await page.evaluate(() => window.__exported.text())
  await page.evaluate(s => { document.body.innerHTML = s; document.querySelectorAll('metadata').forEach(m => m.remove()); document.body.style.cssText = 'margin:0;background:#fff' }, svg)
}

/** Every control a reader sees on the page, and whether something clips it (runs in the page). */
function pageControls() {
  const out = []
  for (const el of document.querySelectorAll('button,input,select,textarea,a[href],[role="tab"],[role="menuitem"]')) {
    const r = el.getBoundingClientRect(), st = getComputedStyle(el)
    // a styled toggle's own checkbox is hidden under its label
    if (r.width < 8 || r.height < 8 || st.visibility === 'hidden' || Number(st.opacity) === 0) continue
    let [l, t, rt, b] = [Math.max(0, r.left), Math.max(0, r.top), Math.min(innerWidth, r.right), Math.min(innerHeight, r.bottom)]
    for (let p = el.parentElement; p && p !== document.body; p = p.parentElement) {
      const s = getComputedStyle(p)
      if (s.overflowX === 'visible' && s.overflowY === 'visible') continue
      const q = p.getBoundingClientRect()
      l = Math.max(l, q.left); t = Math.max(t, q.top); rt = Math.min(rt, q.right); b = Math.min(b, q.bottom)
    }
    if (rt - l <= 2 || b - t <= 2) continue                       // scrolled or folded away
    const at = document.elementFromPoint((l + rt) / 2, (t + b) / 2)
    if (at && !el.contains(at) && !at.contains(el)) continue      // under another panel
    out.push({ name: (el.getAttribute('aria-label') || el.innerText || el.placeholder || el.tagName).trim().replace(/\s+/g, ' ').slice(0, 40),
      x: r.x, y: r.y, width: r.width, height: r.height, clipped: rt - l < r.width - 2 || b - t < r.height - 2 })
  }
  return out
}

/** What covers the middle of a cropped element, or '' (runs in the page). Another mark of the same plot does not. */
function coveredBy(el) {
  const r = el.getBoundingClientRect(), [x, y] = [r.x + r.width / 2, r.y + r.height / 2]
  if (x < 0 || y < 0 || x > innerWidth || y > innerHeight) return 'the edge of the window'
  const seen = e => { for (let p = e; p; p = p.parentElement) if (Number(getComputedStyle(p).opacity) === 0) return false; return true }   // hover-only chrome is not
  const at = document.elementsFromPoint(x, y).find(seen), own = el.closest('svg') ?? el
  return !at || own.contains(at) || at.contains(el) ? '' : `<${at.tagName.toLowerCase()} class="${at.getAttribute('class') ?? ''}">`
}

async function capture(browser, a, shot, fixture, out, b, theme) {
  const vp = { width: shot.windowWidth ?? VIEWPORT.width, height: shot.height ?? VIEWPORT.height }
  const ctx = await browser.newContext({ viewport: vp, deviceScaleFactor: SCALE })
  const errors = []
  const tab = async () => {
    const p = await ctx.newPage()
    p.on('pageerror', e => errors.push(String(e).slice(0, 200)))
    return p
  }
  let page = await tab()
  const problems = []
  try {
    await signIn(page, a.base, a.configDir)
    await selectProfile(page, shot.profile ?? 'default')
    await closeDialogs(page)
    await vue(page, (g, t) => { const s = g.$pinia._s.get('settings'); s.colourScheme = t; s.plotsMaximised = false; s.kiwiOpen = false
      // saved with the profile, so an earlier shot's choice would carry
      s.sidebarCollapsed = false; s.chainPaletteCollapsed = false; s.tasksShowHistory = false }, theme)
    const proj = shot.project ? fixture?.projects[shot.project] : null
    if (shot.project && !proj) throw new Error(`fixture project "${shot.project}" is not set up: run pixi run doc-fixture`)
    if (proj) await openProject(page, proj.uid)
    const image = shot.image ? proj.images[shot.image] : null
    if (shot.canvas) await layCanvas(page, shot.canvas, image)
    if (shot.stored) await page.evaluate(o => { for (const k in o) localStorage.setItem(k, o[k]) }, shot.stored)
    // the name the instance shows, as doc-fixture measured it (the spec's is what a copy is renamed to)
    const name = shot.image ? fixture?.facts?.[`${shot.project}.${shot.image}.name`] ?? b.fixture.projects[shot.project].images[shot.image] : undefined
    const act = async () => { for (const x of shot.actions ?? []) await runAction(page, x) }
    if (shot.route) await land(page, shot.route, shot.scope ?? '', image ? [image] : [])
    if (shot.viewer) {
      // picked on the page, shown in the viewer: its own window, as leaving the page drops what was picked
      if (shot.route) { await closeDialogs(page); await act(); page = await tab() }
      await viewerReady(page, a.base, proj.uid, image, { ...shot.viewer, name }, problems)
    } else if (!shot.route) await settle(page)
    Object.assign(vp, page.viewportSize())
    await closeDialogs(page)
    if (!(shot.viewer && shot.route)) await act()
    await settle(page, 60000)            // what the last action or the landing started (a plot loading)
    if (shot.exported) await showExported(page, shot.exported)
    await page.addStyleTag({ content: FREEZE })

    for (const m of shot.masks ?? []) await loc(page, m).evaluate(el => el.classList.add('doc-mask')).catch(() => problems.push(`mask ${m} not found`))
    for (const r of shot.recorded ?? []) await loc(page, r).evaluate(el => el.classList.add('doc-recorded')).catch(() => problems.push(`${r} not found`))
    const named = [...new Set([...shot.crop, ...(shot.marks ?? []), ...(shot.point ? [shot.point.anchor] : []), ...(shot.expect ?? []).map(e => e.anchor)])]
    const boxes = {}
    for (const an of named) {
      const box = await loc(page, an).boundingBox({ timeout: 3000 }).catch(() => null)
      if (!box || box.width === 0 || box.height === 0) problems.push(`anchor ${an} is missing or not visible`)
      else boxes[an] = box
      const over = box && isPoster(b) && shot.crop.includes(an) ? await loc(page, an).evaluate(coveredBy) : ''
      if (over) problems.push(`${an} is hidden behind ${over}: make the window or the plot fit`)
    }
    for (const e of shot.expect ?? []) {
      if (!e.text) continue   // the control itself, checked with the other anchors above
      const want = fillFacts(e.text, fixture?.facts ?? {})
      if (want.missing.length) { problems.push(`expect cites ${want.missing.join(', ')}, which the fixture did not measure: run pixi run doc-fixture`); continue }
      // the app's label as written (textContent) or as shown (innerText: CSS may upper-case it)
      const text = await loc(page, e.anchor).evaluate(el => `${el.innerText}\n${el.textContent}`, null, { timeout: 2000 }).catch(() => '')
      if (!text.includes(want.text)) problems.push(`"${want.text}" not in ${e.anchor} (it reads "${text.replace(/\s+/g, ' ').slice(0, 80)}")`)
    }
    for (const an of shot.crop) {
      const text = await loc(page, an).evaluate(el => {
        // text of the anchor minus anything masked
        const c = el.cloneNode(true); c.querySelectorAll('.doc-mask,.doc-recorded').forEach(x => x.remove())
        return el.classList.contains('doc-mask') ? '' : c.innerText ?? c.textContent ?? ''
      }).catch(() => '')
      const shown = (shot.stable ?? []).reduce((t, x) => t.split(fillFacts(x, fixture?.facts ?? {}).text).join(' '), text)
      const hit = shown.match(VOLATILE)
      if (hit) problems.push(`${an} shows "${hit[0]}", which changes between captures: mask it or crop it out`)
    }
    // a picture of the image is the image as Save PNG has it: the canvas wrap's chrome (playback bar,
    // minimap, the On the image panel) hidden by the app's own rule (utils/viewerScreenshot.ts →
    // isScreenshotChrome; the function itself, sent into the page, so the two can never disagree). A
    // shot of the whole viewer window keeps it: the chrome is what it shows.
    if (isPicture(shot)) await page.evaluate(([src, keep]) => {
      const chrome = (0, eval)(`(() => { const SCREENSHOT_KEEP = ${JSON.stringify(keep)}; return (${src}) })()`)
      const c = document.querySelector('canvas'), host = c?.parentElement
      for (const el of host?.children ?? []) if (chrome(el, host, c)) el.style.visibility = 'hidden'
    }, [isScreenshotChrome.toString(), SCREENSHOT_KEEP])
    await page.mouse.move(vp.width - 2, vp.height - 2)   // park the mouse: no stray hover
    await page.evaluate(() => document.activeElement?.blur?.())   // nor the focus ring of the last control clicked
    await page.waitForTimeout(200)
    // the scheme the pixels are in, read off the page (utils/colourScheme.ts: dark is no attribute)
    const shown = await page.evaluate(() => document.documentElement.dataset.theme ?? 'dark')
    if (shown !== theme) throw new Error(`the page is in the ${shown} scheme, not ${theme}`)
    const controls = isPoster(b) ? await page.evaluate(pageControls) : undefined
    const file = shotFile(shot.id, theme)
    // the pixels once they stop changing: the viewer's histograms and loaded-range strip fill in as data
    // streams, and a capture taken mid-way differs on the next run (a new image in git for nothing)
    let shot_ = await page.screenshot(), still = false
    for (let i = 0; i < 20 && !still; i++) {
      await page.waitForTimeout(500)
      const next = await page.screenshot()
      still = next.equals(shot_)
      shot_ = next
    }
    if (!still) problems.push('the page kept changing for 10 s: an animation or a spinner is in the crop')
    writeFileSync(join(out, file), shot_)
    writeFileSync(join(out, file.replace(/\.png$/, '.json')), JSON.stringify({
      id: shot.id, viewport: vp, scale: SCALE, boxes, point: shot.point ?? null, crop: shot.crop, theme, controls,
      version: screenVersion(), commit: mainCommit(), capturedAt: new Date().toISOString(), pageErrors: errors,
    }, null, 1))
  } catch (e) {
    problems.push(String(e.message ?? e).split('\n')[0].slice(0, 240))
  } finally {
    // what the shot saw when it failed, to diagnose without rerunning headed
    if (problems.length) await page.screenshot({ path: join(out, shotFile(shot.id, theme).replace(/\.png$/, '.fail.png')) }).catch(() => {})
    await ctx.close()
  }
  return problems
}

async function main() {
  const a = parseArgs(process.argv.slice(2))
  refuseSlotZero(a.base, a.allowDefaultPorts)
  const issues = checkShotSets(SHOT_SETS)
  if (issues.length) { for (const i of issues) console.error(`✗ ${i.set}: ${i.problem}`); process.exit(1) }
  const shots = SHOT_SETS.flatMap(b => b.shots.filter(s => shotPicked(b, s, a.only)).map(s => [b, s]))
  const recordPath = join(a.configDir, FIXTURE_RECORD)
  const record = existsSync(recordPath) ? JSON.parse(readFileSync(recordPath, 'utf8')) : {}
  if (shots.length === 0) throw new Error(a.only ? `no shot or set "${a.only}"` : 'no set defines a shot')
  const out = resolve(a.out)
  mkdirSync(out, { recursive: true })
  const browser = await chromium.launch({ executablePath: findChromium(), headless: true })
  // only when a shot needs it: it starts a display of its own
  const headed = shots.some(([, s]) => s.viewer)
    ? await launchViewerBrowser(VIEWPORT) : null
  let failed = 0
  // the fixture's numbers, beside the shots they were checked against: compose and the page generators read these
  for (const b of new Set(shots.map(([bk]) => bk))) {
    if (!record[b.id]?.facts) continue
    // only the projects the set names now: the record may hold a project the set has since dropped
    const keep = Object.keys(b.fixture.projects ?? {})
    const facts = Object.fromEntries(Object.entries(record[b.id].facts).filter(([k]) => keep.includes(k.split('.')[0])))
    record[b.id] = { ...record[b.id], facts }   // and the shots' label checks see the same facts
    writeFileSync(join(out, `${b.id}.facts.json`), JSON.stringify(facts, null, 1))
  }
  try {
    for (const [b, s] of shots) for (const theme of shotThemes(b, s)) {
      const problems = await capture(s.viewer ? headed : browser, a, s, record[b.id], out, b, theme)
      if (problems.length) { failed++; console.log(`✗ ${s.id} (${theme})\n${problems.map(p => `    ${p}`).join('\n')}`) }
      else console.log(`✓ ${s.id} (${theme})`)
    }
  } finally {
    await browser.close()
    await headed?.close()
  }
  const n = shots.reduce((k, [b, s]) => k + shotThemes(b, s).length, 0)
  console.log(`${n - failed}/${n} shots → ${out}`)
  if (failed) process.exit(1)
}

main().catch(e => { console.error(`doc-shots: ${e.message}`); process.exit(1) })
