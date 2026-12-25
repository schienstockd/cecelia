// The browser the repo's page scripts drive: playwright-core (a frontend devDependency) with a SYSTEM
// Chromium — no browser download. CECELIA_CHROMIUM picks the binary (scripts/agent_eval/board_render.py
// reads the same variable). Used by scripts/gui_capture.mjs, scripts/docshots/{capture,compose}.mjs and
// scripts/agent_eval/open_viewers.mjs.

import { execFileSync } from 'node:child_process'
import { createRequire } from 'node:module'
import { existsSync, readFileSync } from 'node:fs'
import { dirname, join, resolve } from 'node:path'
import { fileURLToPath } from 'node:url'

export const repo = resolve(dirname(fileURLToPath(import.meta.url)), '..', '..')
/** Short commit of the checkout, for stamps; '?' outside git. */
export function commit() {
  try { return execFileSync('git', ['-C', repo, 'rev-parse', '--short=9', 'HEAD'], { encoding: 'utf-8' }).trim() } catch { return '?' }
}

/** The newest commit of main this checkout holds, for stamps that outlive the branch: a squash merge drops
 *  the branch's own commits. The checkout's commit when there is no origin/main. */
export function mainCommit() {
  try { return execFileSync('git', ['-C', repo, 'merge-base', 'HEAD', 'origin/main'], { encoding: 'utf-8' }).trim().slice(0, 9) } catch { return commit() }
}

/** The app version as tools outside Julia read it: frontend/package.json, kept in step with
 *  app/Project.toml by a testset (app/src/config.jl → cecelia_version). */
export function version() {
  return JSON.parse(readFileSync(join(repo, 'frontend', 'package.json'), 'utf-8')).version ?? '?'
}

/** The version a screen shows: `0.3.0+` when the checkout is past the released 0.3.0, so a stamp does not
 *  promise that release something only main has. */
export function screenVersion() {
  const v = version()
  const git = (...args) => execFileSync('git', ['-C', repo, ...args], { encoding: 'utf-8', stdio: ['ignore', 'pipe', 'ignore'] }).trim()
  try { return +git('rev-list', '--count', `v${v}..HEAD`) ? `${v}+` : v } catch { return v }   // no such tag: this version is being cut
}

export const { chromium } = createRequire(join(repo, 'frontend', 'package.json'))('playwright-core')

export function findChromium() {
  const c = [process.env.CECELIA_CHROMIUM, '/usr/bin/chromium-browser', '/usr/bin/chromium', '/snap/bin/chromium',
    '/usr/bin/google-chrome', '/Applications/Google Chrome.app/Contents/MacOS/Google Chrome'].filter(Boolean)
  const hit = c.find(p => existsSync(p))
  if (!hit) throw new Error('no Chromium found; set CECELIA_CHROMIUM')
  return hit
}

/** Launch args for a HEADED Chromium the pop-out viewer can draw in. WebGPU works only headed, with
 *  ANGLE on Vulkan (X11 through Xwayland); headless gets no adapter or loses the device
 *  (GUIDE_SCREENSHOTS_PLAN, T3 and *Viewer shot recipe*). Launch it with `launchViewerBrowser`
 *  (hidden_display.mjs), which keeps it off the screen; a visible window goes on a second monitor when
 *  there is one. */
export function viewerArgs({ width, height }, { hidden = false } = {}) {
  return ['--enable-unsafe-webgpu', '--ozone-platform=x11', '--use-angle=vulkan',
    '--enable-features=Vulkan,VulkanFromANGLE,DefaultANGLEVulkan', `--window-size=${width},${height}`,
    ...(hidden ? [] : secondScreen())]
}

/** Put the headed window on a non-primary monitor (`xrandr --listmonitors`), out of the way of whoever
 *  is working on the main one; nothing when there is only one screen or no xrandr. */
function secondScreen() {
  try {
    const m = execFileSync('xrandr', ['--listmonitors'], { encoding: 'utf-8' }).split('\n')
      .map(l => l.match(/^\s*\d+:\s+\+(\*?)\S+\s+\d+\/\d+x\d+\/\d+\+(\d+)\+(\d+)/)).filter(Boolean)
    const other = m.find(x => x[1] !== '*')
    return other ? [`--window-position=${other[2]},${other[3]}`] : []
  } catch { return [] }
}
