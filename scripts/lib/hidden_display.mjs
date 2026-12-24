// A display nobody sees, for the browser windows WebGPU needs (`viewerArgs`, chromium.mjs): on the
// workstation's own screen each one takes the focus from whoever is working. On Linux a headless GNOME
// Shell with a virtual monitor runs on a private session bus and runtime dir, and a private Xwayland
// inside it is the X display Chromium draws to, on the real GPU. Used by scripts/docshots/capture.mjs
// and scripts/agent_eval/open_viewers.mjs through `launchViewerBrowser`.
//
// Why two servers: GNOME Shell starts its own Xwayland services through systemd, which a private bus does
// not have, and X clients then hang.

import { execFileSync, spawn } from 'node:child_process'
import { chmodSync, mkdtempSync, writeFileSync } from 'node:fs'
import { tmpdir } from 'node:os'
import { join } from 'node:path'
import { chromium, findChromium, viewerArgs } from './chromium.mjs'

const SCREEN = '1920x1200'
const START_S = 20

// A bus with no service files: on the user's own, the shell would start their file manager, calendar, ….
const BUS = `<busconfig><type>session</type><listen>unix:tmpdir=/tmp</listen>
<policy context="default"><allow send_destination="*" eavesdrop="true"/><allow eavesdrop="true"/><allow own="*"/></policy></busconfig>`

// Runs until stdin closes, so the display ends, and its folder goes, even when this process is killed.
// Prints the display number.
const RUN = `
dbus-run-session --config-file="$XDG_RUNTIME_DIR/bus.conf" -- \\
  gnome-shell --headless --no-x11 --virtual-monitor ${SCREEN} --wayland-display hidden </dev/null >&2 & shell=$!
xw=
end() { trap - EXIT TERM INT HUP; kill $xw 2>/dev/null; pkill -TERM -P $shell 2>/dev/null; kill $shell 2>/dev/null; wait; rm -rf "$XDG_RUNTIME_DIR"; }
trap 'end; exit' EXIT TERM INT HUP
i=0
while [ ! -S "$XDG_RUNTIME_DIR/hidden" ]; do
  kill -0 $shell 2>/dev/null && [ $i -lt ${START_S * 10} ] || exit 1
  i=$((i+1)); sleep 0.1
done
WAYLAND_DISPLAY=hidden Xwayland -displayfd 3 -geometry ${SCREEN} -noreset 3>&1 </dev/null >&2 & xw=$!
cat >/dev/null`

/** Start a hidden display. Resolves to its X display (":3") and `stop`; throws why it could not start. */
export async function hiddenDisplay() {
  for (const bin of ['gnome-shell', 'Xwayland', 'dbus-run-session', 'pkill']) {
    try { execFileSync('which', [bin], { stdio: 'ignore' }) } catch { throw new Error(`${bin} is not installed`) }
  }
  const dir = mkdtempSync(join(tmpdir(), 'cc-display-'))
  chmodSync(dir, 0o700)
  writeFileSync(join(dir, 'bus.conf'), BUS)
  // GSETTINGS_BACKEND + the plain session mode: none of the user's desktop settings or extensions
  const env = { ...process.env, XDG_RUNTIME_DIR: dir, GSETTINGS_BACKEND: 'memory', GNOME_SHELL_SESSION_MODE: 'gnome' }
  for (const k of ['DISPLAY', 'WAYLAND_DISPLAY', 'XAUTHORITY', 'DBUS_SESSION_BUS_ADDRESS']) delete env[k]
  // its own process group: Ctrl-C reaches this process, which closes the browser before the display
  const proc = spawn('sh', ['-c', RUN], { env, stdio: ['pipe', 'pipe', 'pipe'], detached: true })
  let log = ''
  proc.stderr.on('data', d => { log = (log + d).slice(-4000) })
  proc.stdin.on('error', () => {})
  const gone = new Promise(r => proc.once('close', r))
  const stop = async () => { proc.stdin.end(); await gone }
  let timer
  const n = await Promise.race([
    new Promise(r => { let s = ''; proc.stdout.on('data', d => { s += d; if (/^\d+\n/.test(s)) r(s.trim()) }) }),
    gone.then(() => null),
    new Promise(r => { timer = setTimeout(r, (START_S + 5) * 1000, null) }),
  ])
  clearTimeout(timer)
  if (n === null) { await stop(); throw new Error(`it did not start:\n${log.trim().split('\n').slice(-6).join('\n')}`) }
  return { display: `:${n}`, stop }
}

/** Launch the headed Chromium the pop-out viewer can draw in, on a hidden display on Linux. It never falls
 *  back to the screen: CECELIA_SHOW_VIEWER=1 asks for a visible window (to watch a shot, or where there is
 *  no GNOME Shell). Closing the browser ends the display. */
export async function launchViewerBrowser(viewport, platform = process.platform) {
  const launch = (hidden, env) => chromium.launch({ executablePath: findChromium(), headless: false, args: viewerArgs(viewport, { hidden }), env })
  if (platform !== 'linux' || process.env.CECELIA_SHOW_VIEWER === '1') return launch(false, process.env)
  let screen
  try { screen = await hiddenDisplay() } catch (e) {
    throw new Error(`no hidden display for the viewer: ${e.message}\nCECELIA_SHOW_VIEWER=1 opens it on your screen instead`)
  }
  // Chromium keeps the user's bus and runtime dir (the snap needs them); only its display changes
  const env = { ...process.env, DISPLAY: screen.display }
  delete env.WAYLAND_DISPLAY
  delete env.XAUTHORITY
  let browser
  try { browser = await launch(true, env) } catch (e) { await screen.stop(); throw e }
  const close = browser.close.bind(browser)
  browser.close = async (...a) => { try { await close(...a) } finally { await screen.stop() } }
  return browser
}
