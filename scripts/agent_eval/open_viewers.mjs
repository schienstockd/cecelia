// The app's windows an agent run's viewer tools answer through, held open while the agent runs
// (docs/todo/RECIPE_AGENT_RUNS_PLAN.md Decision 7): a MAIN window on the copy project (it answers
// `open_in_viewer`; a pop-out never does) and one pop-out viewer per image (`set_viewer_view` and
// `seek_roi` answer `no_viewer` unless a window shows that exact image). `run_app.py --viewers` starts
// this between building the copy and launching the agent, and stops it after.
//
//     node scripts/agent_eval/open_viewers.mjs --base http://127.0.0.1:8085 --config-dir <dev dir> \
//         --project <copy uid> --image <uid> [--image <uid> …]
//
// Prints ONE JSON line once every window has loaded or failed — {"main": true | why, "opened": [uid…],
// "failed": {uid: why}} — then keeps the windows open until SIGTERM or stdin closes. Headed (WebGPU needs a display):
// `viewerArgs`, the docshots recipe. Isolated instance only: `refuseSlotZero`.

import { chromium, findChromium, viewerArgs } from '../lib/chromium.mjs'
import { closeDialogs, openProject, openViewerWindow, refuseSlotZero, signIn } from '../lib/app_page.mjs'

const VIEWPORT = { width: 1280, height: 800 }

function parseArgs(argv) {
  const a = { images: [] }
  for (let i = 0; i < argv.length; i++) {
    const k = argv[i], v = argv[i + 1]
    if (k === '--base') { a.base = v; i++ } else if (k === '--config-dir') { a.configDir = v; i++ }
    else if (k === '--project') { a.project = v; i++ } else if (k === '--image') { a.images.push(v); i++ }
    else throw new Error(`unknown argument ${k}`)
  }
  if (!a.base || !a.configDir || !a.project || !a.images.length)
    throw new Error('needs --base, --config-dir, --project and at least one --image')
  return a
}

/** Open `image` in a pop-out viewer page; resolves once its controls exist, throws why it could not. */
async function openOne(ctx, base, project, image) {
  const page = await ctx.newPage()
  await openViewerWindow(page, base, project, image)
  await page.locator('[aria-label="View mode"]').waitFor({ state: 'attached', timeout: 120000 })
}

async function main() {
  const a = parseArgs(process.argv.slice(2))
  refuseSlotZero(a.base)
  const browser = await chromium.launch({ executablePath: findChromium(), headless: false, args: viewerArgs(VIEWPORT) })
  const stop = async () => { await browser.close().catch(() => {}); process.exit(0) }
  process.on('SIGTERM', stop)
  process.stdin.on('end', stop)
  process.stdin.resume()
  const ctx = await browser.newContext({ viewport: VIEWPORT })
  // the main window: signed in, on the copy project, kept open
  const main = await ctx.newPage()
  await signIn(main, a.base, a.configDir)
  let mainOk = true
  try { await closeDialogs(main); await openProject(main, a.project) } catch (e) { mainOk = String(e.message ?? e) }
  const opened = [], failed = {}
  for (const im of a.images) {
    try { await openOne(ctx, a.base, a.project, im); opened.push(im) } catch (e) { failed[im] = String(e.message ?? e) }
  }
  process.stdout.write(JSON.stringify({ main: mainOk, opened, failed }) + '\n')
}

main().catch(e => { process.stdout.write(JSON.stringify({ opened: [], error: String(e.message ?? e) }) + '\n'); process.exit(1) })
