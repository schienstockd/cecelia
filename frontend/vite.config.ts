// defineConfig comes from vitest/config (not vite) so the `test` block below typechecks; the Vite
// build behaviour is identical.
import { existsSync } from 'node:fs'
import { fileURLToPath, URL } from 'node:url'
import { configDefaults, defineConfig } from 'vitest/config'
import vue from '@vitejs/plugin-vue'
import { rangeFillTransform } from './src/utils/rangeFillTransform'
import { createLogger } from 'vite'
import { backendDownNoise } from './src/utils/devProxyNoise'

// Sibling checkout of `~/cc-workspace/feijoa` gets hot-reload from the local source; otherwise
// Vite resolves `feijoa` via node_modules (github:schienstockd/feijoa#main). Note the FOUR levels:
// frontend → cecelia-feijoa → cecelia → cc-workspace → feijoa (the cecelia repo has an inner
// cecelia-feijoa/ dir, so feijoa is three "../" hops away, not two).
// See docs/todo/SKETCH_ENGINE_PLAN.md.
const feijoaSibling = fileURLToPath(new URL('../../../feijoa/src/lib/index.ts', import.meta.url))
const feijoaAlias: Record<string, string> = existsSync(feijoaSibling) ? { feijoa: feijoaSibling } : {}

// A BACKEND RESTART IS NOT AN ERROR HERE — see `src/utils/devProxyNoise.ts` for why, and why the
// filter sits on the LOGGER rather than on a proxy `error` listener (the first attempt did the latter
// and could not work: Vite attaches its own logging listener after ours, and both fire).
//
// Wrapping the logger and not replacing it: `createLogger()` is Vite's own, so `info`/`warn`/`warnOnce`/
// `clearScreen`/`hasErrorLogged` keep their real behaviour and only the one message class changes.
// Vite's proxy handler still answers the request (502 for /api, socket end for /ws), so a `catch` in the
// client runs when it should — that was never the logging's job.
const logger = createLogger()
const printError = logger.error.bind(logger)
logger.error = (msg, opts) => {
  const quiet = backendDownNoise(msg, opts?.error as NodeJS.ErrnoException | undefined)
  if (quiet === null) return printError(msg, opts)
  logger.info(quiet, { timestamp: true })
}

// Ports come from the dev supervisor (`api/dev.jl`), which resolves this user's port slot and passes
// both explicitly — several users can each run Cecelia on one machine (app/src/ports.jl). Standalone
// `pixi run frontend` gets the slot-0 defaults. `strictPort`: on a taken port Vite would otherwise
// quietly move to the next one, which may be another user's slot.
const backendPort = process.env.CECELIA_PORT ?? '8080'
const frontendPort = Number(process.env.CECELIA_FRONTEND_PORT ?? 5173)
// …and the scheme: `api/dev.jl` pins `CECELIA_TLS` for the backend and for us, so the proxy speaks
// whatever the backend serves. `secure: false` — the dev cert is self-signed (api/src/tls.jl).
const backendTls = ['1', 'true', 'yes', 'on'].includes((process.env.CECELIA_TLS ?? '').trim().toLowerCase())
const [httpScheme, wsScheme] = backendTls ? ['https', 'wss'] : ['http', 'ws']

export default defineConfig({
  customLogger: logger,
  // every `<input type="range">` gets `v-range-fill` (the base slider's fill) — see utils/rangeFillTransform.ts
  plugins: [vue({ template: { compilerOptions: { nodeTransforms: [rangeFillTransform] } } })],
  resolve: {
    alias: feijoaAlias,
    // feijoa marks vue as peer; keep a single Vue instance across the two entry points.
    dedupe: ['vue'],
  },
  // Vitest stubs CSS imports to '' by default, which would make the design-token guard in
  // utils/cssTokens.test.ts read an empty style.css and pass vacuously. No Node test mounts components,
  // so processing CSS costs nothing else. `*.browser.test.ts` mount in a real Chromium and run from
  // their own config (`vitest.browser.config.ts`, `npm run test:browser`), never in this Node run.
  // the PDF worker (plots/pdf.worker.ts) lazy-loads pdf-lib — a code-split worker needs ES output
  worker: { format: 'es' },
  test: { css: true, exclude: [...configDefaults.exclude, 'src/**/*.browser.test.ts'] },
  server: {
    host: '127.0.0.1',
    port: frontendPort,
    strictPort: true,
    proxy: {
      '/ws': { target: `${wsScheme}://127.0.0.1:${backendPort}`, ws: true, changeOrigin: false, secure: false },
      '/api': { target: `${httpScheme}://127.0.0.1:${backendPort}`, changeOrigin: false, secure: false },
    },
  },
})
