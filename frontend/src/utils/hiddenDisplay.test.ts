// @vitest-environment node
// scripts/lib/hidden_display.mjs: a viewer capture never opens a window on the user's screen unasked.
import { afterEach, beforeEach, expect, it, vi } from 'vitest'
import { chromium, repo } from '../../../scripts/lib/chromium.mjs'
import { launchViewerBrowser } from '../../../scripts/lib/hidden_display.mjs'

const VIEWPORT = { width: 800, height: 600 }
const launch = vi.spyOn(chromium, 'launch')

beforeEach(() => {
  launch.mockReset().mockResolvedValue({} as never)
  vi.stubEnv('CECELIA_CHROMIUM', `${repo}/pixi.toml`)   // any file that exists: nothing is launched
  vi.stubEnv('PATH', '')                             // no GNOME Shell to be found
  vi.stubEnv('CECELIA_SHOW_VIEWER', '')
})
afterEach(() => { vi.unstubAllEnvs() })

it('fails, naming the way to a visible window, when no hidden display can start', async () => {
  await expect(launchViewerBrowser(VIEWPORT, 'linux')).rejects.toThrow(/CECELIA_SHOW_VIEWER=1/)
  expect(launch).not.toHaveBeenCalled()
})

it('opens a visible window when asked for one', async () => {
  vi.stubEnv('CECELIA_SHOW_VIEWER', '1')
  await launchViewerBrowser(VIEWPORT, 'linux')
  expect(launch).toHaveBeenCalledOnce()
})
