import { describe, it, expect } from 'vitest'
import { pluginRestartHint } from './pluginRestart'

describe('pluginRestartHint', () => {
  it('says nothing when no restart is needed', () => {
    expect(pluginRestartHint({ restartRequired: false, runnerRestartRequired: false })).toBeNull()
    expect(pluginRestartHint(null)).toBeNull()
  })
  it('asks for a server restart after updating a loaded plugin', () => {
    expect(pluginRestartHint({ restartRequired: true })).toMatch(/Restart the server/)
    expect(pluginRestartHint({ restartRequired: true })).not.toMatch(/runner/)
  })
  // A backend restart adopts the runner, so a hint naming only the server leaves the runner on the
  // old handler — the new form then drives the old code.
  it('names the task runner when the runner still holds the old handler', () => {
    const h = pluginRestartHint({ restartRequired: true, runnerRestartRequired: true })
    expect(h).toMatch(/Restart the server/)
    expect(h).toMatch(/task runner/)
    expect(pluginRestartHint({ runnerRestartRequired: true })).toMatch(/task runner/)
  })
})
