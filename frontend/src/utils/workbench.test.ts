import { describe, it, expect } from 'vitest'
import { workbenchCanvasKey, workbenchCaptureSet, WORKBENCH_TAG } from './workbench'
import { moduleRouteFor } from './moduleRoute'

describe('workbench keys', () => {
  it('the canvas key is a summary key filed under the set, so canvasPanels saves it', () => {
    expect(workbenchCanvasKey('S1')).toBe('summary:workbench:S1')
    expect(workbenchCanvasKey('S1').split(':')[2]).toBe('S1')       // objectOf takes the 3rd segment
  })

  it('a reopen routes back to the Workbench', () => {
    expect(moduleRouteFor(WORKBENCH_TAG)).toBe('/workbench')
  })

  it('reads the set a Workbench capture was shared from, and nothing from another page', () => {
    const env = (params: Record<string, unknown>) => ({ address: { plotSpec: { specId: 'multi-panel', params } } })
    expect(workbenchCaptureSet(env({ module: 'workbench', setUid: 'S1' }))).toBe('S1')
    expect(workbenchCaptureSet(env({ module: 'phenotype', setUid: 'S1' }))).toBeNull()
    expect(workbenchCaptureSet(env({ module: 'workbench' }))).toBeNull()
    expect(workbenchCaptureSet({ address: null })).toBeNull()
  })
})
