import { describe, it, expect } from 'vitest'
import { viewerWindowQuery } from './viewerWindow'
import viewerWindowSrc from '../modules/ViewerWindow.vue?raw'

describe('viewerWindowQuery', () => {
  it('carries only identity — project, image, optional version', () => {
    // A pop-out is a fresh app instance with no project open. The window used to carry `set=` and
    // `name=` too; both moved to /api/viewer/meta (2026-08-28) — the server already knows them.
    expect(viewerWindowQuery({
      projectUid: 'zolIMa', imageUid: 'fXgbTl', valueName: 'driftCorrected',
    })).toBe('project=zolIMa&image=fXgbTl&valueName=driftCorrected')
  })

  it('omits an unspecified version rather than sending it empty', () => {
    // `valueName=` empty would echo back through `resolve_image_version` as an explicit empty
    // string; that's not the same as "server, pick the active version".
    expect(viewerWindowQuery({ projectUid: 'p', imageUid: 'i' })).toBe('project=p&image=i')
    expect(viewerWindowQuery({ projectUid: 'p', imageUid: 'i', valueName: '' }))
      .toBe('project=p&image=i')
  })
})

// The viewer window is being split into `useVw*` composables (docs/todo/VIEWER_SPLIT_PLAN.md). This
// ceiling keeps the split from being eaten by growth: each slice lowers it. Over the ceiling? Put the
// new code in the composable that owns its concern, not here — don't raise the number.
const VIEWER_WINDOW_MAX_LINES = 6150

describe('ViewerWindow.vue size', () => {
  it(`stays under ${VIEWER_WINDOW_MAX_LINES} lines`, () => {
    expect(viewerWindowSrc.split('\n').length).toBeLessThanOrEqual(VIEWER_WINDOW_MAX_LINES)
  })
})
