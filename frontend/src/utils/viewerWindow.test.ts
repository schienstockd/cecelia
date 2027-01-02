import { describe, it, expect } from 'vitest'
import { viewerWindowQuery, viewerOpenAnswer } from './viewerWindow'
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

  it('names the strip to edit on, with a fresh value each time', () => {
    const edit = (strip: 'cells' | 'tracks') => new URLSearchParams(viewerWindowQuery({ projectUid: 'p', imageUid: 'i', edit: strip })).get('edit')
    expect(viewerWindowQuery({ projectUid: 'p', imageUid: 'i', edit: 'tracks', track: 28 })).toMatch(/&track=28$/)
    expect(viewerWindowQuery({ projectUid: 'p', imageUid: 'i', edit: 'tracks', track: 28, frame: 0 })).toMatch(/&track=28&frame=0$/)
    expect(edit('tracks')).toMatch(/^tracks-\d+$/); expect(edit('cells')).toMatch(/^cells-\d+$/)
  })
})

describe('viewerOpenAnswer', () => {
  it('a window is opened; none means the browser blocked it and the person opens it', () => {
    expect(viewerOpenAnswer({} as Window)).toEqual({ opened: true })
    expect(viewerOpenAnswer(null)).toEqual({ opened: false, reason: 'blocked' })
  })
})

// The viewer window is being split into `useVw*` composables (docs/todo/VIEWER_SPLIT_PLAN.md). This
// ceiling keeps the split from being eaten by growth: each slice lowers it. Over the ceiling? Put the
// new code in the composable that owns its concern, not here — don't raise the number.
const VIEWER_WINDOW_MAX_LINES = 5650

describe('ViewerWindow.vue size', () => {
  it(`stays under ${VIEWER_WINDOW_MAX_LINES} lines`, () => {
    expect(viewerWindowSrc.split('\n').length).toBeLessThanOrEqual(VIEWER_WINDOW_MAX_LINES)
  })
})
