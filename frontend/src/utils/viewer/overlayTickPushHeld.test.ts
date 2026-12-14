// RESULT-REVIEW: result-54ce5f1c — with manual apply on, the gating store's held recolour of /A reached the
// viewer early: another writer's later push (Claude recolouring /B) became a `look` tick carrying the
// whole tree, held /A colour included. The tick now lists only the paths that push changed.
import { describe, it, expect } from 'vitest'
import { pushTick, type PopTreePush, type PushSeen } from './overlayTick'

const push = (a: string, b: string, viewerTickFor?: string): PopTreePush => ({
  imageUid: 'img', valueName: 'seg', popType: 'flow', ...(viewerTickFor ? { viewerTickFor } : {}),
  tree: { populations: [
    { name: 'A', colour: a, show: true, children: [] },
    { name: 'B', colour: b, show: true, children: [] },
  ] },
})

describe('a held write, then another writer', () => {
  it('recolours only what the other writer changed', () => {
    const seen = new Map<string, PushSeen>()
    pushTick(seen, push('#ff0000', '#0000ff'), 'img')
    expect(pushTick(seen, push('#00ff00', '#0000ff', 'img'), 'img')).toBeNull()      // held for Apply
    expect(pushTick(seen, push('#00ff00', '#ffff00'), 'img')).toEqual({ imageUid: 'img', scope: 'look',
      valueName: 'seg', popType: 'flow', look: { '/B': { colour: '#ffff00', show: true } } })
  })
})
