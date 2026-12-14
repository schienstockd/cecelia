// #2947: Claude's `set_gate` changed a population's colour and the viewer kept drawing the old one until
// it was reloaded. The viewer only redrew on the main window's localStorage tick, which the gating store
// sends for its OWN writes; a write it did not make reached the viewer as the server's `gating:pop-tree`
// push alone, and the viewer ignored it. `pushTick` turns that push into a tick.
import { describe, it, expect } from 'vitest'
import { pushTick, type PopTreePush, type PushSeen } from './overlayTick'

const rect = (x: number) => ({ kind: 'rectangle', x_channel: 'a', y_channel: 'b', x_min: x, x_max: 1, y_min: 0, y_max: 1 })
const push = (colour: string, ax = 0.1, extra: Partial<PopTreePush> = {}, pick?: string): PopTreePush => ({
  imageUid: 'img', valueName: 'seg', popType: 'flow', ...extra,
  tree: { populations: [
    { name: 'A', colour, show: true, gate: rect(ax), children: [] },
    ...(pick ? [{ name: 'Pick selection', colour: '#ffffff', show: true, transient: true, membership_sig: pick, children: [] }] : []),
  ] },
})

describe('the server push, as the viewer tick', () => {
  it('a colour change another writer made recolours the viewer, fetching nothing', () => {
    const seen = new Map<string, PushSeen>()
    pushTick(seen, push('#ff0000'), 'img')
    expect(pushTick(seen, push('#ff2d55'), 'img')).toEqual({ imageUid: 'img', scope: 'look', valueName: 'seg',
      popType: 'flow', look: { '/A': { colour: '#ff2d55', show: true } } })
  })

  it('a gate move refetches the populations; a document not seen before does too', () => {
    const seen = new Map<string, PushSeen>()
    expect(pushTick(seen, push('#ff0000'), 'img')?.scope).toBe('pops')
    expect(pushTick(seen, push('#ff0000', 0.3), 'img')?.scope).toBe('pops')
  })

  it('nothing for a push that changed nothing the viewer draws — a pick on the viewer', () => {
    const seen = new Map<string, PushSeen>()
    pushTick(seen, push('#ff0000'), 'img')
    expect(pushTick(seen, push('#ff0000', 0.1, {}, 'labels-1'), 'img')).toBeNull()
    expect(pushTick(seen, push('#ff0000', 0.1, {}, 'labels-2'), 'img')).toBeNull()
  })

  it('leaves the gating store\'s own writes to its tick (held under manual apply), but remembers them', () => {
    const seen = new Map<string, PushSeen>()
    pushTick(seen, push('#ff0000'), 'img')
    expect(pushTick(seen, push('#00ff00', 0.1, { viewerTickFor: 'img' }), 'img')).toBeNull()
    // the next push is scoped against the tree as the store's write left it
    expect(pushTick(seen, push('#00ff00'), 'img')).toBeNull()
    // a copy from another image's store names that image: this viewer follows the push
    expect(pushTick(seen, push('#0000ff', 0.1, { viewerTickFor: 'other' }), 'img')?.scope).toBe('look')
  })

  it('ignores another image\'s push', () => {
    expect(pushTick(new Map(), push('#ff0000', 0.1, { imageUid: 'other' }), 'img')).toBeNull()
  })
})
