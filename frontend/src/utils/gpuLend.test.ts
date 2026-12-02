import { describe, it, expect } from 'vitest'
import { gpuLendStep, type GpuLendState } from './gpuLend'

const held: GpuLendState = { lentTo: null }

describe('gpuLendStep — a viewer lending its GPU to a movie render', () => {
  it('a lend frees a built renderer and says so in the ack', () => {
    const { state, actions } = gpuLendStep(held, { kind: 'lend', label: 'a.mp4', holding: true })
    expect(state.lentTo).toBe('a.mp4')
    expect(actions).toMatchObject({ release: true, released: true, reclaim: false })
  })
  it('a window with nothing built goes lent without freeing anything', () => {
    const { state, actions } = gpuLendStep(held, { kind: 'lend', label: 'a.mp4', holding: false })
    expect(state.lentTo).toBe('a.mp4')
    expect(actions.release).toBe(false)
    expect(actions.released).toBe(false)
  })
  it('a batch: return starts the grace timer, the next lend cancels it — no rebuild between movies', () => {
    let s = gpuLendStep(held, { kind: 'lend', label: 'a.mp4', holding: true }).state
    const ret = gpuLendStep(s, { kind: 'return' })
    expect(ret.actions.timer).toBe(true)
    expect(ret.actions.reclaim).toBe(false)
    s = ret.state
    const next = gpuLendStep(s, { kind: 'lend', label: 'b.mp4', holding: false })
    expect(next.state.lentTo).toBe('b.mp4')
    expect(next.actions).toMatchObject({ release: false, released: false, timer: false })
  })
  it('the grace timer (or Take back) rebuilds once', () => {
    const s = gpuLendStep(held, { kind: 'lend', label: 'a.mp4', holding: true }).state
    const r = gpuLendStep(s, { kind: 'reclaim' })
    expect(r.state.lentTo).toBeNull()
    expect(r.actions.reclaim).toBe(true)
    expect(gpuLendStep(r.state, { kind: 'reclaim' }).actions.reclaim).toBe(false)
  })
  it('a return while not lent does nothing', () => {
    expect(gpuLendStep(held, { kind: 'return' }).actions).toMatchObject({ release: false, reclaim: false })
    expect(gpuLendStep(held, { kind: 'return' }).actions.timer).toBeUndefined()
  })
})
