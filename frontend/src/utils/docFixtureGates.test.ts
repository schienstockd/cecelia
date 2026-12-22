// The doc fixture's gates (scripts/docshots/gates.mjs) against a stand-in for the app's gating routes: a
// rerun on an existing copy must give a population the shape the recipe has now, not keep its old one.
import { describe, expect, it, vi } from 'vitest'
import { addGate } from '../../../scripts/docshots/gates.mjs'
import type { FixtureGate } from '../../../user-docs/shots/spec.ts'

const filter = { measure: 'clusters', fun: 'in', values: [1, 2] }, boolean = { op: 'and', pops: ['/g'], not: [] }
// the source image's gating file, the only file read
vi.mock('node:fs', () => ({ readFileSync: () => JSON.stringify({ populations: [
  { name: 'g', gate: { kind: 'polygon', vertices: [[0, 0]] } }, { name: 'f', filter }, { name: 'b', boolean }] }) }))

const axis = [{ pos: 0, label: '0' }, { pos: 1, label: '100' }]
const META = { xTicks: axis, yTicks: axis, xExtent: [0, 1], yExtent: [0, 1], xSpec: 'x', ySpec: 'y' }

/** The routes `addGate` calls; `posts` = what it wrote. */
function app(populations: Record<string, unknown>[]) {
  const posts: { route: string; body: Record<string, unknown> }[] = []
  const api = async (url: string, body?: Record<string, unknown>) => {
    const route = url.split('?')[0].replace('/api/gating/', '')
    if (body) posts.push({ route, body })
    return { ok: true, body: route === 'pop-tree' ? { tree: { populations } }
      : route === 'channels' ? { channelNames: ['A', 'B'], channels: ['a', 'b'] } : route === 'plotmeta' ? META : {} }
  }
  return { api, posts }
}
const box = (max: number): FixtureGate => ({ image: 'i', name: 'qc', x: 'A', y: 'B', xRange: [0, max], yRange: [null, null] })

describe('doc fixture gates', () => {
  it('adds a gate the copy does not have', async () => {
    const { api, posts } = app([])
    expect(await addGate(api, 'p', 'i', box(50), '')).toBe(true)
    expect(posts).toMatchObject([{ route: 'pop/add', body: { name: 'qc', gate: { x_channel: 'a', x_max: 0.5 } } }])
  })

  it('gives a gate the copy already has its shape in the recipe', async () => {
    const { api, posts } = app([{ name: 'qc', gate: { kind: 'rectangle', x_max: 0.5 } }])
    expect(await addGate(api, 'p', 'i', box(80), '')).toBe(false)
    expect(posts).toMatchObject([{ route: 'pop/set-gate', body: { path: '/qc', gate: { x_channel: 'a', x_max: 0.8 } } }])
  })

  it('re-applies a source gate, filter or combination, and refuses a change of kind', async () => {
    const { api, posts } = app([{ name: 'g', gate: {} }, { name: 'f', filter: {} }, { name: 'b', boolean: {} }])
    for (const name of ['g', 'f', 'b']) await addGate(api, 'p', 'i', { image: 'i', name, fromSource: true }, 'src')
    expect(posts).toMatchObject([
      { route: 'pop/set-gate', body: { path: '/g', gate: { kind: 'polygon' } } },
      { route: 'pop/update', body: { path: '/f', filter } },
      { route: 'pop/update', body: { path: '/b', boolean } }])
    const asGate = app([{ name: 'f', gate: {} }])
    await expect(addGate(asGate.api, 'p', 'i', { image: 'i', name: 'f', fromSource: true }, 'src')).rejects.toThrow('not as a filter')
    expect(asGate.posts).toEqual([])
  })
})
