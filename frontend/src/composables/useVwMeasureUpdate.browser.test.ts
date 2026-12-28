// *Update measures* against a stand-in server: what is sent, and what Edit knows once the task has ended.
import { beforeEach, describe, expect, it, vi } from 'vitest'
import { effectScope, ref } from 'vue'
import { createPinia, setActivePinia } from 'pinia'
import { useWsStore } from '../stores/ws'
import { circle, json, settle, setup, srv, state, useLabelEditServer } from '../test/browser/labelEditServer'
import { useVwMeasureUpdate } from './useVwMeasureUpdate'

describe('Update measures', () => {
  useLabelEditServer()
  const sent: Record<string, any>[] = []
  let status: (m: Record<string, unknown>) => unknown
  beforeEach(() => {
    setActivePinia(createPinia())
    sent.length = 0
    vi.spyOn(useWsStore(), 'send').mockImplementation(m => { sent.push(m as Record<string, any>) })
    vi.spyOn(useWsStore(), 'on').mockImplementation((_, f) => { status = f as typeof status })
  })
  async function open() {
    const { e } = await setup()
    const u = effectScope().run(() => useVwMeasureUpdate({ projectUid: 'p', imageUid: 'i', imageName: () => 'movie', edit: e, flags: { key: ref(''), lost: ref(0), check: () => {} } as never, onRun: () => {} }))!
    return { e, u }
  }

  it('does nothing without edits; with some, runs the task once', async () => {
    const { e, u } = await open()
    u.update()
    expect(sent).toHaveLength(0)
    circle(e); await settle(e)
    u.update(); u.update()
    expect(sent).toHaveLength(1)
    expect(sent[0]).toMatchObject({ type: 'task:run', funName: 'segment.update_measures', imageUid: 'i', params: { valueName: 'Tcells' } })
    expect(u.updating.value).toBe(true)
  })

  it('when it ends, Edit goes on from what the server says now', async () => {
    const { e, u } = await open()
    circle(e); await settle(e)
    u.update()
    srv.seq = 8                                              // the server: the edits are in the mask
    await status({ taskId: sent[0].taskId, imageUid: 'i', status: 'done' })
    expect(u.updating.value).toBe(false)
    expect(e.state.value).toMatchObject({ seq: 8, pending: 0 })
    expect(e.note.value).toEqual({ text: 'Measures updated' })
    circle(e); await settle(e)
    expect(srv.sent.at(-1)!.seq).toBe(8)
  })

  it('a failed update says the edits are kept', async () => {
    const { e, u } = await open()
    circle(e); await settle(e)
    u.update({ intensityValueName: 'default', intensityMeasure: 'median', gaussianFilter: 1, extendedMeasures: false })
    expect(sent[0].params).toMatchObject({ intensityValueName: 'default', intensityMeasure: 'median' })
    await status({ taskId: sent[0].taskId, imageUid: 'i', status: 'failed' })
    expect(e.note.value).toMatchObject({ bad: true })
    expect(e.note.value!.text).toContain('Your edits are kept')
  })

  it('no stroke while a task writes the mask, until any task on the image ends', async () => {
    const { e, u } = await open()
    srv.reply = () => json({ error: 'busy', state: state({ updating: true }) }, 409)
    circle(e); await settle(e)
    expect(u.updating.value).toBe(true)
    expect(e.ready.value).toBe(false)
    await status({ taskId: 'someone', imageUid: 'other', status: 'done' })
    expect(e.ready.value).toBe(false)
    await status({ taskId: 'someone', imageUid: 'i', status: 'done' })
    expect(e.ready.value).toBe(true)
  })
})
