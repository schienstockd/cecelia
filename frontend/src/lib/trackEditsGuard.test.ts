import { beforeEach, describe, expect, it, vi } from 'vitest'

const postJson = vi.hoisted(() => vi.fn())
vi.mock('../utils/api', () => ({ postJson }))
import { confirmTrackEdits, trackEditsQuestion } from './trackEditsGuard'

const run = (funName: string, imageUids = ['a', 'b'], params: unknown = {}) => ({ funName, params, projectUid: 'p', imageUids })
const asked = () => vi.waitFor(() => { expect(trackEditsQuestion.value).not.toBeNull(); return trackEditsQuestion.value! })

describe('confirmTrackEdits', () => {
  beforeEach(() => { postJson.mockReset(); trackEditsQuestion.value = null })

  it('does not ask the backend about a function that is not tracking', async () => {
    expect(await confirmTrackEdits([run('segment.cellpose')])).toBe(true)
    expect(postJson).not.toHaveBeenCalled()
  })

  it('goes ahead when nothing is replaced, and when the check fails', async () => {
    postJson.mockResolvedValueOnce({ replaces: { a: {} } })
    expect(await confirmTrackEdits([run('tracking.bayesian_tracking')])).toBe(true)
    postJson.mockRejectedValueOnce(new Error('down'))
    expect(await confirmTrackEdits([run('tracking.bayesian_tracking')])).toBe(true)
    expect(trackEditsQuestion.value).toBeNull()
  })

  it.each([true, false])('waits for the answer (%s) and closes the question', async answer => {
    postJson.mockResolvedValue({ trackEdits: { a: 3 } })
    const p = confirmTrackEdits([run('tracking.bayesian_tracking')])
    const q = await asked()
    expect(q.edits).toEqual({ a: 3 })
    expect(await confirmTrackEdits([run('tracking.bayesian_tracking')])).toBe(false)   // a second press
    q.answer(answer)
    expect(await p).toBe(answer)
    expect(trackEditsQuestion.value).toBeNull()
  })

  it('counts an edit once when a sweep sends several runs', async () => {
    postJson.mockResolvedValue({ trackEdits: { a: 3 } })
    const p = confirmTrackEdits([run('tracking.x', ['a'], { v: 1 }), run('tracking.x', ['a'], { v: 2 })])
    const q = await asked()
    expect(q.edits).toEqual({ a: 3 })
    q.answer(false); await p
  })
})
