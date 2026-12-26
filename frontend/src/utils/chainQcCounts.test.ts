// The Chain page's QC pass under its real scheduler: during a live run every finished task schedules a
// new pass, so a superseded pass has to stop its requests (not wait for each image's reply) and must
// not write over the table the newer pass is filling.
import { afterEach, describe, expect, it, vi } from 'vitest'
import { debouncedLatest } from './debouncedLatest'
import { runQcPass, type QcCount } from './chainQcCounts'

type Req = { imageUid: string; valueName: string; signal: AbortSignal | null | undefined }

/** /api/plot_data that answers only when told to (a slow server) and stops when its request is aborted. */
function slowServer() {
  const requests: Req[] = []
  const answers: (() => void)[] = []
  vi.stubGlobal('fetch', vi.fn((_url: string, init: RequestInit) => {
    const b = JSON.parse(String(init.body))
    requests.push({ imageUid: b.imageUid, valueName: b.series[0].valueName, signal: init.signal })
    return new Promise<Response>((res, rej) => {
      answers.push(() => res(new Response(JSON.stringify({ series: [{ value: 2 }, { value: 3 }] }),
                                          { headers: { 'Content-Type': 'application/json' } })))
      init.signal?.addEventListener('abort', () => rej(new DOMException('aborted', 'AbortError')), { once: true })
    })
  }))
  return { requests, answerAll: () => { for (const a of answers.splice(0)) a() } }
}

async function until(cond: () => boolean, ms = 500) {
  for (let t = 0; t < ms && !cond(); t += 5) await new Promise(r => setTimeout(r, 5))
}

const CELLS = [{ key: 'seg::vn1', valueName: 'vn1' }, { key: 'seg::vn2', valueName: 'vn2' }]

function chainQc() {
  const table = new Map<string, QcCount>()
  const writes: { pass: string; key: string; s: QcCount }[] = []
  const sched = debouncedLatest<string>((pass, isCurrent, signal) => runQcPass('p', ['img1', 'img2'], CELLS, {
    isCurrent, signal,
    update: (key, f) => { const s = f(table.get(key)); table.set(key, s); writes.push({ pass, key, s }) },
  }), { wait: 5 })
  return { table, writes, sched }
}

afterEach(() => vi.unstubAllGlobals())

describe('runQcPass under debouncedLatest', () => {
  it('a superseded pass stops its requests, and the next pass starts without waiting for them', async () => {
    const srv = slowServer()
    const { sched, writes } = chainQc()
    sched.schedule('first')
    await until(() => srv.requests.length === 2)           // first pass: vn1 × both images, in flight
    sched.schedule('second')                               // a task finished: the next pass is due
    await until(() => srv.requests.length === 4)
    expect(srv.requests.slice(0, 2).every(r => r.signal?.aborted)).toBe(true)
    expect(srv.requests.length).toBe(4)                    // the second pass is asking already
    expect(srv.requests.slice(2).map(r => r.valueName)).toEqual(['vn1', 'vn1'])
    // the superseded pass wrote nothing after its requests stopped — no `loading: false` over the new pass
    expect(writes.filter(w => w.pass === 'first').map(w => w.s)).toEqual([{ loading: true }])
    sched.cancel()
  })

  it('cancel (leaving the page) stops the requests in flight and writes nothing more', async () => {
    const srv = slowServer()
    const { sched, writes } = chainQc()
    sched.schedule('only')
    await until(() => srv.requests.length === 2)
    sched.cancel()
    await new Promise(r => setTimeout(r, 30))
    expect(srv.requests.every(r => r.signal?.aborted)).toBe(true)
    expect(srv.requests.length).toBe(2)                    // vn2 never asked
    expect(writes.map(w => w.s)).toEqual([{ loading: true }])
  })

  it('a pass left alone fills each cell: per-image count = the sum of its series, total = their sum', async () => {
    const srv = slowServer()
    const { sched, table } = chainQc()
    sched.schedule('only')
    for (let i = 0; i < 2; i++) {
      await until(() => srv.requests.length === 2 * (i + 1))
      srv.answerAll()
    }
    await until(() => table.get('seg::vn2')?.loading === false)
    // each reply's series is [2, 3] → 5 per image, 2 images → 10
    expect(table.get('seg::vn1')).toEqual({ loading: false, imageCount: 2, values: [5, 5], total: 10 })
    expect(table.get('seg::vn2')).toEqual({ loading: false, imageCount: 2, values: [5, 5], total: 10 })
  })
})
