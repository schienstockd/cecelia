// The flags in the Tracks strip (docs/todo/TRACK_DIRECT_PLAN.md → T4): each opens the right tool on the right cell and
// frame, one fixed or called fine does not return, and *Update measures* says how many it would lose.
import { describe, expect, it, vi } from 'vitest'
import { issues, json, net, openTracks, useTrackEditServer, type Answer, type CaseCell } from '../test/browser/trackEditServer'

// 1 ends at frame 1 and 2 starts at 3; 3 jumps into frame 2; 44 is in no track
const CELLS: CaseCell[] = [[10, 0, 1], [11, 1, 1], [23, 3, 2], [24, 4, 2], [30, 0, 3], [31, 1, 3], [32, 2, 3], [33, 3, 3], [44, 4, 0]]
const flag = (key: string, kind: string, op: object, cells: [number, number][], reason: string) =>
  ({ key, kind, op, trackIds: [], atT: cells[0][1], centroid: [0, 0], severity: 1, reason, advice: 'Look', cells: cells.map(([label, t]) => ({ label, t })) })
const GAP = flag('g', 'gap', { op: 'track.join', trackIds: [1, 2] }, [[11, 1], [23, 3]], 'ends t=1')
const JUMP = flag('j', 'jump', { op: 'track.split', trackId: 3, atT: 2 }, [[31, 1], [32, 2]], 'jumps 9 µm')
const NEW = flag('n', 'new', { op: 'points.add', labels: [44] }, [[44, 4]], 'new cell without a track')
const linked: Answer = { post: { outcome: 'track_link', cell: 0, undo: 'track_link', giveBack: null },
  tracks: { cells: [], changes: [23, 24].map(label => ({ label, before: 2, after: 1, source: '' })) } }
/** The scan's next answer, held back until `go`. */
function hold() {
  const h = { go: () => {}, asked: 0 }, usual = net.reply
  net.reply = p => {
    if (!p.endsWith('/tracking/issues')) return undefined
    net.reply = usual; h.asked++
    const now = issues()
    return new Promise<Response>(r => { h.go = () => r(json(now)) })
  }
  return h
}

describe('Tracks strip: the flags', () => {
  useTrackEditServer()
  type Strip = Awaited<ReturnType<typeof openTracks>>
  async function open(flags: object[] = [GAP, JUMP, NEW], over = {}) {
    net.cells = CELLS; net.flags = flags as never
    const u = await openTracks(over)
    await u.scanned()
    return u
  }
  const next = async (u: Strip, k = '.') => { u.key(k); await u.settle() }

  it('Next and Previous open each on its track, frame and tool, and change nothing', async () => {
    const u = await open()
    expect(u.text()).toContain('3 to check')
    await next(u)
    expect([u.t.value, u.e.track.picked.value?.id, u.e.track.tool.value]).toEqual([3, 1, 'link'])
    expect(u.hint()).toBe('Track 1 ends, and track 2 starts close by. If it is the same cell, click it to link it'); expect(u.text()).toContain('1 of 3')
    u.button('Next').click(); await u.settle()
    expect([u.t.value, u.e.track.picked.value?.id, u.e.track.tool.value]).toEqual([2, 3, 'select'])
    await next(u)
    expect([u.t.value, u.e.track.picked.value, u.e.track.tool.value]).toEqual([4, null, 'select'])
    expect(u.e.outlined.value).toEqual([44]); expect(u.hint()).toContain('This cell is in no track')
    await u.step(3); expect(u.e.outlined.value).toEqual([])
    await next(u, ','); expect(u.e.track.picked.value?.id).toBe(3)
    u.button('Previous').click(); await u.settle(); expect(u.e.track.picked.value?.id).toBe(1)
    await next(u, ','); expect(u.t.value).toBe(4)
    expect(net.sent).toEqual([])
  })
  it('the tool it opens repairs it: Link with one click, B at the jump', async () => {
    const u = await open()
    net.answers = [linked]
    await next(u); net.flags = [JUMP, NEW] as never; await u.click(23)
    expect(net.sent).toMatchObject([{ action: 'track_link', t: 3, trackId: 1, label: 23 }])
    await u.scanned(); await next(u); u.key('b'); await u.settle()
    expect(net.sent[1]).toMatchObject({ action: 'track_break', label: 32 })
  })
  it.each([['Start a track', 'track_start', async () => {}],
    // its track is selected where that has a cell; back at the flag it can take this one
    ['Add to track 1', 'track_add', async (u: Strip) => { await u.step(1); await u.click(11); await u.step(4) }],
  ])('a new cell opens with its repair at hand: %s', async (name, action, first) => {
    const u = await open([NEW])
    await next(u); await first(u)
    expect(u.text()).toContain('Cell 44 is in no track')
    net.answers = [{ post: { outcome: action, cell: 44, undo: action }, tracks: { cells: [], changes: [{ label: 44, before: 0, after: action === 'track_add' ? 1 : 4, source: '' }] } }]
    net.flags = []
    u.button(name).click(); await u.settle()
    expect(net.sent).toMatchObject([{ action, label: 44, trackStamp: 'S1' }])
    await u.scanned(); expect(u.text()).toContain('Nothing left to check'); expect(u.button('Start a track')).toBeUndefined()
  })
  it('opens the plane, and a cell outside the picture is brought into it', async () => {
    const u = await open([GAP], { nZ: 5 })
    net.reply = p => p.endsWith('/overlays') ? json({ nCells: 2, cells: { label: [11, 23], t: [1, 3], x: [8, 20], y: [12, 12], z: [0, 9], track: [1, 2] }, pops: [], values: null, trackStamp: 'S3' }) : undefined
    net.stamp = 'S3'; await u.e.refresh(); await u.settle(); await u.scanned()
    const still = u.cam.value
    await next(u); expect(u.z.value).toBe(3); expect(u.cam.value).toBe(still)
    u.cam.value = { ...still, dist: still.dist / 10, panX: still.panX + 40 }; await u.settle()
    await next(u)
    const box = u.host.querySelector('canvas')!.getBoundingClientRect(), [x, y] = u.px(10.5, 6.5)
    expect(x).toBeCloseTo(box.left + box.width / 2, 0); expect(y).toBeCloseTo(box.top + box.height / 2, 0)
  })

  it('a fixed flag is gone, the next is the one after it, and the last leaves nothing', async () => {
    const u = await open()
    await next(u); net.answers = [linked]; net.flags = [JUMP, NEW] as never; await u.click(23); await u.scanned()
    expect(u.text()).toContain('2 to check'); expect(u.text()).toContain('Fixed. Go to the next one.')
    expect(u.button('Fine')).toBeUndefined()
    await next(u); expect(u.e.track.picked.value?.id).toBe(3)
    net.flags = []; u.key('b'); await u.settle(); await u.scanned()
    expect(u.text()).toContain('Nothing left to check'); expect(u.button('Next').disabled).toBe(true)
    const t = u.t.value; await next(u); expect(u.t.value).toBe(t)
  })
  it('an answer for older edits that arrives late is not shown, and the scan holds up neither edits nor clicks', async () => {
    const u = await open()
    await next(u)
    const old = hold()                                       // scans before the edit, answers after it
    u.push({ seq: ++net.seq }); await vi.waitFor(() => expect(old.asked).toBe(1))
    expect(u.text()).toContain('Checking…'); expect(u.text()).not.toContain('of 3')
    net.answers = [linked]; net.flags = [JUMP] as never
    await u.click(23); expect(net.sent.map(b => b.action)).toEqual(['track_link'])
    await u.click(31); await u.step(1); await u.click(31); expect(u.e.track.picked.value?.id).toBe(3)
    old.go(); await u.scanned()
    expect(u.text()).toContain('1 to check')
  })
  it('an answer about other edits or tracks than those named is not shown', async () => {
    const u = await open()
    net.reply = p => p.endsWith('/tracking/issues') ? json({ ...issues(), seq: net.seq - 1 }) : undefined
    u.push({ seq: ++net.seq }); await vi.waitFor(() => expect(u.text()).toContain('Couldn\'t look for flags'))
    expect(u.text()).not.toContain('to check')
    net.reply = p => p.endsWith('/tracking/issues') ? json({ ...issues(), stamp: 'S0' }) : undefined
    u.button('Try again').click(); await vi.waitFor(() => expect(u.text()).toContain('Checking…')); await vi.waitFor(() => expect(u.text()).toContain('Couldn\'t look'))
    expect(u.text()).not.toContain('to check')
  })

  it('Fine takes a flag off by its key, also when a scan begun before it still has it', async () => {
    const u = await open()
    await next(u); await next(u)
    const old = hold()
    u.e.track.flags.again(); await vi.waitFor(() => expect(old.asked).toBe(1))
    u.button('Fine').click(); await vi.waitFor(() => expect(u.text()).toContain('2 to check'))
    expect(net.fine).toEqual([{ projectUid: 'p', imageUid: 'i', valueName: 'A', key: 'j', fine: true }])
    old.go(); await vi.waitFor(() => expect(u.e.track.flags.lost.value).toBe(0))
    expect(u.text()).toContain('2 to check'); expect(u.text()).toContain('Off the list. Go to the next one.')
    await next(u); expect(u.t.value).toBe(4)                 // the one after it
    expect(net.sent).toEqual([])
  })
  it('Flag again takes a Fine back: the flag is current again, and counted before the update', async () => {
    const u = await open()
    net.given = [linked]; net.state = { measured: { intensityMeasure: 'mean' } }
    u.push({ seq: ++net.seq, measured: { intensityMeasure: 'mean' } }); await u.settle(); await u.scanned()
    await next(u); await next(u); await next(u)              // the new cell: no timeline lists it
    expect(u.button('Flag again')).toBeUndefined()
    u.button('Fine').click(); await vi.waitFor(() => expect(u.button('Flag again')).toBeTruthy())
    expect(u.text()).toContain('Off the list. Go to the next one.'); expect(u.text()).toContain('2 to check')
    net.unfinished = 1
    u.button('Flag again').click(); await vi.waitFor(() => expect(u.text()).toContain('of 3'))
    expect(net.fine.map(b => [b.key, b.fine])).toEqual([['n', true], ['n', false]])
    expect(u.hint()).toContain('This cell is in no track'); expect(u.e.outlined.value).toEqual([44])
    expect(u.button('Fine')).toBeTruthy(); expect(u.button('Flag again')).toBeUndefined()
    u.button('Update measures').click(); await u.settle()
    expect(u.text()).toContain('1 track flag will be lost'); expect(u.ran).toEqual([])
  })
  it.each([
    ['the next step', async (u: Strip) => { await next(u) }],
    ['an edit', async (u: Strip) => { u.push({ seq: ++net.seq }); await u.settle(); await u.scanned() }],
    ['leaving the strip', async (u: Strip) => { await u.strip('Cells'); await u.strip('Tracks'); await u.scanned() }],
  ])('Flag again goes with %s', async (_, leave) => {
    const u = await open()
    await next(u); u.button('Fine').click()
    await vi.waitFor(() => { expect(u.button('Flag again')).toBeTruthy(); expect(u.e.track.flags.lost.value).toBe(0) })
    await leave(u)
    expect(u.button('Flag again')).toBeUndefined(); expect(net.fine).toHaveLength(1)
  })
  it('Undo right after Fine takes that back, and is the log\'s again after it', async () => {
    const u = await open()
    net.given = [linked]; u.push({ seq: ++net.seq }); await u.settle(); await u.scanned()
    await next(u); u.button('Fine').click(); u.key('z', { ctrlKey: true })      // before it is saved: nothing else is undone instead
    await vi.waitFor(() => expect(u.button('Flag again')).toBeTruthy()); await u.settle()
    expect(net.sent).toEqual([])
    u.key('z', { ctrlKey: true }); await vi.waitFor(() => expect(u.button('Fine')).toBeTruthy())
    expect(net.fine.map(b => b.fine)).toEqual([true, false]); expect(net.sent).toEqual([])
    await u.scanned(); u.button('Undo').click(); await u.settle()
    expect(net.sent.map(b => b.action)).toEqual(['undo']); expect(u.e.note.value?.text).toBe('Undone: link')
  })
  it('Undo takes a Fine back with nothing in the log', async () => {
    const u = await open()
    await next(u); expect(u.button('Undo').disabled).toBe(true)
    u.button('Fine').click(); await vi.waitFor(() => expect(u.button('Undo').disabled).toBe(false))
    u.button('Undo').click(); await vi.waitFor(() => expect(net.fine).toHaveLength(2))
    expect(net.sent).toEqual([])
  })
  it('a Fine that was not saved says so and keeps the flag', async () => {
    const u = await open()
    await next(u)
    net.reply = p => p.endsWith('/flag-fine') ? json({ error: 'Disk full' }, 500) : undefined
    u.button('Fine').click(); await vi.waitFor(() => expect(u.text()).toContain('Disk full'))
    expect(u.text()).toContain('1 of 3')
  })
  it('a click answered after Next does not act on the flag\'s track', async () => {
    const u = await open()
    await u.step(1)
    let go = () => {}
    net.reply = p => { if (!p.endsWith('/edits/cell')) return undefined; net.reply = () => undefined
      return new Promise<Response>(r => { go = () => r(json({ cell: 31, planes: [] })) }) }
    const click = u.click(31)
    await vi.waitFor(() => expect(net.asked).toContain('labels/edits/cell'))
    u.key('.'); go(); await click
    expect([u.t.value, u.e.track.picked.value?.id, u.e.track.tool.value]).toEqual([3, 1, 'link'])
  })

  it('Next waits for an edit on its way, which would otherwise land on the next flag\'s track', async () => {
    const u = await open()
    await next(u); await next(u)
    let late = () => {}
    const held = new Promise<void>(r => { late = r })
    void u.e.enqueue(() => held)                             // the queue is busy
    u.key('b'); u.key('.')
    expect([u.t.value, u.e.track.picked.value?.id]).toEqual([2, 3])
    late(); await u.settle()
    expect(net.sent).toMatchObject([{ action: 'track_break', label: 32 }])
  })

  // ── Before Update measures ──
  const waiting = async (unfinished: number) => {
    const u = await open()
    net.given = [linked]; net.unfinished = unfinished; net.state = { measured: { intensityMeasure: 'mean' } }
    return u
  }
  const edited = async (u: Strip) => { u.push({ seq: ++net.seq, measured: { intensityMeasure: 'mean' } }); await u.settle() }
  it('none would be lost: the update starts at once', async () => {
    const u = await waiting(0)
    await edited(u); await u.scanned()
    u.button('Update measures').click()
    expect(u.ran).toHaveLength(1)
  })
  it('some would be lost: it says how many, and goes on or back as told', async () => {
    const u = await waiting(2)
    await edited(u); await u.scanned()
    u.button('Update measures').click(); await u.settle()
    expect(u.text()).toContain('2 track flags will be lost'); expect(u.ran).toEqual([])
    u.button('Go back').click(); await u.settle()
    expect(u.text()).not.toContain('will be lost'); expect(u.ran).toEqual([])
    u.button('Update measures').click(); await u.settle()
    u.button('Update anyway').click()
    expect(u.ran).toMatchObject([{ type: 'task:run', params: { valueName: 'A' } }])
  })
  it('from the Cells strip too, where nothing has scanned yet: it waits for the answer', async () => {
    const u = await waiting(0)
    await u.strip('Cells'); const slow = hold(); await edited(u)
    expect(slow.asked).toBe(0)                               // no scan after each stroke there
    u.button('Update measures').click(); await vi.waitFor(() => expect(slow.asked).toBe(1))
    expect(u.text()).toContain('Checking the track flags'); expect(u.ran).toEqual([])
    slow.go(); await vi.waitFor(() => expect(u.ran).toHaveLength(1))
  })
  it('a question that was asked is only answered by a click: mending the last flag starts nothing', async () => {
    const u = await waiting(1)
    await edited(u); await u.scanned()
    u.button('Update measures').click(); await u.settle(); expect(u.text()).toContain('1 track flag will be lost')
    net.unfinished = 0; await edited(u); await u.scanned()
    expect(u.text()).not.toContain('will be lost'); expect(u.ran).toEqual([])
  })
  it('nor does calling it fine with the question up', async () => {
    const u = await waiting(1)
    await edited(u); await u.scanned(); await next(u)
    u.button('Update measures').click(); await u.settle(); expect(u.text()).toContain('1 track flag will be lost')
    net.unfinished = 0; u.button('Fine').click()
    await vi.waitFor(() => expect(u.e.track.flags.lost.value).toBe(0)); await u.settle()
    expect(u.text()).not.toContain('will be lost'); expect(u.ran).toEqual([])
  })
  it('an edit while it still checks starts nothing either, and says so', async () => {
    const u = await waiting(0), slow = hold()
    await edited(u); u.button('Update measures').click(); await vi.waitFor(() => expect(slow.asked).toBe(1))
    await edited(u); await u.scanned()
    expect(u.ran).toEqual([]); expect(u.text()).toContain('Update again')
  })
  it('a scan that fails or never answers does not block the update', async () => {
    const u = await waiting(0)
    net.reply = p => p.endsWith('/tracking/issues') ? json({ error: 'No' }, 500) : undefined
    await edited(u); await vi.waitFor(() => expect(u.text()).toContain('Couldn\'t look for flags'))
    u.button('Update measures').click()
    await vi.waitFor(() => expect(u.text()).toContain('Couldn\'t check the track flags')); expect(u.ran).toEqual([])
    u.button('Go back').click(); await u.settle()
    net.reply = p => p.endsWith('/tracking/issues') ? new Promise<Response>(() => {}) : undefined
    u.button('Update measures').click(); await vi.waitFor(() => expect(u.text()).toContain('Checking the track flags'))
    u.button('Update anyway').click()
    expect(u.ran).toHaveLength(1)
  })
  it('fits its place with the question up', async () => {
    const u = await waiting(12)
    await edited(u); await u.scanned(); await next(u)
    u.button('Update measures').click(); await u.settle()
    for (const el of [document.querySelector('.cc-popover')!, u.host.querySelector('.vw-edit-row-in')!]) expect(el.scrollWidth).toBeLessThanOrEqual(el.clientWidth + 1)
  })
})
