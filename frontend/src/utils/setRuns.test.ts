import { describe, it, expect } from 'vitest'
import { setRunEntries } from './setRuns'
import type { TaskEntry } from '../stores/tasks'
import type { HistoryImage } from './taskHistoryRows'

const live = (over: Partial<TaskEntry>): TaskEntry => ({
  id: 'L1', seq: 1, module: 'segment', label: 'Cellpose', imageUid: 'i1', imageName: 'A',
  status: 'running', log: [], taskName: 'cellpose', funName: 'segment.cellpose', params: {},
  projectUid: 'P1', startedAt: new Date('2026-12-08T10:00:00'), ...over,
})
const SET: HistoryImage[] = [
  { uid: 'i1', name: 'A', runLog: [{ fun: 'segment.cellpose', at: '2026-12-01T09:00:00', taskId: 'T1' }] },
  { uid: 'i2', name: 'B', runLog: [{ fun: 'track.bayesian', at: '2026-12-02T09:00:00' }] },
]
const CTX = { projectUid: 'P1' }

describe('setRunEntries', () => {
  it('lists the set’s live rows first, then its history newest first', () => {
    const rows = setRunEntries(SET, [live({})], CTX)
    expect(rows.map(r => r.id)).toEqual(['L1', 'history::i2::0::track.bayesian', 'T1'])
  })

  it('leaves out runs on images outside the set, and other projects’ runs', () => {
    const rows = setRunEntries(SET, [live({ id: 'X', imageUid: 'other' }), live({ id: 'Y', projectUid: 'P2' })], CTX)
    expect(rows.map(r => r.id)).not.toContain('X')
    expect(rows.map(r => r.id)).not.toContain('Y')
  })

  it('a live row replaces its own history record, matched on the scheduler id', () => {
    const rows = setRunEntries(SET, [live({ id: 'chain-row', backendTaskId: 'T1' })], CTX)
    expect(rows.filter(r => r.imageUid === 'i1').map(r => r.id)).toEqual(['chain-row'])
  })

  it('never re-lists the Task Manager’s history rows from the store', () => {
    const managers = live({ id: 'history::i1::0::segment.cellpose', history: true, status: 'done' })
    const rows = setRunEntries(SET, [managers], CTX)
    expect(rows.filter(r => r.id === managers.id)).toHaveLength(0)
  })
})
