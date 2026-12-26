// Find leads shapes for tests, as /api/leads/* and an entry's `leads` meta have them (made-up names and values).
import type { LeadItem, LeadsMeta, LeadsRunning, LeadsStatus } from '../utils/leadsApi'

const replicate = { attrs: ['Mouse'], name: 'Mouse', n: 8, one: 'mouse', many: 'mice' }

export const runningLeads = (o: Partial<LeadsRunning> = {}): LeadsRunning => ({
  runId: 'r1', setUid: 'S1', setName: 'Set 1', stage: 'finding', stopping: false, startedAt: '', seconds: 30, count: 12,
  turnId: 't1', model: 'sonnet', ...o })

export const leadsStatus = (o: Partial<LeadsStatus> = {}): LeadsStatus => ({
  canStart: true, reason: null, message: '', replicate,
  group: { attrs: ['Panel'], name: 'Panel', values: [{ value: 'A', n: 5 }, { value: 'B', n: 3 }] },
  warnings: [], running: null, count: 0, runs: 0, lastRun: null, lastEntry: null, ...o })

export const leadItem = (o: Partial<LeadItem> = {}): LeadItem => ({
  id: 'L1', sentence: 'Type 2 cells have a higher track speed than type 1 cells.', why: 'You expect them to behave the same.',
  verdict: 'lead', measureLabel: 'speed', sides: ['type 1', 'type 2'], pairing: 'paired',
  values: ['m1', 'm2', 'm3'].flatMap((replicate, i) => [
    { side: 1 as const, replicate, value: 14 + i, n: 50 }, { side: 2 as const, replicate, value: 15 + i, n: 60 }]),
  percent: 4.92, nAgree: 3, nReplicates: 3, p: 0.0001, pAdjusted: 0.0024, replicatesLeftOut: [], notHeldBecause: [],
  openQuestions: [], plot: null, plotReason: '', decision: { value: 'open' }, ...o })

export const leadsMeta = (o: Partial<LeadsMeta> = {}): LeadsMeta => ({
  runId: 'r1', setUid: 'S1', setName: 'Set 1', at: '', seconds: 170, model: 'sonnet', replicate, count: 69, countRun: 37, runs: 3,
  distinct: 24, sameReplicates: 'Found and checked on the same 8 mice', secondLook: { done: true, error: '' }, note: '',
  leads: [leadItem(), leadItem({ id: 'L2', verdict: 'maybe', sentence: 'Type 1 cells turn more than type 2 cells.', pAdjusted: 0.4,
    plotReason: 'The two populations share tracks', openQuestions: [{ source: 'check', at: 'x', text: 'Only one panel here' }] })],
  notHeld: [leadItem({ id: 'N1', verdict: 'failed', sentence: 'Type 1 cells are larger.', notHeldBecause: ['only near the edge'] })], ...o })
