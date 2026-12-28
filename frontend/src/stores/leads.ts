// Find leads: each set's status and the project's one run (docs/todo/FIND_LEADS_PLAN.md). The button on every module
// page reads it, and App.vue tells of a run that ended while the user was elsewhere (`ended`).
// The server says when to look again: `leads:run` at each stage and at the end, and, while a popover is open, `kiwi:step`
// for the count (a step is one comparison asked for).
import { defineStore, acceptHMRUpdate } from 'pinia'
import { computed, ref, watch } from 'vue'
import { useProjectMetaStore } from './projectMeta'
import { useProjectStore } from './project'
import { useWsStore } from './ws'
import { debouncedLatest } from '../utils/debouncedLatest'
import { fetchLeadsStatus, startLeads, stopLeads, type LeadsCounts, type LeadsEnd, type LeadsStatus } from '../utils/leadsApi'
import { leadsStartedMs } from '../utils/leads'

export interface LeadsEnded { runId: string; setUid: string; setName: string; state: LeadsEnd; entryId: string; error: string; counts: LeadsCounts | null }

export const useLeadsStore = defineStore('leads', () => {
  const pm = useProjectMetaStore()
  const project = useProjectStore()
  const ws = useWsStore()
  const projectUid = computed(() => pm.current?.uid ?? '')

  const statuses = ref<Record<string, LeadsStatus>>({})
  /** when the project's run began, on this browser's clock */
  const startedMs = ref(0)
  /** the set whose popover is open ('' = none) */
  const openSet = ref('')
  const ended = ref<LeadsEnded | null>(null)
  /** the lead whose plot was just opened to claim it: its claim box opens by itself, once (ClaimStrip.vue) */
  const claiming = ref<{ entryId: string; leadId: string } | null>(null)
  const latest = new Map<string, number>()     // per set, so a slow reply can't undo a newer one
  let asked = 0

  async function load(setUid: string, signal?: AbortSignal): Promise<LeadsStatus | null> {
    const puid = projectUid.value
    if (!puid || !setUid) return null
    const mine = ++asked
    latest.set(setUid, mine)
    const st = await fetchLeadsStatus(puid, setUid, signal)
    if (!st || projectUid.value !== puid || latest.get(setUid) !== mine) return st
    statuses.value = { ...statuses.value, [setUid]: st }
    if (st.running) startedMs.value = leadsStartedMs(st.running, Date.now())
    return st
  }
  const reloadAll = () => Promise.all(Object.keys(statuses.value).map(s => load(s)))
  const loadSoon = debouncedLatest<string>(async (setUid, _current, signal) => { await load(setUid, signal) }, { wait: 400, maxWait: 2000 })

  /** Throws the server's reason. */
  async function start(setUid: string, model: string) {
    try { await startLeads(projectUid.value, setUid, model) } finally { await load(setUid) }
  }
  async function stop() {
    try { await stopLeads(projectUid.value) } finally { await reloadAll() }
  }

  watch(projectUid, () => { statuses.value = {}; latest.clear(); ended.value = null; claiming.value = null })
  // an event sent while the socket was down is lost
  watch(() => ws.status, s => { if (s === 'connected') void reloadAll() })
  ws.on('leads:run', (d: Record<string, unknown>) => {
    if (d.projectUid !== projectUid.value) return
    const setUid = String(d.setUid ?? ''), runId = String(d.runId ?? ''), puid = projectUid.value
    if (d.state === 'running') { void reloadAll(); return }
    // the run's own set too: its page may never have been opened here
    const others = Object.keys(statuses.value).filter(s => s !== setUid)
    void Promise.all([load(setUid), ...others.map(s => load(s))]).then(([st]) => {
      if (projectUid.value !== puid) return
      const entryId = String(d.entryId ?? '')
      ended.value = { runId, setUid, entryId, state: d.state as LeadsEnd, error: String(d.error ?? ''),
                      setName: project.sets.find(s => s.uid === setUid)?.name ?? '',
                      counts: st?.lastEntry?.entryId === entryId ? st.lastEntry : null }
    })
  })
  ws.on('kiwi:step', (d: Record<string, unknown>) => {
    if (d.projectUid === projectUid.value && openSet.value && statuses.value[openSet.value]?.running) loadSoon.schedule(openSet.value)
  })

  return { statuses, startedMs, openSet, ended, claiming, load, start, stop }
})

if (import.meta.hot) import.meta.hot.accept(acceptHMRUpdate(useLeadsStore, import.meta.hot))
