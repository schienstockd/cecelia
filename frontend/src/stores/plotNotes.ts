import { defineStore, acceptHMRUpdate } from 'pinia'
import { ref, watch } from 'vue'
import { getJson, postJson } from '../utils/api'
import { setBlackboardStatus } from '../utils/blackboardApi'
import { parsePlotNotes, unitChain, notesForPanel, type PlotNote } from '../utils/plotNotes'
import { useProjectMetaStore } from './projectMeta'
import { useBlackboardStore } from './blackboard'

// The open project's notes on canvas plots (docs/todo/WORKBENCH_PLAN.md → Step 3), for every panel's
// badge (components/canvas/PlotNotesButton.vue). One list per project, read on first use and again on
// `blackboard:changed` (a note is a Blackboard entry). The canvases that place agent units record which
// unit each panel shows (`setPanelUnits`) and the redraw chain (`setUnitReplaces`), so a note on a unit
// shows on the panel that shows it, or its redraw.
export const usePlotNotesStore = defineStore('plotNotes', () => {
  const notes = ref<PlotNote[]>([])
  const loadedFor = ref('')
  const panelUnit = ref<Record<string, string>>({})      // plotId → unit id it shows
  const replaces = ref<Record<string, string>>({})       // unit id → the unit it redraws
  const meta = useProjectMetaStore()
  let started = false

  async function load() {
    const uid = meta.current?.uid
    if (!uid) { notes.value = []; loadedFor.value = ''; return }
    const raw = await getJson('/api/blackboard/plot-notes', { query: { projectUid: uid } }).catch(() => null)
    if (meta.current?.uid !== uid) return
    notes.value = parsePlotNotes(raw); loadedFor.value = uid
  }
  // The watchers live in the store's own scope (set up here, not in `ensure`), so they outlive the first
  // badge that asked for the list; they read only once some badge has (`started`).
  const bb = useBlackboardStore()
  watch(() => meta.current?.uid, () => { panelUnit.value = {}; replaces.value = {}; if (started) void load() })
  watch(() => bb.tick, () => { if (started && bb.lastProjectUid === meta.current?.uid) void load() })
  /** Start reading (once): now, then on a project switch and on every Blackboard change in this project. */
  function ensure() {
    if (started) return
    started = true
    void load()
  }

  function setPanelUnits(prefix: string, map: Record<string, string>) {
    const next = Object.fromEntries(Object.entries(panelUnit.value).filter(([k]) => !k.startsWith(prefix)))
    panelUnit.value = { ...next, ...map }
  }
  function setUnitReplaces(map: Record<string, string>) { replaces.value = { ...replaces.value, ...map } }

  const forPanel = (plotId: string): PlotNote[] =>
    notesForPanel(notes.value, plotId, unitChain(panelUnit.value[plotId], replaces.value))

  async function add(plotId: string, text: string) {
    const projectUid = meta.current?.uid
    if (!projectUid) return
    await postJson('/api/blackboard/plot-note', { projectUid, plotId, text })
    await load()
  }
  async function resolve(entryId: string) {
    const projectUid = meta.current?.uid
    if (!projectUid) return
    const applied = await setBlackboardStatus(projectUid, entryId, 'resolved')
    await load()
    if (applied === null) throw new Error('Could not resolve the note')
  }

  return { notes, loadedFor, ensure, load, setPanelUnits, setUnitReplaces, forPanel, add, resolve }
})

if (import.meta.hot) import.meta.hot.accept(acceptHMRUpdate(usePlotNotesStore, import.meta.hot))
