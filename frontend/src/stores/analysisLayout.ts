import { defineStore, acceptHMRUpdate } from 'pinia'
import { reactive, ref, toRaw, watch } from 'vue'
import { uniform, type LayoutTemplate } from '../plots/layoutTemplates'
import { useAnalysisTabsStore } from './analysisTabs'
import { relBoardKey, rekeyBoards } from '../utils/boardKeys'
import { boardsPayload, tabGroupOf, shouldReloadBoards, type BoardsDoc } from '../utils/boardDoc'
import { shortId } from '../utils/id'
import { createUndoStack, type UndoStack } from '../utils/undoStack'
import { debouncedSave } from '../utils/debouncedSave'
import { ApiError, getJson, postJson, tryApi } from '../utils/api'
import type { ParamsSnapshot } from '../utils/boardProvenance'

// Per-tab grid layout for the Analysis board (docs/todo/ANALYSIS_CANVAS_PLAN.md, Phase A2). Keyed by
// the tab's canvas key (`analysis:tab:<id>`), parallel to `canvasPanels`/`analysisTabs`. Holds the
// chosen template (cols/rows + per-slot grid-area) and each slot's CONTENT, plus the canvas-level
// `shared` bag consumed by useSummaryData. PERSISTED per project: the autosave below POSTs the whole
// {tabs, layouts} payload to /api/projects/boards → settings/analysisBoards.json, restored by `load()`
// at project open; the store is also cleared per-project from stores/project.ts. (This said "in-memory,
// not reload" until 2026-08-08 — it predated the autosave, and had a reader conclude boards weren't
// persisted at all.) A slot's content is routed by `kind`:
//   summary     → a SummaryPanel bound to a plot spec (ref = specId)
//   interactive → an InteractivePanel view (ref = view key)
//   image       → a static PNG (viewer screenshot)
//   filmstrip   → N captioned images with separators
export interface SlotContent { kind: 'summary' | 'interactive' | 'image' | 'filmstrip'; ref: string; state: Record<string, unknown> }
interface LayoutEntry {
  cols: number; rows: number; slotAreas: string[]
  rowTracks?: string; colTracks?: string   // non-uniform plates (e.g. a short header row)
  rowHeight?: number                       // px per grid row (board-level slot-height slider); the board
                                           // scrolls in the page if taller than the viewport
  // A4 sheet lock: 'a4-portrait' | 'a4-landscape' constrain the board's on-screen box to page
  // proportions (WYSIWYG with the PDF); 'free' lets it fill the page width (the old behaviour).
  // Undefined (older persisted boards) is read as 'a4-portrait' so the fix applies retroactively.
  sheet?: 'free' | 'a4-portrait' | 'a4-landscape'
  // Panel letters (A, B, C… on each filled slot, on screen and in the PDF / SVG export — the same letters
  // the Legends use). Undefined (older boards) reads as ON.
  panelLetters?: boolean
  contents: (SlotContent | null)[]     // aligned 1:1 with slotAreas
  activeIndex: number
  shared: Record<string, unknown>      // canvas-level view-state for useSummaryData (compare/scope/sel/vis)
  // The steps behind the board's plots, frozen when a plot was last added/replaced/re-scoped — what the
  // Parameters CSV and the figure provenance export (utils/boardProvenance). Absent on older boards.
  paramsSnapshot?: ParamsSnapshot
}

// One step of a board's undo history: the grid, the active slot and REFERENCES to the slot contents, so a
// plot that comes back keeps whatever was changed in it since. The references are raw objects: the proxy
// Vue makes for one is the same wherever it sits.
interface Arrangement {
  cols: number; rows: number; slotAreas: string[]; rowTracks?: string; colTracks?: string
  activeIndex: number
  contents: (SlotContent | null)[]
}
const sameList = <T>(a: readonly T[], b: readonly T[]) => a.length === b.length && a.every((v, i) => v === b[i])
// the active slot is not compared: picking a slot is not a change to undo
const sameArrangement = (a: Arrangement, b: Arrangement) =>
  a.cols === b.cols && a.rows === b.rows && a.rowTracks === b.rowTracks && a.colTracks === b.colTracks
  && sameList(a.slotAreas, b.slotAreas) && sameList(a.contents, b.contents)

export const useAnalysisLayoutStore = defineStore('analysisLayout', () => {
  const entries = ref<Record<string, LayoutEntry>>({})

  function ensure(key: string): LayoutEntry {
    if (!entries.value[key]) {
      const t = uniform(2, 2)
      entries.value[key] = { cols: t.cols, rows: t.rows, slotAreas: t.slots, contents: t.slots.map(() => null), activeIndex: 0, shared: {} }
    }
    return entries.value[key]
  }

  // ── Undo history: per board, this session only ────────────────────────────
  // Recorded here, not by the callers, so every way to rearrange a board is covered.
  const histories = new Map<string, UndoStack<Arrangement>>()
  const historyTick = ref(0)                              // the stacks are plain; this makes `canUndo` react
  const resizeStart = new Map<string, Arrangement>()      // a slider drag in progress: the board before it

  function arrangementOf(key: string): Arrangement {
    const e = ensure(key)
    return { cols: e.cols, rows: e.rows, slotAreas: [...e.slotAreas], rowTracks: e.rowTracks, colTracks: e.colTracks,
             activeIndex: e.activeIndex, contents: e.contents.map(c => toRaw(c)) }
  }
  function arrange(key: string, a: Arrangement) {
    Object.assign(ensure(key), { ...a, slotAreas: [...a.slotAreas], contents: [...a.contents] })
  }
  // Slot CONTENTS are kept by index: extra new slots are empty, dropped slots leave the board.
  function withTemplate(from: Arrangement, t: LayoutTemplate): Arrangement {
    return { cols: t.cols, rows: t.rows, slotAreas: t.slots, rowTracks: t.rowTracks, colTracks: t.colTracks,
             activeIndex: from.activeIndex < t.slots.length ? from.activeIndex : 0,
             contents: t.slots.map((_, i) => from.contents[i] ?? null) }
  }
  function recordFrom(key: string, before: Arrangement) {
    if (sameArrangement(before, arrangementOf(key))) return
    let h = histories.get(key)
    if (!h) histories.set(key, h = createUndoStack<Arrangement>())
    h.push(before)
    historyTick.value++
  }
  function rearrange(key: string, change: () => void) {
    endResize(key)
    const before = arrangementOf(key)
    change()
    recordFrom(key, before)
  }

  // A size slider while it moves: always from the board as it was when the drag started, so passing
  // through a smaller grid empties no slot. `endResize` (on release) makes the drag one step.
  function resizeLive(key: string, t: LayoutTemplate) {
    let start = resizeStart.get(key)
    if (!start) resizeStart.set(key, start = arrangementOf(key))
    arrange(key, withTemplate(start, t))
  }
  function endResize(key: string) {
    const start = resizeStart.get(key)
    if (!start) return
    resizeStart.delete(key)
    recordFrom(key, start)
  }

  const canUndo = (key: string) => (historyTick.value, histories.get(key)?.canUndo ?? false)
  const canRedo = (key: string) => (historyTick.value, histories.get(key)?.canRedo ?? false)
  function step(key: string, dir: 'undo' | 'redo') {
    endResize(key)
    const to = histories.get(key)?.[dir](arrangementOf(key))
    if (!to) return
    arrange(key, to)
    historyTick.value++
  }
  const undo = (key: string) => step(key, 'undo')
  const redo = (key: string) => step(key, 'redo')
  function clearHistory(key?: string) {
    if (key === undefined) { histories.clear(); resizeStart.clear() }
    else { histories.delete(key); resizeStart.delete(key) }
    historyTick.value++
  }
  /** The board's plots AND those its history can bring back: what a population rename has to reach. */
  function contentsAndHistory(key: string): SlotContent[] {
    const start = resizeStart.get(key)
    const held = [arrangementOf(key), ...(start ? [start] : []), ...(histories.get(key)?.held() ?? [])]
    return [...new Set(held.flatMap(a => a.contents))].filter(c => c !== null).map(c => reactive(c))
  }

  function applyTemplate(key: string, t: LayoutTemplate) {
    rearrange(key, () => arrange(key, withTemplate(arrangementOf(key), t)))
  }

  function setContent(key: string, i: number, c: SlotContent | null) {
    const e = ensure(key)
    if (i >= 0 && i < e.contents.length) rearrange(key, () => { e.contents[i] = c })
  }
  function setActive(key: string, i: number) {
    endResize(key)
    const e = ensure(key)
    if (i >= 0 && i < e.contents.length) e.activeIndex = i
  }
  // swap two slots' contents (drag-to-rearrange)
  function swap(key: string, a: number, b: number) {
    const e = ensure(key)
    if (a === b || a < 0 || b < 0 || a >= e.contents.length || b >= e.contents.length) return
    rearrange(key, () => { const t = e.contents[a]; e.contents[a] = e.contents[b]; e.contents[b] = t })
  }

  // Deep-clone a board's whole layout (template, slot contents incl. their state, shared view-state)
  // onto a new key — backs "duplicate board". Autosave then persists the new key. Falls back to a fresh
  // default board if the source has no layout yet. NB: any sidecar assets referenced in slot state
  // (filmstrip/image assetIds) are still SHARED after this raw clone — the caller must re-copy them to
  // new ids so the duplicate is independent (see TabbedCanvas.duplicateBoard).
  function duplicateEntry(srcKey: string, tgtKey: string) {
    const src = entries.value[srcKey]
    if (src) entries.value[tgtKey] = JSON.parse(JSON.stringify(src))
    else ensure(tgtKey)
  }

  // Drop ONE board's layout (e.g. closing a tab) so it doesn't linger in the store / autosaved JSON.
  function drop(key: string) { delete entries.value[key]; clearHistory(key) }

  function clear() { entries.value = {}; clearHistory() }

  // persistence with the project (analysisBoards.json): dump the tab layouts for a project, keyed
  // PROJECT-RELATIVE (`tab:<id>`, stripped of the `analysis:<uid>:` prefix) so the file never embeds the
  // uid — see utils/boardKeys. `groupKey` = `analysis:<uid>` for the current project.
  function serialize(groupKey: string): Record<string, LayoutEntry> {
    const out: Record<string, LayoutEntry> = {}
    const prefix = `${groupKey}:tab:`
    for (const [k, v] of Object.entries(entries.value)) if (k.startsWith(prefix)) out[relBoardKey(k)] = v
    return out
  }
  // ── Board autosave (→ analysisBoards.json) ────────────────────────────────
  // The /analysis board persisted on its own (no manual save button): a debounced, dirty-tracked POST
  // of the WHOLE board payload {tabs, layouts} for the current project, mirroring the module-canvas
  // autosave (canvasPanels). Board IMAGES are sidecar files (board-assets/), so this JSON stays small
  // and cheap to rewrite. Triggered by any deep change to the layouts OR the tab list.
  const _boardLastSaved: Record<string, string> = {}
  // The document version each project was last READ or WRITTEN at — the optimistic-concurrency token
  // the next write echoes back. See utils/boardDoc.ts.
  const _boardVersion: Record<string, number> = {}
  // Identifies THIS client's writes in the boards:changed broadcast. The server broadcasts before it
  // returns, so a writer cannot recognise its own echo by version — it still holds the pre-write one.
  const _clientId = shortId()

  function setVersion(uid: string, v: number) { if (Number.isFinite(v)) _boardVersion[uid] = v }
  function versionOf(uid: string) { return _boardVersion[uid] ?? 0 }

  // Pull the current document and put it in the stores. Used by both recovery paths: a write rejected
  // as stale, and another client's `boards:changed`.
  async function reloadBoards(uid: string) {
    const groupKey = `analysis:${uid}`
    const r = await tryApi(getJson<{ boards?: BoardsDoc } | null>('/api/projects/boards', { query: { projectUid: uid } }))
    const body = r.ok ? r.data : null
    if (!body?.boards) return false
    useAnalysisTabsStore().load(groupKey, tabGroupOf(body.boards) as never)
    load(groupKey, body.boards.layouts as never)
    setVersion(uid, body.boards.version)
    _boardLastSaved[uid] = ''   // whatever we were about to save no longer describes the document
    return true
  }

  // Write-behind autosave (shared helper — utils/debouncedSave). The helper owns the timer and the
  // restore suppression; the version/conflict handling below is this store's own.
  const _autosave = debouncedSave(async () => {
    // lazy import projectMeta to avoid a store-init cycle (projectMeta → analysisLayout)
    const { useProjectMetaStore } = await import('./projectMeta')
    const uid = useProjectMetaStore().current?.uid
    if (!uid) return
    const groupKey = `analysis:${uid}`
    const boards = boardsPayload(useAnalysisTabsStore().serialize(groupKey), serialize(groupKey))
    const s = JSON.stringify(boards)
    if (_boardLastSaved[uid] === s) return   // nothing changed → no request
    _boardLastSaved[uid] = s
    let saved: { version?: number } | null
    try {
      // quiet on 409: a stale version is resolved below (reload + its own warning)
      saved = await postJson<{ version?: number } | null>('/api/projects/boards',
        { projectUid: uid, boards, version: versionOf(uid), clientId: _clientId }, { quiet: [409] })
    } catch (e) {
      if (!(e instanceof ApiError && e.status === 409)) return   // logged by the client; autosave is best-effort
      // Another client (or tab) wrote since we loaded. Take THEIR document rather than overwrite
      // it — this whole file is one blob, so "retry with our copy" would just move the clobber one
      // step later and lose their boards instead of ours. The debounced edit that lost the race is
      // dropped; the user sees the current state instead of silently destroying someone's work.
      _boardLastSaved[uid] = ''
      if (await reloadBoards(uid)) {
        const { useLogStore } = await import('./log')
        useLogStore().warn('Boards were changed elsewhere — reloaded, your last edit was not saved.',
                           { source: 'analysis' })
      }
      return
    }
    if (typeof saved?.version === 'number') setVersion(uid, saved.version)
  }, { wait: 800 })
  // A VIEW-ONLY session (the headless board render, modules/BoardRenderView.vue) shows boards without
  // owning them: panels settle their own state on first render (a resolved segmentation, a default
  // column), and saving that would rewrite the project's boards from a window nobody is using.
  let _readOnly = false
  function setReadOnly(v: boolean) { _readOnly = v }
  const scheduleBoardAutosave = () => { if (!_readOnly) _autosave.schedule() }

  // Re-key the loaded layouts onto the CURRENT project's group (`analysis:<uid>`) — tolerating both the
  // new relative form (`tab:<id>`) and a legacy baked-in `analysis:<oldUid>:tab:<id>` — so a project's
  // boards survive a uid change (import-as-copy / rename) instead of orphaning. See utils/boardKeys.
  function load(groupKey: string, map: Record<string, LayoutEntry> | null | undefined) {
    clearHistory()   // its steps point at the contents being replaced
    // don't echo the just-loaded board straight back to disk. The suppression window is derived from
    // the autosave's own debounce (utils/debouncedSave), so the two can't drift apart.
    _autosave.duringRestore(() => {
      for (const [k, v] of Object.entries(rekeyBoards(groupKey, map))) entries.value[k] = v
    })
  }

  // Autosave on any change to the grid layouts (slot contents incl. strip cells) or the tab list.
  const tabsStore = useAnalysisTabsStore()
  watch([entries, () => tabsStore.entries], scheduleBoardAutosave, { deep: true })

  // Another client wrote the boards → pick it up, so a second browser tab converges instead of sitting
  // on a stale document until reload. `load()` already suppresses the echo autosave (duringRestore
  // holds past the debounce window), and shouldReloadBoards drops our own broadcast.
  import('./ws').then(({ useWsStore }) => {
    useWsStore().on('boards:changed', (frame: unknown) => {
      import('./projectMeta').then(({ useProjectMetaStore }) => {
        const uid = useProjectMetaStore().current?.uid
        if (uid && shouldReloadBoards(frame as never, uid, versionOf(uid), _clientId)) void reloadBoards(uid)
      })
    })
  })

  return { entries, ensure, applyTemplate, resizeLive, endResize, setContent, setActive, swap,
           canUndo, canRedo, undo, redo, clearHistory, contentsAndHistory, duplicateEntry, drop, clear,
           serialize, load, setVersion, reloadBoards, setReadOnly }
})

// Replace the live instance on hot-reload — see the note in `stores/customModules.ts`.
if (import.meta.hot) import.meta.hot.accept(acceptHMRUpdate(useAnalysisLayoutStore, import.meta.hot))
