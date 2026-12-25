import { defineStore, acceptHMRUpdate } from 'pinia'
import { ref, watch } from 'vue'
import { useLogStore } from './log'
import { getJson, tryApi } from '../utils/api'
import { useTaskStore } from './tasks'
import { useProjectStore, type CciaImage } from './project'
import { frameTargetsOpenProject, newImageUidsOf, frameImageUidsOf } from '../utils/taskScope'
import { useProjectMetaStore } from './projectMeta'
import { useTaskDefsStore } from './taskDefs'
import { useLabCaptureStore } from './labCapture'
import { usePushStore } from './push'
import { useLinkedSelectionStore, linkedSourceKey, outlineSource } from './linkedSelection'
import { useBlackboardStore } from './blackboard'
import { useAppControlStore } from './appControl'
import { fetchRecentOutcomes, newestFinishedAt, recoveredTaskFrames } from '../utils/taskReconcile'
import { fetchInFlightTasks, adoptableTasks, adoptsForeignTask, staleInFlightStatuses, expiredCancels } from '../utils/runningTasks'
import { debouncedLatest } from '../utils/debouncedLatest'
import { useViewerStore } from './viewer'
import { scratchLayerFrame } from '../utils/viewer/scratchLayers'
import { markTtlSeconds } from '../utils/viewer/markLifetime'
import { pickBoardTab } from '../utils/boardNav'
import { openViewerWindow, viewerOpenAnswer } from '../utils/viewerWindow'
import { replyToRequest } from '../utils/viewer/viewerRequest'
import { popoutRouteOfWindow } from '../lib/popout'
import { parseRailTime } from '../utils/taskElapsed'
import { adoptsRailJob, railJobRow } from '../utils/railJobs'
import { invalidateSystemEnvs } from '../utils/systemEnvs'
import { HPC_ENV_JOB_ID, HPC_CLEAN_JOB_ID, notifyHpcEnvChanged } from '../utils/hpcSettings'
import { writtenImageVersion } from '../utils/taskResultVersion'
import { extraMetaAfterCalibrationEdit } from '../utils/physicalSize'
import { refusalLines } from '../utils/chainManual'

// `signedOut`: the backend is up but refuses this browser — it has no sign-in cookie (the API token,
// app/src/api_token.jl). Only reachable in dev, where Vite serves the page without the backend's gate.
export type WsStatus = 'connecting' | 'connected' | 'disconnected' | 'error' | 'signedOut'

type MessageHandler = (data: Record<string, unknown>) => void
const handlers = new Map<string, MessageHandler[]>()


// Stable identifier for THIS browser tab / process (BIDIR PR #8 — list_open_plots registry). Sent on
// every WS reconnect via `viewer:hello`, then threaded into every /api/viewer/plots/{register,
// deregister} POST so the server can drop THIS tab's registry entries when the socket disconnects
// without affecting a second tab that registered the same persistKey. Lives in `utils/clientId.ts`
// so a Vitest importer can pull it without dragging this file's DOM-reading transitive deps —
// re-exported here for legacy import sites.
import { wsClientId as _CLIENT_ID } from '../utils/clientId'
import { isTerminalStatus } from '../lib/taskStatus'
export { wsClientId } from '../utils/clientId'

export const useWsStore = defineStore('ws', () => {
  const status = ref<WsStatus>('disconnected')
  // Successful connections so far (1 = the first). A reconnect is `connects > 1` — watch THIS, not
  // `status`, when you need to know one happened: a paused watcher (a page hidden under <KeepAlive>)
  // sees only the latest value, and connected→disconnected→connected reads as no change.
  const connects = ref(0)
  const lastPong = ref<string | null>(null)

  let socket: WebSocket | null = null
  let reconnectTimer: ReturnType<typeof setTimeout> | null = null
  let connectTimeoutTimer: ReturnType<typeof setTimeout> | null = null
  // Outcome backstop (see utils/taskReconcile.ts): polls how in-flight tasks ENDED, because the frame
  // that says so is droppable. Only runs while something is actually in flight in this tab, so an idle
  // app issues no extra requests.
  let outcomePollTimer: ReturnType<typeof setInterval> | null = null
  let outcomeSince = ''
  // Tasks whose terminal frame we RECONSTRUCTED. If the real one then turns up late, it must be
  // swallowed: re-running the completion side effects would refetch plots, reload viewer and — the one
  // that actually corrupts something — count a second attempt in the observer's completion watch.
  // Same idea as the console's SEEN_TERM. Cleared per id, so a later run under that id works normally.
  const recovered = new Set<string>()
  const OUTCOME_POLL_MS = 3000

  // A refused upgrade looks like any failed socket, so ask a plain route: 401 means the backend is up
  // and this browser is not signed in. Keeps reconnecting — signing in from another tab then just works.
  async function detectSignedOut() {
    // quiet: a probe during reconnect — 401 is the answer it looks for, and "backend down" is
    // already what 'disconnected' says
    const r = await tryApi(getJson('/api/diagnostics', { quiet: true }))
    if (!r.ok && r.status === 401 && status.value !== 'connected') status.value = 'signedOut'
  }

  function connect() {
    // Only skip if already OPEN; do not skip if stuck in CONNECTING — the
    // socket may be hung from a previous attempt during server startup.
    if (socket && socket.readyState === WebSocket.OPEN) return

    // Kill any hung socket that never left CONNECTING.
    if (socket && socket.readyState === WebSocket.CONNECTING) {
      socket.onopen = null; socket.onerror = null; socket.onclose = null
      socket.close()
      socket = null
    }

    status.value = 'connecting'
    const log = useLogStore()
    log.info('Connecting to Julia backend…', { source: 'ws' })

    // Match the page's scheme: under TLS (`[tls].enabled` / CECELIA_TLS=1) a `ws://` socket is either
    // mixed-content-blocked or a plaintext handshake against the TLS listener — the badge flaps while REST works.
    const wsScheme = location.protocol === 'https:' ? 'wss' : 'ws'
    socket = new WebSocket(`${wsScheme}://${location.host}/ws`)

    // Force-retry if the handshake hasn't completed within 5 s (e.g. Julia still starting).
    if (connectTimeoutTimer) clearTimeout(connectTimeoutTimer)
    connectTimeoutTimer = setTimeout(() => {
      if (socket && socket.readyState === WebSocket.CONNECTING) {
        socket.onopen = null; socket.onerror = null; socket.onclose = null
        socket.close()
        socket = null
        scheduleReconnect()
      }
    }, 5000)

    socket.onopen = () => {
      if (connectTimeoutTimer) { clearTimeout(connectTimeoutTimer); connectTimeoutTimer = null }
      status.value = 'connected'
      connects.value++
      if (reconnectTimer) { clearTimeout(reconnectTimer); reconnectTimer = null }
      useLogStore().info('Connected to Julia backend', { source: 'ws' })
      // A reconnect means the backend may have restarted, so its outcome ring is a different one —
      // start reading it from the beginning again rather than from a cursor it never issued.
      outcomeSince = ''
      recovered.clear()
      // Read the backend's log ring from wherever this tab left off. On a cold load that is the whole
      // ring (the console opens on what already happened, instead of empty until the next line); on a
      // reconnect it is everything said while we were away — including a restart's startup banner and
      // whatever the runner reported in the meantime.
      useLogStore().backfill()
      startOutcomePoll()
      void adoptInFlight()
      // BIDIR PR #8 — announce this tab's clientId so the backend can key WS-disconnect cleanup
      // of the plot registry (and any other future per-tab bag) to THIS socket. Sent before the
      // ping so the id is set the moment any subsequent register POST lands.
      send({ type: 'viewer:hello', clientId: _CLIENT_ID })
      ping()
    }

    socket.onmessage = (event) => {
      dispatch(JSON.parse(event.data) as Record<string, unknown>)
    }

    socket.onclose = () => {
      if (connectTimeoutTimer) { clearTimeout(connectTimeoutTimer); connectTimeoutTimer = null }
      stopOutcomePoll()
      const wasConnected = status.value === 'connected'
      status.value = 'disconnected'
      if (wasConnected) {
        useLogStore().warn('Connection to Julia backend lost — retrying in 3 s', { source: 'ws' })
      }
      void detectSignedOut()
      scheduleReconnect()
    }

    socket.onerror = () => {
      status.value = 'error'
      useLogStore().error('WebSocket error — check that the Julia server is running', { source: 'ws' })
    }
  }

  /**
   * Pull the backend's in-flight set into the task list.
   *
   * The other half of the same idea as `startOutcomePoll`: this store only ever learns about tasks from
   * frames it happened to receive, so a reload (or a second tab, or another machine) mid-run showed an
   * empty task list while the backend was busy — and the terminal frames then landed on rows that didn't
   * exist. Runs on every (re)connect, because a reconnect can mean the backend restarted OR that this tab
   * was away while work carried on.
   *
   * The browser half of the task console's `_reconcile_snapshot!` — same route, same fields, mirrored
   * because the clients share no runtime. It deliberately does NOT copy the console's retire-on-miss rule:
   * `startOutcomePoll` recovers the REAL outcome of a row that vanished, rather than guessing "ended".
   */
  async function adoptInFlight(signal?: AbortSignal) {
    const projectUid = useProjectMetaStore().current?.uid ?? ''
    if (!projectUid) return                      // nothing to resolve image names against yet
    const rows = await fetchInFlightTasks(signal)
    if (!rows.length) return
    const project = useProjectStore()
    const imageNames: Record<string, string> = {}
    for (const set of project.sets) for (const img of set.images) imageNames[img.uid] = img.name
    const defs = useTaskDefsStore()
    void defs.ensureLoaded()                     // fire-and-forget; labelFor falls back to the fun name
    const tasks = useTaskStore()
    // scheduler id → the store row wearing it. A chain row's scheduler id lives on `backendTaskId`
    // while its own `id` is the synthetic `runId::nodeId::imageUid` key, so the map keeps both ends.
    const byBackendId = new Map(tasks.tasks.map(t => [t.backendTaskId || t.id, t]))
    tasks.adopt(adoptableTasks(rows, {
      projectUid, imageNames, labelFor: (f: string) => defs.labelFor(f),
    }, id => byBackendId.has(id)))
    // …and repair the rows adoption skipped: one that started while the socket was down never got its
    // `running` frame and would sit at Queued for the rest of the run (utils/runningTasks.ts).
    for (const r of staleInFlightStatuses(rows, id => byBackendId.get(id)))
      tasks.setStatus(r.id, r.status, { startedAt: r.startedAt, pool: r.pool })
  }

  // A task started from ANOTHER socket (Claude in the user's session, a second tab) arrives as frames for
  // an id with no row — pull the snapshot so it gets one (`adoptsForeignTask`). Debounced: a set task's
  // burst of frames, or several started at once, is one fetch.
  const adoptSoon = debouncedLatest<void>((_a, _isCurrent, signal) => adoptInFlight(signal), { wait: 300 })

  // A reload races: the socket usually opens BEFORE the project finishes loading, and until it has, a
  // snapshot row can't be resolved to an image name (so `adoptInFlight` declines). Retry when a project
  // appears — which also covers switching projects, where the other project's in-flight work belongs in
  // the list too.
  watch(() => useProjectMetaStore().current?.uid, uid => { if (uid) void adoptInFlight() })

  // ONE path for every task/chain frame — whether it arrived on the socket or was RECONSTRUCTED from
  // the backend's outcome ring (see startOutcomePoll). That's what makes the backstop a fix for all five
  // completion listeners (this store's image-status/dataVersion/meta refresh, useViewerAutoUpdate's viewer
  // refresh, TasksModule's auto-follow, useOverlayAutoShow, the observer's completion watch) instead of a
  // second, drifting copy of the completion side effects.
  function dispatch(data: Record<string, unknown>) {
    const type = data.type as string | undefined

    // A late REAL terminal frame for a task we already recovered: drop it whole, listeners included.
    // Keyed by the SCHEDULER task id, which both carriers put on `taskId`.
    if (!data.recovered && (type === 'task:status' || type === 'chain:node:done' ||
                            type === 'chain:node:failed')) {
      const tid = String(data.taskId ?? '')
      const terminal = type !== 'task:status' || isTerminalStatus(String(data.status ?? ''))
      if (tid && terminal && recovered.has(tid)) {
        recovered.delete(tid)
        return
      }
    }

    if (type === 'pong') {
      lastPong.value = new Date().toISOString()
    }

    if (type === 'error') {
      useLogStore().error(
        String(data.message ?? 'Unknown server error'),
        { source: 'ws', detail: JSON.stringify(data, null, 2) }
      )
    }

    // Everything the BACKEND SIDE says: its own @info/@warn/@error, plus every line the legacy bridge,
    // the preview worker, the Pluto server and the detached runner produce (they are all on the one log
    // rail now — see app/src/log_stream.jl). The record carries `source`, `detail`, `ts` and `seq`;
    // `pushServer` is what reads them, including the gap check that repairs a dropped frame.
    if (type === 'server:log') {
      useLogStore().pushServer(data as Parameters<ReturnType<typeof useLogStore>['pushServer']>[0])
    }

    // a lab-log entry was appended by ANY path (incl. an external Chat-to-Claude MCP session) — reload
    // an open panel if it's for the current project. Reuses notifyAppended() (bumps the tick the panel
    // watches). Covers the case the frontend didn't initiate the append, so it has no other signal.
    if (type === 'lab_log_updated') {
      const puid = String(data.projectUid ?? '')
      if (puid && puid === useProjectMetaStore().current?.uid) useLabCaptureStore().notifyAppended()
    }

    // BIDIR Part 5 PR #3: push pairing changes + push delivery signals. Fired by
    // api/src/push_api.jl (on pair-write) and api/src/push_writer.jl (on stale-clear +
    // successful push). The frontend consumers watch these to flip the "paired ✓" chip
    // without waiting for the next Share click, and to show a transient "sent ✓" state.
    // Any listener wanting per-project scoping filters on `projectUid` themselves.
    // `movies:changed` (FIGURES_PLAN) — a figure saved / re-made / deleted, which no task reports; the
    // Movies & figures page re-lists. Same tick: one more kind on the same thin store.
    if (type === 'push_target:changed' || type === 'push:sent' || type === 'captures:changed' ||
        type === 'movies:changed') {
      // Delivery model matches lab_log_updated: publish a bumped tick on the push store, panel
      // components decide whether to refetch. Kept intentionally cheap in the dispatch path.
      // `captures:changed` (post-PR #3) rides the same store because Kiwi is the only consumer
      // and adding a second store for one event would be premature.
      usePushStore().notify(String(data.type), data as Record<string, unknown>)
    }

    // BIDIR Part 4 (Blackboard) — content-changed pings from create/revise/restore/prune/delete.
    // Separate store from `push` because the shapes don't overlap and the consumer set is different
    // (`/blackboard` module page only). Same thin-dispatcher pattern.
    if (type === 'blackboard:changed') {
      useBlackboardStore().notify(String(data.projectUid ?? ''))
    }

    // Bidirectional point-out (BIDIR_CONTEXT_PLAN Part 3, PR #4). Claude's mark_tracks / mark_cells
    // MCP tools deliver here — same delivery model as task:status. Route into the existing highlight
    // setters so a viewer that already renders track/pick outlines paints Claude's pointer with the
    // same shader path, no per-consumer branch. Scope is per (image, vn): a mark on a different vn
    // must not narrow the current one (track/label id namespaces are per-vn — see TrackHighlight /
    // PickHighlight docstrings in stores/viewer.ts).
    if (type === 'viewer:mark') {
      const viewer = useViewerStore()
      const projectUid = String(data.projectUid ?? '')
      const imageUid   = String(data.imageUid   ?? '')
      const valueName  = String(data.valueName  ?? '')
      const label      = String(data.label      ?? '')
      const openProj   = useProjectMetaStore().current?.uid ?? ''
      // Silently drop a mark aimed at a different project (a stray broadcast from a shared server)
      // — a same-project stale-image mark (image not currently open) still lands so the highlight
      // shows the moment the user switches to that image.
      if (projectUid && openProj && projectUid !== openProj) return
      // Every kind lapses at the frame's TTL (`utils/viewer/markLifetime.ts`).
      const ttl        = markTtlSeconds(data.ttlSeconds)
      if (data.kind === 'track') {
        const trackIds = Array.isArray(data.trackIds)
          ? (data.trackIds as unknown[]).map(v => Number(v)).filter(n => Number.isFinite(n)) : []
        if (imageUid && valueName && trackIds.length) {
          // origin='claude' distinguishes this mark from a user's Show / cockpit selection so plot
          // consumers (Decision 19) can paint a distinct visual + "C" glyph. Same bag, different
          // provenance — the last writer still wins.
          viewer.setTrackHighlight({ imageUid, valueName, trackIds, label, origin: 'claude', ttlSeconds: ttl })
          // Also mirror into the shared linkedSelection bag (LINKED_BRUSHING_PLAN.md Follow-up 1
          // precursor). Any future subscriber that reads linkedSelection ('tracks') scope sees
          // Claude's mark alongside user brushes — same code path, no per-writer branch.
          useLinkedSelectionStore().set({ scope: 'tracks', ids: trackIds, source: 'claude:mark_tracks', sourcePlotId: 'claude:mark_tracks',
                                          perSource: { [linkedSourceKey(imageUid, valueName)]: trackIds } })
        }
      } else if (data.kind === 'cell') {
        const labels = Array.isArray(data.labels)
          ? (data.labels as unknown[]).map(v => Number(v)).filter(n => Number.isFinite(n)) : []
        const focusId = Number(data.focusId ?? 0)
        if (imageUid && valueName && labels.length) {
          viewer.setPickHighlight({ imageUid, valueName, labels, focusId, label, origin: 'claude', ttlSeconds: ttl })
          useLinkedSelectionStore().set({ scope: 'cells', ids: labels, source: 'claude:mark_cells', sourcePlotId: 'claude:mark_cells',
                                          perSource: { [linkedSourceKey(imageUid, valueName)]: labels } })
        }
      } else if (data.kind === 'ui') {
        // BIDIR PR #5. Ephemeral UI-anchor pointer; PointerBubble resolves the anchor and paints.
        const markerId = String(data.markerId ?? '')
        const anchor   = String(data.anchor   ?? '')
        if (markerId && anchor) viewer.pushUiMark({ markerId, anchor, label, ttlSeconds: ttl })
      } else if (data.kind === 'freeform') {
        const markerId = String(data.markerId ?? '')
        const target   = String(data.target   ?? '')
        const overlay  = Array.isArray(data.overlay)
          ? (data.overlay as Array<Record<string, unknown>>).map(o => ({
              kind: String(o.kind ?? ''),
              geom: o.geom,
              ...(o.label ? { label: String(o.label) } : {}),
            })).filter(o => o.kind)
          : []
                if (markerId && target && overlay.length) {
          viewer.pushFreeformMark({
            markerId, target, overlay, label, ttlSeconds: ttl,
            imageUid: imageUid || undefined, valueName: valueName || undefined,
          })
        }
      } else if (data.kind === 'select') {
        // LINKED_BRUSHING follow-up — `select_on_plot` MCP tool. Reverse of the plot-brush emit
        // shape: Claude passes multiple `(imageUid, valueName, pop, ids)` scopes and we write ONE
        // linkedSelection bag with the full perSource map so every subscribed plot lights up in a
        // single update. `objectKind` picks the scope (tracks / cells). The viewer outline is one
        // bag, so it gets ONE source — the open image's (`outlineSource`) — using the same shader
        // path as `mark_tracks` / `mark_cells`.
        const objectKind = String(data.objectKind ?? '')
        if (objectKind !== 'track' && objectKind !== 'cell') return
        const rawSources = Array.isArray(data.sources) ? (data.sources as Array<Record<string, unknown>>) : []
        const perSource: Record<string, number[]> = {}
        const flat: number[] = []
        const valid: Array<{ imageUid: string; valueName: string; ids: number[] }> = []
        for (const s of rawSources) {
          const uid = String(s.imageUid ?? '')
          const vn  = String(s.valueName ?? '')
          const pop = String(s.pop ?? '')
          const ids = Array.isArray(s.ids) ? (s.ids as unknown[]).map(v => Number(v)).filter(n => Number.isFinite(n)) : []
          if (!uid || !vn || !ids.length) continue
          perSource[linkedSourceKey(uid, vn, pop)] = ids
          for (const id of ids) flat.push(id)
          valid.push({ imageUid: uid, valueName: vn, ids })
        }
        const shown = outlineSource(valid, viewer.openImage?.imageUid)
        // two pops on the outlined (image, vn) share its id space — outline their union, not just the first
        const ids = shown ? [...new Set(valid.filter(v => v.imageUid === shown.imageUid && v.valueName === shown.valueName)
                                             .flatMap(v => v.ids))] : []
        if (shown && objectKind === 'track') {
          viewer.setTrackHighlight({ imageUid: shown.imageUid, valueName: shown.valueName, trackIds: ids, label, origin: 'claude', ttlSeconds: ttl })
        } else if (shown) {
          viewer.setPickHighlight({ imageUid: shown.imageUid, valueName: shown.valueName, labels: ids, focusId: 0, label, origin: 'claude', ttlSeconds: ttl })
        }
        if (flat.length) {
          useLinkedSelectionStore().set({
            scope: objectKind === 'track' ? 'tracks' : 'cells',
            ids: flat, source: 'claude:select_on_plot', sourcePlotId: 'claude:select_on_plot',
            perSource,
          })
        }
      } else if (data.kind === 'tile') {
        // `mark_tile`: a Set-of-Mark tile id ("B3"). `TileMarkOverlay` in the viewer draws it.
        const markerId = String(data.markerId ?? '')
        const cellId   = String(data.cellId   ?? '')
        if (markerId && imageUid && cellId) viewer.pushTileMark({ markerId, imageUid, cellId, label, ttlSeconds: ttl })
      } else if (data.kind === 'plot') {
        // BIDIR PR #4b. Plot point-out — Claude's "look at THIS spot on that panel". Consumers
        // (per plot family) filter by `(family, plotId, cell?)` and render a marker at their
        // `getFrame().fromNorm(u, v)`.
        const markerId = String(data.markerId ?? '')
        const family   = String(data.family   ?? '')
        const plotId   = String(data.plotId   ?? '')
        const u = Number(data.u)
        const v = Number(data.v)
        const cell = String(data.cell ?? '')
                if (markerId && family && plotId && Number.isFinite(u) && Number.isFinite(v)) {
          viewer.pushPlotMark({
            markerId, family, plotId, u, v,
            ...(cell ? { cell } : {}),
            label, ttlSeconds: ttl,
          })
        }
      }
    }

    // An agent's scratch layer (`show_layer` in run_scratch → POST /api/viewer/scratch-layer): into the
    // viewer's bag for that image, which the popup reads through the storage bridge. Create-only — no
    // frame removes one; only the user's close does (docs/todo/SCRATCH_VIEWS_PLAN.md → S3).
    if (type === 'viewer:scratchLayer') {
      const openProj = useProjectMetaStore().current?.uid ?? ''
      const push = scratchLayerFrame(data)
      if (push && !(push.layer.projectUid && openProj && push.layer.projectUid !== openProj))
        useViewerStore().setScratchLayer(push.imageUid, push.kind, push.layer)
    }

    // Viewer navigation — Claude's `seek_viewer` MCP tool (RUBBER_DUCK_FIT_PLAN P2). Fires when
    // Claude wants the user to look at a specific (t, z) but hasn't got a capture to point at.
    // Delivered by `api/src/viewer_nav_api.jl::api_viewer_seek`. Routes into the same
    // `pendingViewState.focus` bag Kiwi Refocus writes to — no new frontend state, the popup's
    // watcher on pendingViewState applies the seek exactly like a legacy-capture Refocus click.
    if (type === 'viewer:seek') {
      const viewer     = useViewerStore()
      const projectUid = String(data.projectUid ?? '')
      const imageUid   = String(data.imageUid   ?? '')
      const openProj   = useProjectMetaStore().current?.uid ?? ''
      // Same cross-project guard as viewer:mark — don't move the camera on a stray broadcast
      // aimed at a project we're not on.
      if (projectUid && openProj && projectUid !== openProj) return
      const focusRaw = (data.focus ?? {}) as Record<string, unknown>
      const t = Number(focusRaw.t)
      const z = Number(focusRaw.z)
      const focus: { t?: number; z?: number } = {}
      if (Number.isFinite(t)) focus.t = t
      if (Number.isFinite(z)) focus.z = z
      if (imageUid && (focus.t !== undefined || focus.z !== undefined)) {
        viewer.setPendingViewState({ focus, imageUid })
      }
    }

    // Claude's `open_in_viewer` MCP tool (`api/src/viewer_request.jl` → `api_viewer_open`): the MAIN
    // window on that project opens the image in the viewer as the image table's eye does, and answers.
    // A pop-out never does — it would open a viewer from the viewer.
    if (type === 'viewer:open') {
      const projectUid = String(data.projectUid ?? '')
      const imageUid   = String(data.imageUid   ?? '')
      const requestId  = String(data.requestId  ?? '')
      if (popoutRouteOfWindow() !== null || !requestId || !imageUid) return
      if (!projectUid || projectUid !== (useProjectMetaStore().current?.uid ?? '')) return
      const valueName = String(((data.args ?? {}) as Record<string, unknown>).valueName ?? '') || undefined
      useProjectStore().openImageUid = imageUid
      replyToRequest(requestId, viewerOpenAnswer(openViewerWindow({ projectUid, imageUid, valueName })))
    }

    // Viewer navigation — Claude's `open_analysis_board_plot` MCP tool (RUBBER_DUCK_FIT_PLAN P2B).
    // Fires when Claude wants the user to look at a plot that isn't currently on screen. Path is
    // a plain Vue Router route (`/analysis`, `/gate`, …); `boardName`, when set, selects the tab
    // on the destination page (only meaningful for `/analysis`). Ambiguity and no-match cases are
    // resolved MCP-side — the frame only arrives when there's exactly one target to navigate to.
    if (type === 'viewer:navigate') {
      const projectUid = String(data.projectUid ?? '')
      const openProj   = useProjectMetaStore().current?.uid ?? ''
      if (projectUid && openProj && projectUid !== openProj) return
      const path      = String(data.path ?? '')
      const boardName = String(data.boardName ?? '')
      if (!path) return
      // Dynamic import — `main.ts` calls `createWebHashHistory()` at module load, which throws
      // in vitest's node env (`location is not defined`). A dynamic import keeps ws.ts safe to
      // import in tests; the browser only pays the (already-loaded) main-chunk cost.
      void import('../main').then(({ router }) => router.push(path).then(() => {
        // board selection waits for `/analysis` to mount (`utils/boardNav.ts`)
        if (path === '/analysis' && boardName) void pickBoardTab(projectUid || openProj, boardName)
      }))
    }

    // Software-update apply is one long POST (download → extract → on dev, `npm install` + `npm run
    // build`, minutes on a fresh box). Without a live signal the "Updating…" button reads as a hang.
    // Backend broadcasts a step string per stage; mirror it into `appCtl.updateMsg` so the Settings
    // panel shows what's happening. Completion still comes from the POST response.
    if (type === 'update:progress') {
      const step = String(data.step ?? '')
      if (step) useAppControlStore().updateMsg = `Updating — ${step}…`
    }

    // Another window staged an update or a revert: this one shows "Restart to finish" too.
    if (type === 'update:staged' || type === 'update:revert-staged')
      useAppControlStore().markStaged(type === 'update:staged' ? 'update' : 'revert')

    if (type === 'task:progress') {
      const taskId   = String(data.taskId ?? '')
      const progress = Number(data.progress ?? 0)
      if (taskId) useTaskStore().setProgress(taskId, progress)
    }

    // A cluster run's stage (hpc_api / dispatch.jl): uploading → queued → running → downloading.
    if (type === 'task:hpc') {
      const taskId = String(data.taskId ?? '')
      if (taskId) useTaskStore().setHpc(taskId, String(data.stage ?? ''), String(data.jobId ?? ''))
    }

    if (type === 'task:log') {
      const taskId = String(data.taskId ?? '')
      const line   = String(data.line   ?? '')
      if (taskId) useTaskStore().appendLog(taskId, line)
    }

    // The answer to a `task:cancel` (api/src/sockets.jl → handle_task_cancel): `found: false` means no
    // part of the backend was running that id, so the row's pending "cancelling…" is withdrawn.
    if (type === 'task:cancel:ack') {
      const taskId = String(data.taskId ?? '')
      if (taskId) useTaskStore().cancelAcked(taskId, data.found === true)
    }

    if (type === 'task:status') {
      const taskId  = String(data.taskId ?? '')
      const status  = String(data.status ?? '')
      // imageUid is now sent by the backend on every status message
      const imageUid = String(data.imageUid ?? '')
        || useTaskStore().tasks.find(t => t.id === taskId)?.imageUid
        || ''
      if (taskId && status) {
        // A FAILED run gets a console line. Its `[ERROR] …` output went only to `task:log`, i.e. into
        // one row's log drawer — so the console, the thing that is meant to answer "did anything go
        // wrong", stayed empty through every failed segmentation. The drawer is still where the full
        // run log lives; this is the notification, with the tail of that log as the detail.
        if (status === 'failed') {
          const t = useTaskStore().tasks.find(x => x.id === taskId)
          const tail = (t?.log ?? []).slice(-40).join('\n')
          useLogStore().error(
            `Task failed: ${t?.label ?? taskId}${t?.imageName ? ` — ${t.imageName}` : ''}`,
            { source: 'task', detail: tail || undefined },
          )
        }
        // A job the backend started (cluster env install, model weights) has no row until this frame.
        const job = { taskId, status, fun: String(data.fun ?? ''), pool: String(data.pool ?? ''),
                      startedAt: parseRailTime(data.startedAt) }
        if (adoptsRailJob(job, useTaskStore().tasks.find(t => t.id === taskId))) {
          useTaskStore().adoptJob(railJobRow(job))
        }
        if (adoptsForeignTask(job, id => useTaskStore().tasks.some(t => (t.backendTaskId || t.id) === id)))
          adoptSoon.schedule()
        // the backend's own timestamps — see utils/taskElapsed.ts for why they beat stamping locally
        useTaskStore().setStatus(taskId, status as any, {
          startedAt:  parseRailTime(data.startedAt),
          finishedAt: parseRailTime(data.finishedAt),
          pool:       String(data.pool ?? '') || undefined,
        })
        // An opt-in pixi env install (system_api.jl's `_run_env_install`) ends with a `done`/`failed`
        // task:status. Invalidate the systemEnvs cache so the next `getSystemEnvs()` — the advisor
        // re-runs on the model dropdown's next interaction — reads the new `installed` state.
        // Prefix check keeps the invalidation scoped: no other task type touches this cache.
        if (taskId.startsWith('system-env-install:') && (status === 'done' || status === 'failed')) {
          invalidateSystemEnvs()
        }
        // The cluster env install or clean-up (hpc_api.jl) — Settings → HPC re-reads the env state.
        if ((taskId === HPC_ENV_JOB_ID || taskId === HPC_CLEAN_JOB_ID) &&
            isTerminalStatus(status)) {
          notifyHpcEnvChanged()
        }
        if (imageUid) {
          if (status === 'running') {
            useProjectStore().updateImageStatus(imageUid, 'converting')
          } else if (status === 'done' || status === 'failed') {
            useProjectStore().updateImageStatus(imageUid, status as any)
          }
        }
        // A set task names every member in `imageUids` (`imageUid` is only the representative), so act
        // on all of them. `done` → bump each data version so only the plots showing them refetch.
        const uids = frameImageUidsOf(data)
        if (status === 'done') for (const u of uids) useProjectStore().bumpDataVersion(u)
        // ANY end re-reads each touched image's meta: a done run may have changed filepaths/labels/
        // value_names, and every end closes the run log's `running` entry, which the module page's
        // result line reads (it stuck at "running" after a cancel). The runner sends a second terminal
        // frame AFTER `close_run_log!`; the early `cancelled` from `cancel_task!` races the close.
        const projectUid = useProjectMetaStore().current?.uid
        if (projectUid && isTerminalStatus(status))
          for (const u of uids) useProjectStore().refreshImageMeta(projectUid, u)
      }
    }

    if (type === 'chain:log') {
      const line = String(data.line ?? '')
      // Forward to console bar
      if (line.startsWith('ERROR ')) {
        useLogStore().error(line, { source: 'chain' })
      } else {
        useLogStore().info(line, { source: 'chain' })
      }
      // Also route to the matching task entry's log.
      // Chain log format: "[imageUid/nodeId] actual line"
      // runId is NOT in the log prefix — match all task entries whose nodeId+imageUid fits.
      const m = line.match(/^\[([^/\]]+)\/([^\]]+)\] (.*)$/)
      if (m) {
        const [, imageUid, nodeId, rest] = m
        const taskStore = useTaskStore()
        // Find the most-recent chain task entry that matches this imageUid+nodeId
        const entry = taskStore.tasks.find(t =>
          t.chainNodeId === nodeId && t.imageUid === imageUid
        )
        if (entry) taskStore.appendLog(entry.id, rest)
      }
    }

    // A chain run's start (to the window that sent `chain:run`) and its end; a failure is the error below.
    if (type === 'chain:run:started')
      useLogStore().info(`Chain ${String(data.chain ?? '')} started on ${Number(data.imageCount ?? 0)} image(s)`,
                         { source: 'chain' })
    if (type === 'chain:run:done')
      useLogStore().info(`Chain ${String(data.chain ?? '')} finished`, { source: 'chain' })

    if (type === 'chain:run:failed') {
      useLogStore().error(
        `Chain run failed: ${String(data.error ?? 'unknown error')}`,
        { source: 'chain', detail: JSON.stringify(data) }
      )
    }

    // The answer to a Live-view Continue (utils/chainManual.ts). Refused images stay parked; say why.
    if (type === 'chain:continue:result') {
      const project = useProjectStore()
      const nameOf = (uid: string) => project.imageByUid(uid)?.name ?? uid
      for (const line of refusalLines(data as { refused?: Record<string, string>; error?: string }, nameOf))
        useLogStore().warn(`Not continued — ${line}`, { source: 'chain' })
    }

    if (type === 'chain:node:queued' || type === 'chain:node:running' || type === 'chain:node:waiting' ||
        type === 'chain:node:done'   || type === 'chain:node:failed') {
      const fn         = String(data.fn         ?? '')
      const imageUid   = String(data.imageUid   ?? '')
      const projectUid = String(data.projectUid ?? '')

      const defsStore = useTaskDefsStore()
      void defsStore.ensureLoaded()  // fire-and-forget; label falls back to fn if not ready
      const label = defsStore.labelFor(fn)

      const project   = useProjectStore()
      const imageName = project.sets.flatMap(s => s.images)
        .find(i => i.uid === imageUid)?.name ?? imageUid

      let status: 'queued' | 'running' | 'waiting' | 'done' | 'cancelled' | 'failed'
      if (type === 'chain:node:queued') {
        status = 'queued'
      } else if (type === 'chain:node:running') {
        status = 'running'
      } else if (type === 'chain:node:waiting') {
        status = 'waiting'
      } else if (type === 'chain:node:done') {
        status = 'done'
      } else {
        // node:failed carries the real terminal status — :cancelled must not look :failed
        status = String(data.status ?? 'failed') === 'cancelled' ? 'cancelled' : 'failed'
      }

      // Same notification as a failed `task:status`, for the carrier that has no `task:status` at all:
      // a chain run emits only node frames, so without this a chain that died mid-way said nothing in
      // the console. Cancelled is a request, not a failure — it stays quiet.
      if (status === 'failed') {
        useLogStore().error(`Chain step failed: ${label || fn} — ${imageName}`,
                            { source: 'chain', detail: String(data.error ?? '') || undefined })
      }

      useTaskStore().addFromChainEvent({
        runId:      String(data.runId      ?? ''),
        nodeId:     String(data.nodeId     ?? ''),
        chainName:  String(data.chainName  ?? ''),
        imageUid,
        imageName,
        fn,
        label,
        status,
        projectUid,
        // the scheduler task this node ran as — "" / absent for a node with no task id yet (skipped
        // before submission, set-scope). Recorded so a dropped terminal frame can be recovered.
        taskId:     String(data.taskId ?? ''),
        pool:       String(data.pool ?? '') || undefined,
        by:         String(data.by ?? '') || undefined,   // the run's launcher/resumer, from the server
        // the scheduler's own timing. A chain run emits no `task:status`, so these frames are the only
        // live carrier of it — without them a node's elapsed is timed from frame arrival.
        startedAt:  parseRailTime(data.startedAt),
        finishedAt: parseRailTime(data.finishedAt),
        // a node that reused a past run instead of running: that run's task id ("Reuse unchanged steps")
        reused:     String(data.reused ?? '') || undefined,
      })
      // A chain step's end closes its run-log entry like a task's does (see `task:status` above) —
      // and a chain sends no `task:status`, so this is its only chance to re-read it.
      const openUid = useProjectMetaStore().current?.uid
      if (imageUid && openUid && isTerminalStatus(status)
          && frameTargetsOpenProject(projectUid, openUid))
        project.refreshImageMeta(openUid, imageUid)
    }

    if (type === 'task:result') {
      const imageUid = String(data.imageUid ?? '')
      const meta = (data.meta ?? {}) as Record<string, unknown>
      if (imageUid) {
        const patch: Record<string, unknown> = {}
        const removedValue = meta.removedValue as string | undefined
        if (removedValue) {
          // remove task: drop the deleted valueName from filepaths — through `updateImageMeta`, so a
          // remembered viewer pick of that version is re-pointed too (a chain node sends no task:status)
          const store = useProjectStore()
          const img = store.imageByUid(imageUid)
          if (img?.filepaths) {
            const { [removedValue]: _gone, ...filepaths } = img.filepaths
            store.updateImageMeta(imageUid, { filepaths })
          }
        }

        // Only a pixel writer's (valueName, filename) pair is a new image version — see utils/taskResultVersion
        const addedValueName = writtenImageVersion(meta)
        const addedFilename  = meta.filename as string
        // Through `updateImageMeta`, so an open viewer's version picker hears of it too.
        if (addedValueName) {
          const store = useProjectStore()
          const img = store.imageByUid(imageUid)
          if (img) store.updateImageMeta(imageUid, { filepaths: { ...(img.filepaths ?? {}), [addedValueName]: addedFilename } })
        }
        // cropImage (and any task that produces a NEW image) reports the new uid + its set; pull the
        // fresh image payload and add it to the set so it appears without a full project reload.
        // A task that makes several (split into tissues) reports `newImageUids`.
        const newImageUids   = newImageUidsOf(meta)
        const newImageSetUid = meta.setUid as string | undefined
        // ONLY into the project the frame belongs to. A task outlives the switch that leaves it
        // running, so a crop/copy finishing in the project you just left used to `ensureSet` ITS set
        // into the project you just opened and add its image to it — foreign rows in the image table,
        // indistinguishable from your own, until the next project load wiped them. See
        // `utils/taskScope.frameTargetsOpenProject` for why an unattributed frame still writes.
        if (newImageUids.length && newImageSetUid
            && frameTargetsOpenProject(data.projectUid as string | undefined,
                                       useProjectMetaStore().current?.uid)) {
          const projectUid = String((data.projectUid as string | undefined) ?? '')
            || useProjectMetaStore().current?.uid || ''
          if (projectUid) {
            // copyImage can target a brand-new set the store doesn't know yet — ensure it exists first
            // (no-op if already present; addImagesFromApi silently drops images for an unknown set).
            const newImageSetName = meta.setName as string | undefined
            if (newImageSetName) useProjectStore().ensureSet(newImageSetUid, newImageSetName)
            for (const uid of newImageUids)
              getJson<{ image?: CciaImage } | null>('/api/images/meta', { query: { projectUid, imageUid: uid } })
                .then(d => { if (d?.image) useProjectStore().addImagesFromApi(newImageSetUid, [d.image]) })
                .catch(() => { /* the client logged it; the row appears on the next project load */ })
          }
        }

        const labelValueName = meta.labelValueName as string | undefined
        const labelFiles     = meta.labelFiles as string[] | undefined
        if (labelValueName) {
          const store = useProjectStore()
          for (const set of store.sets) {
            const img = set.images.find(i => i.uid === imageUid)
            if (img) {
              if (!img.labels) img.labels = {}
              img.labels[labelValueName] = labelFiles ?? ['labels.zarr']
              break
            }
          }
        }

        if (meta.cleared) {
          // primary image removed: wipe dimensions/channels, reset image to pending
          patch.sizeC            = undefined
          patch.sizeT            = undefined
          patch.sizeZ            = undefined
          patch.channelNames     = []
          patch.physicalSizeX    = undefined
          patch.physicalSizeY    = undefined
          patch.physicalSizeZ    = undefined
          patch.physicalSizeUnit = undefined
          patch.physicalSizeZCorrected = undefined
          patch.timeIncrement    = undefined
          patch.timeIncrementUnit = undefined
          useProjectStore().updateImageStatus(imageUid, 'pending')
        } else {
          if (meta.SizeC !== undefined) patch.sizeC = Number(meta.SizeC)
          if (meta.SizeT !== undefined) patch.sizeT = Number(meta.SizeT)
          if (meta.SizeZ !== undefined) patch.sizeZ = Number(meta.SizeZ)
          if (Array.isArray(meta.channel_names)) patch.channelNames = meta.channel_names as string[]
          if (meta.PhysicalSizeX !== undefined) patch.physicalSizeX = Number(meta.PhysicalSizeX)
          if (meta.PhysicalSizeY !== undefined) patch.physicalSizeY = Number(meta.PhysicalSizeY)
          if (meta.PhysicalSizeZ !== undefined) patch.physicalSizeZ = Number(meta.PhysicalSizeZ)
          if (meta.PhysicalSizeUnit !== undefined) patch.physicalSizeUnit = String(meta.PhysicalSizeUnit)
          // a per-axis PhysicalSize{X,Y,Z}Unit lives in extraMeta — refresh it with the axis, or a stale
          // one relabels the new value (PhysicalSizeDialog sends it back with the axis)
          if (['X', 'Y', 'Z'].some(A => meta[`PhysicalSize${A}`] !== undefined))
            patch.extraMeta = extraMetaAfterCalibrationEdit(useProjectStore().imageByUid(imageUid)?.extraMeta, meta)
          if (meta.PhysicalSizeZ_raw !== undefined) patch.physicalSizeZCorrected = true
          if (meta.TimeIncrement !== undefined) patch.timeIncrement = Number(meta.TimeIncrement)
          if (meta.TimeIncrementUnit !== undefined) patch.timeIncrementUnit = String(meta.TimeIncrementUnit)
        }
        useProjectStore().updateImageMeta(imageUid, patch)

        // QC findings are written to disk during the run but NOT carried in task:result, so pull the
        // fresh image meta to surface the QC badge live (no full project reload). See docs/todo/QC_PLAN.md.
        const projectUid = String((data.projectUid as string | undefined) ?? '')
          || useProjectMetaStore().current?.uid || ''
        if (projectUid) {
          getJson<{ image?: { qc?: CciaImage['qc']; runLog?: CciaImage['runLog'];
                              intensitySources?: CciaImage['intensitySources'] } } | null>('/api/images/meta',
            { query: { projectUid, imageUid } })
            .then(d => {
              if (d?.image?.qc !== undefined) useProjectStore().updateImageMeta(imageUid, { qc: d.image.qc })
              if (d?.image?.runLog !== undefined) useProjectStore().updateImageMeta(imageUid, { runLog: d.image.runLog })
              // derived from the run log server-side, so a denoise finishing re-points it (measure form)
              if (d?.image?.intensitySources !== undefined)
                useProjectStore().updateImageMeta(imageUid, { intensitySources: d.image.intensitySources })
            })
            .catch(() => { /* the client logged it; the badge catches up on the next load */ })
        }
      }
    }

    if (type) {
      handlers.get(type)?.forEach(h => h(data))
    }
  }

  // ── Outcome backstop ────────────────────────────────────────────────────────
  // Asks the backend how this tab's in-flight tasks ended and re-emits the frame the socket didn't
  // deliver. Idle-quiet: no request while nothing is in flight here. Only acts on an outcome the server
  // can NAME — a task that vanished with no recorded outcome (e.g. the backend restarted under us) is
  // left alone rather than guessed at, so this never invents a completion.
  async function pollOutcomes() {
    if (!useTaskStore().running().length) return          // idle-quiet: nothing of ours to reconcile
    const rows = await fetchRecentOutcomes(outcomeSince)
    outcomeSince = newestFinishedAt(rows, outcomeSince)
    // Re-read the in-flight set AFTER the await, never before it. The real frame may have landed while
    // the request was open (or an overlapping poll may have already recovered the task), and matching
    // against a pre-fetch list would then re-announce a task that is already finished — running the
    // completion side effects a second time, which is exactly what `recovered` exists to prevent.
    for (const frame of recoveredTaskFrames(useTaskStore().running(), rows)) {
      recovered.add(String(frame.recoveredFrom))
      useLogStore().info(
        `Recovered task outcome from the backend (${frame.status}) — the live update was dropped`,
        { source: 'ws', detail: JSON.stringify(frame) },
      )
      dispatch(frame)
    }
    // …and a cancel nobody answered. Asks `/api/tasks` only when one has actually timed out, so the
    // common case adds no request. Checked again after the await, like the outcomes above.
    const tasks = useTaskStore()
    if (!expiredCancels(tasks.running(), [], Date.now()).length) return
    const inFlight = await fetchInFlightTasks()
    for (const c of expiredCancels(tasks.running(), inFlight, Date.now())) tasks.cancelTimedOut(c.id, c.live)
  }

  function startOutcomePoll() {
    if (outcomePollTimer) return
    outcomePollTimer = setInterval(() => { void pollOutcomes() }, OUTCOME_POLL_MS)
  }

  function stopOutcomePoll() {
    if (outcomePollTimer) { clearInterval(outcomePollTimer); outcomePollTimer = null }
  }

  function scheduleReconnect() {
    reconnectTimer = setTimeout(connect, 3000)
  }

  function send(msg: Record<string, unknown>) {
    if (socket?.readyState === WebSocket.OPEN) {
      socket.send(JSON.stringify(msg))
    } else {
      useLogStore().warn(
        'Cannot send message — not connected to Julia backend',
        { source: 'ws', detail: JSON.stringify(msg) }
      )
    }
  }

  function ping() {
    send({ type: 'ping' })
  }

  function on(type: string, handler: MessageHandler) {
    if (!handlers.has(type)) handlers.set(type, [])
    handlers.get(type)!.push(handler)
  }

  function off(type: string, handler: MessageHandler) {
    const list = handlers.get(type)
    if (list) handlers.set(type, list.filter(h => h !== handler))
  }

  return { status, connects, lastPong, connect, send, ping, on, off }
})

// Replace the live instance on hot-reload — see the note in `stores/customModules.ts`.
if (import.meta.hot) import.meta.hot.accept(acceptHMRUpdate(useWsStore, import.meta.hot))
