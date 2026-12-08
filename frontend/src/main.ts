import { createApp, watch } from 'vue'
import { installAppPlugins } from './appPlugins'
import { createPinia } from 'pinia'
import { createRouter, createWebHashHistory } from 'vue-router'
import { openSettings } from './lib/settingsOpen'
import './icons.css'
import './style.css'
import App from './App.vue'
import { useAppControlStore } from './stores/appControl'
import { useSettingsStore } from './stores/settings'
import { useLogStore } from './stores/log'
import { useLinkedSelectionStore } from './stores/linkedSelection'
import { useViewerStore } from './stores/viewer'
import { clearsLinkedSelection } from './utils/viewer/markLifetime'
import { installRoLoopTrace } from './utils/roLoopTrace'
import { popoutRouteOfWindow } from './lib/popout'
import { applyColourScheme, parseColourScheme, COLOUR_SCHEME_KEY } from './utils/colourScheme'

// Module pages are lazy-loaded so each becomes its own chunk fetched on navigation, instead of one
// giant eager `index` bundle at boot (the heavy ones — ChainModule pulls @vue-flow, the canvas pages
// pull the plot stack — should not load until visited). See docs/UI.md → "Route-level code splitting".
const pinia = createPinia()

// Exported so non-component code (WS handlers in `stores/ws.ts` — RUBBER_DUCK_FIT_PLAN P2B's
// viewer:navigate frame) can call `router.push()` without needing a Vue setup context. Callers
// MUST use a dynamic `import('../main')` — this module runs `createWebHashHistory()` at load
// time and throws in a non-browser env (vitest), so a static import poisons every test that
// transitively touches ws.ts.
export const router = createRouter({
  history: createWebHashHistory(),
  routes: [
    // A real page, NOT a redirect. `/` used to redirect to /manage-images, which a view profile can
    // hide — and a record's `redirect` resolves BEFORE any guard, so the profile list had not arrived
    // yet and a cold boot landed on the fallback and then bounced. A neutral home removes the race
    // rather than timing around it. See docs/todo/VIEW_PROFILES_PLAN.md → Decision 9.
    { path: '/',          component: () => import('./modules/WelcomeModule.vue'), meta: { label: 'Welcome' } },
    { path: '/manage-images', component: () => import('./modules/ManageImagesModule.vue'), meta: { label: 'Manage images' } },
    { path: '/preprocess', component: () => import('./modules/PreprocessingModule.vue'),  meta: { label: 'Preprocessing' } },
    { path: '/metadata',  component: () => import('./modules/MetadataModule.vue'),      meta: { label: 'Metadata' } },
    { path: '/cleanup',   component: () => import('./modules/CleanupModule.vue'),       meta: { label: 'Cleanup' } },
    { path: '/model-training', component: () => import('./modules/ModelTrainingModule.vue'), meta: { label: 'Model training' } },
    // `/optical-flow` was the pre-Phase-C route; kept as a redirect so pinned tabs, bookmarks and
    // deep links from the old guide catalogue still land on the renamed page. See
    // docs/todo/DENOISE_INTEGRATION_PLAN.md → Phase C.
    { path: '/optical-flow', redirect: '/model-training' },
    { path: '/segment',   component: () => import('./modules/SegmentModule.vue'),       meta: { label: 'Segment' } },
    { path: '/gate',      component: () => import('./modules/GatingModule.vue'),        meta: { label: 'Gate' } },
    { path: '/phenotype', component: () => import('./modules/PhenotypeModule.vue'),     meta: { label: 'Phenotype' } },
    { path: '/track',     component: () => import('./modules/TrackingModule.vue'),      meta: { label: 'Track' } },
    { path: '/behaviour', component: () => import('./modules/BehaviourModule.vue'),     meta: { label: 'Behaviour' } },
    { path: '/clust-cells',  component: () => import('./modules/ClusterCellsModule.vue'),  meta: { label: 'Cluster cells' } },
    { path: '/clust-tracks', component: () => import('./modules/ClusterTracksModule.vue'), meta: { label: 'Cluster tracks' } },
    { path: '/regions',   component: () => import('./modules/RegionClusteringModule.vue'), meta: { label: 'Cluster regions' } },
    { path: '/spatial',   component: () => import('./modules/SpatialAnalysisModule.vue'),  meta: { label: 'Spatial' } },
    { path: '/analysis',  component: () => import('./modules/AnalysisModule.vue'),      meta: { label: 'Analysis board' } },
    { path: '/workbench', component: () => import('./modules/WorkbenchModule.vue'),     meta: { label: 'Workbench' } },
    { path: '/notebooks', component: () => import('./modules/NotebooksModule.vue'),     meta: { label: 'Notebooks' } },
    { path: '/animation', component: () => import('./modules/AnimationModule.vue'),     meta: { label: 'Animation' } },
    { path: '/batch-movies', component: () => import('./modules/BatchMoviesModule.vue'), meta: { label: 'Batch movies' } },
    { path: '/movies',    component: () => import('./modules/MoviesModule.vue'),        meta: { label: 'Movies & figures' } },
    { path: '/tasks',     component: () => import('./modules/TasksModule.vue'),         meta: { label: 'Tasks' } },
    { path: '/blackboard', component: () => import('./modules/BlackboardModule.vue'),   meta: { label: 'Blackboard' } },
    { path: '/chain',     component: () => import('./modules/ChainModule.vue'),         meta: { label: 'Chains' } },
    // Generic page for a user custom-module category with no built-in page (docs/CUSTOM_MODULES.md).
    { path: '/custom/:category', component: () => import('./modules/CustomModule.vue'),  meta: { label: 'Custom', customPage: true } },
    // Settings is a modal (components/SettingsModal.vue, opened from the sidebar footer); the old
    // page URL still opens it, over the welcome page, so a bookmark or a pasted link lands somewhere.
    { path: '/settings',  redirect: () => { openSettings(); return '/' },               meta: { label: 'Settings' } },
    // bare = rendered full-window without the app shell (opened in its own window via window.open)
    { path: '/console',   component: () => import('./modules/ConsoleView.vue'),         meta: { label: 'Console', bare: true } },
    // the Task Manager in its own window — same idiom, and it carries `?project=<uid>` because a
    // popup opens with no project and this list is scoped to one (modules/TasksView.vue).
    { path: '/tasks-window', component: () => import('./modules/TasksView.vue'),          meta: { label: 'Task Manager', bare: true } },
    // the in-browser volume viewer in its own window, seeded with
    // `?project=<uid>&image=<uid>&valueName=<vn>` because a popup opens with no project open.
    // docs/todo/WEB_VIEWER_PLAN.md.
    { path: '/viewer-window', component: () => import('./modules/ViewerWindow.vue'),      meta: { label: 'Viewer', bare: true } },
    // a headless render of one Analysis board, driven by the agent-run record (stage_boards.py) — opens
    // the project view-only and exposes `window.__ccBoardRender`. Not a page anyone navigates to.
    { path: '/board-render', component: () => import('./modules/BoardRenderView.vue'),   meta: { label: 'Board render', bare: true } },
    // first-launch setup wizard — bare (clean welcome screen, no sidebar/header). The boot guard
    // below routes here when the backend reports setupRequired. See docs/todo/ONBOARDING_PLAN.md.
    { path: '/setup',     component: () => import('./modules/SetupModule.vue'),          meta: { label: 'Setup', bare: true } },
    // Launch-time profile picker — bare (matches /setup). Shown when more than one profile exists;
    // auto-skipped otherwise. See docs/todo/USER_PROFILE_PLAN.md Phase 2.
    { path: '/profile-picker', component: () => import('./modules/AppProfilePicker.vue'), meta: { label: 'Profile', bare: true } },
  ],
})

// First-launch boot guard: ask the backend once whether config setup is still needed. While it is,
// every route redirects to /setup; once done, /setup bounces back to the app. `setupRequired` stays
// null if the diagnostics call fails, so a backend blip never traps the user on /setup.
let _startupChecked = false
router.beforeEach(async (to) => {
  const appCtl = useAppControlStore()
  if (!_startupChecked) {
    _startupChecked = true
    await appCtl.refreshStartup()
  }
  if (appCtl.setupRequired === true && to.path !== '/setup') return '/setup'
  if (appCtl.setupRequired === false && to.path === '/setup') return '/'
  // Launch-time profile picker (USER_PROFILE_PLAN Phase 2). Only runs once setup is out of the way,
  // so a first-launch install never sees the picker before it has a projects dir. Popouts are exempt
  // — a picker in a Task Manager popup would strand the popup with no way home — and so is the
  // headless board render: no one is there to pick, and it only reads, as the active profile.
  if (appCtl.setupRequired === false && !popoutRouteOfWindow() && to.path !== '/board-render') {
    if (appCtl.needsProfilePick === true && to.path !== '/profile-picker') return '/profile-picker'
    if (appCtl.needsProfilePick === false && to.path === '/profile-picker') return '/'
  }
  // Hydrate per-profile settings once both gates have resolved (USER_PROFILE_PLAN Phase 4). Fires
  // on the FIRST navigation after picker completion (or straight through on a single-profile
  // install). The store guards `hydrateFromProfile()` internally so a re-entry is a no-op. The board
  // render skips the picker (above), so it hydrates as the active profile without one.
  if (appCtl.setupRequired === false && (appCtl.needsProfilePick === false || to.path === '/board-render')) {
    void useSettingsStore().hydrateFromProfile()
  }
  // A popout window stays the view it was opened as. Its NAME says which one (lib/popout.ts) and the
  // name survives what the hash does not — a reload, a restored session, a stale bundle whose router
  // had no such route yet. A window that ends up somewhere else is not a page you can use: the Task
  // Manager popup on `/tasks` is `TasksModule` with `standalone` false, so nothing tells it which
  // project to show and nothing follows the main window's switches — an empty list in a window with
  // no way to fix itself. Send it home instead. (Skipped while setup is required, so this and the
  // /setup redirect above cannot bounce a window between them.)
  if (appCtl.setupRequired !== true) {
    const own = popoutRouteOfWindow()
    if (own && to.path !== own) return own
  }
  return true
})

// The colour scheme goes on <html> before anything paints, so a light-scheme user never sees a dark
// flash; the settings store keeps it in step from here on (utils/colourScheme.ts).
applyColourScheme(parseColourScheme(localStorage.getItem(COLOUR_SCHEME_KEY)), document.documentElement)

const app = createApp(App)
installAppPlugins(app, pinia)   // pinia, keep-alive pause, v-tooltip, v-range-fill (shared with the browser tests)
app.use(router)

// ── The browser's own failures → the console ─────────────────────────────────
// The console reported everything the SERVER side could go wrong with and nothing this half could. A
// Vue render error or a rejected promise showed up only in the browser devtools — which nobody has
// open — so the visible symptom of a frontend bug was a panel that just never appeared, with a console
// sitting underneath it saying all was well. Three hooks cover the three ways JS fails; each keeps its
// default behaviour (rethrow / log) so devtools is unaffected.
//
// Registered after `app.use(pinia)`, because `useLogStore()` needs the active pinia.
const bootLog = useLogStore(pinia)
app.config.errorHandler = (err, _instance, info) => {
  bootLog.error(`UI error (${info}): ${err instanceof Error ? err.message : String(err)}`,
                { source: 'frontend', detail: err instanceof Error ? err.stack : String(err) })
  console.error(err)                                       // keep the devtools behaviour we replaced
}
window.addEventListener('error', e => {
  // Suppress the benign ResizeObserver loop message — the browser fires it as a bare ErrorEvent
  // when an observer callback resizes something the observer sees, and it means the browser skipped
  // ONE notification tick (it'll fire again next frame). Nothing actionable to log; without this,
  // it fills the rail during ordinary layout work. In dev the
  // `installRoLoopTrace` hook below still lands one attributed warn per observer creation site,
  // which is the useful signal.
  if (e.message && /ResizeObserver loop/.test(e.message)) return
  bootLog.error(`Script error: ${e.message}`,
                { source: 'frontend', detail: e.error instanceof Error ? e.error.stack : `${e.filename}:${e.lineno}` })
})
window.addEventListener('unhandledrejection', e => {
  const r = e.reason
  bootLog.error(`Unhandled promise rejection: ${r instanceof Error ? r.message : String(r)}`,
                { source: 'frontend', detail: r instanceof Error ? r.stack : undefined })
})
// The hook above can only log "ResizeObserver loop completed with undelivered notifications" verbatim:
// the browser fires it as a bare ErrorEvent with no script origin, so the rail says a callback resized
// what it observes and names nobody. This attributes it at the source instead — DEV only, one line per
// creation site, and it reports a dependency's observer as readily as ours (`regl-scatterplot` and
// several PrimeVue components observe too), which is what decides whether the answer is a fix or a
// classification. Installed BEFORE `app.mount`, since an observer built earlier keeps the native class.
if (import.meta.env.DEV) {
  installRoLoopTrace((message, detail) => bootLog.warn(message, { source: 'frontend', detail }))
}

// Linked-brushing bag sync (LINKED_BRUSHING_PLAN.md, Follow-up 1 precursor). During MVP the
// shared `linkedSelection` bag shadows the shipped `TrackHighlight` / `PickHighlight` bags — one
// is written, the other is mirrored. A CLEAR from either side must clear the other, otherwise a
// stale selection lingers on whichever bag was not touched. Bidirectional to catch both paths:
// user hits × on the viewer's highlight indicator (clears TrackHighlight, we clear the linked
// bag), or a page-level Clear/Escape clears the linked bag (we drop the viewer bags). The
// mirror is scope-aware — clearing linkedSelection('cells') only drops PickHighlight, and vice
// versa — so a track-scope selection isn't wiped by a cell-side clear.
{
  const linkedSel = useLinkedSelectionStore(pinia)
  const viewer = useViewerStore(pinia)
  // An assistant mark lapsing (or cleared) takes only an assistant selection with it, never a brush
  // the user made since — `clearsLinkedSelection`.
  watch(() => viewer.trackHighlight, (v, old) => {
    if (v === null && linkedSel.bag?.scope === 'tracks' && clearsLinkedSelection(old, linkedSel.bag)) linkedSel.clear()
  })
  watch(() => viewer.pickHighlight, (v, old) => {
    if (v === null && linkedSel.bag?.scope === 'cells' && clearsLinkedSelection(old, linkedSel.bag)) linkedSel.clear()
  })
  watch(() => linkedSel.bag, v => {
    if (v !== null) return
    if (viewer.trackHighlight) viewer.setTrackHighlight(null)
    if (viewer.pickHighlight)  viewer.setPickHighlight(null)
  })
}

app.mount('#app')
