// The guide runtime: which guide is running, which step, and what that step is waiting for.
// Content lives in `lib/guides/`; the bubble is `components/GuideBubble.vue`; the picker is
// `components/GuidesDialog.vue`. Design + decisions: docs/todo/GUIDE_SYSTEM_PLAN.md.
//
// This store READS other stores and never writes to them (plan D1) — the guide points and observes.
// The one thing it persists is which guides you've finished (`cc.guide.<id>.done`, a per-profile
// flag), so the picker can tick them off.
//
// Why there is a poll: most gates are predicates over store state and update reactively, but some ask
// about a control that reports to no store (`TaskRunner`'s function `<select>`) or about whether an
// element is on screen yet — both DOM reads, which Vue cannot track. One ~250ms interval, alive only
// while a guide is open, re-evaluates everything. Cheaper than teaching six components to publish
// their local state, and it means a new gate never needs a component change.
//
// The route comes from `location.hash` rather than `useRoute()`: the app uses hash history, so the
// hash IS the route, and a store that reads it needs no router injection context (no other store
// touches vue-router — this one shouldn't be the first to require it).

import { defineStore, acceptHMRUpdate } from 'pinia'
import { profileStorage } from '../utils/profileStorage'
import { ref, computed, watch, nextTick, onScopeDispose } from 'vue'
import { useAppControlStore } from './appControl'
import { useProjectStore } from './project'
import { useProjectMetaStore } from './projectMeta'
import { useLayoutFoldStore } from './layoutFold'
import { useTaskStore } from './tasks'
import { useCustomModulesStore } from './customModules'
import { useViewProfilesStore } from './viewProfiles'
import { useObserverStore } from './observer'
import { allNavGroups, navLabelFor } from '../lib/navGroups'
import { applyProfile, availablePaths, hiddenGuideRoutes } from '../utils/viewProfiles'
import { GUIDES, guideById } from '../lib/guides'
import { guideStepsFor, type GuideCtx, type GuideDef, type GuideStep, type Prereq, type Reveal } from '../lib/guides/types'
import { readAnchorValue, resolveAnchor, isReachable, routePathFromHash } from '../utils/guideAnchor'
import { awaitedRun, highestSeq } from '../utils/guideAwait'
import { getOpenPopoutWindow, isPopoutWindow } from '../lib/popout'
import { GUIDE_REMOTE_KEY, GUIDE_CMD_KEY, remoteStep, viewerStandIn, parseGuideCmd, type GuideRemote } from '../lib/guides/remote'

const doneKey = (id: string) => `cc.guide.${id}.done`
const POLL_MS = 250
// How long a satisfied gate stays on screen before advancing, so the user sees their action
// acknowledged instead of the bubble vanishing out from under the cursor.
const ADVANCE_DELAY_MS = 450

export type GuidePhase = 'step' | 'waiting' | 'failed' | 'done'

export const useGuideStore = defineStore('guide', () => {
  const appCtl = useAppControlStore()
  const project = useProjectStore()
  const meta = useProjectMetaStore()
  const fold = useLayoutFoldStore()
  const tasks = useTaskStore()

  const active = ref<GuideDef | null>(null)
  const index = ref(0)
  const phase = ref<GuidePhase>('step')
  // The task an `awaitTask` step is parked on, and why it stopped if it didn't finish.
  const awaitedTaskId = ref<string | null>(null)
  // The highest task number in the list when this guide started — everything at or below it is work
  // that finished before the guide, so an `awaitTask` step must not park on it. See utils/guideAwait.
  const startSeq = ref(0)
  const failureNote = ref('')
  const completed = ref<Set<string>>(new Set())
  // Bumped by the poll; anything DOM-derived reads this so it re-evaluates. See the header comment.
  const domTick = ref(0)

  // The route, re-read from the hash. It MUST be polled rather than only listened for: vue-router
  // navigates a hash history with `history.pushState`, which does **not** fire `hashchange` — so a
  // listener-only version sat at whatever the path was when this store was constructed (`/`, before
  // the boot redirect resolved) and every step declaring a `route` read as off-route forever.
  // `hashchange`/`popstate` still cover a manual URL edit and back/forward, which the poll would only
  // catch up with on its next tick.
  const currentPath = ref(routePathFromHash(window.location.hash))
  const syncPath = () => { currentPath.value = routePathFromHash(window.location.hash) }
  window.addEventListener('hashchange', syncPath)
  window.addEventListener('popstate', syncPath)

  // ── completion memory ────────────────────────────────────────────────────────────────────────
  function loadCompleted() {
    const s = new Set<string>()
    for (const g of GUIDES) {
      try { if (profileStorage.getItem(doneKey(g.id)) === '1') s.add(g.id) } catch { /* private mode */ }
    }
    completed.value = s
  }
  loadCompleted()

  function markDone(id: string) {
    completed.value = new Set(completed.value).add(id)
    try { profileStorage.setItem(doneKey(id), '1') } catch { /* private mode — this session only */ }
  }
  function clearCompleted() {
    for (const g of GUIDES) { try { profileStorage.removeItem(doneKey(g.id)) } catch { /* ignore */ } }
    completed.value = new Set()
  }

  // ── the snapshot every predicate sees ────────────────────────────────────────────────────────
  const ctx = computed<GuideCtx>(() => {
    void domTick.value                        // the DOM reads below must re-run on the poll
    const set = project.activeSet()
    const viewerOpen = getOpenPopoutWindow('/viewer-window') !== null
    return {
      route: currentPath.value,
      hasProject: meta.current !== null,
      profileCount: appCtl.profileCount,
      setUid: set?.uid ?? null,
      setCount: project.sets.length,
      images: set?.images ?? [],
      viewerImageUid: viewerOpen ? project.openImageUid : null,
      selection: (module: string) => (set ? project.getImageSelection(module, set.uid) : []),
      rightPanelCollapsed: fold.rightPanelFolded,   // the SHOWN fold (narrow windows fold)
      viewerOpen,
      anchorValue: readAnchorValue,
      anchorExists: (id: string) => resolveAnchor(id) !== null,
      anchorReachable: (id: string) => isReachable(resolveAnchor(id)),
      canManageMachine: appCtl.canManageMachine,
      aiEnabled: useObserverStore().ai.enabled,
    }
  })

  // ── the current step, and the reveal bubble that may stand in front of it ────────────────────
  const currentStep = computed<GuideStep | null>(() => active.value?.steps[index.value] ?? null)
  const total = computed(() => active.value?.steps.length ?? 0)

  // Is the user on the page this step is about? The guide never navigates (D1), so when they wander
  // off we point back at the sidebar item rather than yanking them there.
  const offRoute = computed(() => {
    const s = currentStep.value
    return !!s?.route && currentPath.value !== s.route
  })

  // Which of the step's declared reveal causes applies, if any. First match wins; a step with none
  // matching but whose anchor is present-yet-hidden falls back to the LAST declared cause, so an
  // unforeseen way of hiding a control still produces advice rather than a bubble pointing at nothing.
  const activeReveal = computed<Reveal | null>(() => {
    const s = currentStep.value
    if (!s?.reveal || offRoute.value || s.window === 'viewer') return null
    void domTick.value
    const causes = Array.isArray(s.reveal) ? s.reveal : [s.reveal]
    for (const r of causes) if (r.needed(ctx.value)) return r
    const el = resolveAnchor(s.anchor)
    if (el && !isReachable(el)) return causes[causes.length - 1] ?? null
    return null
  })
  const needsReveal = computed(() => activeReveal.value !== null)

  // What the bubble actually renders: the reveal stand-in, or the step itself.
  const step = computed<GuideStep | null>(() => {
    const s = currentStep.value
    if (!s) return null
    if (s.window === 'viewer') return viewerStandIn(s)   // the viewer window shows the step itself
    const r = activeReveal.value
    if (r) {
      return {
        anchor: r.anchor ?? s.anchor,
        text: r.text,
        placement: r.placement ?? s.placement,
        route: s.route,
      }
    }
    return s
  })

  // ── gates ───────────────────────────────────────────────────────────────────────────────────
  // A click gate is satisfied imperatively — the bubble owns the listener, since it has the element.
  const clickSatisfied = ref(false)
  function satisfyClick() { if (currentStep.value?.clickAnchor) clickSatisfied.value = true }

  const gateSatisfied = computed(() => {
    const s = currentStep.value
    if (!s || needsReveal.value || offRoute.value) return false
    if (s.awaitTask) return false                        // the park watcher owns these, not this
    if (s.when && !s.when(ctx.value)) return false
    if (s.clickAnchor && !clickSatisfied.value) return false
    return !!(s.when || s.clickAnchor)                   // no gate ⇒ nothing to satisfy; Next only
  })

  // ── progression ─────────────────────────────────────────────────────────────────────────────
  let advanceTimer: ReturnType<typeof setTimeout> | null = null
  function cancelAdvance() { if (advanceTimer) { clearTimeout(advanceTimer); advanceTimer = null } }

  function resetStepState() {
    cancelAdvance()
    clickSatisfied.value = false
    awaitedTaskId.value = null
    failureNote.value = ''
    phase.value = 'step'
  }

  /** How many steps this window would walk — what the picker and a card's "Show me" advertise. Not
   *  `g.steps.length`: `onlyIf` drops steps, and an `aiVariants` pair counts once. */
  function stepCount(g: GuideDef): number {
    return guideStepsFor(g.steps, ctx.value).length
  }

  function start(id: string) {
    const g = guideById(id)
    if (!g) return
    syncPath()                                 // never start a guide against a stale route
    startSeq.value = highestSeq(tasks.tasks)   // runs from before now are not what a step waits for
    active.value = { ...g, steps: guideStepsFor(g.steps, ctx.value) }
    index.value = 0
    resetStepState()
  }

  function exit() {
    // No resurrection: a half-finished tour reappearing days later is worse than none (plan D3).
    cancelAdvance()
    active.value = null
    index.value = 0
    resetStepState()
  }

  function next() {
    if (!active.value) return
    if (index.value >= total.value - 1) { finish(); return }
    index.value++
    resetStepState()
  }

  function back() {
    if (!active.value || index.value === 0) return
    index.value--
    resetStepState()
  }

  function finish() {
    if (active.value) markDone(active.value.id)
    cancelAdvance()
    // Drop any parked task before switching phase: a last step with `awaitTask` would otherwise stay
    // subscribed, and a later status change on that run would re-enter next() behind the done card.
    awaitedTaskId.value = null
    failureNote.value = ''
    phase.value = 'done'
  }

  // Auto-advance fires only when the gate becomes satisfied WHILE THIS STEP IS SHOWING. A step whose
  // gate was already satisfied when you arrived shows a tick and waits for Next instead.
  //
  // `armed` is per step, and it has to be: watching for a false→true transition on `gateSatisfied`
  // alone compares the NEW step's gate against the OLD step's, which is meaningless across a step
  // change — pressing Next onto an already-satisfied step read as "just satisfied" and advanced again,
  // so the guide walked itself through every step the user had already done. Arm on entry only when
  // the gate starts out unsatisfied.
  const armed = ref(false)
  watch([() => active.value?.id, () => index.value], () => {
    armed.value = false
    const at = index.value
    // one tick, so a step's anchors/derived state have settled before we judge "already satisfied"
    nextTick(() => { if (index.value === at) armed.value = !gateSatisfied.value })
  }, { immediate: true, flush: 'post' })

  watch(gateSatisfied, ok => {
    cancelAdvance()
    if (ok && armed.value) advanceTimer = setTimeout(() => { advanceTimer = null; next() }, ADVANCE_DELAY_MS)
  }, { flush: 'post' })

  // ── parking on a long task (plan D3) ────────────────────────────────────────────────────────
  // On entering an `awaitTask` step, adopt the newest run the step could be waiting for (the user has
  // usually just pressed Run, so it already exists); if none does yet, adopt the first that shows up.
  // WHICH runs qualify is `utils/guideAwait.ts` — a run from before the guide that has already
  // finished is not one of them, and taking the newest match outright made a Next past the Run step
  // act on it. `startSeq` is that "before the guide" line.

  const awaitedTask = computed(() =>
    awaitedTaskId.value ? tasks.tasks.find(t => t.id === awaitedTaskId.value) ?? null : null)

  watch([currentStep, () => tasks.tasks.length], () => {
    if (!currentStep.value?.awaitTask) return
    if (!awaitedTaskId.value) {
      const newest = awaitedRun(tasks.tasks, currentStep.value.awaitTask, startSeq.value)
      if (newest) awaitedTaskId.value = newest.id
    }
    if (phase.value === 'step' && awaitedTaskId.value) phase.value = 'waiting'
  }, { immediate: true })

  watch(() => awaitedTask.value?.status, st => {
    if (!currentStep.value?.awaitTask || !st) return
    if (st === 'done') { phase.value = 'step'; next() }
    else if (st === 'failed' || st === 'cancelled') {
      phase.value = 'failed'
      failureNote.value = st === 'cancelled' ? 'That run was cancelled.' : 'That run failed.'
    }
  })

  // Retry after a failure: drop the dead task and wait for the next matching one. Dropping the id is
  // not enough on its own — the dead run is still the newest match, so the next thing that changes the
  // task list re-adopts it and the failure card comes straight back. Raising the mark past it is what
  // makes "the next matching one" true.
  function rearm() {
    if (awaitedTask.value) startSeq.value = Math.max(startSeq.value, awaitedTask.value.seq)
    awaitedTaskId.value = null
    failureNote.value = ''
    phase.value = 'step'
  }

  // ── the viewer window (lib/guides/remote.ts) ──────────────────────────────────────────────────
  // Publish the running guide for the viewer window to mirror, and take its Next / Back / leave and
  // anchor clicks back. Data only: every gate stays here. The main window only: a popout that builds
  // this store (its Help menu) runs no guide, and publishing its empty one would wipe the real one.
  const publishes = !isPopoutWindow()
  if (publishes) watch(() => active.value ? JSON.stringify({
    title: active.value.title, index: index.value, total: total.value, phase: phase.value,
    gateSatisfied: gateSatisfied.value, step: currentStep.value ? remoteStep(currentStep.value) : null,
  } satisfies GuideRemote) : null, raw => {
    try { raw ? localStorage.setItem(GUIDE_REMOTE_KEY, raw) : localStorage.removeItem(GUIDE_REMOTE_KEY) } catch { /* private mode */ }
  }, { immediate: true })
  const onRemoteCmd = (e: StorageEvent) => {
    if (e.key !== GUIDE_CMD_KEY || !active.value) return
    const c = parseGuideCmd(e.newValue)
    if (c?.cmd === 'next') next()
    else if (c?.cmd === 'back') back()
    else if (c?.cmd === 'exit') exit()
    else if (c?.cmd === 'click' && currentStep.value?.window === 'viewer') satisfyClick()
  }
  if (publishes) window.addEventListener('storage', onRemoteCmd)

  // ── the poll ────────────────────────────────────────────────────────────────────────────────
  let poll: ReturnType<typeof setInterval> | null = null
  watch(active, g => {
    if (g && !poll) poll = setInterval(() => { syncPath(); domTick.value++ }, POLL_MS)
    else if (!g && poll) { clearInterval(poll); poll = null }
  })
  onScopeDispose(() => {
    if (poll) clearInterval(poll)
    cancelAdvance()
    window.removeEventListener('hashchange', syncPath)
    window.removeEventListener('popstate', syncPath)
    window.removeEventListener('storage', onRemoteCmd)
  })

  // ── prerequisites (plan D6) ─────────────────────────────────────────────────────────────────
  // Evaluated for the picker. A miss is a WARNING plus a better suggestion, never a blocked Start —
  // the user may well know something we can't see.
  //
  // One prereq is DERIVED rather than declared: a guide walks specific pages (`GuideStep.route`), and
  // a view profile can hide some of them — so a guide would keep nudging towards a page the user's
  // menu doesn't show. It is computed from the guide's own steps instead of being listed on each of
  // the 16 guides, so a new guide is covered without remembering anything (and a guide tied to no
  // page is never flagged). Same treatment as any other miss: an amber line, counted in "N missing",
  // Start still works — the page is still reachable, this is decluttering not access control.
  // See docs/todo/VIEW_PROFILES_PLAN.md.
  const profileNavGroups = computed(() => allNavGroups(useCustomModulesStore().categories))
  // The menu's own paths, before and after the profile. Both, because only the difference between
  // them is a hidden page: a route that is in NEITHER is chrome the sidebar reaches some other way
  // (`/settings` from the footer, `/` as the welcome route) and no profile can hide it.
  const profileCuratablePaths = computed(() => availablePaths(profileNavGroups.value))
  const profileVisiblePaths = computed(() =>
    availablePaths(applyProfile(profileNavGroups.value, useViewProfilesStore().activeItems)))

  const hiddenPagesOf = (g: GuideDef) =>
    hiddenGuideRoutes(guideStepsFor(g.steps, ctx.value), profileVisiblePaths.value, profileCuratablePaths.value)

  function profilePrereq(g: GuideDef): (Prereq & { met: boolean }) | null {
    const hidden = hiddenPagesOf(g)
    if (!hidden.length) return null
    const names = hidden.map(p => navLabelFor(profileNavGroups.value, p)).join(', ')
    return { id: 'profileVisible', label: `pages your sidebar layout hides (${names})`,
             ok: () => false, met: false }
  }

  const prereqState = (g: GuideDef) => {
    const base = g.prereqs.map(p => ({ ...p, met: p.ok(ctx.value) }))
    const hidden = profilePrereq(g)
    return hidden ? [...base, hidden] : base
  }
  const prereqsMet = (g: GuideDef) =>
    g.prereqs.every(p => p.ok(ctx.value)) && !hiddenPagesOf(g).length

  return {
    // state
    active, index, phase, total, step, currentStep, ctx, completed, currentPath,
    offRoute, needsReveal, gateSatisfied, awaitedTask, failureNote, domTick,
    // actions
    start, exit, next, back, finish, satisfyClick, rearm, markDone, clearCompleted, loadCompleted,
    // picker
    prereqState, prereqsMet, stepCount,
  }
})

// Replace the live instance on hot-reload — see the note in `stores/customModules.ts`.
if (import.meta.hot) import.meta.hot.accept(acceptHMRUpdate(useGuideStore, import.meta.hot))
