<script setup lang="ts">
import { computed, onMounted, watch } from 'vue'
import { useRoute } from 'vue-router'
import { useProjectMetaStore } from '../stores/projectMeta'
import { useLayoutFoldStore } from '../stores/layoutFold'
import { useAppControlStore } from '../stores/appControl'
import { useCustomModulesStore } from '../stores/customModules'
import { useViewProfilesStore } from '../stores/viewProfiles'
import { allNavGroups, navGroupFor, placeItems, withoutPlaces, stageTint, type NavItem } from '../lib/navGroups'
import { applyProfile } from '../utils/viewProfiles'
import { isSettingsOpen, openSettings } from '../lib/settingsOpen'
import { useGuideStore } from '../stores/guide'
import { NAV_PREFIX } from '../utils/guideAnchor'
import { pageMaturity } from '../utils/maturity'
import MaturityIndicator from './MaturityIndicator.vue'
import { useProjectStore } from '../stores/project'
import { useStaleOutputsStore } from '../stores/staleOutputs'
import { writtenRecipe } from '../utils/setRecipe'
import { checkedTip, staleTip, flowRows, flowCount, rowChecked, splitPlaces, FLOW_TONE, type FlowRow } from '../utils/flowRail'
import { dotClass } from '../utils/statusDot'
import { taskHome } from '../utils/kiwiTurn'
import { rememberTaskFn } from '../utils/taskModule'
import { useStoredSectionOpen } from '../utils/sectionOpen'
import SetRecipePicker from './SetRecipePicker.vue'

const projectMeta = useProjectMetaStore()
const fold = useLayoutFoldStore()
const appCtl = useAppControlStore()
const customModules = useCustomModulesStore()
const viewProfiles = useViewProfilesStore()

// `refreshDev` feeds the header's avatar menu (Restart backend is dev only); Quit / Log out live there too.
onMounted(() => { appCtl.refreshDev(); customModules.ensureLoaded(); viewProfiles.ensureLoaded() })

// Re-scan custom modules when a project opens — the custom-module nav group needs a project anyway, and
// this way a module dropped after startup appears without a detour through Settings (the old symptom:
// `ensureLoaded` fetched once at boot and never retried). Also refreshes the per-category cohortFuns.
watch(() => projectMeta.current?.uid, uid => { if (uid) customModules.refresh() })

// static pipeline groups + the dynamic custom-module group (when any new-category modules exist).
// The catalogue itself lives in lib/navGroups.ts — the view-profile editor and the guide picker read
// the SAME list, so nothing can offer a page this sidebar doesn't have.
const allGroups = computed(() => allNavGroups(customModules.categories))

// A guide step pointing at a sidebar link (`nav:/gate`, or the page an off-route step belongs to)
// needs that link on screen: a page that is neither a rail row nor a place opens the page list.
const guide = useGuideStore()
watch(() => {
  const s = guide.currentStep
  const nav = s?.anchor?.startsWith(NAV_PREFIX) ? s.anchor.slice(NAV_PREFIX.length) : null
  return guide.offRoute && s?.route ? s.route : nav
}, path => { if (path && inPageList(path)) othersOpen.value = true })

// Follow navigation: arriving on a listed page — by a link elsewhere, a guide, Kiwi — opens the list,
// so the page you are on is always visible in the menu. Only on a route CHANGE, so a list the user
// folds on the page they're on stays folded.
const route = useRoute()
// on a narrow window the open menu covers the page: a pick has done its job, so it folds again
watch(() => route.fullPath, () => { if (fold.narrow) fold.sidebarFolded = true })
watch(() => route.path, p => { if (inPageList(p)) othersOpen.value = true })

// The open page's row in the list carries its maturity dot (dot only; the report is on the function
// heading and in the dialog the dot opens). Other rows carry none: dots on the menu are progress.

// …then curated by the active VIEW PROFILE: an ordered subset of the above, so a user doing narrow
// work isn't navigating 20 items they never touch. No profile ⇒ the implicit "All" ⇒ untouched.
// Live-reactive on purpose (`allGroups` is already a computed, and hiding an entry unmounts nothing).
// A hidden page stays reachable by URL — this is decluttering, NOT access control. Filtering logic +
// tests: utils/viewProfiles.ts. See docs/todo/VIEW_PROFILES_PLAN.md.
const shownGroups = computed(() => applyProfile(allGroups.value, viewProfiles.activeItems))
// `--stage` for a group's heading and rows (Decision 15); none for a group with no stage.
const stageStyle = (heading: string): Record<string, string> | undefined => {
  const t = stageTint(heading)
  return t ? { '--stage': t } : undefined
}
// ── The menu (docs/todo/FLOW_RAIL_PLAN.md): the places as an icon row, the active set's recipe as rows
// (one per page, with how many of its images each is done on: utils/flowRail.ts), then every other
// page, grouped, folded under the rail. With no recipe there is no rail and the list is the menu.
const project = useProjectStore()
const staleStore = useStaleOutputsStore()
const activeSet = computed(() => project.activeSet())
const recipe = computed(() => writtenRecipe(activeSet.value?.recipe))
const split = computed(() => splitPlaces(recipe.value && activeSet.value
  ? flowRows(recipe.value, activeSet.value.images, allGroups.value, staleStore.checksByImage, staleStore.byImage) : []))
const rows = computed<FlowRow[]>(() => split.value.steps)
const flowRoutes = computed(() => new Set(rows.value.map(r => r.route)))
const places = computed(() => placeItems(shownGroups.value))

// Every page that is neither a rail row nor a place, after the view profile — folded, never hidden.
const pageGroups = computed(() => withoutPlaces(shownGroups.value, flowRoutes.value))
// flat, in catalogue order: the group headings took ~40% of the open fold; the stage colour stays on the row
const pageItems = computed(() => pageGroups.value.flatMap(g => g.items.map(i => ({ ...i, group: g.heading }))))
const pageCount = computed(() => pageItems.value.length)
const othersOpen = useStoredSectionOpen('cc.sidebar.flowOthers', false)
// no rail ⇒ nothing to fold under: the list shows, without a toggle
const listShown = computed(() => !rows.value.length || othersOpen.value)
function inPageList(path: string): boolean {
  return navGroupFor(pageGroups.value, path) !== null
}

// the tooltip is the recipe's own reason for the row's first required step; an optional row says so
// there, so the row itself stays one line (page · count)
function flowTip(row: FlowRow): string {
  const why = (row.steps.find(s => !s.step.optional) ?? row.steps[0]).step.why
  return [row.optional ? `Optional. ${why}` : why, staleTip(row), checkedTip(row)].filter(Boolean).join(' ')
}

// decision F: a row opens its page on the step's function (`rowFunction`). The link stays the bare
// route, so guides still find the row by its href; the pick goes through the one pre-selection write.
function pickRowFunction(row: FlowRow) {
  if (!row.fn) return
  const home = taskHome(row.fn.funName, { task: row.fn.taskKey })
  if (home?.rememberFn && home.path === row.route) rememberTaskFn(home.rememberFn.module, home.rememberFn.task)
}

function navTip(item: NavItem): string {
  if (item.disabled && item.soon) return `${item.tip} (coming soon)`
  if (item.requiresProject && !projectMeta.hasProject) return 'Open or create a project first.'
  return item.tip
}

function isNavDisabled(item: NavItem): boolean {
  return !!(item.disabled || (item.requiresProject && !projectMeta.hasProject))
}
</script>

<template>
  <!-- narrow window: the menu opens OVER the page, and a pick folds it again (utils/narrowLayout.ts) -->
  <nav class="sidebar" :class="{ 'sidebar-over': fold.narrow }" v-show="!fold.sidebarFolded">

    <!-- ── Navigation groups ───────────────────────────────────────────────
         ONLY this region scrolls (flex:1 + overflow); the footer below stays pinned. The project moved
         to the header crumb (ProjectCrumb.vue). Rows are text only (mock frame 1). -->
    <!-- Places (PLACE_ROUTES): project-wide pages you go to, not steps — an icon row above the flow.
         A place the set's recipe points to next carries the next arrow, as a next row does (and the Next button). -->
    <div v-if="places.length" class="place-row">
      <RouterLink v-for="item in places" :key="item.to" :to="isNavDisabled(item) ? '' : item.to"
                  class="cc-btn cc-btn-bare cc-btn-icon place-btn" :class="{ disabled: isNavDisabled(item) }"
                  :aria-label="item.label" :aria-disabled="isNavDisabled(item)"
                  v-tooltip.bottom="`${split.nextPlace === item.to ? 'Next: ' : ''}${item.label}: ${navTip(item)}`">
        <i :class="['pi', item.icon]" />
        <i v-if="split.nextPlace === item.to" class="pi pi-arrow-right place-next" aria-label="next" />
      </RouterLink>
    </div>

    <!-- ONLY this region scrolls (flex:1 + overflow); the footer below stays pinned. -->
    <div class="nav-scroll" data-guide="sidebar.flow">
      <div v-if="projectMeta.hasProject" class="flow-recipe">
        <span v-if="!activeSet" class="cc-muted cc-fs-xs">No set open</span>
        <SetRecipePicker v-else titled />
      </div>
      <RouterLink v-for="(row, i) in rows" :key="row.route + i" :to="row.route" class="nav-item flow-row"
                  :class="{ 'flow-optional': row.optional }" :style="row.group ? stageStyle(row.group) : undefined"
                  v-tooltip.right="row.next ? `Next: ${flowTip(row)}` : flowTip(row)" @click="pickRowFunction(row)">
        <!-- the next row's arrow takes the status dot's slot, so it costs no width: inline after the label
             it wrapped the row onto two lines on the 190px sidebar. The count still says how far along it is. -->
        <i v-if="row.next" class="pi pi-arrow-right flow-next" aria-label="next" />
        <i v-else-if="rowChecked(row)" class="pi pi-check flow-checked" aria-label="checked" />
        <span v-else :class="['cc-dot', dotClass(FLOW_TONE[row.status])]" :style="FLOW_TONE[row.status] ? undefined : { visibility: 'hidden' }" />
        <span class="nav-label">{{ row.label }}</span>
        <span class="flow-count cc-readout cc-fs-xs">{{ flowCount(row) }}</span>
      </RouterLink>

      <button v-if="rows.length && pageCount" type="button" class="cc-section-toggle flow-others"
              :aria-expanded="othersOpen" @click="othersOpen = !othersOpen">
        <i :class="['pi', othersOpen ? 'pi-chevron-down' : 'pi-chevron-right']" />
        Other pages · {{ pageCount }}
      </button>
      <template v-if="listShown">
        <RouterLink
          v-for="item in pageItems"
          :key="item.to"
          :to="isNavDisabled(item) ? '' : item.to"
          class="nav-item page-item"
          :style="stageStyle(item.group)"
          :class="{ disabled: isNavDisabled(item) }"
          v-tooltip.right="navTip(item)"
          :aria-disabled="isNavDisabled(item)"
        >
          <span class="nav-label">{{ item.label }}</span>
          <MaturityIndicator v-if="route.path === item.to" class="nav-maturity" micro no-report :maturity="pageMaturity(item.to)"
                             :page="item.to" @click.stop.prevent />
          <span v-if="item.soon" class="soon-badge">soon</span>
          <!-- no tip of its own: the row's navTip already says "Open or create a project first."
               in exactly this state, and a second one inside it fired on top of it -->
          <span v-else-if="item.requiresProject && !projectMeta.hasProject" class="lock-badge cc-muted cc-fs-xs">
            <i class="pi pi-lock" />
          </span>
        </RouterLink>
      </template>
    </div>

    <!-- ── Footer: Settings. An app preference, not a pipeline step, so it sits apart from the module
         nav. Quit / Log out / Restart moved to the header's avatar menu. -->
    <div class="sidebar-footer">
      <!-- Opens the Settings MODAL (components/SettingsModal.vue) — not a route, so guides address it
           by its `data-guide`, never a `nav:` anchor. Styled as a nav row so the footer reads the same. -->
      <button type="button" class="nav-item footer-link"
              :class="{ 'router-link-active': isSettingsOpen }"
              data-guide="sidebar.settings"
              v-tooltip.right="'Project, storage, system and machine settings'"
              @click="openSettings()">
        <span class="nav-label">Settings</span>
      </button>
    </div>

  </nav>

</template>

<style scoped>
.sidebar-over {
  /* narrow window (stores/layoutFold.ts): over the page, not beside it — `.cc-content` anchors it */
  position: absolute; top: 0; bottom: 0; left: 0; z-index: 40;
  box-shadow: 4px 0 16px var(--cc-shadow);
}
.sidebar {
  width: var(--cc-sidebar-w);
  flex-shrink: 0;
  background: var(--cc-surface-1);
  border-right: 1px solid var(--cc-border);
  overflow: hidden;               /* only .nav-scroll scrolls — the rest stays pinned */
  display: flex;
  flex-direction: column;
  padding-bottom: 0.5rem;
}

/* the scrollable middle: absorbs all spare height so the viewer/lab-log CTAs + footer sit at the
   bottom, and scrolls on its own when the menu is long (project block above stays pinned too) */
.nav-scroll {
  flex: 1 1 auto;
  min-height: 0;
  overflow-y: auto;
}

/* ── Flow ─────────────────────────────────────────────────────────────── */
.place-row { display: flex; gap: var(--cc-space-2xs); padding: 0.45rem 0.6rem 0.2rem;
             border-bottom: 1px solid var(--cc-border); }
.place-btn { position: relative; }
.place-btn.router-link-active { background: var(--cc-surface-2); color: var(--cc-text); }
.place-btn.disabled { opacity: 0.4; cursor: not-allowed; }
.place-next { position: absolute; top: -1px; right: -2px; font-size: var(--cc-fs-3xs); color: var(--cc-accent); }
.flow-recipe { display: flex; align-items: center; padding: 0.35rem 0.6rem 0.1rem; min-width: 0; }
.flow-optional .nav-label { color: var(--cc-text-dim); }
/* sits in the dot's slot: same box width as `.cc-dot`, so labels stay aligned */
.flow-next { flex-shrink: 0; width: 7px; display: flex; justify-content: center;
             color: var(--cc-accent); font-size: var(--cc-fs-xs); }
.flow-checked { flex-shrink: 0; width: 7px; display: flex; justify-content: center;
                color: var(--cc-sev-ok); font-size: var(--cc-fs-md); }   /* below 13px the icon draws one pixel thin and reads grey */
.flow-checked::before { flex-shrink: 0; }   /* wider than the slot, centred on it */
/* a flow row is always one line: a long label ellipsises rather than pushing the count down */
.flow-row .nav-label { min-width: 0; white-space: nowrap; overflow: hidden; text-overflow: ellipsis; }
.flow-count { flex-shrink: 0; margin-left: auto; }
.flow-others { padding: 0.75rem 0.85rem 0.25rem; }

/* ── Group headings ───────────────────────────────────────────────────────── */
/* ── Nav items ────────────────────────────────────────────────────────────── */
.nav-item {
  display: flex;
  align-items: center;
  gap: 0.55rem;
  padding: 0.22rem 0.85rem;
  border-radius: var(--cc-radius-sm);
  margin: 0 0.35rem;
  font-size: var(--cc-fs-md);
  font-weight: 500;
  color: var(--cc-text-dim);
  text-decoration: none;
  cursor: pointer;
  transition: background 0.12s, color 0.12s;
  position: relative;
}
.nav-item:hover:not(.disabled) { background: var(--cc-surface-2); color: var(--cc-text); }
.nav-item.router-link-active   { background: var(--cc-surface-2); color: var(--cc-text); }
.nav-item.router-link-active::before {
  content: '';
  position: absolute;
  left: -0.35rem; top: 20%; height: 60%; width: 3px;
  background: var(--stage, var(--cc-accent));   /* the page's stage colour; lavender off-stage */
  border-radius: 0 2px 2px 0;
}
.nav-item.disabled { opacity: 0.4; cursor: not-allowed; }

.nav-label { flex: 1; }
.nav-maturity { flex-shrink: 0; }

.soon-badge {
  font-size: var(--cc-fs-2xs);
  font-weight: 700;
  padding: 0.05rem 0.3rem;
  border-radius: var(--cc-radius-xs);
  background: var(--cc-surface-2);
  color: var(--cc-text-dim);
  text-transform: uppercase;
  letter-spacing: 0.05em;
}
.lock-badge { opacity: 0.7; }

/* ── Footer: quick app controls, pinned to the bottom ──────────────────────── */
.sidebar-footer {
  margin-top: auto;                 /* push to the bottom of the flex column */
  flex-shrink: 0;                   /* pinned below the scroll region — never squeezed */
  display: flex;
  align-items: center;
  gap: 0.4rem;
  padding: 0.35rem 0.35rem 0;
}
.footer-link { flex: 1; margin: 0; background: none; border: 0; font-family: inherit; text-align: left; }
</style>
