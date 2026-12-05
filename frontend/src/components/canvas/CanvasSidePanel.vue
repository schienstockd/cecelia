<!--
  Shared CHROME for a canvas SIDE PANEL — the draggable, collapsible box that sits beside the plots on
  a canvas and manages the things they show. Three wrap it: the gating `PopulationManager` (single
  tree, mutating), the summary `SeriesPicker` (read-only, cross-segmentation) and the optical-flow
  `FlowModelVault` (the trained-model list). Owns everything they had in common: the container +
  top-right placement, the draggable header (icon · title · count · collapse), the sticky fold bar
  over the list (`listLabel` / `listKey`, so every host folds its list the same way), the optional
  global/local scope footer, and the optional shared `PlotOptions` styling block. The differing bit —
  the LIST — is the default slot; a host with its own extra controls (the gating manager's gate/viewer
  options) uses the `#options` slot.

  It was `PopulationPanelShell` until the model vault showed the chrome was never population-specific.
  The `vis` styling block is opt-in — pass it for a manager of plot SERIES, omit it for one whose
  contents are not (the vault). `scope` is not: all three managers mean the same thing by it (one pick
  for every plot, or the active plot's own), including the vault — a model is picked per plot exactly
  as a highlight set is.

  What a HOST may ask of the thing slotted in here is `canvasManager.ts` (`CanvasManagerProps`) — the
  contract the Analysis board's rail swaps on. This file is only the box around it.

  Classes are `csp-` (root `.canvas-side-panel`). They were `pm-`, from the days when this WAS the
  population manager; consumers keep their own prefixes (`pm-`, `pick-`, `vault-`) because scoped
  styles mean a slotted row carries the CONSUMER's scope id — nothing here can reach it.

  NOT the app's `FloatingPanel` (Viewer, Lab log). That one is VIEWPORT-fixed and stacks with the other
  app windows; this one is absolutely positioned inside a zoomable canvas and belongs to it. Putting a
  canvas-scoped manager in a top-level window makes it collide with the Viewer and the Lab log — the
  two floating mechanisms are a deliberate split (see INVENTORY.md).
-->
<script setup lang="ts">
import { ref, computed, watch, onMounted, useTemplateRef } from 'vue'
import { profileStorage } from '../../utils/profileStorage'
import { useFloatingPanel } from '../../composables/useFloatingPanel'
import { useResizeHandles } from '../../composables/useResizeHandles'
import PlotOptions from './PlotOptions.vue'
import CollapsibleSection from '../CollapsibleSection.vue'
import ChipSelect, { type ChipOption } from '../ChipSelect.vue'
import type { VisProps } from '../../plots/plot'
import { emptyReadout, type PlotReadout } from '../../plots/plotReadout'
import { hasAnyOption, type OptionSection } from '../../plots/plotControls'

// scope: global = every plot, local = active plot only (icon-only segmented control)
const SCOPE_OPTIONS: ChipOption[] = [
  { value: 'global', label: '', icon: 'pi pi-globe', tip: 'Global — applies to every plot' },
  { value: 'local', label: '', icon: 'pi pi-map-marker', tip: 'Local — applies to the active plot only' },
]

// The PlotOptions block gets crowded — the Layout/Points/Colours/Stats/Labels sections plus the pop
// list on a small panel. This bottom-LEFT toggle folds the block away entirely (mirrors the bottom-
// RIGHT scope chip so the two footer controls sit at the same tier). Persisted globally via
// profileStorage — same pattern as CollapsibleSection's `storageKey`, so the preference survives a
// remount and is shared across canvases (nobody wants to re-hide it per panel).
const PLOT_OPTS_KEY = 'canvasSidePanel.plotOptionsVisible'

const props = withDefaults(defineProps<{
  title?: string
  icon?: string                    // header icon (an icon class, e.g. 'pi-database')
  count?: number | string          // shown at the right of the header (population count)
  width?: number                   // px; a wider list (the model vault's table) needs more room
  // when provided, the global/local footer renders (every manager passes it — see the header)
  scope?: 'global' | 'local'
  // when provided, the shared PlotOptions styling block renders above the footer (obeys `scope`)
  vis?: VisProps
  optionsSections?: OptionSection[]
  readout?: PlotReadout            // active plot's last render (stats test + auto-overrides)
  // DOCKED: render in-flow (a fixed rail, e.g. the Analysis-canvas layout) instead of a draggable
  // floating box — no absolute positioning, no drag, full width of its container.
  docked?: boolean
  // Manual-apply mode toggle + Apply-chip state (OPT-IN, for canvases with many pops / images where
  // per-click fetches trickle pops into the plot). See useSummaryData.manualApply — the host owns
  // the staging state; this shell just surfaces the toggle in the footer and the chip in the header.
  // `manualApply: null` marks the tri-state "the host doesn't offer this" — same anti-cast idiom as
  // `CollapsibleSection.open`; an optional `boolean` gets Vue-cast to `false`, so the toggle would
  // always render on the vault / gating manager.
  manualApply?: boolean | null
  hasStaged?: boolean
  stagedChangeCount?: number
  // Manual reload button (OPT-IN, tri-state like `manualApply`). Emits `reload` — the host bumps its
  // `reloadToken` so every panel that watches it refetches. Ungated by `autoRefreshOnTask`: the user
  // asked for it explicitly. Complements, does NOT replace, `useDataRefresh` (auto on task done).
  reloadable?: boolean | null
  // The LIST folds away under its own sticky bar (open by default, remembered per profile under
  // `listKey`), so a long list can be put away to reach the options below it — every host, one bar.
  listLabel?: string               // the bar's label; defaults to `title`
  listKey?: string                 // profileStorage key for the fold state
}>(), { title: 'Populations', icon: 'pi-sitemap', count: undefined, width: 300, scope: undefined,
        vis: undefined, optionsSections: undefined, readout: emptyReadout, docked: false,
        manualApply: null, hasStaged: false, stagedChangeCount: 0, reloadable: null,
        listLabel: undefined, listKey: undefined })
const emit = defineEmits<{
  'update:scope': ['global' | 'local']
  'update:vis': [patch: Partial<VisProps>]
  'update:manualApply': [boolean]
  'apply:staged': []
  'discard:staged': []
  reload: []
}>()

const collapsed = ref(false)
// the styling block exists only when the host passes a `vis` bag AND the active plot reacts to at least
// one of its rows — a plot that takes none (an image strip, a figure) gets no settings toggle at all
const optionsOffered = computed(() => !!props.vis && hasAnyOption(props.readout.controls, props.optionsSections))
// PlotOptions visibility — defaults OFF (the block is crowded and rarely touched — surface it from
// the footer toggle when it's wanted). Reads from profileStorage so a user who turned it on stays on.
const plotOptionsVisible = ref((() => {
  const v = typeof window !== 'undefined' ? profileStorage.getItem(PLOT_OPTS_KEY) : null
  return v === null ? false : v === '1'
})())
watch(plotOptionsVisible, v => {
  try { profileStorage.setItem(PLOT_OPTS_KEY, v ? '1' : '0') } catch { /* ignore */ }
})
// drag-to-move, clamped to the workspace; open at the top-right so it doesn't start on the plots.
// (docked mode ignores all of this — it renders in-flow.)
const panel = useTemplateRef<HTMLElement>('panel')
const { pos, startDrag } = useFloatingPanel(panel)
// The 8-handle resize gesture — same rig as `FloatingPanel` and `CanvasPanel` via `useResizeHandles`.
// SidePanel has no `:square` snap, so `setRect` writes DOM styles unconditionally for the edges the
// user grabbed. `max-height: 90vh` in the stylesheet stays as the "long list" guardrail.
const { onResizeDown } = useResizeHandles({
  getRect: () => ({ x: pos.value.x, y: pos.value.y, w: panel.value?.offsetWidth ?? 0, h: panel.value?.offsetHeight ?? 0 }),
  setRect: (r, edges) => {
    if (edges.w || edges.n) pos.value = { x: r.x, y: r.y }
    if (!panel.value) return
    if (edges.e || edges.w) panel.value.style.width = r.w + 'px'
    if (edges.n || edges.s) panel.value.style.height = r.h + 'px'
  },
  bounds: () => {
    const par = panel.value?.offsetParent as HTMLElement | null
    return { minX: 0, minY: 0, maxX: par?.clientWidth ?? 0, maxY: par?.clientHeight ?? 0 }
  },
  viewportSize: () => {
    const par = panel.value?.offsetParent as HTMLElement | null
    return { w: par?.clientWidth ?? window.innerWidth, h: par?.clientHeight ?? window.innerHeight }
  },
  min: { w: 240, h: 140 },   // matches `.canvas-side-panel { min-width / min-height }`
})
onMounted(() => {
  if (props.docked) return
  // `width` is a STARTING width, applied once — not a bound `:style`. CSS `resize` works by writing
  // `style.width` on the element, so a reactive style binding re-applies the prop on the next render
  // and the box visibly snaps back the moment anything else re-renders. Model names are long enough
  // that the widening is worth keeping.
  if (panel.value) panel.value.style.width = `${props.width}px`
  const par = panel.value?.offsetParent as HTMLElement | null
  if (par) pos.value = { x: Math.max(16, par.clientWidth - (panel.value!.offsetWidth || props.width) - 16), y: 16 }
})
function onHeaderDown(e: MouseEvent) { if (!props.docked) startDrag(e) }
</script>

<template>
  <div ref="panel" class="canvas-side-panel" :class="{ docked, collapsed }"
       :style="docked ? undefined : { left: pos.x + 'px', top: pos.y + 'px' }">
    <div class="csp-header" @mousedown.prevent="onHeaderDown">
      <i class="pi" :class="icon" />
      <span class="csp-title">{{ title }}</span>
      <span v-if="count !== undefined" class="csp-count">{{ count }}</span>
      <button v-if="!docked" class="cc-btn cc-btn-bare cc-btn-icon" v-tooltip.left="collapsed ? 'Expand' : 'Collapse'"
              @click.stop="collapsed = !collapsed">
        <i :class="collapsed ? 'pi pi-chevron-down' : 'pi pi-chevron-up'" />
      </button>
    </div>

    <!-- Apply chip: renders in manual-apply mode when the staged selection differs from what the
         plots are showing, or a gate write's refresh is held (`usePopSelectionMode.deferUntilApply`). Compact — small counter + Apply pill + Remove-X. The MODE toggle itself
         sits in the footer next to the settings icon (see below), so it stays visible even when this
         chip is not — the previous "text-button in the row" version pulled the toggle away from the
         other footer chips for no gain. -->
    <div v-if="manualApply && hasStaged" v-show="!collapsed" class="csp-apply">
      <span class="csp-apply-note cc-fs-2xs cc-muted">{{ stagedChangeCount }} pending</span>
      <button class="csp-apply-btn cc-btn cc-btn-primary cc-btn-dense"
              v-tooltip.top="'Apply pending selection and gate updates'"
              @click="emit('apply:staged')">Apply</button>
      <button class="cc-btn cc-btn-ghost cc-btn-icon cc-btn-dense"
              v-tooltip.top="'Remove staged changes'"
              @click="emit('discard:staged')"><i class="pi pi-times" /></button>
    </div>

    <!-- the list folds under a bar pinned to the top of the scrolling body (CollapsibleSection `sticky`) -->
    <div v-show="!collapsed" class="csp-body">
      <CollapsibleSection class="csp-list" :label="listLabel ?? title" max-height="none" sticky
                          :storage-key="listKey ?? `canvasSidePanel.list.${title}`">
        <slot />
      </CollapsibleSection>
    </div>

    <!-- host-specific extra controls (e.g. the gating manager's gate / viewer options) -->
    <div v-show="!collapsed"><slot name="options" /></div>

    <!-- shared plot-styling block (only when the host passes a `vis` bag), obeys the scope below.
         `v-if` on `plotOptionsVisible` UNMOUNTS the block when the settings toggle is off, so it costs
         nothing to render while hidden. -->
    <div v-show="!collapsed" v-if="vis && optionsOffered && plotOptionsVisible" class="csp-opts">
      <PlotOptions :vis="vis" :sections="optionsSections" :readout="readout"
                   @update:vis="emit('update:vis', $event)" />
    </div>

    <!-- footer: settings toggle + manual-apply mode toggle (left, when a `vis` bag / `manualApply`
         is passed) + scope chip (right, when a `scope` is passed). Renders when any half is
         meaningful — hosts without any (rare) get no footer. Manual-apply is only offered when the
         host opts in with `manualApply` defined (null = "the host doesn't support staging" — hide
         the toggle entirely). -->
    <div v-show="!collapsed" v-if="scope || vis || reloadable" class="csp-footer">
      <button v-if="optionsOffered" class="csp-opts-toggle cc-btn cc-btn-ghost cc-btn-icon"
              :class="{ 'cc-btn-on cc-btn-on-tint': plotOptionsVisible }"
              v-tooltip.top="plotOptionsVisible ? 'Hide plot settings' : 'Show plot settings'"
              @click="plotOptionsVisible = !plotOptionsVisible">
        <i class="pi pi-sliders-h" />
      </button>
      <button v-if="manualApply !== null" class="csp-opts-toggle cc-btn cc-btn-ghost cc-btn-icon"
              :class="{ 'cc-btn-on cc-btn-on-tint': manualApply }"
              v-tooltip.top="manualApply
                ? 'Manual apply on — population toggles and gate updates wait for Apply'
                : 'Live — plots update on every population toggle'"
              @click="emit('update:manualApply', !manualApply)">
        <i class="pi pi-clock" />
      </button>
      <button v-if="reloadable" class="csp-opts-toggle cc-btn cc-btn-ghost cc-btn-icon"
              v-tooltip.top="'Reload plots'"
              @click="emit('reload')">
        <i class="pi pi-refresh" />
      </button>
      <ChipSelect v-if="scope" class="csp-seg" variant="segmented" :options="SCOPE_OPTIONS"
                  :model-value="scope" aria-label="Scope"
                  @update:model-value="v => emit('update:scope', v as 'global' | 'local')" />
    </div>
    <!-- 8-handle resize frame — shared with `FloatingPanel` + `CanvasPanel` via `useResizeHandles`.
         Docked/collapsed panels don't resize (docked = in-flow rail; collapsed = header-only). -->
    <template v-if="!docked && !collapsed">
      <div class="csp-edge csp-edge-n" @pointerdown="e => onResizeDown(e, { n: true })" />
      <div class="csp-edge csp-edge-s" @pointerdown="e => onResizeDown(e, { s: true })" />
      <div class="csp-edge csp-edge-e" @pointerdown="e => onResizeDown(e, { e: true })" />
      <div class="csp-edge csp-edge-w" @pointerdown="e => onResizeDown(e, { w: true })" />
      <div class="csp-corner csp-corner-nw" @pointerdown="e => onResizeDown(e, { n: true, w: true })" />
      <div class="csp-corner csp-corner-ne" @pointerdown="e => onResizeDown(e, { n: true, e: true })" />
      <div class="csp-corner csp-corner-sw" @pointerdown="e => onResizeDown(e, { s: true, w: true })" />
      <div class="csp-corner csp-corner-se" @pointerdown="e => onResizeDown(e, { s: true, e: true })" />
    </template>
  </div>
</template>

<style scoped>
/* Width: set ONCE on mount from the `width` prop (see onMounted — a bound `:style` would fight the
   resize handles), so a drag sticks. Docked fills its container instead.
   `overflow: hidden` is kept so the box clips and the LIST scrolls inside it — a taller drag shows
   more rows instead of just more empty box. The height cap (`max-height: 90vh`) stays as the "long
   list" guardrail so a resize can't run the panel off the canvas. Resize handles come from
   `useResizeHandles` — same rig as `CanvasPanel` and `FloatingPanel`. */
.canvas-side-panel {
  position: absolute; z-index: 20;
  display: flex; flex-direction: column;
  max-height: 90vh; min-width: 240px; min-height: 140px;
  overflow: hidden;
  background: var(--cc-surface-1); border: 1px solid var(--cc-border);
  border-radius: var(--cc-radius-md); box-shadow: 0 6px 24px var(--cc-shadow);
  font-size: var(--cc-fs-sm); color: var(--cc-text); user-select: none;
}
/* docked: in-flow rail (no float/drag/resize/shadow), fills its container column */
.canvas-side-panel.docked { position: static; z-index: auto; width: 100%; box-shadow: none;
                            overflow: visible; max-height: none; min-height: 0; }
.canvas-side-panel.docked .csp-header { cursor: default; }
/* docked has no box height of its own to fill, so the list keeps its own cap (the board rail must not
   grow without bound on a long population list) */
.canvas-side-panel.docked .csp-body { max-height: 60vh; }
/* collapsed: shrink to the header, overriding any dragged height; handles hidden via v-if */
.canvas-side-panel.collapsed { height: auto !important; min-height: 0 !important; }
.csp-header {
  display: flex; align-items: center; gap: 6px; padding: 6px 8px; flex-shrink: 0;
  cursor: move; border-bottom: 1px solid var(--cc-border); background: var(--cc-surface-2);
  border-radius: var(--cc-radius-md) 6px 0 0;
}
.csp-title { font-weight: 600; }
.csp-count { color: var(--cc-text-dim); margin-left: auto; }
/* the one flexible row: takes the leftover height and scrolls (min-height:0 or flex won't shrink it) */
.csp-body { flex: 1 1 auto; min-height: 0; overflow-y: auto; }
/* the header's border-bottom already separates it; the section's own border-top would double it */
.csp-body > .csp-list { border-top: 0; }
/* the collapse button is `cc-btn cc-btn-bare cc-btn-icon` and nothing more — its old `.pm-icon:hover`
   rule was byte-identical to `.cc-btn-bare:hover`, so it went rather than got renamed. */
.csp-opts { border-top: 1px solid var(--cc-border); flex-shrink: 0; }
.csp-footer { display: flex; align-items: center; gap: 6px; padding: 6px 8px; flex-shrink: 0; border-top: 1px solid var(--cc-border); background: var(--cc-surface-2); border-radius: 0 0 6px 6px; }
.csp-seg { margin-left: auto; }
/* apply chip: sits directly under the header when there are staged changes in manual-apply mode.
   Small count on the left, Apply pill + Remove-X on the right. Accent tint separates it from the
   list rows. The MODE toggle itself lives in the footer next to the settings icon. */
.csp-apply { display: flex; align-items: center; gap: 6px; padding: 5px 8px; flex-shrink: 0;
             border-bottom: 1px solid var(--cc-border);
             background: color-mix(in srgb, var(--cc-accent) 12%, transparent); }
.csp-apply-note { flex: 1; }
.csp-apply-btn { min-width: 4rem; }
/* ── resize frame ─────────────────────────────────────────────────────────────
   Same 8-handle rig as CanvasPanel + FloatingPanel; pointer loop lives in
   `useResizeHandles`. Panel has `overflow: hidden`, so handles sit INSIDE
   the frame. */
.csp-edge, .csp-corner { position: absolute; z-index: 1; }
.csp-edge-n { top: 0; left: 10px; right: 10px; height: 5px; cursor: ns-resize; }
.csp-edge-s { bottom: 0; left: 10px; right: 10px; height: 5px; cursor: ns-resize; }
.csp-edge-e { top: 10px; bottom: 10px; right: 0; width: 5px; cursor: ew-resize; }
.csp-edge-w { top: 10px; bottom: 10px; left: 0; width: 5px; cursor: ew-resize; }
.csp-corner { width: 14px; height: 14px; z-index: 2; }
.csp-corner-nw { top: 0; left: 0; cursor: nwse-resize; }
.csp-corner-se { bottom: 0; right: 0; cursor: nwse-resize; }
.csp-corner-ne { top: 0; right: 0; cursor: nesw-resize; }
.csp-corner-sw { bottom: 0; left: 0; cursor: nesw-resize; }
.csp-corner-se {
  background:
    linear-gradient(135deg, transparent 0 6px, var(--cc-border) 6px 7px, transparent 7px 9px,
                    var(--cc-border) 9px 10px, transparent 10px);
}
</style>
