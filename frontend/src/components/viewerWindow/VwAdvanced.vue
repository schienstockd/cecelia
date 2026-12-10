<!--
  The viewer window's Advanced popover (docs/todo/VIEWER_SPLIT_PLAN.md S4).
  Renderer, cache size and brick Quality tier, projection, corner overlay, Debug. Trigger is the panel's
  gear (`advancedTrigger` in the window). Renderer flip persists in `settings.viewerBricksMode`
  and forces a full reallocate via the existing watcher (short canvas flash). Quality
  tier writes `settings.viewerBrickTier` and rides through `effectiveMaxIntersect` +
  watcher — no reallocate, applies within a few scheduler ticks. Tier hidden when the
  effective renderer is Flat (`?brickThr=` overriding is still visible in the label).
  URL `?bricks=` / `?brickThr=` win over both controls; the tier chip shows disabled
  with the URL value in its tooltip in that case, so the user isn't quietly ignored.
  The values are `useVwRendererConfig`'s; the choices write the settings store directly, as before.
-->
<script setup lang="ts">
import TeleportPopover from '../TeleportPopover.vue'
import ChipSelect, { type ChipOption } from '../ChipSelect.vue'
import CcToggle from '../CcToggle.vue'
import { useSettingsStore } from '../../stores/settings'
import { publishViewerCacheClear } from '../../lib/viewerCacheClearChannel'

defineProps<{
  anchor: HTMLElement | null
  imageUid: string
  mode: 'plane' | 'volume'
  bricksEnabled: boolean
  tierHasNoEffect: boolean
  effectiveRendererLabel: string
  effectiveCacheMBLabel: string
  cacheSeverity: string
  cacheMBFromUrl: boolean
  cacheMBUrl: number
  cacheMBAsString: string
  cacheMbOptions: ChipOption[]
  brickKnobThrFromUrl: boolean
  brickKnobThr: number
}>()
const open = defineModel<boolean>('open', { required: true })
const overviewShown = defineModel<boolean>('overviewShown', { required: true })
const gizmoShown = defineModel<boolean>('gizmoShown', { required: true })
const debugShown = defineModel<boolean>('debugShown', { required: true })
const settings = useSettingsStore()

/** 3D renderer selection. Auto uses `shouldUseBricks(meta)`; the two overrides are the safety
 *  valves for images the predicate gets wrong. Copy stays short — "Auto/Brick/Flat" reads faster
 *  than "Auto-select/Force brick/Force flat" in a segmented control. All three chips stay
 *  enabled even after an OOM fallback — the flag is mode-scoped, so a 3D flat OOM does not
 *  block a 2D flat pick, and an explicit user pick beats the fallback in `bricksEnabled`. */
const BRICKS_MODES = [
  { value: 'auto', label: 'Auto', tip: 'Pick based on image size vs cache' },
  { value: 'brick', label: 'Brick', tip: 'Force per-viewport streaming' },
  { value: 'flat', label: 'Flat', tip: 'Force per-timepoint cache' },
]
const BRICK_TIERS = [
  { value: 'quick', label: 'Quick', tip: 'Fewer bricks per view — faster on wide zooms, coarser' },
  { value: 'balanced', label: 'Balanced', tip: 'Shipped default' },
  { value: 'detailed', label: 'Detailed', tip: 'More bricks per view — finer at cost' },
]
// 3D projection toggle — Imaris-style. Ortho is the default (matches the offline movie renderer and
// reads more head-on for intravital movies, ); Persp adds foreshortening depth cue.
const PROJECTIONS = [
  // Flat square = head-on / no depth cue; angled box = converging depth. Tooltips carry the
  // full name — the glyphs are the recognisable shortcut once you know which is which.
  { value: 'ortho', label: '', icon: 'pi pi-stop', tip: 'Orthographic — head-on, no foreshortening (matches movie output)' },
  { value: 'persp', label: '', icon: 'pi pi-box', tip: 'Perspective — closer geometry looks larger' },
]
</script>

<template>
  <TeleportPopover v-model="open" :anchor="anchor" placement="bottom-end">
    <div class="cc-eyebrow cc-fs-2xs">Advanced viewer</div>
    <div class="vw-adv-body">
      <div class="cc-row cc-row-tight">
        <span class="cc-muted cc-fs-2xs cc-lbl-col" v-tooltip.right="'Save contrast, colours, T and Z as you change them'">Remember</span>
        <CcToggle v-model="settings.viewerAutoSaveLayerProps" aria-label="Save contrast, colours, T and Z as you change them" />
      </div>
      <div class="cc-row cc-row-tight">
        <span class="cc-muted cc-fs-2xs cc-lbl-col">Pixels</span>
        <button class="cc-btn cc-btn-ghost cc-btn-dense cc-fs-2xs" :disabled="!imageUid"
                v-tooltip.right="'Use if the image looks stale after a task re-ran'"
                @click="imageUid && publishViewerCacheClear({ imageUid, force: true })">
          <i class="pi pi-sync" /> Re-read from disk
        </button>
      </div>
      <div class="cc-row cc-row-tight">
        <span class="cc-muted cc-fs-2xs cc-lbl-col"
              v-tooltip.right="'Auto picks based on image size vs cache'">Renderer</span>
        <ChipSelect
          :options="BRICKS_MODES" :model-value="settings.viewerBricksMode"
          variant="segmented" aria-label="Renderer"
          @update:model-value="v => (settings.viewerBricksMode = v as 'auto' | 'brick' | 'flat')"
        />
      </div>
      <div class="cc-fs-3xs vw-adv-using cc-sev-ok">{{ effectiveRendererLabel }}</div>
      <!-- Cache size — one budget for both renderers. Flat uses it as its timepoint-cache
           ceiling; brick uses it as its atlas ceiling. Auto = 1500 MB, the pre-setting default.
           `?cacheMB=N` in the URL disables the chip and shows the override in its tooltip.
           Placed BEFORE Quality so the popover height doesn't reflow when Flat hides Quality. -->
      <div class="cc-row cc-row-tight">
        <span class="cc-muted cc-fs-2xs cc-lbl-col"
              v-tooltip.right="cacheMBFromUrl
                ? `?cacheMB=${cacheMBUrl} overrides the setting`
                : 'VRAM the viewer may hold — bigger = smoother scrub'">Cache</span>
        <!-- S4: 8 cache chips (Auto + 7 sizes) wrap into a 3-cell grid so the popover
             stays narrow — 3 rows × 3 columns (last row has 2). Same segmented visual. -->
        <ChipSelect
          :options="cacheMbOptions" :model-value="cacheMBAsString"
          variant="grid" :columns="3" aria-label="Viewer cache size"
          :disabled="cacheMBFromUrl"
          @update:model-value="v => (settings.viewerCacheMB = v === 'auto' ? -1 : Number(v))"
        />
      </div>
      <div class="cc-fs-3xs vw-adv-using" :class="`cc-sev-${cacheSeverity}`">{{ effectiveCacheMBLabel }}</div>
      <div class="cc-row cc-row-tight" v-if="bricksEnabled">
        <span class="cc-muted cc-fs-2xs cc-lbl-col"
              v-tooltip.right="brickKnobThrFromUrl
                ? `?brickThr=${brickKnobThr} overrides the tier`
                : 'Caps bricks per view — limits detail at wide zoom'">Quality</span>
        <ChipSelect
          :options="BRICK_TIERS" :model-value="settings.viewerBrickTier"
          variant="segmented" aria-label="Brick quality tier"
          :disabled="brickKnobThrFromUrl"
          @update:model-value="v => (settings.viewerBrickTier = v as 'quick' | 'balanced' | 'detailed')"
        />
      </div>
      <div v-if="bricksEnabled && tierHasNoEffect" class="cc-muted-warn cc-fs-2xs vw-adv-note">
        No effect on this image
      </div>
      <!-- 3D projection: Ortho (default) matches the offline movie renderer's parallel-ray MIP
           and reads head-on; Persp adds foreshortening. Hidden in 2D because the plane view is
           always orthographic (perspective would foreshorten a flat plane). Imaris analogue. -->
      <div v-if="mode === 'volume'" class="cc-row cc-row-tight">
        <span class="cc-muted cc-fs-2xs cc-lbl-col">Projection</span>
        <ChipSelect
          :options="PROJECTIONS" :model-value="settings.viewerVolumeProjection"
          variant="segmented" aria-label="3D projection"
          @update:model-value="v => (settings.viewerVolumeProjection = v as 'ortho' | 'persp')"
        />
      </div>
      <!-- The corner overlay (overview in 2D, XYZ axes in 3D) and the Debug section are set-once
           switches, so they live here and the panel's top row stays one line (GUI_LAYOUT_PLAN V3). -->
      <div class="cc-row cc-row-tight">
        <span class="cc-muted cc-fs-2xs cc-lbl-col">Corner</span>
        <button v-if="mode === 'plane'" :class="['cc-btn cc-btn-ghost cc-btn-icon', { 'cc-btn-on cc-btn-on-tint': overviewShown }]"
                @click="overviewShown = !overviewShown" :aria-pressed="overviewShown"
                v-tooltip.top="'Overview in the corner — click it to jump'" aria-label="Show the overview minimap">
          <i class="pi pi-overview" />
        </button>
        <button v-if="mode === 'volume'" :class="['cc-btn cc-btn-ghost cc-btn-icon', { 'cc-btn-on cc-btn-on-tint': gizmoShown }]"
                @click="gizmoShown = !gizmoShown" :aria-pressed="gizmoShown"
                v-tooltip.top="'XYZ axes in the corner'" aria-label="Show the orientation gizmo">
          <i class="pi pi-axes" />
        </button>
      </div>
      <div class="cc-row cc-row-tight">
        <span class="cc-muted cc-fs-2xs cc-lbl-col"
              v-tooltip.right="'Render knobs, live perf and diagnostics, as a section in the panel'">Debug</span>
        <CcToggle v-model="debugShown" aria-label="Show the Debug section" />
      </div>
    </div>
  </TeleportPopover>
</template>

<style scoped>
.vw-adv-using { margin: -0.15rem 0 0.15rem calc(var(--cc-lbl-col) + 0.4rem); }
.vw-adv-using.cc-sev-ok { color: var(--cc-sev-ok); }
.vw-adv-using.cc-sev-warn { color: var(--cc-sev-warn); }
.vw-adv-body { display: flex; flex-direction: column; gap: 0.4rem; margin-top: 4px; min-width: 16rem; }
.vw-adv-note { padding: 0.2rem 0 0.1rem; margin-left: calc(var(--cc-lbl-col) + 0.4rem); }
</style>
