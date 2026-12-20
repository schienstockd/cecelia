<!--
  The viewer window's Populations section (docs/todo/GUI_LAYOUT_PLAN.md, V0: split the viewer): one
  row per gated population drawn as points, the section-wide eyes, the legend of the *Colour* column
  when one is picked, z reach, point size and border. The *Colour* pick itself is under "On the image"
  (docs/todo/VIEWER_ON_THE_IMAGE_PLAN.md, Decision 2) — one pick for points, mask and ribbons. The window owns the layers and the eyes;
  this renders them and reports the user's changes.
-->
<script setup lang="ts">
import CollapsibleSection from '../CollapsibleSection.vue'
import CcToggle from '../CcToggle.vue'
import ChipSelect from '../ChipSelect.vue'
import { computed } from 'vue'
import { useSettingsStore } from '../../stores/settings'
import { popRowLabels } from '../../utils/popName'
import { runGroupKey } from '../../utils/popRuns'
import { colourByLabel } from '../../utils/viewer/colourByColumns'
import type { ColourScale, OverlayPayload, OverlayPop } from '../../utils/viewerOverlays'

/** one segmentation × pop type's populations, as the window draws them */
export interface VwPopLayer { vn: string; popType: string; payload: OverlayPayload }

const props = defineProps<{
  /** "On the image" has a pop type on — off reads as inactive, not as an empty summary */
  panelOn: boolean
  summary: { cells: number; pops: number; dropped: number }
  /** why the overlays failed to load, '' when they did */
  error: string
  layers: VwPopLayer[]
  /** per `vn::popType`, the clustering runs its pops come from and the ones listed (`utils/popRuns.ts`) */
  runs: Map<string, { all: string[]; shown: string[] }>
  /** distinct segmentations / pop types listed — a group is named only when there is more than one */
  segs: number
  types: number
  isDrawn: (l: VwPopLayer, path: string) => boolean
  allVisible: boolean
  turnsOn: boolean      // what the every-eye does next (`bulkTurnsOn`, utils/tableSelection)
  /** one at a time — showing a population hides the others */
  solo: boolean
  colourBy: string
  legend: ColourScale | null
  /** the *Colour* column's cluster populations, when it has them — the legend lists these, not ids */
  legendGroups?: { name: string; colour: string }[] | null
  rampStyle: Record<string, string>
  singlePlane: boolean
  hasZ: boolean
  pointSize: number
  pointBorder: number
  pointCount: number
  mode: 'plane' | 'volume'
  zLoaded: [number, number]
}>()
const emit = defineEmits<{
  setAll: [visible: boolean]
  'update:solo': [solo: boolean]
  popEye: [l: VwPopLayer, pop: OverlayPop, visible: boolean]
  /** list (and draw) only these runs of the layer's pops */
  setRuns: [l: VwPopLayer, shown: string[]]
  'update:pointSize': [px: number]
  'update:pointBorder': [px: number]
  redraw: []
}>()
const settings = useSettingsStore()
// a layer's runs, when its pops come from two or more — one chip per run, at least one kept on
const layerRuns = (l: VwPopLayer) => {
  const r = props.runs.get(runGroupKey(l.vn, l.popType))
  return r && r.all.length > 1 ? r : null
}
const runChips = (all: string[]) => all.map(r => ({ value: r, label: r, tip: `Clustering run ${r}` }))
// the group header already names the segmentation; within a group, two pops sharing a name (every
// tracked pop is `_tracked`) are named by as much of their path as tells them apart
const popLabels = computed(() => props.layers.map(l => {
  const labels = popRowLabels(l.payload.pops)
  return new Map(l.payload.pops.map((p, i) => [p.path, labels[i]!]))
}))
</script>

<template>
  <CollapsibleSection label="Populations" tip="Gated cell populations drawn as coloured points"
                      accordion="cc.vw.section" section="pops"
                      fill="content">
    <!-- Populations. Only when there is something to say: an unsegmented image has no cell table
         and no populations, and an empty group would read as a broken feature rather than as an
         image that has not been through segmentation yet.
         Panel gate off = the whole section reads as inactive rather than as a cell-count summary
         ("how you can show a pops stats when the pops toggle in the viewer
         controls is off").
         Empty-state phrasing lines up with Segmentation and Tracks. -->
    <template v-if="!panelOn">
      <div class="cc-empty-inline cc-fs-2xs">
        No populations shown — turn a type on under On the image
      </div>
    </template>
    <template v-else-if="summary.cells > 0 || error">
      <div v-if="error" class="cc-muted-warn cc-fs-2xs">{{ error }}</div>
      <!-- "cells but no populations" is a DIFFERENT state from "no cells", and they look identical
           on the canvas — so the panel names which one it is. -->
      <div v-else-if="summary.pops === 0" class="cc-muted cc-fs-2xs">
        {{ summary.cells }} cells, no populations gated
      </div>
      <template v-else>
        <!-- Section-wide eyes, same icons as the Channels row. They act on EVERY listed pop —
             all segmentations × pop types the panel has on — so "one at a time" means one pop
             on screen, whichever segmentation it is from. -->
        <div class="cc-row cc-row-tight">
          <div class="cc-row-group">
          <button :class="['cc-btn cc-btn-ghost cc-btn-icon', { 'cc-btn-on cc-btn-on-tint': allVisible }]"
                  @click="emit('setAll', turnsOn)" :aria-pressed="allVisible"
                  v-tooltip.right="turnsOn ? 'Show every population' : 'Hide every population'"
                  aria-label="Toggle every population">
            <i :class="['pi', allVisible ? 'pi-eye' : 'pi-eye-slash']" />
          </button>
          <button :class="['cc-btn cc-btn-ghost cc-btn-icon', { 'cc-btn-on cc-btn-on-tint': solo }]"
                  @click="emit('update:solo', !solo)" :aria-pressed="solo"
                  v-tooltip.right="'One at a time — showing a population hides the others'"
                  aria-label="Show one population at a time">
            <i class="pi pi-dot-circle" />
          </button>
          </div>
        </div>
        <template v-for="(l, li) in layers" :key="l.vn + '::' + l.popType">
          <!-- one group per (segmentation, pop type); named only when there is more than one -->
          <div v-if="segs > 1 || types > 1" class="cc-muted cc-fs-3xs">
            {{ segs > 1 ? l.vn : '' }}{{ segs > 1 && types > 1 ? ' · ' : '' }}{{ types > 1 ? l.popType : '' }}
          </div>
          <div v-if="layerRuns(l)" class="cc-row cc-row-tight" v-tooltip.bottom="'Clustering runs to list'">
            <span class="cc-muted cc-fs-2xs cc-lbl-col">Runs</span>
            <ChipSelect multiple :options="runChips(layerRuns(l)!.all)" :model-value="layerRuns(l)!.shown"
                        aria-label="Clustering runs to list"
                        @update:model-value="v => emit('setRuns', l, v as string[])" />
          </div>
          <div v-for="pop in l.payload.pops" :key="pop.path" class="cc-row cc-row-tight">
            <span class="vw-swatch" :style="{ background: pop.colour }" />
            <span class="cc-fs-2xs vw-pop-name" :title="pop.path">{{ popLabels[li]?.get(pop.path) ?? pop.name }}</span>
            <span class="cc-readout cc-fs-3xs">{{ pop.labels.length }}</span>
            <CcToggle
              :model-value="isDrawn(l, pop.path)"
              v-tooltip.bottom="'Draw this population over the image'"
              :aria-label="'Show ' + pop.name" @update:modelValue="v => emit('popEye', l, pop, v)"
            />
          </div>
        </template>
        <!-- The *Colour* column's legend, titled by it (picked under "On the image"). It says which
             SCALE is in use, because that is the server's decision (the same rule the plots use) and
             the two kinds look nothing alike. Without a column the swatches above are the legend. -->
        <div v-if="colourBy && legend?.kind === 'numeric'" class="cc-row cc-row-tight cc-fs-3xs" :title="colourBy">
          <span class="cc-fs-2xs vw-legend-name">{{ colourByLabel(colourBy) }}</span>
          <span class="cc-muted">{{ (legend.range?.[0] ?? 0).toPrecision(3) }}</span>
          <span class="vw-ramp" :style="rampStyle" />
          <span class="cc-muted">{{ (legend.range?.[1] ?? 1).toPrecision(3) }}</span>
        </div>
        <div v-else-if="colourBy" class="cc-row cc-row-tight cc-fs-3xs" :title="colourBy">
          <span class="cc-fs-2xs vw-legend-name">{{ colourByLabel(colourBy) }}</span>
          <span v-if="legend?.kind === 'categorical' && !legendGroups?.length" class="cc-muted">{{ legend.levels.length }} levels</span>
          <span v-else-if="legend?.kind === 'track'" class="cc-muted">by track, as the ribbons</span>
        </div>
        <div v-for="g in (colourBy ? legendGroups ?? [] : [])" :key="g.name" class="cc-row cc-row-tight">
          <span class="vw-swatch" :style="{ background: g.colour }" />
          <span class="cc-fs-2xs vw-pop-name">{{ g.name }}</span>
        </div>

        <div v-if="singlePlane && hasZ" class="cc-row cc-row-tight">
          <span class="cc-muted cc-fs-2xs cc-lbl-col">Z reach</span>
          <input
            type="range" class="vw-grow" :min="0" :max="10" :step="1"
            v-model.number="settings.viewerPointZTol" @input="emit('redraw')"
            v-tooltip.bottom="'Planes either side that still show a cell — 0 is the exact plane'"
          >
          <span class="cc-readout cc-fs-2xs vw-num">±{{ settings.viewerPointZTol }}</span>
        </div>
        <div class="cc-row cc-row-tight">
          <span class="cc-muted cc-fs-2xs cc-lbl-col">Point size</span>
          <input
            type="range" class="vw-grow" :min="1" :max="30" :step="1"
            :value="pointSize" @input="emit('update:pointSize', Number(($event.target as HTMLInputElement).value)); emit('redraw')"
            v-tooltip.bottom="'Marker size in image pixels — scales with zoom'"
          >
          <span class="cc-readout cc-fs-2xs vw-num">{{ pointSize }}</span>
        </div>
        <div class="cc-row cc-row-tight">
          <span class="cc-muted cc-fs-2xs cc-lbl-col">Border</span>
          <input
            type="range" class="vw-grow" :min="0" :max="6" :step="1"
            :value="pointBorder" @input="emit('update:pointBorder', Number(($event.target as HTMLInputElement).value)); emit('redraw')"
            v-tooltip.bottom="'Black outline around every point (0 = none)'"
          >
          <span class="cc-readout cc-fs-2xs vw-num">{{ pointBorder }}</span>
        </div>
        <div class="cc-muted cc-fs-3xs">
          <template v-if="segs === 1">{{ layers[0]?.vn }} · </template>
          {{ pointCount }} drawn · {{ summary.cells }} cells
          <template v-if="summary.dropped">· {{ summary.dropped }} without a centroid</template>
          <template v-if="singlePlane">· this plane only</template>
          <template v-else-if="mode === 'plane'">· planes {{ zLoaded[0] }}–{{ zLoaded[1] }}</template>
        </div>
      </template>
    </template>

  </CollapsibleSection>
</template>

<style scoped>
.vw-grow { flex: 1; min-width: 0; }
.vw-num { flex: none; min-width: 4.5rem; text-align: right; }
/* A population row: swatch, name that can shrink, count, toggle. The name is the only flexible part —
   letting the count or the toggle shrink is what made the channel rows overlap. */
.vw-swatch { flex: none; width: 0.7rem; height: 0.7rem; border-radius: var(--cc-radius-xs);
  border: 1px solid var(--cc-border); }
.vw-pop-name { flex: 1; min-width: 0; overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
.vw-legend-name { flex: 0 1 auto; min-width: 0; overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
.vw-ramp { flex: 1; min-width: 2rem; height: 0.5rem; border-radius: var(--cc-radius-xs); }
</style>
