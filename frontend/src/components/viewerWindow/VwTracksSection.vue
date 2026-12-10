<!--
  The viewer window's Tracks section (docs/todo/GUI_LAYOUT_PLAN.md, V0: split the viewer): one ribbon
  row per gated population with tracks and per track-cluster pop, the *Ribbons* colour (as cells — each hop
  as its cell's dot: by the *Colour* column, else its sub-population, `ribbonColourMode` / population /
  dominant sub-population — each track in its class, `utils/viewer/trackClass.ts` / track / speed / source)
  with its legend, z reach and tail. Which segmentations draw is ticked under "On the image" (`VwOnImageOverlay`); the
  window owns the ribbon state, this renders it and reports the user's changes.
-->
<script setup lang="ts">
import CollapsibleSection from '../CollapsibleSection.vue'
import CcToggle from '../CcToggle.vue'
import ColourPicker from '../ColourPicker.vue'
import { PALETTES } from '../../plots/plot'
import { useSettingsStore } from '../../stores/settings'
import { orphanTracksLine, orphanTracksTip, type OrphanTracks, type TrackColorMode, type UntrackedDots } from '../../utils/viewerOverlays'
import type { TrackPopRow } from '../../utils/viewer/popEyes'
import { computed } from 'vue'
import { popRowLabels } from '../../utils/popName'
import { isStepMode, TRACK_CLASS_THRESHOLDS, TRACK_MIXED_HEX, type TrackClassInfo } from '../../utils/viewer/trackClass'

const props = defineProps<{
  /** ribbon segments drawn */
  segCount: number
  pops: TrackPopRow[]
  colorMode: TrackColorMode
  /** µm per frame, for the speed ramp; null when not colouring by speed */
  speedRange: [number, number] | null
  /** the speed ramp's CSS gradient — the same lookup the ribbons are shaded with */
  rampStyle: Record<string, string>
  /** one per ticked segmentation that drew, for the source legend */
  sources: { vn: string; hex: string; count: number }[]
  singlePlane: boolean
  hasZ: boolean
  /** the *Colour* column — what *as cells* paints hops by; null when none is picked */
  colourBy?: string | null
  /** the dots of cells with no track, while tracks are drawn: dimmed, dropped or as usual */
  untracked: UntrackedDots
  /** the sub-population modes: each drawn ribbon pop's track classes, by row key */
  classes?: ReadonlyMap<string, TrackClassInfo>
  /** tracks whose population was deleted — nothing can draw them, so they are named instead */
  orphans?: OrphanTracks[]
}>()
const emit = defineEmits<{
  togglePop: [pop: TrackPopRow]
  'update:colorMode': [mode: TrackColorMode]
  'update:untracked': [mode: UntrackedDots]
  trackClass: [key: string, patch: { threshold?: number; level?: number }]
  sourceColour: [vn: string, hex: string]
  redraw: []
}>()
const settings = useSettingsStore()
// every tracked pop is `_tracked`: name each row by as much of its path as tells it apart
const rowLabels = computed(() => popRowLabels(props.pops))
// the class settings line under a row, in the sub-population modes, when the pop has sub-populations
const classOf = (key: string) => {
  const c = isStepMode(props.colorMode) ? props.classes?.get(key) : undefined
  return c && c.children.length ? c : null
}
// the offered thresholds, plus a stored one that is not among them
const thresholds = (c: TrackClassInfo) =>
  TRACK_CLASS_THRESHOLDS.includes(c.threshold) ? TRACK_CLASS_THRESHOLDS : [...TRACK_CLASS_THRESHOLDS, c.threshold].sort()
const pct = (t: number) => `> ${Math.round(t * 100)} %`
// *as cells* is drawn as `cell` or `subpop` (`ribbonColourMode`): one option for both
const shownMode = computed(() => props.colorMode === 'subpop' ? 'cell' : props.colorMode)
const orphanLines = computed(() => (props.orphans ?? []).map(o => ({ text: orphanTracksLine(o), tip: orphanTracksTip(o) })))
</script>

<template>
  <CollapsibleSection label="Tracks" tip="Track ribbons from each ticked segmentation"
                      accordion="cc.vw.section" section="tracks"
                      fill="content">
    <!-- Tracks. The per-segmentation tracks switch in "On the image" ticks vns on; this
         section colours + shapes the ribbons. Gated on a ribbon-drawable pop as well as on
         drawn segments: hiding every pop's ribbon drops segCount to 0, and the per-pop eyes
         that turn them back on must stay. -->
    <template v-if="segCount > 0 || pops.length > 0">
      <!-- Per-pop ribbon rows: one line per gated pop with tracks (isTrack || hasTracks),
           mirroring the Populations section above (swatch/name/count/toggle). The eye hides
           the ribbon layer WITHOUT touching the point layer's eye — `ribbonEyes` is a
           separate bag from `popEyes` (MULTI_POP_TRACKING_PLAN.md Decision 5). -->
      <div v-for="(pop, i) in pops" :key="pop.key" class="cc-row cc-row-tight">
        <span class="vw-swatch" :style="{ background: pop.colour }" />
        <span class="cc-fs-2xs vw-pop-name" :title="pop.vn + ' ' + pop.path">{{ rowLabels[i] }}</span>
        <span class="cc-readout cc-fs-3xs"
              v-tooltip.bottom="pop.tracked !== undefined ? 'Tracked / gated cells' : 'Cells'">{{
          pop.tracked !== undefined ? `${pop.tracked} / ${pop.count}` : pop.count }}</span>
        <CcToggle
          :model-value="pop.drawn" :disabled="pop.clusterHeld"
          v-tooltip.bottom="pop.clusterHeld ? 'Track clusters are drawing this segmentation' : 'Draw this population as a track ribbon layer'"
          :aria-label="'Show tracks for ' + pop.name" @update:modelValue="emit('togglePop', pop)"
        />
      </div>
      <template v-for="pop in pops" :key="'cls-' + pop.key">
        <div v-if="classOf(pop.key)" class="cc-row cc-row-tight cc-fs-3xs">
          <span class="cc-muted cc-fs-2xs vw-pop-name">{{ pop.name }}</span>
          <select v-if="classOf(pop.key)!.maxLevel > 1" class="cc-fs-2xs" :value="classOf(pop.key)!.level"
                  v-tooltip.bottom="'Which level of sub-populations'"
                  @change="emit('trackClass', pop.key, { level: Number(($event.target as HTMLSelectElement).value) })">
            <option v-for="l in classOf(pop.key)!.maxLevel" :key="l" :value="l">level {{ l }}</option>
          </select>
          <template v-if="colorMode === 'class'">
            <select class="cc-fs-2xs" :value="classOf(pop.key)!.threshold"
                    v-tooltip.bottom="'Share of a track its sub-population needs'"
                    @change="emit('trackClass', pop.key, { threshold: Number(($event.target as HTMLSelectElement).value) })">
              <option v-for="t in thresholds(classOf(pop.key)!)" :key="t" :value="t">{{ pct(t) }}</option>
            </select>
            <span class="vw-swatch" :style="{ background: TRACK_MIXED_HEX }" />
            <span class="cc-readout" v-tooltip.bottom="'Tracks with no majority'">{{
              classOf(pop.key)!.mixedPct === null ? '–' : Math.round(classOf(pop.key)!.mixedPct!) + ' % mixed' }}</span>
          </template>
        </div>
      </template>
      <div class="cc-row cc-row-tight">
        <span class="cc-muted cc-fs-2xs cc-lbl-col">Untracked</span>
        <select :value="untracked" aria-label="Untracked dots" class="cc-fs-2xs vw-grow"
                v-tooltip.bottom="'Dots of cells that are not in a track'"
                @change="emit('update:untracked', ($event.target as HTMLSelectElement).value as UntrackedDots)">
          <option value="dim">dim</option>
          <option value="hide">hide</option>
          <option value="show">show</option>
        </select>
      </div>
      <div class="cc-row cc-row-tight">
        <span class="cc-muted cc-fs-2xs cc-lbl-col">Ribbons</span>
        <select :value="shownMode" @change="emit('update:colorMode', ($event.target as HTMLSelectElement).value as TrackColorMode)" class="cc-fs-2xs vw-grow"
                aria-label="Ribbon colour" v-tooltip.bottom="'How ribbons are coloured'">
          <option value="cell" title="Each step as its cell's point">as cells</option>
          <option value="pop" title="The whole ribbon in its population's colour">population</option>
          <option value="class" title="Each track in its main sub-population">dominant sub-population</option>
          <option value="track" title="A colour per track">track</option>
          <option value="speed" title="Step length per frame">speed</option>
          <option value="solid" title="A colour per segmentation">source</option>
        </select>
      </div>
      <!-- Numeric ramp for speed mode — same shape as the point colour-by legend, so the reading
           stays consistent across overlay kinds. µm per frame (Δt = 1 hop). -->
      <div v-if="colorMode === 'speed' && speedRange"
           class="cc-row cc-row-tight cc-fs-3xs">
        <span class="cc-muted">{{ speedRange[0].toPrecision(3) }}</span>
        <span class="vw-ramp" :style="rampStyle" />
        <span class="cc-muted">{{ speedRange[1].toPrecision(3) }} µm/frame</span>
      </div>
      <!-- Per-source legend for solid mode — one row per ticked vn, showing a clickable
           swatch (the shared ColourPicker) + count. The chips are the track palette (`cecelia`),
           the one the sources' default colours and the offline movie renderer come from.
           Doubles as a diagnostic: a vn with count 0 would be ticked but have no tracked
           cells; buildMultiTrackBuffer filters those out already, so the legend only lists
           sources that actually drew. -->
      <template v-if="colorMode === 'solid' && sources.length">
        <div v-for="src in sources" :key="src.vn" class="cc-row cc-row-tight cc-fs-3xs">
          <ColourPicker :model-value="src.hex" :palette="PALETTES.cecelia"
                        @update:model-value="hex => emit('sourceColour', src.vn, hex)"
                        :tip="'Colour for ' + src.vn" />
          <span class="cc-fs-2xs vw-pop-name" :title="src.vn">{{ src.vn }}</span>
          <span class="cc-readout cc-fs-3xs">{{ src.count }}</span>
        </div>
      </template>
      <div v-if="singlePlane && hasZ" class="cc-row cc-row-tight">
        <span class="cc-muted cc-fs-2xs cc-lbl-col">Z reach</span>
        <input
          type="range" class="vw-grow" :min="0" :max="10" :step="1"
          v-model.number="settings.viewerTrackZTol" @input="emit('redraw')"
          v-tooltip.bottom="'Planes either side that still show a tail'"
        >
        <span class="cc-readout cc-fs-2xs vw-num">±{{ settings.viewerTrackZTol }}</span>
      </div>
      <div class="cc-row cc-row-tight">
        <span class="cc-muted cc-fs-2xs cc-lbl-col">Tail</span>
        <input
          type="range" class="vw-grow" :min="0" :max="60" :step="1"
          v-model.number="settings.viewerTailLength" @input="emit('redraw')"
          v-tooltip.bottom="'Track history in frames — 0 hides the tails'"
        >
        <span class="cc-readout cc-fs-2xs vw-num">{{ settings.viewerTailLength }}</span>
      </div>
      <div v-if="settings.viewerTailLength > 0" class="cc-row cc-row-tight">
        <span class="cc-muted cc-fs-2xs cc-lbl-col">Tail width</span>
        <input
          type="range" class="vw-grow" :min="1" :max="12" :step="1"
          v-model.number="settings.viewerTailWidth" @input="emit('redraw')"
          v-tooltip.bottom="'Tail thickness in image pixels — scales with zoom'"
        >
        <span class="cc-readout cc-fs-2xs vw-num">{{ settings.viewerTailWidth }}</span>
      </div>
      <div class="cc-muted cc-fs-3xs">
        {{ segCount }} segments · {{ sources.length }} source{{ sources.length === 1 ? '' : 's' }}
      </div>
      <div v-for="o in orphanLines" :key="o.text" class="cc-muted cc-fs-3xs" v-tooltip.bottom="o.tip">
        {{ o.text }}
      </div>
    </template>
    <!-- Nothing drawn. Tracks whose population was deleted draw under no population's ribbon, only
         under their segmentation's own tracks button — name them, so "turn tracks on" doesn't read as
         wrong to a user whose Cell-track ribbons switch is already on (`orphan_track_sources`). -->
    <template v-else>
      <div v-for="o in orphanLines" :key="o.text" class="cc-empty-inline cc-fs-2xs" v-tooltip.bottom="o.tip">
        {{ o.text }}
      </div>
      <div class="cc-empty-inline cc-fs-2xs">
        No tracks shown — turn tracks on under On the image
      </div>
    </template>

  </CollapsibleSection>
</template>

<style scoped>
.vw-grow { flex: 1; min-width: 0; }
.vw-num { flex: none; min-width: 4.5rem; text-align: right; }
/* A population row: swatch, name that can shrink, count, toggle — as in the Populations section. */
.vw-swatch { flex: none; width: 0.7rem; height: 0.7rem; border-radius: var(--cc-radius-xs);
  border: 1px solid var(--cc-border); }
.vw-pop-name { flex: 1; min-width: 0; overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
.vw-ramp { flex: 1; min-width: 2rem; height: 0.5rem; border-radius: var(--cc-radius-xs); }
</style>
