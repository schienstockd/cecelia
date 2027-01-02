<!--
  Shared plot-styling controls (VisProps) for every canvas population panel — the collapsible
  Layout / Points / Colours / Stats / Labels sub-sections ported from the old R plotCharts adjustments.
  Presentational only: reads `vis`, emits `update:vis` patches. Embedded by SeriesPicker (summary
  canvas) and PopulationManager (gating / cluster canvas) so the styling UI lives in ONE place — the
  same knobs everywhere, and the future universal analysis board gets them for free.

  Each section is a `CollapsibleSection` (canonical primitive, see `frontend/CLAUDE.md` — the
  hand-rolled `.po-toggle` chevrons drifted away from the ones every other menu uses). They are one
  accordion (`accordion="plotOptions.openSection"`): one open at a time, persisted per profile.

  `sections` optionally restricts which sub-sections show (e.g. a plot family with no raw points hides
  Points). Default = all four. Within them, each ROW shows only when the active plot reacts to it —
  `readout.controls`, declared per chart kind in plots/plotControls.ts.
-->
<script setup lang="ts">
import { computed } from 'vue'
import { facetMode, SUBSAMPLE_POINTS, type VisProps } from '../../plots/plot'
import { pointLayoutOf } from '../../plots/pointLayout'
import CcToggle from '../CcToggle.vue'
import CollapsibleSection from '../CollapsibleSection.vue'
import InlineNote from '../InlineNote.vue'
import { emptyReadout, offers, overrideFor, type PlotReadout } from '../../plots/plotReadout'
import { DEFAULT_SECTIONS, SECTION_ROWS, type OptionSection, type VisControl } from '../../plots/plotControls'
import { overrideTooltip, effectiveOf } from '../../plots/autoOverride'
import { useFieldDraft } from '../../composables/useFieldDraft'


const props = withDefaults(defineProps<{
  vis: VisProps
  sections?: OptionSection[]
  // What the active plot's last render actually DID, as opposed to what these controls asked for: which
  // stats test `auto` resolved to (and why), and any setting the renderer had to substitute. A control
  // whose value was overridden marks itself amber and explains in its tooltip — see plots/plotReadout.ts.
  readout?: PlotReadout
}>(), { sections: () => DEFAULT_SECTIONS, readout: emptyReadout })
const emit = defineEmits<{ 'update:vis': [patch: Partial<VisProps>] }>()

// ACCORDION: only one section open at a time — the sections below share
// `accordion="plotOptions.openSection"` (persisted per profile under that key; none open by default).

// the facet mode, migrating the legacy boolean so a canvas saved before the mode existed still
// shows as faceted rather than silently reverting to None. (A chart that can't facet hides the row —
// plots/plotControls.ts — so there is no "ignored" state to display.)
const facetBy = computed(() => facetMode(props.vis))

// the x-tick-label rotation the renderer applied without being asked (labels wouldn't fit their bands)
const xLabelOverride = computed(() => overrideFor(props.readout, 'X labels'))
// …and the toggle DISPLAYS that, while still writing the user's preference — same contract as the gating
// transform selects (see effectiveOf). An ambered control showing the value that was NOT used reads as
// "your setting is being ignored".
const rotateXShown = computed<boolean>({
  get: () => effectiveOf(xLabelOverride.value, !!props.vis.rotateXLabel, true),
  set: v => set({ rotateXLabel: v }),
})
const set = (patch: Partial<VisProps>) => emit('update:vis', patch)

// Free-text fields commit on `@change` (blur / Enter) — an axis caption applied per keystroke would
// re-render the plot on every letter. That leaves them uncontrolled while focused, and Vue force-patches
// an input's `value` on every element patch, so a board re-render mid-typing replaced what was typed
// with the stored value. Same defect (and fix) as the movie filename field. See useFieldDraft.
const titleDraft  = useFieldDraft(() => props.vis.title)
const labXDraft   = useFieldDraft(() => props.vis.labX)
const labYDraft   = useFieldDraft(() => props.vis.labY)
const yMinDraft   = useFieldDraft(() => props.vis.yMin)
const yMaxDraft   = useFieldDraft(() => props.vis.yMax)
const coloursDraft = useFieldDraft(() => props.vis.userColors)
// A row shows only when the active plot reacts to it (`readout.controls`, plots/plotControls.ts) —
// a control that changes nothing reads as broken. A section left with no rows is not drawn. The hidden
// value is kept, not reset: under Global scope it still drives the plots that do use it.
const can = (c: VisControl) => offers(props.readout, c)
// the Test menu: one entry per test family, named by its paired form when Paired is on (stats.jl `_paired_test`)
const testOptions = computed(() => props.vis.statsPaired
  ? [{ value: 'mannwhitney', label: 'Wilcoxon signed-rank' }, { value: 'ttest', label: 'Paired t-test' },
     { value: 'kruskal', label: 'Friedman' }, { value: 'anova', label: 'Repeated-measures ANOVA' }]
  : [{ value: 'mannwhitney', label: 'Mann-Whitney U' }, { value: 'ttest', label: "Welch's t-test" },
     { value: 'kruskal', label: 'Kruskal-Wallis' }, { value: 'anova', label: 'One-way ANOVA' }])
const has = (s: OptionSection) => props.sections.includes(s) && SECTION_ROWS[s].some(can)
</script>

<template>
  <div class="po">
    <!-- Layout / scale -->
    <CollapsibleSection v-if="has('layout')" label="Layout" max-height="none"
                        accordion="plotOptions.openSection" section="layout">
      <div class="po-body">
        <div v-if="can('legend')" class="po-row cc-muted cc-fs-xs" v-tooltip.top="'Show the series key beside the plot'"><span>Legend</span>
          <CcToggle aria-label="Legend" :model-value="vis.legend" @update:model-value="set({ legend: $event })" /></div>
        <div v-if="can('logScale')" class="po-row cc-muted cc-fs-xs" v-tooltip.top="'Log scale on the measure axis'"><span>Log scale</span>
          <CcToggle aria-label="Log scale" :model-value="vis.logScale" @update:model-value="set({ logScale: $event })" /></div>
        <div v-if="can('grid')" class="po-row cc-muted cc-fs-xs" v-tooltip.top="'Draw axis gridlines behind the data'"><span>Gridlines</span>
          <CcToggle aria-label="Gridlines" :model-value="vis.grid" @update:model-value="set({ grid: $event })" /></div>
        <div v-if="can('rotateXLabel')" class="po-row cc-muted cc-fs-xs" :class="{ 'cc-auto-override': !!xLabelOverride }"
             v-tooltip.top="overrideTooltip(xLabelOverride, 'Rotate the x tick labels (angle below)')">
          <span>Rotate X labels<i v-if="xLabelOverride" class="pi pi-exclamation-triangle po-warn" /></span>
          <CcToggle aria-label="Rotate X labels" v-model="rotateXShown" /></div>
        <!-- the angle applies whenever labels are rotated, however that came about -->
        <label v-if="can('rotateXLabel') && rotateXShown" class="po-row cc-muted cc-fs-xs" v-tooltip.top="'X tick-label angle (degrees)'"><span>X angle</span>
          <input type="range" min="0" max="90" step="5" :value="vis.rotateXAngle ?? 45"
                 @input="set({ rotateXAngle: parseInt(($event.target as HTMLInputElement).value) })" />
          <span class="po-val">{{ vis.rotateXAngle ?? 45 }}°</span></label>
        <div v-if="can('rotate')" class="po-row cc-muted cc-fs-xs" v-tooltip.top="'Flip 90° — measure on X, series labels on Y (R coord_flip)'"><span>Rotate 90°</span>
          <CcToggle aria-label="Rotate 90 degrees" :model-value="vis.rotate"
                 @update:model-value="set({ rotate: $event, ...($event ? { facetBy: 'none' } : {}) })" /></div>
        <!-- WHAT a small-multiple panel is one OF. Image = compare the selected images side by side,
             each panel holding that image's segmentations/populations. -->
        <label v-if="can('facetBy')" class="po-row cc-muted cc-fs-xs"
               v-tooltip.top="'Split into small multiples (mutually exclusive with rotate)'">
          <span>Facet by</span>
          <select class="po-sel" :value="facetBy"
                  @change="set({ facetBy: ($event.target as HTMLSelectElement).value as VisProps['facetBy'],
                                 ...(($event.target as HTMLSelectElement).value !== 'none' ? { rotate: false } : {}) })">
            <option value="none">None</option>
            <option value="image">Image</option>
            <option value="series">Series</option>
          </select></label>
        <label v-if="can('yRange')" class="po-row cc-muted cc-fs-xs" v-tooltip.top="'Measure-axis range (blank = auto)'"><span>Y min</span>
          <input class="po-txt" type="text" v-model="yMinDraft" @change="set({ yMin: yMinDraft })" /></label>
        <label v-if="can('yRange')" class="po-row cc-muted cc-fs-xs" v-tooltip.top="'Measure-axis range (blank = auto)'"><span>Y max</span>
          <input class="po-txt" type="text" v-model="yMaxDraft" @change="set({ yMax: yMaxDraft })" /></label>
      </div>
    </CollapsibleSection>

    <!-- Points / data -->
    <CollapsibleSection v-if="has('points')" label="Points" max-height="none"
                        accordion="plotOptions.openSection" section="points">
      <div class="po-body">
        <div v-if="can('superplot')" class="po-row cc-muted cc-fs-xs" v-tooltip.top="'Each replicate\'s points under its mean'"><span>SuperPlot</span>
          <CcToggle aria-label="SuperPlot" :model-value="vis.superplot !== false" @update:model-value="set({ superplot: $event })" /></div>
        <div v-if="can('subsample')" class="po-row cc-muted cc-fs-xs" v-tooltip.top="`At most ${SUBSAMPLE_POINTS} points per series; off draws all`"><span>Subsample</span>
          <CcToggle aria-label="Subsample" :model-value="vis.subsample !== false" @update:model-value="set({ subsample: $event })" /></div>
        <label v-if="can('jitter')" class="po-row cc-muted cc-fs-xs" v-tooltip.top="'Data offset (sina / random / none)'"><span>Offset</span>
          <select class="po-sel" :value="pointLayoutOf(vis.jitter)" @change="set({ jitter: ($event.target as HTMLSelectElement).value as VisProps['jitter'] })">
            <option value="sina">sina</option><option value="random">random</option><option value="none">none</option>
          </select></label>
        <div v-if="can('colorData')" class="po-row cc-muted cc-fs-xs" v-tooltip.top="'Colour points by series (else grey)'"><span>Colour data</span>
          <CcToggle aria-label="Colour data" :model-value="vis.colorData" @update:model-value="set({ colorData: $event })" /></div>
        <label v-if="can('pointSize')" class="po-row cc-muted cc-fs-xs" v-tooltip.top="'Radius of each plotted cell'"><span>Point size</span>
          <input type="range" min="0.5" max="8" step="0.5" :value="vis.pointSize"
                 @input="set({ pointSize: Number(($event.target as HTMLInputElement).value) })" />
          <span class="po-val">{{ vis.pointSize }}</span></label>
        <label v-if="can('pointOpacity')" class="po-row cc-muted cc-fs-xs" v-tooltip.top="'Lower it where points overlap heavily'"><span>Point opacity</span>
          <input type="range" min="0.05" max="1" step="0.05" :value="vis.pointOpacity"
                 @input="set({ pointOpacity: Number(($event.target as HTMLInputElement).value) })" />
          <span class="po-val">{{ vis.pointOpacity.toFixed(2) }}</span></label>
      </div>
    </CollapsibleSection>

    <!-- Colours -->
    <CollapsibleSection v-if="has('colours')" label="Colours" max-height="none"
                        accordion="plotOptions.openSection" section="colours">
      <div class="po-body">
        <label class="po-row cc-muted cc-fs-xs" v-tooltip.top="'Colour scheme series are drawn in'"><span>Palette</span>
          <select class="po-sel" :value="vis.palette" @change="set({ palette: ($event.target as HTMLSelectElement).value as VisProps['palette'] })">
            <option value="standard">standard (population)</option><option value="distinct">distinct</option>
            <option value="cecelia">Cecelia</option>
            <option value="okabe-ito">Okabe-Ito</option>
            <option value="tol-bright">Tol bright</option><option value="tol-muted">Tol muted</option>
            <option value="tol-light">Tol light</option><option value="user">user</option>
          </select></label>
        <label v-if="vis.palette === 'user'" class="po-row po-col cc-muted cc-fs-xs" v-tooltip.top="'Comma-separated colours/hex, in series order'">
          <span>Colours</span>
          <input class="po-txt wide" type="text" v-model="coloursDraft" placeholder="#4477AA,#EE6677,…"
                 @change="set({ userColors: coloursDraft })" /></label>
      </div>
    </CollapsibleSection>

    <!-- Stats — between-group hypothesis test (applies to bar/boxplot/violin/strip) -->
    <CollapsibleSection v-if="has('stats')" label="Stats" max-height="none"
                        accordion="plotOptions.openSection" section="stats">
      <div class="po-body">
        <div class="po-row cc-muted cc-fs-xs" v-tooltip.top="'Between-group test — Mann-Whitney (2 groups) / Kruskal-Wallis (>2) by default'"><span>Compare groups</span>
          <CcToggle aria-label="Compare groups" :model-value="!!vis.statsEnabled" @update:model-value="set({ statsEnabled: $event })" /></div>
        <!-- Paired: offered where the dots pair (one per image in each population), or to switch it back off -->
        <div v-if="vis.statsEnabled && (readout.stats.pairable || vis.statsPaired)" class="po-row cc-muted cc-fs-xs"
             v-tooltip.top="'Test within each dot\'s image or replicate; link them'"><span>Paired</span>
          <CcToggle aria-label="Paired" :model-value="!!vis.statsPaired" @update:model-value="set({ statsPaired: $event })" /></div>
        <label v-if="vis.statsEnabled" class="po-row cc-muted cc-fs-xs"
               v-tooltip.top="vis.statsPaired ? 'auto = signed-rank (2) / Friedman (>2)' : 'auto = Mann-Whitney (2) / Kruskal-Wallis (>2)'"><span>Test</span>
          <select class="po-sel" :value="vis.statsTest ?? 'auto'"
                  @change="set({ statsTest: ($event.target as HTMLSelectElement).value as VisProps['statsTest'] })">
            <option value="auto">auto</option>
            <option v-for="t in testOptions" :key="t.value" :value="t.value">{{ t.label }}</option>
          </select></label>
        <div v-if="vis.statsEnabled && (vis.statsTest ?? 'auto') === 'auto' && readout.stats.note"
             class="po-note cc-muted cc-fs-2xs"
             v-tooltip.top="readout.stats.reason || 'Test the active plot ran'">{{ readout.stats.note }}</div>
        <!-- QC on the comparison (stats.jl `stats_qc_findings`): the problem, the action on hover -->
        <InlineNote v-for="f in (vis.statsEnabled ? readout.stats.findings : [])" :key="f.code"
                    class="po-note cc-fs-2xs" severity="warn" :short="f.short" :detail="f.long" />
        <div v-if="vis.statsEnabled" class="po-row cc-muted cc-fs-xs" v-tooltip.top="'One letter per group; shared letter = no difference'"><span>Compact letters</span>
          <CcToggle aria-label="Compact letters" :model-value="!!vis.statsUseLetters" @update:model-value="set({ statsUseLetters: $event })" /></div>
        <div v-if="vis.statsEnabled && !vis.statsUseLetters" class="po-row cc-muted cc-fs-xs" v-tooltip.top="'Also show non-significant brackets'"><span>Show ns</span>
          <CcToggle aria-label="Show ns" :model-value="!!vis.statsShowNs" @update:model-value="set({ statsShowNs: $event })" /></div>
        <div v-if="vis.statsEnabled && !vis.statsUseLetters" class="po-row cc-muted cc-fs-xs" v-tooltip.top="'Swap p-values for the * / ** / *** ladder'"><span>Stars only</span>
          <CcToggle aria-label="Stars only" :model-value="!!vis.statsUseStars" @update:model-value="set({ statsUseStars: $event })" /></div>
      </div>
    </CollapsibleSection>

    <!-- Labels / captions -->
    <CollapsibleSection v-if="has('labels')" label="Labels" max-height="none"
                        accordion="plotOptions.openSection" section="labels">
      <div class="po-body">
        <label v-if="can('title')" class="po-row po-col cc-muted cc-fs-xs" v-tooltip.top="'Heading above the plot (blank = none)'"><span>Title</span>
          <input class="po-txt wide" type="text" v-model="titleDraft" @change="set({ title: titleDraft })" /></label>
        <label v-if="can('labX')" class="po-row po-col cc-muted cc-fs-xs" v-tooltip.top="'X axis caption (blank = the measure name)'"><span>X label</span>
          <input class="po-txt wide" type="text" v-model="labXDraft" @change="set({ labX: labXDraft })" /></label>
        <label v-if="can('labY')" class="po-row po-col cc-muted cc-fs-xs" v-tooltip.top="'Y axis caption (blank = the measure name)'"><span>Y label</span>
          <input class="po-txt wide" type="text" v-model="labYDraft" @change="set({ labY: labYDraft })" /></label>
        <label v-if="can('fontSize')" class="po-row cc-muted cc-fs-xs" v-tooltip.top="'Type size for titles, axes and tick labels'"><span>Font size</span>
          <input type="range" min="8" max="20" step="1" :value="vis.fontSize"
                 @input="set({ fontSize: Number(($event.target as HTMLInputElement).value) })" />
          <span class="po-val">{{ vis.fontSize }}</span></label>
      </div>
    </CollapsibleSection>
  </div>
</template>

<style scoped>
/* inline warning glyph on an auto-overridden row (amber comes from .cc-auto-override) */
.po-warn { margin-left: 4px; }
.po { display: flex; flex-direction: column; }
/* padding + rhythm for a section's body; sits inside CollapsibleSection's .cs-body wrapper */
.po-body { padding: 4px 10px 10px; display: flex; flex-direction: column; gap: 8px; }
.po-row { display: flex; align-items: center; gap: 8px; }
.po-row > span:first-child { flex: 1; }
.po-row input[type="range"] { flex: 1; max-width: 110px; }
.po-val { width: 2.2rem; text-align: right; font-variant-numeric: tabular-nums; }
.po-sel { font-size: var(--cc-fs-xs); max-width: 7rem; }
.po-txt { font-size: var(--cc-fs-xs); width: 4rem; padding: 1px 4px; }
.po-txt.wide { width: 100%; }
/* readout under the Test select — the test `auto` actually resolved to (right-aligned to the select) */
.po-note { margin-top: -5px; text-align: right; }
.po-col { flex-direction: column; align-items: stretch; gap: 3px; }
.po-col > span:first-child { flex: none; }
</style>
