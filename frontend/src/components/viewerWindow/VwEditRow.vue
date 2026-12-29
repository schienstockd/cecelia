<!--
  The row under the Edit bar: what is selected, what can be done to it, and in Tracks the flags. One row down to a
  900 px window, and always there, so the image keeps its place. Cells tools stay on; Link and Draw cell are for one use.
  State is `composables/useVwEditMode.ts` (`row`); docs/todo/TRACK_DIRECT_PLAN.md → U2.
-->
<script setup lang="ts">
import { computed } from 'vue'
import ConfirmButton from '../ConfirmButton.vue'
import TrackFlagAnswer from '../plots/TrackFlagAnswer.vue'
import { BRUSH, hasGap, planesText, type EditCell } from '../../utils/viewer/labelEdit'
import { framesText, trackNameColour, type EditStrip } from '../../utils/viewer/trackEdit'

const props = defineProps<{
  strip: EditStrip
  tools: readonly { value: string; name: string; key: string; tip: string; disabled?: boolean }[]
  tool: string
  /** the mask takes edits now; without it everything is greyed */
  ready: boolean
  /** why it can't be edited, in place of the tools */
  blocked: string
  /** edits waiting that were drawn on an older mask, and made on older tracks: they can only be taken off */
  foreign: number; stale: number; canRetire: boolean; saving: boolean
  /** the edits are being written: no flags to look at meanwhile */
  updating: boolean
  /** the Cells strip: what is selected, and the brush's width (null for a tool without one) */
  selected: number[]; cell: EditCell | null; stack: boolean; brush: number | null
  /** the Tracks strip: 0 for no track; `here`: it has a cell in this frame */
  track: number; colour: string; cells: { t: number }[]; here: boolean
  /** the end a Link cut off, and the track to give it to */
  offer: { trackId: number; other: number } | null
  /** the cell in no track, and the track it can go to (0 for none). `taken`: that one has a cell in this frame */
  loose: { label: number; track: number; taken: boolean } | null
  /** the selected cell is the one outline round the two cells the flag on screen is about */
  touching: boolean
  flags: {
    state: 'checking' | 'failed' | 'known'
    /** how many, and which of them is on screen (0 for none) */
    left: number; at: number
    canStep: boolean; canFine: boolean; answering: boolean
    /** the flag was called fine just now */
    canTakeBack: boolean
  }
}>()
defineEmits<{ tool: [string]; 'update:brush': [number]
              fill: []; merge: []; remove: []; clear: []; discard: []; retire: []
              takeOut: []; removeTrack: []; split: []; giveBack: []; start: []; add: []
              go: [by: 1 | -1]; answer: []; again: [] }>()
const tracks = computed(() => props.strip === 'tracks')
const count = computed(() => {
  const f = props.flags
  return f.state === 'checking' ? 'Checking…' : f.at ? `${f.at} of ${f.left}` : f.left ? `${f.left} to check` : 'Nothing left to check'
})
const planes = computed(() => props.stack && props.cell ? planesText(props.cell) : '')
const more = computed(() => props.loose ? `Cell ${props.loose.label} is in no track` : framesText(props.cells))
const edits = (n: number) => `${n} edit${n === 1 ? '' : 's'}`
</script>

<template>
  <div class="vw-edit-row" data-guide="viewer.editRow"><div class="vw-edit-row-in cc-row cc-row-tight" role="toolbar" aria-label="Edit tools">
    <span v-if="blocked" class="cc-muted-warn cc-fs-xs">{{ blocked }}</span>
    <template v-else-if="foreign">
      <span class="cc-muted-warn cc-fs-xs">{{ edits(foreign) }} drawn on an older mask</span>
      <ConfirmButton v-slot="{ armed, press }" @confirm="$emit('discard')">
        <button class="cc-btn cc-btn-dense" :class="armed ? 'cc-btn-danger' : 'cc-btn-danger-ghost'" @click="press"
                v-tooltip.bottom="armed ? 'Click again to remove them' : 'Remove them and edit the mask as it is now'">
          <i class="pi" :class="armed ? 'pi-exclamation-triangle' : 'pi-trash'" /> Remove</button>
      </ConfirmButton>
    </template>
    <template v-else>
      <span class="vw-edit-what" role="status">
        <template v-if="!tracks">
          <b v-if="selected.length">{{ selected.length === 1 ? `Cell ${selected[0]}` : `${selected.length} cells` }}</b>
          <span v-else class="cc-muted">No cell selected</span>
          <span v-if="planes" class="cc-muted cc-fs-2xs vw-edit-more" v-tooltip.bottom="planes">{{ planes }}</span>
        </template>
        <template v-else>
          <b v-if="track" :style="{ color: trackNameColour(colour) }">Track {{ track }}</b>
          <b v-else-if="loose">Cell {{ loose.label }} is in no track</b>
          <span v-else class="cc-muted">No track selected</span>
          <span v-if="track" class="cc-muted cc-fs-2xs vw-edit-more" v-tooltip.bottom="more">{{ more }}</span>
        </template>
      </span>

      <button v-for="x in tools" :key="x.value" class="cc-btn cc-btn-ghost cc-btn-dense vw-edit-tool"
              :class="{ 'cc-btn-on': tool === x.value }" :aria-pressed="tool === x.value" :disabled="!ready || x.disabled"
              v-tooltip.bottom="`${x.tip} (${x.key})`" @click="$emit('tool', x.value)">{{ x.name }} <kbd class="cc-fs-2xs">{{ x.key }}</kbd></button>
      <span v-if="brush !== null && !tracks" class="cc-row-group">
        <input type="range" class="vw-edit-brush" :min="BRUSH.min" :max="BRUSH.max" :step="1" :value="brush" aria-label="Brush size"
               :disabled="!ready" v-tooltip.bottom="'Brush width in image pixels ([ and ])'"
               @input="$emit('update:brush', Number(($event.target as HTMLInputElement).value))">
        <span class="cc-readout cc-fs-2xs">{{ brush }} px</span>
      </span>
      <span class="cc-toolbar-sep" />

      <template v-if="!tracks">
        <button v-if="cell && hasGap(cell)" class="cc-btn cc-btn-ghost cc-btn-dense" :disabled="!ready"
                v-tooltip.bottom="'In shapes between those above and below (F)'" @click="$emit('fill')">Fill planes <kbd class="cc-fs-2xs">F</kbd></button>
        <button v-else class="cc-btn cc-btn-ghost cc-btn-dense" :disabled="!ready || selected.length < 2"
                v-tooltip.bottom="'Into the first cell; Shift+click selects more (M)'" @click="$emit('merge')">Merge <kbd class="cc-fs-2xs">M</kbd></button>
        <button class="cc-btn cc-btn-danger-ghost cc-btn-dense" :disabled="!ready || !selected.length"
                v-tooltip.bottom="'On every plane of this timepoint (Delete)'" @click="$emit('remove')">Delete</button>
        <button class="cc-btn cc-btn-ghost cc-btn-dense" :disabled="!selected.length" v-tooltip.bottom="'Clear the selection (Esc)'"
                @click="$emit('clear')">Deselect</button>
      </template>
      <template v-else>
        <!-- an offer takes the place of what does nothing while it stands -->
        <template v-if="loose">
          <button v-if="loose.taken && here" class="cc-btn cc-btn-ghost cc-btn-dense" :disabled="!ready"
                  v-tooltip.bottom="'The cell stays, without a track'" @click="$emit('takeOut')">Take out cell</button>
          <button v-if="loose.track && !loose.taken" class="cc-btn cc-btn-ghost cc-btn-dense" :disabled="!ready"
                  v-tooltip.bottom="'The track keeps its other cells and its mother'" @click="$emit('add')">Add to track {{ loose.track }}</button>
          <button class="cc-btn cc-btn-ghost cc-btn-dense" :disabled="!ready" v-tooltip.bottom="'A new track with this cell, to link on from'"
                  @click="$emit('start')">Start a track</button>
          <button v-if="track" class="cc-btn cc-btn-ghost cc-btn-dense" :disabled="!ready" v-tooltip.bottom="'Its cells stay, without a track'"
                  @click="$emit('removeTrack')">Remove track</button>
        </template>
        <template v-else>
          <button class="cc-btn cc-btn-ghost cc-btn-dense" :disabled="!ready || !here" v-tooltip.bottom="'The cell stays, without a track'"
                  @click="$emit('takeOut')">Take out cell</button>
          <button v-if="offer" class="cc-btn cc-btn-ghost cc-btn-dense" :disabled="!ready" v-tooltip.bottom="'The two tracks then trade cells from the link on'"
                  @click="$emit('giveBack')">Give track {{ offer.trackId }} to track {{ offer.other }}</button>
          <button v-if="touching" class="cc-btn cc-btn-ghost cc-btn-dense" :disabled="!ready"
                  v-tooltip.bottom="'Two cells in one outline: cut it with the Cells tools'" @click="$emit('split')">Split outline</button>
          <button class="cc-btn cc-btn-ghost cc-btn-dense" :disabled="!ready || !track" v-tooltip.bottom="'Its cells stay, without a track'"
                  @click="$emit('removeTrack')">Remove track</button>
        </template>
      </template>
    </template>

    <span v-if="canRetire" class="vw-edit-row-end cc-row-group">
      <span v-if="stale" class="cc-muted-warn cc-fs-xs">{{ edits(stale) }} made on older tracks</span>
      <ConfirmButton v-slot="{ armed, press }" @confirm="$emit('retire')">
        <button class="cc-btn cc-btn-dense" :class="armed ? 'cc-btn-danger' : 'cc-btn-danger-ghost'" :disabled="saving" @click="press"
                v-tooltip.bottom="armed ? 'Click again to remove them' : 'Outlines you drew stay'">
          <i class="pi" :class="armed ? 'pi-exclamation-triangle' : 'pi-trash'" /> Remove track edits</button>
      </ConfirmButton>
    </span>
    <span v-else-if="tracks && !blocked && !foreign && !updating" class="vw-edit-row-end cc-row-group" data-guide="viewer.trackFlags">
      <template v-if="flags.state === 'failed'">
        <span class="cc-muted-warn cc-fs-xs">Couldn't look for flags</span>
        <button class="cc-btn cc-btn-ghost cc-btn-dense" v-tooltip.bottom="'Look for tracks that may be wrong'" @click="$emit('again')">Try again</button>
      </template>
      <template v-else>
        <TrackFlagAnswer v-if="flags.canFine || flags.canTakeBack" :fine="flags.canTakeBack" :disabled="flags.answering" @answer="$emit('answer')" />
        <span class="cc-muted cc-fs-xs" role="status">{{ count }}</span>
        <button class="cc-btn cc-btn-ghost cc-btn-dense" :disabled="!flags.canStep" aria-label="Previous"
                v-tooltip.bottom="'Previous track to check (,)'" @click="$emit('go', -1)">‹</button>
        <button class="cc-btn cc-btn-ghost cc-btn-dense" :disabled="!flags.canStep" aria-label="Next"
                v-tooltip.left="'Next track to check (.)'" @click="$emit('go', 1)">Next ›</button>
      </template>
    </span>
  </div></div>
</template>

<style scoped>
.vw-edit-row {
  flex-shrink: 0; container-type: inline-size;
  background: var(--cc-surface-1); border-bottom: 1px solid var(--cc-border);
}
.vw-edit-row-in { flex-wrap: nowrap; min-height: 2.2rem; padding: 0.2rem 0.75rem; white-space: nowrap; }
.vw-edit-row-in > * { flex: none; }
/* gives way first: its text is in its tooltip */
.vw-edit-row-in > .vw-edit-what { display: flex; align-items: baseline; gap: 0.4rem; flex: 0 1 auto; min-width: 0; overflow: hidden; margin-right: 0.3rem; }
.vw-edit-what b { flex: none; }
.vw-edit-more { overflow: hidden; text-overflow: ellipsis; min-width: 0; }
.vw-edit-brush { width: 5rem; }
.vw-edit-row-in > .vw-edit-row-end { margin-left: auto; }
.vw-edit-row kbd { color: inherit; opacity: 0.65; }
@container (max-width: 1080px) { .vw-edit-row kbd { display: none; } }
@container (max-width: 860px) { .vw-edit-row-in { flex-wrap: wrap; } }
</style>
