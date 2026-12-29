<!--
  The viewer window's shortcuts reference: a row per gesture and a column per mode, since the same
  gesture does different things in Pan and Select. The active mode's column is highlighted, so a user
  reads the current effect first. Edit's keys only work in Edit: there they come first, the strip that is on
  before the other, and elsewhere last.
-->
<script setup lang="ts">
import { computed } from 'vue'
import { EDIT_SHORTCUTS } from '../../utils/viewer/labelEdit'
import { TRACK_SHORTCUTS } from '../../utils/viewer/trackEdit'

const props = defineProps<{ select: boolean; edit: boolean; tracks?: boolean }>()
const SHORTCUTS: { keys: string; pan: string; select: string }[] = [
  { keys: 'Drag',          pan: '2D: pan · 3D: rotate',   select: 'Rectangle (2D)' },
  { keys: 'Shift + drag',  pan: 'Pan',                    select: 'Pan (escape hatch)' },
  { keys: 'Wheel',         pan: 'Zoom',                   select: 'Zoom' },
  { keys: 'Shift + wheel', pan: 'Step z (2D, or 3D z-window)', select: 'Step z (2D, or 3D z-window)' },
  { keys: 'Alt + wheel',   pan: 'Lens on: size the lens', select: 'Lens on: size the lens' },
  { keys: 'Click',         pan: 'Lens on: pin / unpin it', select: 'Pick cell (replace)' },
  { keys: 'Shift + click', pan: '—',                      select: 'Add cell to selection' },
  { keys: 'Alt + click',   pan: '—',                      select: 'Toggle cell in selection' },
  { keys: 'Space',         pan: 'Play / pause',           select: 'Play / pause' },
  { keys: '← / →',         pan: 'Prev / next frame',      select: 'Prev / next frame' },
  { keys: '↑ / ↓',         pan: 'Prev / next channel, or ROI with ROIs open', select: 'Prev / next channel, or ROI with ROIs open' },
  { keys: 'A / R / F / U', pan: 'ROIs open: accept / reject / flag / undo', select: 'ROIs open: accept / reject / flag / undo' },
  { keys: '1–9',           pan: 'ROIs open: set the label', select: 'ROIs open: set the label' },
  { keys: 'Esc',           pan: 'Clear the ruler',        select: 'Clear the ruler' },
  { keys: 'Mode icon',     pan: 'Switch to select',       select: 'Switch to pan' },
]
type Group = { name: string; rows: { keys: string; what: string }[] }
const groups = computed<(Group | null)[]>(() => {     // null: the Pan / Select rows
  const cells = { name: 'Edit cells', rows: EDIT_SHORTCUTS }, tracks = { name: 'Edit tracks', rows: TRACK_SHORTCUTS }
  return !props.edit ? [null, cells, tracks] : props.tracks ? [tracks, cells, null] : [cells, tracks, null]
})
</script>

<template>
  <div class="cc-eyebrow cc-fs-2xs">Shortcuts</div>
  <!-- MAINT-EXEMPT: a static key reference, nothing to sort or select -->
  <table class="vw-keys">
    <tbody v-for="(g, i) in groups" :key="g?.name ?? 'view'">
      <template v-if="g">
        <tr><th colspan="3" class="cc-eyebrow cc-fs-2xs vw-keys-edit">{{ g.name }}</th></tr>
        <tr v-for="s in g.rows" :key="s.keys">
          <td><kbd class="cc-fs-3xs vw-kbd">{{ s.keys }}</kbd></td>
          <td colspan="2" class="cc-muted cc-fs-2xs" :class="{ 'vw-keys-active': edit && !i }">{{ s.what }}</td>
        </tr>
      </template>
      <template v-else>
        <tr class="cc-muted cc-fs-3xs">
          <th></th>
          <th :class="{ 'vw-keys-active': !edit && !select }">Pan</th>
          <th :class="{ 'vw-keys-active': !edit && select }">Select</th>
        </tr>
        <tr v-for="s in SHORTCUTS" :key="s.keys">
          <td><kbd class="cc-fs-3xs vw-kbd">{{ s.keys }}</kbd></td>
          <td class="cc-muted cc-fs-2xs" :class="{ 'vw-keys-active': !edit && !select }">{{ s.pan }}</td>
          <td class="cc-muted cc-fs-2xs" :class="{ 'vw-keys-active': !edit && select }">{{ s.select }}</td>
        </tr>
      </template>
    </tbody>
  </table>
</template>

<style scoped>
.vw-keys { border-collapse: collapse; margin-top: 4px; }
.vw-keys th, .vw-keys td { padding: 3px 8px 3px 0; text-align: left; vertical-align: middle; white-space: nowrap; }
.vw-keys th { font-weight: normal; }
.vw-keys .vw-keys-active { color: var(--cc-text); font-weight: 500; }
.vw-keys th.vw-keys-active { color: var(--cc-accent-strong); }
.vw-kbd { flex: none; min-width: 6.5rem; padding: 0.1rem 0.3rem; border: 1px solid var(--cc-border);
  border-radius: var(--cc-radius-xs); background: var(--cc-surface-2); font-family: inherit; }
.vw-keys .vw-keys-edit { padding-top: 0.5rem; }
</style>
