<!--
  The viewer window's shortcuts reference: a row per gesture and a column per mode, since the same
  gesture does different things in Pan and Select. The active mode's column is highlighted, so a user
  reads the current effect first. Edit's keys only work in Edit, so they are listed below on their own.
-->
<script setup lang="ts">
import { EDIT_SHORTCUTS } from '../../utils/viewer/labelEdit'
import { TRACK_SHORTCUTS } from '../../utils/viewer/trackEdit'

const props = defineProps<{ select: boolean; edit: boolean; tracks?: boolean }>()
const EDIT = [{ name: 'Edit cells', rows: EDIT_SHORTCUTS, tracks: false }, { name: 'Edit tracks', rows: TRACK_SHORTCUTS, tracks: true }]
const active = (tracks: boolean) => props.edit && !!props.tracks === tracks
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
</script>

<template>
  <div class="cc-eyebrow cc-fs-2xs">Shortcuts</div>
  <!-- MAINT-EXEMPT: a static key reference, nothing to sort or select -->
  <table class="vw-keys">
    <thead>
      <tr class="cc-muted cc-fs-3xs">
        <th></th>
        <th :class="{ 'vw-keys-active': !select }">Pan</th>
        <th :class="{ 'vw-keys-active': select }">Select</th>
      </tr>
    </thead>
    <tbody>
      <tr v-for="s in SHORTCUTS" :key="s.keys">
        <td><kbd class="cc-fs-3xs vw-kbd">{{ s.keys }}</kbd></td>
        <td class="cc-muted cc-fs-2xs" :class="{ 'vw-keys-active': !select }">{{ s.pan }}</td>
        <td class="cc-muted cc-fs-2xs" :class="{ 'vw-keys-active': select }">{{ s.select }}</td>
      </tr>
      <template v-for="g in EDIT" :key="g.name">
        <tr><td colspan="3" class="cc-eyebrow cc-fs-2xs vw-keys-edit">{{ g.name }}</td></tr>
        <tr v-for="s in g.rows" :key="g.name + s.keys">
          <td><kbd class="cc-fs-3xs vw-kbd">{{ s.keys }}</kbd></td>
          <td colspan="2" class="cc-muted cc-fs-2xs" :class="{ 'vw-keys-active': active(g.tracks) }">{{ s.what }}</td>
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
