<script setup lang="ts">
/** The viewer's mouse and keyboard reference: what each gesture does while panning and while selecting. */
defineProps<{ select: boolean }>()

// The one list of what the canvas responds to. The same gesture differs by mode, hence a column each;
// `—` = nothing in that mode.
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
  <!-- A column per mode, the active one highlighted: "what does drag do right now" in one glance. -->
  <!-- MAINT-EXEMPT: a fixed key reference, no rows to select or sort -->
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
</style>
