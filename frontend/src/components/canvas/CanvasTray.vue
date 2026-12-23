<!--
  The canvas's minimise tray: one row in the host's toolbar (so minimising the first plot never pushes
  the canvas down), shown while any plot is minimised. Your plots first, then Claude's after a ✦, each
  most recently minimised first; what doesn't fit goes behind "+N", a searchable list. A chip click
  restores the plot, its × closes it; closing can be undone for a few seconds. Layout rules:
  `utils/canvasTray.ts`.

  Injects the tray `useFloatingCanvas` provides, so it must sit inside the host component that called
  it (every host's toolbar does). A minimised plot's `plot:<key>` anchor (Kiwi's pointer) moves onto
  its chip, while it has one on the bar.
-->
<script setup lang="ts">
import { computed, inject, nextTick, onBeforeUnmount, onMounted, ref, watch } from 'vue'
import { CANVAS_TRAY_KEY } from '../../composables/useFloatingPanel'
import TeleportPopover from '../TeleportPopover.vue'
import { rafCoalesce } from '../../utils/rafCoalesce'
import { fitTray, middleTruncate, searchTray, trayEntry, trayGroups } from '../../utils/canvasTray'

const tray = inject(CANVAS_TRAY_KEY, null)

// chips are one fixed width, so the fit is a count and the cut a character budget
const CHIP_REM = 11, GAP_REM = 0.25, MORE_REM = 3.25, MARK_REM = 1.5, UNDO_REM = 7.5, CHIP_CHARS = 22

const items = computed(() => (tray?.items.value ?? []).map(trayEntry))
const groups = computed(() => trayGroups(items.value))

const root = ref<HTMLElement | null>(null)
const width = ref(0)
let ro: ResizeObserver | null = null
// next frame, width only: filling the row changes its height, and a same-frame update would loop
const measure = rafCoalesce((w: number) => { if (w !== width.value) width.value = w })
onMounted(() => { ro = new ResizeObserver(([e]) => measure.schedule(e!.contentRect.width)) })
// the row comes and goes with the tray's contents: observe whichever element is there
watch(root, (el, old) => { if (old) ro?.unobserve(old); if (el) ro?.observe(el) }, { flush: 'post' })
onBeforeUnmount(() => { ro?.disconnect(); measure.cancel() })
const rem = () => parseFloat(getComputedStyle(document.documentElement).fontSize) || 16

const fit = computed(() => {
  const { mine, agent } = groups.value
  const r = rem(), slot = (CHIP_REM + GAP_REM) * r
  const avail = width.value - (mine.length && agent.length ? MARK_REM * r : 0) - (tray?.undoable.value ? UNDO_REM * r : 0)
  const cap = Math.floor(avail / slot), capMore = Math.floor((avail - MORE_REM * r) / slot)
  return fitTray(mine.length, agent.length, cap, capMore)
})
const shownMine = computed(() => groups.value.mine.slice(0, fit.value.mine))
const shownAgent = computed(() => groups.value.agent.slice(0, fit.value.agent))
const hidden = computed(() => [...groups.value.mine.slice(fit.value.mine), ...groups.value.agent.slice(fit.value.agent)])

// ── the "+N" list ──
const open = ref(false)
const moreBtn = ref<HTMLElement | null>(null)
const filterEl = ref<HTMLInputElement | null>(null)
const query = ref('')
// the rows it opened with stay put while you close several — chips move onto the bar once it closes
const frozen = ref<string[]>([])
watch(open, o => {
  if (!o) return
  query.value = ''
  frozen.value = hidden.value.map(i => i.key)
  nextTick(() => filterEl.value?.focus())
})
const listed = computed(() => {
  if (query.value.trim()) return searchTray(items.value, query.value)
  const byKey = new Map(items.value.map(i => [i.key, i]))
  return frozen.value.map(k => byKey.get(k)).filter(i => !!i)
})
const listedMine = computed(() => listed.value.filter(i => !i.claude))
const listedAgent = computed(() => listed.value.filter(i => i.claude))

const restore = (key: string) => tray?.setMinimised(key, false)
const close = (keys: string[]) => tray?.close(keys)
function restoreAll() { for (const i of items.value) restore(i.key); open.value = false }
function closeAll(which: 'all' | 'claude') {
  close(items.value.filter(i => i.closable && (which === 'all' || i.claude)).map(i => i.key))
  open.value = false
}
function onEnter() { const first = listed.value[0]; if (first) restore(first.key) }
const chipText = (t: string) => middleTruncate(t, CHIP_CHARS)
</script>

<template>
  <div v-if="tray && (items.length || tray.undoable.value)" ref="root" class="canvas-tray">
    <template v-for="(grp, g) in [shownMine, shownAgent]" :key="g">
      <i v-if="g === 1 && grp.length && shownMine.length" class="pi pi-sparkles tray-mark" v-tooltip.bottom="'Added by Claude'" />
      <span v-for="it in grp" :key="it.key" class="tray-item cc-btn cc-btn-dense" :class="{ 'tray-claude': it.claude }"
            :data-guide="`plot:${it.key}`" role="button" tabindex="0"
            @click="restore(it.key)" @keydown.enter="restore(it.key)">
        <span class="tray-title" v-tooltip.bottom="it.title">{{ chipText(it.title) }}</span>
        <button v-if="it.closable" class="tray-x cc-btn cc-btn-bare cc-btn-icon cc-btn-micro" aria-label="Close"
                v-tooltip.bottom="'Close'" @click.stop="close([it.key])"><i class="pi pi-times" /></button>
      </span>
    </template>
    <span class="tray-fill" />
    <button v-if="tray.undoable.value" class="cc-btn cc-btn-ghost cc-btn-micro tray-undo" @click="tray.undo()">
      <i class="pi pi-undo" /> Closed {{ tray.undoable.value }} · Undo
    </button>
    <button v-if="hidden.length" ref="moreBtn" class="cc-btn cc-btn-dense tray-more" :class="{ 'cc-btn-on': open }"
            v-tooltip.bottom="'More minimised plots'" @click="open = !open">+{{ hidden.length }} <i class="pi pi-chevron-down" /></button>
    <TeleportPopover v-model="open" :anchor="moreBtn" placement="bottom-end" flush>
      <div class="cc-actions-menu tray-menu">
        <input ref="filterEl" v-model="query" type="search" class="cc-input-xs tray-filter"
               v-tooltip.bottom="'Enter restores the first match'" :placeholder="`Search all ${items.length} minimised plots`" @keydown.enter="onEnter" />
        <template v-for="(grp, g) in [listedMine, listedAgent]" :key="g">
          <div v-if="grp.length" class="cc-actions-head">
            <template v-if="g === 0">Yours</template><template v-else><i class="pi pi-sparkles tray-mark" /> Claude</template>
          </div>
          <div v-for="it in grp" :key="it.key" class="tray-row">
            <button class="cc-actions-item tray-row-title" v-tooltip.left="it.title" @click="restore(it.key)">{{ it.title }}</button>
            <button v-if="it.closable" class="tray-x cc-btn cc-btn-bare cc-btn-icon cc-btn-micro" aria-label="Close"
                    v-tooltip.right="'Close'" @click="close([it.key])"><i class="pi pi-times" /></button>
          </div>
        </template>
        <div v-if="!listed.length" class="cc-actions-head">No match</div>
        <div class="tray-foot cc-row cc-row-tight">
          <button class="cc-btn cc-btn-micro" @click="restoreAll">Restore all</button>
          <button v-if="groups.agent.some(i => i.closable)" class="cc-btn cc-btn-micro" @click="closeAll('claude')">
            Close <i class="pi pi-sparkles tray-mark" /> Claude's
          </button>
          <button class="cc-btn cc-btn-micro" @click="closeAll('all')">Close all</button>
        </div>
      </div>
    </TeleportPopover>
  </div>
</template>

<style scoped>
.canvas-tray { flex: 1 1 14rem; min-width: 10rem; display: flex; align-items: center; gap: 0.25rem; overflow: hidden; }
.tray-item { flex: none; width: 11rem; justify-content: space-between; gap: 0.15rem; cursor: pointer;
  background: var(--cc-surface-2); font-size: var(--cc-fs-xs); }
.tray-claude { background: var(--cc-kiwi-tint); }
.tray-title { flex: 1; overflow: hidden; white-space: nowrap; text-overflow: ellipsis; min-width: 0; text-align: left; }
/* the × is quiet until the chip is hovered — a stray click near it shouldn't look like a target */
.tray-x { opacity: 0.35; flex: none; }
.tray-item:hover .tray-x, .tray-row:hover .tray-x, .tray-x:focus-visible { opacity: 1; }
.tray-mark { color: var(--cc-kiwi); font-size: var(--cc-fs-2xs); flex: none; }
.tray-fill { flex: 1; }
.tray-more, .tray-undo { flex: none; }
.tray-menu { width: 22rem; max-height: 60vh; overflow-y: auto; }
.tray-filter { margin: 0.25rem 0.4rem; }
.tray-row { display: flex; align-items: center; padding-right: 0.3rem; }
.tray-row-title { flex: 1; min-width: 0; overflow: hidden; white-space: nowrap; text-overflow: ellipsis; display: block; }
.tray-foot { border-top: 1px solid var(--cc-border); margin-top: 0.25rem; padding: 0.35rem 0.4rem 0.15rem; }
</style>
