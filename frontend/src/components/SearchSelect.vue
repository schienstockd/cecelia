<!--
  A single-pick dropdown with a filter box — the `<select>` for a list too long to scroll: a gate axis
  on a 40-channel multiplex panel. Closed, it looks like a native select (`.cc-select` shares the global
  `select` styling); open, the filter box has focus, so typing narrows the list at once. Arrows move,
  Enter picks, Escape closes. Built on TeleportPopover (positioning, outside-click, Escape); the
  filtering is `utils/searchSelect.ts` (tested).

  A TREE list (options with a `depth` — every population dropdown, `popPickGroups`) indents each option,
  shows its colour and count, and folds a branch under its chevron (or ← / →). While searching the indent
  goes and each match names its ancestors under it.

  `variant="text"`: the closed control is plain text with a chevron (the gating plot's breadcrumb).

  With `anchor`, the host opens it (`v-model:open`) at that element, with no control drawn: the chain
  editor's next-step list.

  Use a plain `<select>` for a short, fixed list (a transform, a mode): a filter box there is noise.
-->
<script setup lang="ts">
import { ref, computed, watch, nextTick } from 'vue'
import TeleportPopover from './TeleportPopover.vue'
import { moveHighlight } from '../utils/suggestInput'
import { filterGroups, flatOptions, labelFor, optionLabel, foldGroups, hasChildren,
         type SearchGroup, type SearchOption } from '../utils/searchSelect'

const props = defineProps<{
  modelValue: string
  groups: readonly SearchGroup[]
  ariaLabel?: string
  disabled?: boolean
  /** shown closed when `modelValue` is none of the options — an "add one" picker */
  placeholder?: string
  variant?: 'select' | 'text'
  /** the host opens the list (`v-model:open`) at this element; no control of its own is drawn */
  anchor?: HTMLElement | null
}>()
const emit = defineEmits<{ 'update:modelValue': [string] }>()

const trigger = ref<HTMLButtonElement | null>(null)
const filterEl = ref<HTMLInputElement | null>(null)
const listEl = ref<HTMLElement | null>(null)
const open = defineModel<boolean>('open', { default: false })
const query = ref('')
const highlight = ref(-1)
// the folded branches of a tree list, by value — how the list was left, while this control lives
const folded = ref(new Set<string>())

const searching = computed(() => !!query.value.trim())
const isTree = computed(() => props.groups.some(g => g.options.some(o => o.depth !== undefined)))
const parents = computed(() => new Set(props.groups.flatMap(g => g.options.filter((_, i) => hasChildren(g.options, i)))
  .map(o => o.value)))
const shown = computed(() => searching.value ? filterGroups(props.groups, query.value) : foldGroups(props.groups, folded.value))
const flat = computed(() => flatOptions(shown.value))
const label = computed(() => labelFor(props.groups, props.modelValue))
// the open list is at least the control's width, and grows to its longest name (capped by `.ss-menu`):
// a narrow panel's control must not cut `flow.cell.edge_dist#regions.loc` to `flow.cell.edge_dist#re…`
const minWidth = computed(() => (trigger.value ? `${Math.max(trigger.value.offsetWidth, 160)}px` : undefined))

function scrollToHot() {
  nextTick(() => listEl.value?.querySelector('.ss-hot')?.scrollIntoView({ block: 'nearest' }))
}

watch(open, (o) => {
  if (!o) return
  query.value = ''
  highlight.value = flat.value.findIndex(x => x.value === props.modelValue)
  nextTick(() => { filterEl.value?.focus(); scrollToHot() })
})
// Typing narrows; the first match is then the one Enter takes.
watch(query, () => { highlight.value = flat.value.length ? 0 : -1 })

function pick(value: string) {
  open.value = false
  if (value !== props.modelValue) emit('update:modelValue', value)
  trigger.value?.focus()
}

function setFold(o: SearchOption, fold: boolean) {
  if (!parents.value.has(o.value) || folded.value.has(o.value) === fold) return
  const next = new Set(folded.value)
  if (fold) next.add(o.value); else next.delete(o.value)
  folded.value = next
  highlight.value = flat.value.indexOf(o)
}

function onKeydown(e: KeyboardEvent) {
  if (e.key === 'ArrowDown' || e.key === 'ArrowUp') {
    e.preventDefault()
    highlight.value = moveHighlight(highlight.value, e.key === 'ArrowDown' ? 1 : -1, flat.value.length)
    scrollToHot()
  } else if (e.key === 'Enter') {
    e.preventDefault()
    const o = flat.value[highlight.value]
    if (o) pick(o.value)
  } else if ((e.key === 'ArrowLeft' || e.key === 'ArrowRight') && isTree.value && !searching.value) {
    const o = flat.value[highlight.value]
    if (o && parents.value.has(o.value)) { e.preventDefault(); setFold(o, e.key === 'ArrowLeft') }
  } else if (e.key === 'Escape') {
    trigger.value?.focus()   // TeleportPopover closes on it; focus returns to the control
  }
}
</script>

<template>
  <span class="ss">
    <button v-if="anchor === undefined" ref="trigger" type="button" :disabled="disabled"
            :class="variant === 'text' ? 'cc-btn cc-btn-bare ss-text' : 'cc-select ss-trigger'"
            :aria-label="ariaLabel" aria-haspopup="listbox" :aria-expanded="open"
            @click="open = !open"
            @keydown.down.prevent="open = true"><span class="ss-tlabel">{{ label || placeholder }}</span><i
              v-if="variant === 'text'" class="pi pi-chevron-down ss-chev cc-muted cc-fs-3xs" /></button>
    <TeleportPopover v-model="open" :anchor="anchor ?? trigger" placement="bottom-start" flush>
      <div class="ss-menu" :style="{ minWidth }">
        <input ref="filterEl" v-model="query" type="search" class="cc-input-xs ss-filter"
               placeholder="Search" aria-label="Search the list"
               v-tooltip.top="'Type to narrow; Enter picks'" @keydown="onKeydown" />
        <div ref="listEl" class="ss-list" role="listbox">
          <template v-for="(g, gi) in shown" :key="gi">
            <div v-if="g.title" class="ss-group cc-fs-2xs cc-muted">{{ g.title }}</div>
            <button v-for="o in g.options" :key="o.value" type="button"
                    :class="['ss-item', { 'ss-hot': flat[highlight] === o, 'ss-on': o.value === modelValue, 'ss-tree': isTree }]"
                    :style="isTree && !searching ? { '--ss-depth': String(o.depth ?? 0) } : undefined"
                    role="option" :aria-selected="o.value === modelValue"
                    v-tooltip.right="o.hint"
                    @mousedown.prevent="pick(o.value)"
                    @mouseenter="highlight = flat.indexOf(o)">
              <span v-if="isTree" class="ss-main">
                <i v-if="!searching" :class="['ss-tw', 'cc-muted', 'cc-fs-3xs', 'pi', parents.has(o.value) ? (folded.has(o.value) ? 'pi-chevron-right' : 'pi-chevron-down') : '']"
                   :aria-label="parents.has(o.value) ? (folded.has(o.value) ? 'Unfold' : 'Fold') : undefined"
                   @mousedown.prevent.stop="setFold(o, !folded.has(o.value))" />
                <span v-if="o.swatch" class="cc-dot" :style="{ background: o.swatch }" />
                <span class="ss-lbl">{{ optionLabel(o) }}</span>
                <span v-if="o.count" class="ss-n cc-muted cc-fs-xs">{{ o.count }}</span>
              </span>
              <template v-else>{{ optionLabel(o) }}</template>
              <span v-if="isTree && searching && o.path" class="ss-path cc-muted cc-fs-xs">{{ o.path }}</span>
            </button>
          </template>
          <div v-if="!flat.length" class="cc-empty cc-empty-inline">No match</div>
        </div>
      </div>
    </TeleportPopover>
  </span>
</template>

<style scoped>
.ss { display: inline-flex; min-width: 0; }
.ss-trigger { flex: 1; min-width: 0; text-align: left;
  white-space: nowrap; overflow: hidden; text-overflow: ellipsis; }
.ss-trigger .ss-tlabel { display: block; overflow: hidden; text-overflow: ellipsis; }
/* the text variant: a breadcrumb's last crumb — the name, then a small chevron */
.ss-text { min-width: 0; gap: 0.25rem; padding-inline: 0.2rem; font-weight: 600; color: var(--cc-text); }
.ss-text .ss-tlabel { overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
.ss-menu { display: flex; flex-direction: column; gap: 0.25rem;      /* padding: TeleportPopover (flush) */
  width: max-content; max-width: min(34rem, calc(100vw - 2rem)); }
.ss-filter { width: 100%; box-sizing: border-box; }
/* Block flow, not a flex column: flex items with overflow:hidden shrink to 0 to fit max-height, so a
   40-channel list collapsed into overlapping slivers. */
.ss-list { max-height: 18rem; overflow-y: auto; }
.ss-group { padding: 0.3rem 0.55rem 0.1rem; font-weight: 600; }
.ss-item {
  display: block; width: 100%; padding: 0.25rem 0.55rem 0.25rem 0.9rem;
  border: none; border-radius: var(--cc-radius-xs);
  background: none; color: var(--cc-text);
  font-size: var(--cc-fs-sm); text-align: left; cursor: pointer;
  white-space: nowrap; overflow: hidden; text-overflow: ellipsis;
}
/* a tree row: indented by its depth (none while searching — the path line says where it sits) */
.ss-item.ss-tree { padding-left: calc(0.3rem + var(--ss-depth, 0) * 0.85rem); }
.ss-main { display: flex; align-items: center; gap: 0.35rem; min-width: 0; }
.ss-tw { width: 0.8rem; flex-shrink: 0; text-align: center; }
.ss-lbl { overflow: hidden; text-overflow: ellipsis; }
.ss-n { margin-left: auto; padding-left: 0.75rem; flex-shrink: 0; }
.ss-path { display: block; padding-left: 1.15rem; overflow: hidden; text-overflow: ellipsis; }
.ss-hot { background: var(--cc-surface-2); }
.ss-on { color: var(--cc-accent); font-weight: 600; }
</style>
