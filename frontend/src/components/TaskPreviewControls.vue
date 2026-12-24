<script setup lang="ts">
/**
 * The task-preview control: run this task's real compute over the region viewer is showing, so params
 * can be judged before committing to a full run. Sits beside Run because that is the choice it informs.
 *
 * All state and timing live in `stores/taskPreview` (which delegates to the tested
 * `utils/taskPreview` + `utils/debouncedLatest`); this file only renders it. In particular the preview
 * re-runs on view change by itself — the store subscribes to `viewer:view-changed` — so there is
 * nothing to drive from here.
 */
import { computed, onMounted, watch } from 'vue'
import { useTaskPreviewStore } from '../stores/taskPreview'
import InlineNote from './InlineNote.vue'
import { useVaultRows, useVaultScope } from '../composables/useVaultModel'
import { vaultKindForSource } from '../utils/modelVaultKinds'
import { vaultNamesInScope } from '../utils/vaultScope'
import { COMPARE_MAX, formModels, picksAfterUse, type CompareOption } from '../utils/modelCompare'
import { useViewerStore } from '../stores/viewer'
import { startingLabel, previewToggleFace, type PreviewContext } from '../utils/taskPreview'

const props = defineProps<{
  projectUid: string
  imageUid: string
  valueName: string
  funName: string
  params: Record<string, unknown> | null
  /** false for tasks with no preview support — the control hides rather than offering a dead toggle */
  previewable?: boolean
  /** the task's other models, for the comparison (`compareOptions`) */
  models?: CompareOption[]
  /** the picker's name for each model, the form's included (`modelLabels`) */
  labels?: Record<string, string>
  /** `optionsFrom` of the model picker: a vault's models keep the picker's scope */
  modelSource?: string
}>()
const emit = defineEmits<{ 'use-model': [string] }>()

const preview = useTaskPreviewStore()

// Keep the store's context current: a parameter edit IS a re-preview trigger (debounced in the store).
const ctx = computed<PreviewContext>(() => ({
  projectUid: props.projectUid, imageUid: props.imageUid,
  valueName: props.valueName, funName: props.funName, params: props.params,
}))
// before the context, so the run it schedules knows the models
watch(() => props.labels ?? {}, l => { preview.compareLabels = l }, { deep: true, immediate: true })
// the picker hides other users' and projects' models (`vaultPickerLayout`); so does the comparison
const { rowFor, ensure } = useVaultRows(() => props.models?.length ? vaultKindForSource(props.modelSource) : undefined)
const vaultScope = useVaultScope()
watch(() => (props.models ?? []).map(m => m.value), ensure, { immediate: true })
const offered = computed(() => {
  const { shown } = vaultNamesInScope((props.models ?? []).map(m => m.value), rowFor, vaultScope.value)
  return (props.models ?? []).filter(m => shown.includes(m.value))
})
watch(offered, m => { preview.compareOffered = m }, { deep: true, immediate: true })
watch(ctx, c => preview.setContext(c), { deep: true, immediate: true })

const inForm = computed(() => formModels(props.params))
const inFormLabel = computed(() => inForm.value.map(m => props.labels?.[m] ?? m).join(' + '))
const picked = (m: string) => preview.compareWith.includes(m)
const full = computed(() => preview.compareWith.length >= COMPARE_MAX - 1)
function pick(m: string, on: boolean) {
  preview.comparePicks = on ? [...preview.comparePicks, m] : preview.comparePicks.filter(x => x !== m)
}
// "Use this model" in the viewer. Several task pages can be alive at once; only the one being previewed answers.
const viewerStore = useViewerStore()
watch(() => viewerStore.compareAction, a => {
  if (a?.kind !== 'use' || !a.model || !preview.enabled || preview.context?.funName !== props.funName) return
  preview.comparePicks = picksAfterUse(preview.comparePicks, a.model, inForm.value)
  emit('use-model', a.model)
})
onMounted(() => { void preview.refreshStatus() })

const toggleFace = computed(() => previewToggleFace(preview))

const label = computed(() => {
  if (preview.starting) return startingLabel(preview.status)
  if (preview.runState !== 'idle') return preview.compareStatus || 'Previewing…'
  return preview.summary.text
})
</script>

<template>
  <!-- `display: contents` so the buttons join the parent's `.run-row` flex directly: they can then
       stretch to the Run button's height, while the status line below carries `flex-basis: 100%` and
       wraps to its own row instead of squeezing Run. -->
  <div v-if="previewable !== false" class="tp">
    <button
      class="tp-btn cc-btn cc-btn-ghost cc-btn-icon"
      data-guide="task.preview"
      :class="{ 'cc-btn-on cc-btn-on-tint': preview.enabled }"
      :disabled="preview.busy && !preview.enabled"
      @click="preview.toggle()"
      v-tooltip.left="toggleFace.tip"
    >
      <i class="pi" :class="toggleFace.icon" />
    </button>

    <template v-if="preview.enabled">
      <!-- pin: stop chasing the view, so a result you want to compare against stays put -->
      <button
        class="tp-btn cc-btn cc-btn-ghost cc-btn-icon"
        :class="{ 'cc-btn-on cc-btn-on-tint': preview.pinned }"
        @click="preview.pinned = !preview.pinned"
        v-tooltip.left="preview.pinned
          ? 'Unpin — follow the view again'
          : 'Pin — stop following the view'"
      >
        <i class="pi" :class="preview.pinned ? 'pi-lock' : 'pi-lock-open'" />
      </button>

    </template>

    <div v-if="preview.enabled" class="tp-status cc-row cc-row-tight">
      <span v-if="label" class="cc-readout cc-fs-2xs">{{ label }}</span>
      <!-- why there is no fresh preview. A mismatch between what the viewer shows and what the task
           reads is amber, not muted: it looks exactly like a working preview of the wrong pixels, so
           it has to be as loud as the other warnings. `utils/taskPreview.previewNotice` decides. -->
      <InlineNote v-if="preview.notice.short"
        :class="preview.notice.warn ? 'preview-warn cc-fs-2xs' : 'cc-fs-2xs'"
        :severity="preview.notice.warn ? 'warn' : undefined"
        :short="preview.notice.short" :detail="preview.notice.detail || undefined" />
      <!-- Every "the run will not look exactly like this" caveat: 2D fallback / no signal, base model
           only, run-would-tile, composite steps not previewed. Collected in the store (`warnings`) —
           they are the same kind of statement and rendered identically, so one loop rather than a span
           each. All go through the severity model: shape-distinct icon + text, never colour alone
           (lib/severity.ts, WCAG 1.4.1). -->
      <InlineNote v-for="w in preview.warnings" :key="w.short" class="preview-warn cc-fs-2xs"
        severity="warn" :short="w.short" :detail="w.detail" />
    </div>
    <!-- Other models on the same region with these settings, shown beside this one in the viewer -->
    <div v-if="preview.enabled && offered.length" class="tp-compare" role="group" aria-label="Compare models">
      <span class="cc-eyebrow cc-fs-2xs">Compare in preview</span>
      <span class="cc-row cc-row-tight cc-fs-xs">
        <input type="checkbox" checked disabled :aria-label="inFormLabel"
               v-tooltip.left="'The others are matched to this one'" />
        <span class="tp-model">{{ inFormLabel }}</span><span class="cc-muted cc-fs-2xs">in the form</span>
      </span>
      <label v-for="m in offered" :key="m.value" class="cc-row cc-row-tight cc-fs-xs">
        <input type="checkbox" :checked="picked(m.value)" :disabled="full && !picked(m.value)"
               v-tooltip.left="full && !picked(m.value) ? `At most ${COMPARE_MAX} models` : 'Same settings and region, shown in the viewer'"
               @change="pick(m.value, ($event.target as HTMLInputElement).checked)" />
        <span class="tp-model">{{ m.label }}</span>
      </label>
    </div>
  </div>
</template>

<style scoped>
/* children participate in the parent's `.run-row` flex, not in a box of our own */
.tp { display: contents; }
/* stretch, not a hardcoded height — Run's padding stays the single source of the row's height */
.tp-btn { align-self: stretch; height: auto; min-width: 2.4rem; }
/* full basis → wraps onto its own line under Run, so a long warning never narrows the Run button */
.tp-status { flex: 1 0 100%; order: 1; }   /* order: last, after any peer the parent adds */
.tp-compare { flex: 1 0 100%; order: 2; display: flex; flex-direction: column; gap: 0.25rem;
  max-height: 11rem; overflow-y: auto; }
.tp-model { flex: 1; min-width: 0; overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
.preview-warn { color: var(--cc-sev-warn); display: inline-flex; align-items: center; gap: 0.2rem; }
</style>
