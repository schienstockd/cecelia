<!--
  Physical size & timing editor — a focused modal (not squeezed into the metadata sidebar) for
  viewing/fixing an image's voxel size and frame interval. Opens from the ImageTable warning icon
  (docs/UI.md) or the Metadata module page. Shell copied from ProjectPanel.vue's overlay/modal
  pattern (the one hand-rolled modal convention in this codebase — no PrimeVue Dialog).
  Explanatory text lives in tooltips, not inline paragraphs — see feedback from testing.
-->
<script setup lang="ts">
import { ref, computed, watch } from 'vue'
import BaseModal from './BaseModal.vue'
import InlineNote from './InlineNote.vue'
import { useProjectStore, type CciaImage } from '../stores/project'
import { useProjectMetaStore } from '../stores/projectMeta'
import { useLogStore } from '../stores/log'
import { postJson } from '../utils/api'
import { extraMetaAfterCalibrationEdit, axisUnitOverride, withAxisUnitFields, shortUnit } from '../utils/physicalSize'
import { metadataWarning, flaggedFields, downstreamArtifactsNote, type PhysField as WarnField } from '../lib/imageMetadataWarnings'
import ChipSelect, { type ChipOption } from './ChipSelect.vue'

const props = defineProps<{
  setUid: string
  focusUid: string          // the image this dialog was opened for — seeds the form
  selectedUids: string[]    // checkbox selection at time of opening (may be empty or just [focusUid])
}>()
const emit = defineEmits<{ (e: 'close'): void }>()

const project     = useProjectStore()
const projectMeta = useProjectMetaStore()
const log         = useLogStore()

const setImages = computed(() => project.sets.find(s => s.uid === props.setUid)?.images ?? [])
const focusedImg = computed(() => setImages.value.find(i => i.uid === props.focusUid) ?? null)
const focusedWarning = computed(() => focusedImg.value ? metadataWarning(focusedImg.value) : null)
// Any target that already has processed versions/segmentations built from its current calibration.
const downstreamNote = computed(() => {
  for (const uid of targetUids.value) {
    const note = downstreamArtifactsNote(setImages.value.find(i => i.uid === uid) ?? ({} as CciaImage))
    if (note) return note
  }
  return null
})

// Always includes — and leads with — the focused image (the one whose icon was actually
// clicked), regardless of whether it happens to be checked: opening an image's own editor must
// always be able to write back to that image. Any other checked images ride along as additional
// Apply targets; "Copy to selected" / "Fill flagged" are the explicit wide-reaching actions.
const targetUids = computed(() => [...new Set([props.focusUid, ...props.selectedUids])])

// Union of flags across the WHOLE target set, not just the focused image — drives the toggle
// chips (both their default state and their highlight): select a batch flagged for Z + Δt only,
// open a clean reference, and only Z/Δt light up — X/Y were never in question for anyone involved.
const targetFlags = computed<Set<WarnField>>(() => {
  const flags = new Set<WarnField>()
  for (const uid of targetUids.value) {
    const img = setImages.value.find(i => i.uid === uid)
    if (img) for (const f of flaggedFields(img)) flags.add(f)
  }
  return flags
})

type PhysField = 'physicalSizeX' | 'physicalSizeY' | 'physicalSizeZ' | 'timeIncrement'
function fieldValues(field: PhysField): (number | null | undefined)[] {
  return targetUids.value.map(uid => setImages.value.find(i => i.uid === uid)?.[field])
}
// Real files from "the same acquisition settings" still differ by tiny rounding amounts (e.g.
// 0.5964274525755702 vs 0.5960001239680258, ~0.07% apart — independent per-file resolution-tag
// rounding), so exact equality flagged every real dataset as "mixed". A relative tolerance treats
// that noise as equal while still catching genuinely different values (e.g. Z = 3.0 vs 0.6).
function valuesEqual(a: number | null, b: number | null): boolean {
  if (a === null || b === null) return a === b
  if (a === b) return true
  return Math.abs(a - b) / Math.max(Math.abs(a), Math.abs(b), 1e-12) < 1e-3
}
function isMixed(field: PhysField): boolean {
  const vals = fieldValues(field)
  const first = vals[0] ?? null
  return !vals.every(v => valuesEqual(v ?? null, first))
}

const physX     = ref<number | null>(null)
const physY     = ref<number | null>(null)
const physZ     = ref<number | null>(null)
const physUnit  = ref('micrometer')
const timeInc   = ref<number | null>(null)
const timeUnit  = ref('second')

// Which fields Apply / Copy to selected / Fill flagged actually write — e.g. only Z was wrong,
// leave X/Y alone even though the form shows their (correct) values too.
const includeX = ref(true)
const includeY = ref(true)
const includeZ = ref(true)
const includeT = ref(true)

// Which fields Apply/Copy/Fill write — a multi-select over x/y/z/t bridging the four include refs.
// A flagged field (targetFlags) gets an amber `accent` so it reads as "needs attention".
const includeModel = computed<string[]>({
  get: () => [includeX.value && 'x', includeY.value && 'y', includeZ.value && 'z', includeT.value && 't'].filter(Boolean) as string[],
  set: (v) => { includeX.value = v.includes('x'); includeY.value = v.includes('y'); includeZ.value = v.includes('z'); includeT.value = v.includes('t') },
})
const dimOptions = computed<ChipOption[]>(() => ([
  { value: 'x', label: 'X' }, { value: 'y', label: 'Y' },
  { value: 'z', label: 'Z' }, { value: 't', label: 'Δt' },
] as ChipOption[]).map(o => targetFlags.value.has(o.value as WarnField) ? { ...o, accent: 'var(--cc-warn)' } : o))

function reseed() {
  // Always show the FOCUSED image's own real value — never blank it out just because other
  // selected images disagree (that made the value you're trying to copy invisible/unusable).
  // "Mixed" is now a passive highlight on the field (see isMixed in the template), not something
  // that hides the number.
  const seed = (field: PhysField) => focusedImg.value?.[field] ?? null
  physX.value    = seed('physicalSizeX')
  physY.value    = seed('physicalSizeY')
  physZ.value    = seed('physicalSizeZ')
  timeInc.value  = seed('timeIncrement')
  physUnit.value = focusedImg.value?.physicalSizeUnit ?? 'micrometer'
  timeUnit.value = focusedImg.value?.timeIncrementUnit ?? 'second'

  // Default to only fields flagged somewhere in the target set (see targetFlags) — e.g. select a
  // batch flagged for Z + Δt only, open a clean reference image: only Z/Δt default on, so
  // Copy/Fill flagged fixes exactly what's broken without also overwriting X/Y that were fine.
  includeX.value = targetFlags.value.has('x')
  includeY.value = targetFlags.value.has('y')
  includeZ.value = targetFlags.value.has('z')
  includeT.value = targetFlags.value.has('t')
}
watch(targetUids, reseed, { immediate: true })

// A PhysicalSizeZ / TimeIncrement written here is either a human confirming/entering it, or copied
// from a trusted reference — either way it's no longer "auto-corrected" / "read from an irregular
// series", so clear that stale marker (api_images_meta_set treats a null value as "delete this key").
function withAutoFlagsCleared(fields: Record<string, unknown>): Record<string, unknown> {
  const out = { ...fields }
  if ('PhysicalSizeZ' in fields) out.PhysicalSizeZ_raw = null
  if ('TimeIncrement' in fields) out.TimeIncrementIrregular = null
  return out
}
function zFlagPatch(fields: Record<string, unknown>): Record<string, unknown> {
  return 'PhysicalSizeZ' in fields ? { physicalSizeZCorrected: false } : {}
}

function currentFields(): Record<string, unknown> {
  const fields: Record<string, unknown> = {}
  if (includeX.value && physX.value != null)   fields.PhysicalSizeX     = physX.value
  if (includeY.value && physY.value != null)   fields.PhysicalSizeY     = physY.value
  if (includeZ.value && physZ.value != null)   fields.PhysicalSizeZ     = physZ.value
  if ((includeX.value || includeY.value || includeZ.value) && physUnit.value)
    fields.PhysicalSizeUnit = physUnit.value
  if (includeT.value && timeInc.value != null) fields.TimeIncrement     = timeInc.value
  if (includeT.value && timeUnit.value)        fields.TimeIncrementUnit = timeUnit.value
  // an axis still showing the focused image's own-unit value is written with that unit; a typed one
  // is in the shared unit selected beside it
  return withAxisUnitFields(fields, focusedImg.value, true)
}
// The focused image's own unit per axis, shown beside that axis while its value is the seeded one
// (a typed value is in the shared select's unit).
const ownUnit = computed(() => {
  const img = focusedImg.value
  const own = (a: 'X' | 'Y' | 'Z', v: number | null) =>
    v === (img?.[`physicalSize${a}`] ?? null) ? axisUnitOverride(img, a) : null
  return { X: own('X', physX.value), Y: own('Y', physY.value), Z: own('Z', physZ.value) }
})
function referenceFields(img: CciaImage): Record<string, unknown> {
  const fields: Record<string, unknown> = {}
  if (includeX.value && img.physicalSizeX != null)     fields.PhysicalSizeX     = img.physicalSizeX
  if (includeY.value && img.physicalSizeY != null)     fields.PhysicalSizeY     = img.physicalSizeY
  if (includeZ.value && img.physicalSizeZ != null)     fields.PhysicalSizeZ     = img.physicalSizeZ
  if ((includeX.value || includeY.value || includeZ.value) && img.physicalSizeUnit)
    fields.PhysicalSizeUnit = img.physicalSizeUnit
  if (includeT.value && img.timeIncrement != null)     fields.TimeIncrement     = img.timeIncrement
  if (includeT.value && img.timeIncrementUnit)         fields.TimeIncrementUnit = img.timeIncrementUnit
  return withAxisUnitFields(fields, img)
}
// Only copies keys actually present in `fields` (i.e. actually sent to the backend) into the
// local store patch. `Object.assign` in updateImageMeta would otherwise happily write
// `physicalSizeX: undefined` for a toggled-off field, wiping out that image's real stored value
// client-side even though the backend was never asked to touch it (this is exactly what produced
// the bogus "mixed" X/Y highlight after copying only Z/Δt — X/Y silently went to undefined).
function patchFrom(fields: Record<string, unknown>): Record<string, unknown> {
  const patch: Record<string, unknown> = { ...zFlagPatch(fields) }
  if ('PhysicalSizeX' in fields)     patch.physicalSizeX     = fields.PhysicalSizeX
  if ('PhysicalSizeY' in fields)     patch.physicalSizeY     = fields.PhysicalSizeY
  if ('PhysicalSizeZ' in fields)     patch.physicalSizeZ     = fields.PhysicalSizeZ
  if ('PhysicalSizeUnit' in fields)  patch.physicalSizeUnit  = fields.PhysicalSizeUnit
  if ('TimeIncrement' in fields)     patch.timeIncrement     = fields.TimeIncrement
  if ('TimeIncrementUnit' in fields) patch.timeIncrementUnit = fields.TimeIncrementUnit
  return patch
}

// Per image: an edited axis loses its per-axis unit override, as the backend drops it — left in the
// store it would relabel the new value until the image meta is re-read.
function withAxisUnits(uid: string, patch: Record<string, unknown>, fields: Record<string, unknown>) {
  const extraMeta = extraMetaAfterCalibrationEdit(project.imageByUid(uid)?.extraMeta, fields)
  return extraMeta ? { ...patch, extraMeta } : patch
}

async function pushFieldsTo(fields: Record<string, unknown>, uids: string[]): Promise<boolean> {
  const projectUid = projectMeta.current?.uid
  if (!projectUid || !uids.length) return false
  const withCleared = withAutoFlagsCleared(fields)
  const values: Record<string, Record<string, unknown>> = {}
  for (const u of uids) values[u] = withCleared
  // quiet: every caller logs the failure itself
  await postJson('/api/images/meta/set', { projectUid, values }, { quiet: true })
  return true
}

const saving = ref(false)
async function apply() {
  const fields = currentFields()
  if (!Object.keys(fields).length) return
  saving.value = true
  try {
    await pushFieldsTo(fields, targetUids.value)
    const patch = patchFrom(withAutoFlagsCleared(fields))
    for (const uid of targetUids.value) project.updateImageMeta(uid, withAxisUnits(uid, patch, fields))
    log.info(`Updated physical size/timing for ${targetUids.value.length} image(s).`, { source: 'metadata' })
    emit('close')
  } catch (e) {
    log.error(e instanceof Error ? e.message : String(e), { source: 'metadata' })
  } finally {
    saving.value = false
  }
}

const copying = ref(false)
async function copyToSelected() {
  const img = focusedImg.value
  if (!img) return
  const fields = referenceFields(img)
  if (!Object.keys(fields).length) { log.warn('No values to copy yet.', { source: 'metadata' }); return }
  const uids = targetUids.value.filter(u => u !== img.uid)
  if (!uids.length) { log.warn('Select at least one other image first.', { source: 'metadata' }); return }
  copying.value = true
  try {
    await pushFieldsTo(fields, uids)
    const patch = patchFrom(withAutoFlagsCleared(fields))
    for (const u of uids) project.updateImageMeta(u, withAxisUnits(u, patch, fields))
    log.info(`Copied to ${uids.length} selected image(s).`, { source: 'metadata' })
  } catch (e) {
    log.error(e instanceof Error ? e.message : String(e), { source: 'metadata' })
  } finally {
    copying.value = false
  }
}

const propagating = ref(false)
async function fillFlagged() {
  const img = focusedImg.value
  if (!img) return
  const fields = referenceFields(img)
  if (!Object.keys(fields).length) { log.warn('No values to copy yet.', { source: 'metadata' }); return }
  const targets = props.selectedUids
    .filter(uid => uid !== img.uid)
    .map(uid => setImages.value.find(i => i.uid === uid))
    .filter((i): i is CciaImage => !!i && metadataWarning(i) !== null)
  if (!targets.length) { log.warn('No other selected images are flagged.', { source: 'metadata' }); return }
  propagating.value = true
  try {
    await pushFieldsTo(fields, targets.map(t => t.uid))
    const patch = patchFrom(withAutoFlagsCleared(fields))
    for (const t of targets) project.updateImageMeta(t.uid, withAxisUnits(t.uid, patch, fields))
    log.info(`Filled ${targets.length} flagged image(s) from "${img.name}".`, { source: 'metadata' })
  } catch (e) {
    log.error(e instanceof Error ? e.message : String(e), { source: 'metadata' })
  } finally {
    propagating.value = false
  }
}
</script>

<template>
  <BaseModal width="480px" @close="emit('close')">
    <template #title>
      <i class="pi pi-gauge" /> Physical size &amp; timing
      <i class="pi pi-info-circle info-dot"
         v-tooltip.bottom="'Flagged = missing or unusual; check Fiji (Image ▸ Properties)'" />
    </template>

      <div class="pp-form">
        <p v-if="focusedImg" class="focus-name">{{ focusedImg.name }}</p>

        <!-- both through `InlineNote` — the shared "short line, reasoning on hover" shape. The
             warning had hardcoded `pi-exclamation-triangle` rather than reading the severity model,
             so a palette or icon change would have missed it. The re-run note keeps an explicit icon
             because its meaning is history, not severity. -->
        <InlineNote v-if="focusedWarning" class="warn-line cc-callout-warn" severity="warn"
                    :short="focusedWarning.short" :detail="focusedWarning.long" />

        <InlineNote v-if="downstreamNote" class="rerun-line" icon="pi-history"
                    :short="downstreamNote.short" :detail="downstreamNote.long" />

        <ChipSelect class="toggle-row" multiple :options="dimOptions" v-model="includeModel"
          v-tooltip.bottom="'Which fields Apply / Copy / Fill flagged write — untick what\'s already correct'" />

        <div class="dims-row" :class="{ excluded: !includeX && !includeY && !includeZ }">
          <label class="dim-label cc-muted" v-tooltip.bottom="'Pixel size in X'">X</label>
          <input class="field-input" :class="{ warn: targetFlags.has('x'), mixed: isMixed('physicalSizeX') }"
            type="number" step="any" v-model.number="physX" :disabled="!includeX" placeholder="—"
            v-tooltip.bottom="isMixed('physicalSizeX') ? 'Other selected images have a different X — this is just ' + focusedImg?.name + '\'s' : null" />
          <span v-if="ownUnit.X" class="cc-muted axis-unit" v-tooltip.bottom="'X has its own unit'">{{ shortUnit(ownUnit.X) }}</span>
          <label class="dim-label cc-muted" v-tooltip.bottom="'Pixel size in Y'">Y</label>
          <input class="field-input" :class="{ warn: targetFlags.has('y'), mixed: isMixed('physicalSizeY') }"
            type="number" step="any" v-model.number="physY" :disabled="!includeY" placeholder="—"
            v-tooltip.bottom="isMixed('physicalSizeY') ? 'Other selected images have a different Y — this is just ' + focusedImg?.name + '\'s' : null" />
          <span v-if="ownUnit.Y" class="cc-muted axis-unit" v-tooltip.bottom="'Y has its own unit'">{{ shortUnit(ownUnit.Y) }}</span>
          <label class="dim-label cc-muted" v-tooltip.bottom="'Voxel depth — the Z step'">Z</label>
          <input class="field-input" :class="{ warn: targetFlags.has('z'), mixed: isMixed('physicalSizeZ') }"
            type="number" step="any" v-model.number="physZ" :disabled="!includeZ" placeholder="—"
            v-tooltip.bottom="isMixed('physicalSizeZ') ? 'Other selected images have a different Z — this is just ' + focusedImg?.name + '\'s' : null" />
          <span v-if="ownUnit.Z" class="cc-muted axis-unit" v-tooltip.bottom="'Z has its own unit'">{{ shortUnit(ownUnit.Z) }}</span>
          <select class="field-input unit-input" v-model="physUnit" v-tooltip.bottom="'Unit for X/Y/Z'">
            <option value="micrometer">µm</option>
            <option value="nanometer">nm</option>
            <option value="millimeter">mm</option>
          </select>
        </div>

        <div class="dims-row" :class="{ excluded: !includeT }">
          <label class="dim-label cc-muted" v-tooltip.bottom="'Time between frames'">Δt</label>
          <input class="field-input" :class="{ warn: targetFlags.has('t'), mixed: isMixed('timeIncrement') }"
            type="number" step="any" v-model.number="timeInc" :disabled="!includeT" placeholder="—"
            v-tooltip.bottom="isMixed('timeIncrement') ? 'Other selected images have a different Δt — this is just ' + focusedImg?.name + '\'s' : null" />
          <select class="field-input unit-input" v-model="timeUnit" v-tooltip.bottom="'Unit for the frame interval'">
            <option value="second">s</option>
            <option value="minute">min</option>
          </select>
        </div>
      </div>

    <template #footer>
      <button class="cc-btn cc-btn-ghost" :disabled="propagating" @click="fillFlagged"
        v-tooltip.top="'Fill these values into the other flagged selected images'">
        <i v-if="propagating" class="pi pi-spin pi-spinner" /><i v-else class="pi pi-share-alt" />
        Fill flagged
      </button>
      <button class="cc-btn cc-btn-ghost" :disabled="copying" @click="copyToSelected"
        v-tooltip.top="'Copy this image\'s values to the other selected images'">
        <i v-if="copying" class="pi pi-spin pi-spinner" /><i v-else class="pi pi-copy" />
        Copy to selected
      </button>
      <span class="footer-spacer" />
      <button class="cc-btn cc-btn-ghost" @click="emit('close')">Cancel</button>
      <button class="cc-btn cc-btn-primary" :disabled="saving" @click="apply"
        v-tooltip.top="`Apply to ${targetUids.length} image(s); derived measures are not recomputed`">
        <i v-if="saving" class="pi pi-spin pi-spinner" /><i v-else class="pi pi-check" />
        Apply
      </button>
    </template>
  </BaseModal>
</template>

<style scoped>
/* Shell (overlay/box/header/footer) lives in BaseModal; only dialog-specific styles remain here. */
.info-dot { font-size: var(--cc-fs-sm); color: var(--cc-text-dim); cursor: default; }
.pp-form { padding: 1rem 1.25rem; display: flex; flex-direction: column; gap: 0.75rem; }

.focus-name { margin: 0; font-size: var(--cc-fs-md); font-weight: 600; color: var(--cc-text); }

.warn-line {
  display: flex; align-items: center; gap: 0.4rem; margin: 0;
  font-size: var(--cc-fs-sm); padding: 0.35rem 0.55rem; cursor: help;
}

/* Informational (not an error): downstream artifacts need a re-run after a calibration change. */
.rerun-line {
  display: flex; align-items: center; gap: 0.4rem; margin: 0;
  font-size: var(--cc-fs-sm); color: var(--cc-text-dim);
  background: var(--cc-surface-2); border: 1px solid var(--cc-border);
  border-radius: var(--cc-radius-sm); padding: 0.35rem 0.55rem; cursor: help;
}

.toggle-row { gap: 0.35rem; }

.dims-row { display: flex; align-items: center; gap: 0.4rem; transition: opacity 0.1s; }
.dims-row.excluded { opacity: 0.4; }
.dim-label { flex-shrink: 0; width: 1.2rem; text-align: right; font-weight: 600; }
.field-input { flex: 1; min-width: 0; }
.field-input.warn { border-color: var(--cc-sev-warn) !important; background: var(--cc-tint-amber); }
.field-input.mixed { border: 1px dashed var(--cc-ink-blue) !important; background: var(--cc-tint-blue); cursor: help; }
.unit-input { flex: 0 0 4.2rem; }
.axis-unit { flex: 0 0 auto; }

.footer-spacer { flex: 1; }
/* buttons use the global .cc-btn utilities (style.css) */
</style>
