<!--
  Copy the current gating strategy (ONE gating pop_type — flow=cells or track=tracks) from the open
  image to other images in the same set. Gates are a JSON copy (server /api/gating/copy REPLACES each
  target's gating sidecar); membership recomputes per image. Optionally also copy the canvas plot
  layout (client-side, via the canvas store). A precheck (imagesWithValueName → /api/images/value-name-check)
  flags images lacking the segmentation — those are shown separately and never copied to — and (with `popType`)
  which targets already have this gating: those carry a GATED chip, and the footer counts how many picked ones
  the copy will overwrite (their map is replaced, not merged). Ports R "Propagate to Selected".
  A copied target lacking a column a gate/filter reads (e.g. `clusters.<run>`) gets a `warnings` entry; the
  dialog then stays open to show which populations will be empty there (#1737).
-->
<script setup lang="ts">
import { ref, computed, onMounted } from 'vue'
import BaseModal from '../../components/BaseModal.vue'
import { useProjectStore } from '../../stores/project'
import { useProjectMetaStore } from '../../stores/projectMeta'
import { useCanvasPanelsStore } from '../../stores/canvasPanels'
import { useLogStore } from '../../stores/log'
import { postJson } from '../../utils/api'
import { imagesWithValueName } from '../../lib/valueNames'
import CcToggle from '../../components/CcToggle.vue'
import InlineNote from '../../components/InlineNote.vue'
import { copyWarningLines, copySkippedLines, copyRemappedLines, renamePanelColumns, copyWarningAction, overwriteSummary, type CopyWarnings, type CopyWarningLine, type ChannelRemap } from '../../utils/gatingCopyWarnings'
import { useSettingsStore } from '../../stores/settings'
import { bulkTurnsOn } from '../../utils/tableSelection'
import { resyncCheckbox } from '../../utils/checkboxResync'

const props = defineProps<{
  setUid: string
  sourceUid: string
  valueName: string
  popType: string          // 'flow' | 'track' (a gating pop type)
}>()
const emit = defineEmits<{ (e: 'close'): void }>()

const project     = useProjectStore()
const projectMeta = useProjectMetaStore()
const canvas      = useCanvasPanelsStore()
const log         = useLogStore()

// other images in the same set (never the source itself)
const siblings = computed(() =>
  (project.sets.find(s => s.uid === props.setUid)?.images ?? []).filter(i => i.uid !== props.sourceUid))

// precheck: which siblings have the segmentation (copyable) vs not (flagged, never copied to)
const checking = ref(true)
const availableUids = ref<Set<string>>(new Set())
// targets that already have this gating — the copy replaces it; null = the check could not say
const gatedUids = ref<Set<string> | null>(null)
const canCopy = (uid: string) => availableUids.value.has(uid)
const available = computed(() => siblings.value.filter(i => canCopy(i.uid)))
const missing   = computed(() => siblings.value.filter(i => !canCopy(i.uid)))

onMounted(async () => {
  const projectUid = projectMeta.current?.uid
  const uids = siblings.value.map(i => i.uid)
  if (!projectUid || !uids.length) { checking.value = false; return }
  const { available, gated } = await imagesWithValueName(projectUid, props.valueName, uids, props.popType)
  availableUids.value = new Set(available)
  gatedUids.value = gated && new Set(gated)
  checking.value = false
})

const picked = ref<Set<string>>(new Set())
const copyLayout = ref(true)
const busy = ref(false)
// after a copy whose targets lack a column some populations read: shown instead of closing
const warnLines = ref<CopyWarningLine[]>([])
const warnAction = ref('')
const imageName = (uid: string) => siblings.value.find(i => i.uid === uid)?.name ?? uid

function toggle(uid: string) { picked.value.has(uid) ? picked.value.delete(uid) : picked.value.add(uid); picked.value = new Set(picked.value) }
const allPicked = computed(() => available.value.length > 0 && available.value.every(i => picked.value.has(i.uid)))
const settings = useSettingsStore()
function toggleAll(e: Event) {
  const on = bulkTurnsOn(available.value.filter(i => picked.value.has(i.uid)).length, available.value.length,
                         settings.bulkToggleClearsFirst)
  picked.value = on ? new Set(available.value.map(i => i.uid)) : new Set()
  resyncCheckbox(e, () => allPicked.value)
}

const label = computed(() => props.popType === 'track' ? 'track gating' : 'cell gating')
const overwriteNote = computed(() => overwriteSummary(picked.value, gatedUids.value))
const ckey = (uid: string) => `gate:${props.popType}:${uid}:${props.valueName}`

async function copy() {
  const toImageUids = [...picked.value].filter(canCopy)
  if (!toImageUids.length) { log.warn('Select at least one image.', { source: 'gating' }); return }
  const projectUid = projectMeta.current?.uid
  if (!projectUid) return
  busy.value = true
  try {
    // quiet: the catch below logs the failure itself
    const d = (await postJson<{ copied?: string[]; skipped?: Record<string, string>; warnings?: CopyWarnings;
                                remapped?: Record<string, ChannelRemap[]> }>('/api/gating/copy',
      { projectUid, imageUid: props.sourceUid, valueName: props.valueName, popType: props.popType, toImageUids },
      { quiet: true })) ?? {}
    const copied = d.copied ?? []
    if (copyLayout.value) for (const uid of copied) {
      canvas.copyEntry(ckey(props.sourceUid), ckey(uid))
      // a target with another channel order: its plots' axes follow the gates to the same channels
      const e = canvas.entries[ckey(uid)]
      if (e) renamePanelColumns(e.panels.map(p => p.state as Record<string, unknown>), d.remapped?.[uid])
    }
    log.info(`Copied ${label.value} to ${copied.length} image(s)` + (copyLayout.value ? ' (incl. plot layout)' : '') + '.', { source: 'gating' })
    const lines = [...copySkippedLines(d.skipped, imageName), ...copyWarningLines(d.warnings, imageName),
                   ...copyRemappedLines(d.remapped, imageName)]
    if (!lines.length) { emit('close'); return }
    for (const l of lines) {
      if (l.info) log.info(`Copy gating: ${l.text} (${l.pops.join(', ')}).`, { source: 'gating' })
      else log.warn(`Copy gating: ${l.text}.`, { source: 'gating' })
    }
    warnLines.value = lines
    warnAction.value = Object.keys(d.warnings ?? {}).length ? copyWarningAction(d.warnings) : ''
  } catch (e) {
    log.error(`Copy gating: ${e instanceof Error ? e.message : String(e)}`, { source: 'gating' })
  } finally { busy.value = false }
}
</script>

<template>
  <BaseModal width="480px" @close="emit('close')">
    <template #title><i class="pi pi-copy" /> Copy {{ label }} to images</template>

    <div class="cg-body">
      <!-- refused targets, copied ones lacking a column (which populations are empty there), and ones matched by channel name -->
      <div v-if="warnLines.length" class="cg-missing">
        <InlineNote v-for="l in warnLines" :key="l.uid + l.text" :severity="l.info ? undefined : 'warn'" :short="l.text" :detail="l.pops.join(', ')" />
        <span v-if="warnAction" class="cc-muted">{{ warnAction }}</span>
      </div>
      <p v-else-if="checking" class="cg-empty cc-muted">Checking images…</p>
      <template v-else>
        <p v-if="!siblings.length" class="cg-empty cc-muted">No other images in this set.</p>

        <template v-if="available.length">
          <label class="cg-all" v-tooltip.top="'Tick every listed image at once'"><input type="checkbox" :checked="allPicked" @change="toggleAll" /> Select all</label>
          <div class="cg-list">
            <label v-for="i in available" :key="i.uid" class="cg-item"
              v-tooltip.top="gatedUids?.has(i.uid) ? `Has ${label} on ${valueName} — copying replaces it` : 'Copy the gating strategy to this image'">
              <input type="checkbox" :checked="picked.has(i.uid)" @change="toggle(i.uid)" />
              <span class="cg-name">{{ i.name }}</span>
              <span class="cc-uid cg-uid">{{ i.uid }}</span>
              <span v-if="gatedUids?.has(i.uid)" class="cc-label-chip cc-label-chip-amber cg-gated">Gated</span>
            </label>
          </div>
          <CcToggle class="cg-layout" v-model="copyLayout" label="Also copy plot layout"
            v-tooltip.top="'Also copy the plot layout (plots, channels, parents)'" />
        </template>
        <p v-else-if="siblings.length" class="cg-empty cc-muted">No images have the “{{ valueName }}” segmentation.</p>

        <!-- flagged: no such segmentation → never copied to -->
        <div v-if="missing.length" class="cg-missing">
          <span class="cg-missing-head"><i class="pi pi-ban" /> No “{{ valueName }}” segmentation — skipped:</span>
          <span class="cg-missing-names">{{ missing.map(i => i.name).join(', ') }}</span>
        </div>
      </template>
    </div>

    <template #footer>
      <button v-if="warnLines.length" class="cc-btn cc-btn-primary" @click="emit('close')">Close</button>
      <template v-else>
        <InlineNote v-if="overwriteNote" class="cg-overwrite" severity="warn" :short="overwriteNote"
          :detail="`Their ${label} is replaced by this image's, not merged — no undo`" />
        <button class="cc-btn cc-btn-ghost" @click="emit('close')">Cancel</button>
        <button class="cc-btn cc-btn-primary" :disabled="busy || checking || !picked.size" @click="copy">
          <i v-if="busy" class="pi pi-spin pi-spinner" /><i v-else class="pi pi-copy" />
          Copy to {{ picked.size }} image{{ picked.size === 1 ? '' : 's' }}
        </button>
      </template>
    </template>
  </BaseModal>
</template>

<style scoped>
.cg-body { display: flex; flex-direction: column; gap: 0.7rem; }   /* padding from BaseModal */
.cg-empty { margin: 0; }   /* + .cc-muted */
.cg-all { font-size: var(--cc-fs-sm); color: var(--cc-text-dim); display: flex; align-items: center; gap: 0.4rem; cursor: pointer; }
.cg-list { display: flex; flex-direction: column; gap: 0.15rem; max-height: 240px; overflow: auto;
  border: 1px solid var(--cc-border); border-radius: var(--cc-radius-sm); padding: 0.4rem 0.5rem; }
.cg-item { display: flex; align-items: center; gap: 0.5rem; font-size: var(--cc-fs-md); color: var(--cc-text); cursor: pointer; padding: 0.15rem 0; }
.cg-item input, .cg-all input, .cg-layout input { accent-color: var(--cc-accent); cursor: pointer; }
.cg-name { overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
.cg-uid { flex-shrink: 0; }   /* + .cc-uid */
.cg-gated { margin-left: auto; }   /* + .cc-label-chip */
.cg-overwrite { margin-right: auto; }   /* InlineNote, pushed left of the buttons */
.cg-layout { display: flex; align-items: center; gap: 0.4rem; font-size: var(--cc-fs-md); color: var(--cc-text); cursor: pointer; }
.cg-missing { display: flex; flex-direction: column; gap: 0.2rem; font-size: var(--cc-fs-sm); color: var(--cc-text-dim);
  border-top: 1px solid var(--cc-border); padding-top: 0.5rem; }
.cg-missing-head { display: flex; align-items: center; gap: 0.35rem; color: var(--cc-sev-warn); }
.cg-missing-names { padding-left: 1.1rem; word-break: break-word; }

/* buttons use the global .cc-btn utilities (style.css) */
</style>
