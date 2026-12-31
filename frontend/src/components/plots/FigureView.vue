<!--
  A rendered figure on the Analysis board (docs/todo/FIGURES_PLAN.md): one of the project's figures
  (`{project}/figures/`, listed by GET /api/movies), picked by file name and shown as made. The board
  never re-renders it — the Movies & figures page and its editor do that — so the slot holds only the
  name. PDF export hands over the figure file itself, at its full resolution, rather than a DOM capture
  of the shrunk preview.
-->
<script setup lang="ts">
import { ref, computed, watch, onMounted } from 'vue'
import { usePushStore } from '../../stores/push'
import { apiFetch, getJson, tryApi } from '../../utils/api'
import { figureNotes, figureStaleReason, movieStreamUrl, movieDisplayName, isFigure, sortMovies, type MovieEntry } from '../../utils/movies'
import { useOpenMovieSource } from '../../composables/useOpenMovieSource'
import ZoomableImage from '../ZoomableImage.vue'
import InlineNote from '../InlineNote.vue'

const props = defineProps<{ projectUid: string; state: { name?: string } }>()

const figures = ref<MovieEntry[]>([])
const loaded = ref(false)
const failed = ref(false)

async function refresh() {
  if (!props.projectUid) { figures.value = []; return }
  try {
    const r = await tryApi(getJson<{ movies?: MovieEntry[] }>('/api/movies', { query: { projectUid: props.projectUid } }))
    failed.value = !r.ok
    figures.value = sortMovies(((r.ok ? r.data?.movies : undefined) ?? []).filter(isFigure))
    // a new slot shows the newest figure rather than an empty picker
    if (!props.state.name && figures.value.length) props.state.name = figures.value[0].name
  } finally {
    loaded.value = true
  }
}
onMounted(refresh)
watch(() => props.projectUid, refresh)
// a figure is saved or re-made without a task — the server broadcasts `movies:changed`
const push = usePushStore()
watch(() => push.tick, () => {
  const ev = push.lastEvent
  if (ev?.kind === 'movies:changed' && (!ev.projectUid || ev.projectUid === props.projectUid)) refresh()
})

const current = computed(() => figures.value.find(f => f.name === props.state.name))
const notes = computed(() => current.value
  ? figureNotes({ staleReason: figureStaleReason(current.value), lens: current.value.lens }) : [])
// Decision 9 (WORKBENCH_PLAN): a saved figure no longer listed is named as gone, never swapped for another
const gone = computed(() => loaded.value && !failed.value && !!props.state.name && !current.value)
// the image this figure is of, at the figure's view — the Movies page's open-at-source
const openMovieSource = useOpenMovieSource()
function openInViewer() {
  const f = current.value
  if (f?.imageUid) openMovieSource(props.projectUid, { name: f.name, imageUid: f.imageUid, lens: f.lens })
}
// a re-made figure keeps its name — its mtime busts the browser's copy of the old bytes
const src = computed(() => current.value
  ? movieStreamUrl(props.projectUid, current.value.name, current.value.mtime) : '')

// PDF export: the figure file as a data URL — the full-resolution render, not the panel's preview
async function exportImage(): Promise<string | null> {
  if (!src.value) return null
  const r = await tryApi(apiFetch(src.value))
  if (!r.ok) return null
  const blob = await r.data.blob()
  return await new Promise(resolve => {
    const r = new FileReader()
    r.onload = () => resolve(typeof r.result === 'string' ? r.result : null)
    r.onerror = () => resolve(null)
    r.readAsDataURL(blob)
  })
}
defineExpose({ exportImage })
</script>

<template>
  <div class="fv">
    <div v-if="figures.length > 1 || (gone && figures.length)" class="fv-ctrl cc-panel-controls">
      <select class="select-input" :value="state.name" v-tooltip.top="'Which figure'"
              @change="state.name = ($event.target as HTMLSelectElement).value">
        <option v-if="gone" :value="state.name" disabled>{{ state.name }} (gone)</option>
        <option v-for="f in figures" :key="f.name" :value="f.name">{{ movieDisplayName(f) }}</option>
      </select>
    </div>
    <ZoomableImage v-if="src" :src="src" :alt="current ? movieDisplayName(current) : ''" />
    <div v-else-if="loaded" class="fv-empty cc-muted cc-fs-sm">
      {{ failed ? 'Could not list figures' : gone ? `Figure ${state.name} is gone` : figures.length ? 'Pick a figure' : 'No figures yet — make one from the viewer' }}
    </div>
    <button v-if="current?.imageUid" class="fv-open cc-btn cc-btn-bare cc-btn-icon cc-btn-micro"
            v-tooltip.left="'Open in the viewer at this view'" @click="openInViewer">
      <i class="pi pi-locate" />
    </button>
    <span v-if="notes.length" class="fv-stale cc-row">
      <InlineNote v-for="n in notes" :key="n.short" severity="warn" :short="n.short" :detail="n.detail" />
    </span>
  </div>
</template>

<style scoped>
.fv { position: relative; display: flex; align-items: center; justify-content: center; height: 100%; min-height: 0; }
.fv-ctrl { position: absolute; top: 0; left: 0; padding: 4px 6px; }
.fv-empty { padding: 1rem; text-align: center; }
.fv-open { position: absolute; top: 4px; right: 6px; }
.fv-stale { position: absolute; bottom: 4px; right: 6px; }
</style>
