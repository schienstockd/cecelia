<!--
  File browser modal. Calls Julia /api/fs/list to navigate the server filesystem.
  Emits 'select' with an array of ABSOLUTE paths when the user confirms. Navigates the whole
  filesystem (home + mount shortcuts) so mounted network drives / external storage are reachable.
-->
<script setup lang="ts">
import { ref, computed } from 'vue'
import BaseModal from './BaseModal.vue'
import { useLogStore } from '../stores/log'
import { fsBreadcrumbs, isPickable } from '../utils/fsPath'
import { profileStorage } from '../utils/profileStorage'
import { getJson } from '../utils/api'
import { useSettingsStore } from '../stores/settings'
import { bulkTurnsOn } from '../utils/tableSelection'
import { resyncCheckbox } from '../utils/checkboxResync'

const emit = defineEmits<{
  (e: 'select', paths: string[]): void
  (e: 'close'): void
}>()

// Selection mode: 'image' (default, multi-select image files — the image-import flow, unchanged),
// 'dir' (pick the current folder — e.g. an export destination), or 'file' (single-select one entry
// whose name ends with one of `extensions`). They reuse the same server-side browser so mounted
// network drives / servers stay reachable via the shortcuts.
//
// 'bundle' is 'file' with `.ccbundle` — kept as a named mode because project import reads better for
// it, but implemented THROUGH the extension filter rather than beside it, so there is one predicate
// for "which entries may be picked" and adding a format is a prop, not a branch.
const props = withDefaults(defineProps<{
  mode?: 'image' | 'dir' | 'bundle' | 'file'
  /** 'file' mode: pickable suffixes, matched case-insensitively. Empty = any file. */
  extensions?: string[]
  /** 'file' mode: suffixes of a format that is a FOLDER on disk (an OME-Zarr store), picked as one. */
  dirExtensions?: string[]
  /** 'file'/'bundle' mode: modal title, when "Select a file" is too vague to be useful. */
  title?: string
  /** Folder to open in: absolute, or relative to home (`.ssh` reaches a dot-folder the listing
   *  hides). Falls back to home when it does not exist. Empty = home. */
  startPath?: string
  /** Remember the folder a selection was confirmed in (per profile) and reopen there next time.
   *  Ignored when `startPath` is set. */
  rememberKey?: string
}>(), { mode: 'image', extensions: () => [], dirExtensions: () => [], title: '', startPath: '', rememberKey: '' })

const title = computed(() =>
  props.title ? props.title
  : props.mode === 'dir'    ? 'Select a folder'
  : props.mode === 'bundle' ? 'Select a project bundle'
  : props.mode === 'file'   ? 'Select a file'
  : 'Select images')

// Which entries the current mode lets you pick — one predicate for every mode (utils/fsPath).
function isSelectable(e: FsEntry): boolean {
  return isPickable(e, props.mode, props.extensions, props.dirExtensions)
}

interface FsEntry {
  name: string
  path: string     // absolute path on the server
  isdir: boolean
  isimage: boolean
  ext: string
  size: number | null
}

interface FsShortcut { label: string; path: string }

function formatSize(bytes: number | null): string {
  if (bytes === null || bytes === undefined) return ''
  if (bytes < 1024) return `${bytes} B`
  if (bytes < 1024 ** 2) return `${(bytes / 1024).toFixed(1)} KB`
  if (bytes < 1024 ** 3) return `${(bytes / 1024 ** 2).toFixed(1)} MB`
  return `${(bytes / 1024 ** 3).toFixed(2)} GB`
}

interface FsListing {
  root: string
  current: string
  parent: string | null
  shortcuts: FsShortcut[]
  entries: FsEntry[]
}

const log      = useLogStore()
const settings = useSettingsStore()
const listing  = ref<FsListing | null>(null)
const loading  = ref(false)
const selected = ref<Set<string>>(new Set())
const error    = ref<string | null>(null)

async function navigate(path: string, quiet = false) {
  loading.value = true
  error.value   = null
  selected.value = new Set()
  try {
    // quiet: the catch below logs it (or not, for the quiet start-folder fallback)
    listing.value = await getJson<FsListing>('/api/fs/list', { query: { path }, quiet: true })
  } catch (e: unknown) {
    const msg = e instanceof Error ? e.message : String(e)
    error.value = msg
    if (!quiet) log.error(`File browser: ${msg}`, { source: 'manageImages' })
  } finally {
    loading.value = false
  }
}

// open at `startPath`, else the remembered folder, else home; a start folder that no longer exists
// (unmounted drive, deleted folder) is not an error — fall back to home quietly
const initialPath = props.startPath
  || (props.rememberKey ? profileStorage.getItem(props.rememberKey) ?? '' : '')
void navigate(initialPath, !!initialPath).then(() => { if (error.value && initialPath) void navigate('') })

function rememberCurrent() {
  if (props.rememberKey && listing.value?.current)
    profileStorage.setItem(props.rememberKey, listing.value.current)
}

function toggleSelect(entry: FsEntry) {
  if (!isSelectable(entry)) return
  if (props.mode === 'image') {
    if (selected.value.has(entry.path)) selected.value.delete(entry.path)
    else selected.value.add(entry.path)
    selected.value = new Set(selected.value)
  } else {
    // bundle / file: single-select
    selected.value = selected.value.has(entry.path) ? new Set() : new Set([entry.path])
  }
}

// Row click: pick it if selectable, otherwise (a folder) navigate in.
function onRow(entry: FsEntry) {
  if (isSelectable(entry)) toggleSelect(entry)
  else if (entry.isdir) navigate(entry.path)
}

function selectAll(e: Event) {
  const images = listing.value?.entries.filter(e => e.isimage) ?? []
  selected.value = bulkTurnsOn(selected.value.size, images.length, settings.bulkToggleClearsFirst)
    ? new Set(images.map(e => e.path)) : new Set()
  resyncCheckbox(e, () => allSelected.value, () => someSelected.value)
}

function confirm() {
  rememberCurrent()
  if (props.mode === 'dir') {
    if (listing.value?.current) emit('select', [listing.value.current])
    return
  }
  if (selected.value.size === 0) return
  emit('select', [...selected.value])
}

const imageEntries  = computed(() => listing.value?.entries.filter(e => e.isimage) ?? [])
const allSelected   = computed(() =>
  imageEntries.value.length > 0 && selected.value.size === imageEntries.value.length
)
const someSelected  = computed(() =>
  selected.value.size > 0 && selected.value.size < imageEntries.value.length
)
const breadcrumbs = computed(() => fsBreadcrumbs(listing.value?.current ?? ''))
const shortcuts   = computed(() => listing.value?.shortcuts ?? [])
</script>

<template>
  <BaseModal :title="title" width="680px" @close="$emit('close')">

    <!-- shortcuts + breadcrumbs -->
    <template #toolbar>
      <div v-if="shortcuts.length" class="fb-shortcuts cc-row cc-row-tight">
        <i class="pi pi-bookmark fb-sc-icon" />
        <button v-for="sc in shortcuts" :key="sc.path" class="fb-shortcut"
          @click="navigate(sc.path)"
          v-tooltip.bottom="`Go to ${sc.path}`">
          {{ sc.label }}
        </button>
      </div>
      <div class="fb-breadcrumbs cc-row cc-row-tight">
        <template v-for="(crumb, i) in breadcrumbs" :key="crumb.path">
          <span v-if="i > 0" class="crumb-sep">/</span>
          <button class="crumb" @click="navigate(crumb.path)"
            v-tooltip.bottom="`Navigate to ${crumb.label}`">
            {{ crumb.label }}
          </button>
        </template>
      </div>
    </template>

      <!-- body -->
      <div class="fb-body">
        <div v-if="loading" class="fb-state cc-muted cc-fs-md">
          <i class="pi pi-spin pi-spinner" /> Loading…
        </div>

        <div v-else-if="error" class="fb-state error cc-muted cc-fs-md">
          <i class="pi pi-exclamation-triangle" /> {{ error }}
          <button class="cc-btn cc-btn-ghost" @click="navigate('')">Back to home</button>
        </div>

        <table v-else class="fb-table">
          <thead>
            <tr>
              <th class="col-chk">
                <input v-if="mode === 'image'" type="checkbox"
                  data-guide="filebrowser.selectAll"
                  :checked="allSelected"
                  :indeterminate="someSelected"
                  @change="selectAll"
                  :disabled="imageEntries.length === 0"
                  v-tooltip.right="'Select all image files in this directory'"
                />
              </th>
              <th class="col-name">Name</th>
              <th class="col-type">Type</th>
              <th class="col-size">Size</th>
            </tr>
          </thead>
          <tbody>
            <!-- parent directory -->
            <tr v-if="listing?.parent !== null && listing?.parent !== undefined"
              class="fb-row dir-row"
              @click="navigate(listing!.parent!)">
              <td class="col-chk" />
              <td class="col-name">
                <i class="pi pi-arrow-up row-icon" />
                <span class="row-name">..</span>
              </td>
              <td class="col-type dim cc-muted">parent</td>
              <td class="col-size" />
            </tr>

            <!-- entries -->
            <tr
              v-for="entry in listing?.entries"
              :key="entry.path"
              class="fb-row"
              :class="{
                'dir-row':      entry.isdir,
                'image-row':    entry.isimage,
                'row-selected': selected.has(entry.path),
                'non-image':    !entry.isdir && !entry.isimage,
              }"
              @click="onRow(entry)"
              v-tooltip.top="isSelectable(entry)
                ? `Select ${entry.name}`
                : entry.isdir
                  ? `Open folder ${entry.name}`
                  : `${entry.ext} files are not supported`"
            >
              <td class="col-chk" @click.stop>
                <input v-if="isSelectable(entry)"
                  :type="mode === 'image' ? 'checkbox' : 'radio'"
                  :checked="selected.has(entry.path)"
                  @change="toggleSelect(entry)"
                />
              </td>
              <td class="col-name">
                <i :class="[
                  'pi row-icon',
                  entry.isdir ? 'pi-folder' : entry.isimage ? 'pi-file' : 'pi-file-o'
                ]" />
                <span class="row-name">{{ entry.name }}</span>
              </td>
              <td class="col-type dim cc-muted">{{ entry.isdir ? 'folder' : entry.ext }}</td>
              <td class="col-size dim cc-muted">{{ entry.isdir ? '' : formatSize(entry.size) }}</td>
            </tr>

            <tr v-if="listing && listing.entries.length === 0">
              <td colspan="3" class="fb-empty cc-muted">Empty directory</td>
            </tr>
          </tbody>
        </table>
      </div>

    <template #footer>
      <span class="sel-count cc-fs-sm" v-if="mode === 'dir'">This folder: <code>{{ listing?.current ?? '…' }}</code></span>
      <span class="sel-count cc-fs-sm" v-else-if="selected.size > 0">
        {{ selected.size }} {{ mode === 'bundle' ? 'bundle' : 'file' }}{{ selected.size > 1 ? 's' : '' }} selected
      </span>
      <span class="sel-count cc-muted" v-else>{{ mode === 'bundle' ? 'No bundle selected' : 'No files selected' }}</span>

      <div class="footer-actions">
        <button class="cc-btn cc-btn-ghost" @click="$emit('close')"
          v-tooltip.top="'Cancel and close the file browser'">
          Cancel
        </button>
        <!-- dir mode: pick the current folder; image/bundle: confirm the selection -->
        <button v-if="mode === 'dir'" class="cc-btn cc-btn-primary"
          :disabled="!listing?.current" @click="confirm"
          v-tooltip.top="'Use this folder'">
          <i class="pi pi-check" /> Use this folder
        </button>
        <button v-else class="cc-btn cc-btn-primary" data-guide="filebrowser.confirm"
          :disabled="selected.size === 0" @click="confirm"
          v-tooltip.top="mode === 'bundle'
            ? 'Import the selected bundle'
            : (selected.size > 0 ? `Add ${selected.size} selected file(s) to the set` : 'Select at least one image file first')">
          <i class="pi" :class="mode === 'bundle' ? 'pi-upload' : 'pi-plus'" />
          {{ mode === 'bundle' ? 'Select bundle' : `Add ${selected.size > 0 ? selected.size : ''} to set` }}
        </button>
      </div>
    </template>
  </BaseModal>
</template>

<style scoped>
/* Shell (overlay/box/header/footer) lives in BaseModal; only browser-specific styles remain here. */

/* breadcrumbs */
.fb-breadcrumbs { padding: 0.4rem 1rem; border-bottom: 1px solid var(--cc-border); font-size: var(--cc-fs-sm); background: var(--cc-surface-1); flex-shrink: 0; }
/* shortcuts (home + mount points) */
.fb-shortcuts { padding: 0.4rem 1rem; border-bottom: 1px solid var(--cc-border); background: var(--cc-surface-1); }
.fb-sc-icon { font-size: var(--cc-fs-xs); color: var(--cc-text-dim); margin-right: 0.1rem; }
.fb-shortcut {
  background: var(--cc-surface-2); border: 1px solid var(--cc-border); cursor: pointer;
  color: var(--cc-text); font-size: var(--cc-fs-sm);
  padding: 0.12rem 0.5rem; border-radius: var(--cc-radius-pill);
}
.fb-shortcut:hover { border-color: var(--cc-accent); color: var(--cc-accent); }

.crumb-sep { color: var(--cc-text-dim); }
.crumb {
  background: none; border: none; cursor: pointer;
  color: var(--cc-accent); font-size: var(--cc-fs-sm);
  padding: 0.1rem 0.25rem; border-radius: var(--cc-radius-xs);
}
.crumb:hover { background: var(--cc-surface-2); }

/* body — BaseModal's cc-modal-body owns the scroll; .fb-body needs no shell styling. */

.fb-state { display: flex; align-items: center; gap: 0.5rem; padding: 2rem; }
.fb-state.error { color: var(--cc-ink-red); flex-direction: column; align-items: flex-start; }

/* table
   `table-layout: fixed` is load-bearing: with the default `auto`, `width: 100%` is only a MINIMUM and
   the table grows to the min-content width of its widest cell — so one long filename pushed the table
   past the modal and the body grew a horizontal scrollbar. Fixed layout honours
   the three explicit column widths below and gives the name column whatever is left. */
.fb-table { width: 100%; table-layout: fixed; border-collapse: collapse; font-size: var(--cc-fs-md); }
.fb-table thead th {
  text-align: left; font-size: var(--cc-fs-xs); font-weight: 600;
  text-transform: uppercase; letter-spacing: 0.06em;
  color: var(--cc-text-dim);
  padding: 0.4rem 0.75rem;
  border-bottom: 1px solid var(--cc-border);
  position: sticky; top: calc(-1 * var(--cc-scroll-pad-top));   /* flush over the modal body padding */
  background: var(--cc-surface-1);
}
.col-chk  { width: 36px; }
/* no `flex` here — it was dead (a table cell is not a flex item), which is why the intended flexible
   sizing never happened. Under fixed layout the name column simply takes the remainder.
   `overflow-wrap: anywhere` is what stops a long unbroken name (no spaces or hyphens to break at)
   from widening the table: unlike `break-word`, it also shrinks the cell's min-content width. */
.col-name { overflow-wrap: anywhere; }
.col-type { width: 70px; }
.col-size { width: 80px; text-align: right; font-variant-numeric: tabular-nums; }

.fb-row {
  border-bottom: 1px solid var(--cc-border);
  cursor: pointer;
  transition: background 0.1s;
}
.fb-row td { padding: 0.4rem 0.75rem; vertical-align: middle; }
.fb-row:hover { background: var(--cc-surface-2); }
.dir-row  { color: var(--cc-text); }
.image-row { color: var(--cc-text); }
.non-image { opacity: 0.4; cursor: default; }
.row-selected { background: color-mix(in srgb, var(--cc-accent) 8%, transparent); }

.row-icon { font-size: var(--cc-fs-md); margin-right: 0.4rem; }
.dir-row  .row-icon { color: var(--cc-ink-amber); }
.image-row .row-icon { color: var(--cc-accent); }

.col-name { display: table-cell; }
.row-name { vertical-align: middle; }

.fb-empty { text-align: center; padding: 2rem; }   /* + .cc-muted */

/* footer */
/* no colour here: the placeholder variant composes .cc-muted, and a scoped colour would
   outrank it. The other two spans inherit --cc-text from the shell regardless. */
.sel-count { flex: 1; }   /* size via .cc-fs-sm / .cc-muted on each span */
.footer-actions { display: flex; gap: 0.4rem; }
/* buttons use the global .cc-btn utilities (style.css) */
</style>
