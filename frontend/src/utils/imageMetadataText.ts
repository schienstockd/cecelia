// Plain-text forms of the image metadata dialog's sections, for its per-section copy buttons
// (ImageMetadataDialog.vue). Copying the rendered dialog gives one value per line with no separator
// — the grid cells are separate blocks — so each section builds its text from the same rows it
// renders: one "Key: value" line per row, a blank line before a sub-heading.
import type { LightPathItem } from './acquisitionLightPath'
import type { DataPathChannel } from './acquisitionDataPath'

export interface KV { k: string; v: string }

/** One "Key: value" line per row. */
export function kvLines(rows: KV[]): string {
  return rows.map(r => `${r.k}: ${r.v}`).join('\n')
}

/** Join blocks with a blank line, dropping empty ones; a titled block gets its title on top. */
export function blocks(...parts: (string | { title: string; body: string } | null | undefined)[]): string {
  return parts
    .map(p => (p == null ? '' : typeof p === 'string' ? p : p.body ? `${p.title}\n${p.body}` : ''))
    .filter(Boolean)
    .join('\n\n')
}

/** Acquired data: the notes, then one block per channel — its name, then each measured item. */
export function dataPathText(notes: LightPathItem[], channels: DataPathChannel[]): string {
  return blocks(
    notes.map(n => n.text).join('\n'),
    ...channels.map(c => ({ title: c.name, body: c.items.map(i => i.text).join('\n') })),
  )
}

/** Channels: "1. name" per line, matching the numbered chips. */
export function channelsText(names: string[]): string {
  return names.map((c, i) => `${i + 1}. ${c}`).join('\n')
}

export interface StoreEntry {
  /** "default" or "labels · default" — the card's title */
  name: string
  /** "zarr v3 (NGFF 0.5)"; empty when unknown */
  format?: string
  size: string
  files: string
  facts?: KV[]
}

/** Stored files: one block per card — "name · format · size", then the file, then its facts. */
export function storesText(active: string, entries: StoreEntry[]): string {
  return blocks(
    `Active version: ${active}`,
    ...entries.map(e => [
      [e.name, e.format, e.size].filter(Boolean).join(' · '),
      e.files,
      (e.facts ?? []).map(f => `${f.k}: ${f.v}`).join(' · '),
    ].filter(Boolean).join('\n')),
  )
}
