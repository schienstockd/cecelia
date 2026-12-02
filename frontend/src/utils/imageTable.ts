// Pure helpers for the image table (extracted from ImageTable.vue / ModuleLayout.vue so they're
// unit-tested): the timelapse-duration formatter and the CSV-export row builder. Kept out of the SFCs
// per the "testable logic lives in src/utils/*" convention (docs/DEV.md → Tests).
import type { CciaImage } from '../stores/project'
import { attrCsvHeaders } from './attrFilter'
import { isExcluded, isBlocked } from './inclusion'
import { axisLengthUnit, pixelSizeUm } from './physicalSize'
import { sortRows, type SortDir } from './sortRows'
import { toSeconds } from './timeAxis'      // ONE time-unit conversion, shared with the time axis
import { filterSuggestions, type SuggestGroup } from './suggestInput'
import { matchesQuery } from './textQuery'

// Total elapsed duration of a timelapse = (frames − 1) × interval — the time span from the FIRST to
// the LAST frame (an N-frame movie spans N−1 intervals). Returns '' when it isn't a timelapse
// (sizeT ≤ 1) or the interval is unknown. Formatted compactly ("1h 30m", "45s") when the unit is a
// recognised time unit; otherwise the raw value + unit verbatim.
export function timelapseDuration(sizeT?: number | null, timeIncrement?: number | null,
                                  unit?: string | null): string {
  if (!sizeT || sizeT <= 1 || !timeIncrement || timeIncrement <= 0) return ''
  const total = (sizeT - 1) * timeIncrement
  const sec = toSeconds(total, unit)
  return sec == null ? `${round2(total)} ${unit ?? ''}`.trim() : formatSeconds(sec)
}

// ── Sorting ──────────────────────────────────────────────────────────────────
// Clickable-header sort for the image table. Column keys: 'name', 'ch' (channel count), 'z'
// (z-slices), 'duration' (timelapse length), 'scale' (physical calibration, blocked first),
// `attr:<key>` (a user attribute column). Kept pure + tested here; the SFC only holds the sort state
// (which column + direction) and calls sortImages.
export type ImageSortKey = string
export type ImageSortDir = SortDir

// The comparable value for one image under one column key. `null` = "no value" and always sorts LAST
// (in both directions), so blanks never lead the list.
export function imageSortValue(img: CciaImage, key: ImageSortKey): string | number | null {
  if (key === 'name') return img.name ?? ''
  if (key === 'ch') return img.sizeC ?? null
  if (key === 'z') return img.sizeZ ?? null
  if (key === 'duration') return durationSeconds(img)
  // Blocked FIRST, then by pixel size. Sorting this column is how you find the images that need the
  // metadata editor, so the ones with nothing recorded have to lead rather than fall to the end with
  // the other blanks — hence a real value (-1) rather than `null`.
  if (key === 'scale') return isBlocked(img) ? -1 : (pixelSizeUm(img.physicalSizeX, axisLengthUnit(img, 'X')) ?? 0)
  if (key.startsWith('attr:')) return img.attr?.[key.slice(5)] ?? null
  return null
}

// Timelapse length in SECONDS (so images with different time units sort correctly against each
// other). null when it isn't a timelapse or the unit is unknown → sorts last.
function durationSeconds(img: CciaImage): number | null {
  if (!img.sizeT || img.sizeT <= 1 || !img.timeIncrement || img.timeIncrement <= 0) return null
  return toSeconds((img.sizeT - 1) * img.timeIncrement, img.timeIncrementUnit)
}

// The image table's half of the sort: what a COLUMN is worth for an image (`imageSortValue` above).
// The ordering itself — blanks last, numeric strings numerically, stable ties — is the shared
// `sortRows` rule, so every sortable list in the app orders the same way (utils/sortRows.ts).
export function sortImages(images: CciaImage[], key: ImageSortKey, dir: ImageSortDir): CciaImage[] {
  return sortRows(images, img => imageSortValue(img, key), dir)
}

function round2(v: number): number { return Math.round(v * 100) / 100 }
function formatSeconds(sec: number): string {
  const s = Math.round(sec)
  const h = Math.floor(s / 3600), m = Math.floor((s % 3600) / 60), ss = s % 60
  const parts: string[] = []
  if (h) parts.push(`${h}h`)
  if (m) parts.push(`${m}m`)
  if (ss || !parts.length) parts.push(`${ss}s`)
  return parts.join(' ')
}

// Build CSV rows for the whole image table — EVERY image, including excluded ones, each flagged with
// whether it's excluded and the exclusion note (the "why"). Channels are ONE COLUMN PER CHANNEL
// (`Channel 1`…`Channel N`, N = the max across the set, value = that channel's name) so the columns
// line up across images exactly like the table — not a single joined field. One column per attr key
// (union), headed by `attrCsvHeaders` — the rule every CSV export shares (bare name, `attr_` on a
// clash with the columns below). Values are plain (rowsToCsv in plots/export.ts handles quoting);
// missing values become ''.
export function imageTableCsvRows(images: CciaImage[], attrKeys: string[]): Record<string, unknown>[] {
  const maxCh = images.reduce((m, i) => Math.max(m, i.channelNames?.length ?? i.sizeC ?? 0), 0)
  // The table's own columns, split around where the attribute block goes. The attribute headers' clash
  // set is read off these same objects, so a column added here can never slip past the clash check.
  const head = (img: CciaImage): Record<string, unknown> => {
    const row: Record<string, unknown> = { Name: img.name, Channels: img.sizeC ?? '' }
    for (let c = 0; c < maxCh; c++) row[`Channel ${c + 1}`] = img.channelNames?.[c] ?? ''
    row['Z slices'] = img.sizeZ ?? ''
    row.Frames = img.sizeT ?? ''
    row.Duration = timelapseDuration(img.sizeT, img.timeIncrement, img.timeIncrementUnit)
    row['Time increment'] = img.timeIncrement ?? ''
    row['Time unit'] = img.timeIncrementUnit ?? ''
    row['Pixel size X'] = img.physicalSizeX ?? ''
    row['Pixel size Y'] = img.physicalSizeY ?? ''
    row['Pixel size Z'] = img.physicalSizeZ ?? ''
    row['Pixel unit'] = img.physicalSizeUnit ?? ''
    // Each axis may carry its own unit (extraMeta.PhysicalSize{X,Y,Z}Unit, e.g. X in nm, Z in µm) — a
    // value read under the shared unit would be off by orders of magnitude in the spreadsheet.
    for (const a of ['X', 'Y', 'Z'] as const) {
      const v = a === 'X' ? img.physicalSizeX : a === 'Y' ? img.physicalSizeY : img.physicalSizeZ
      row[`Pixel unit ${a}`] = v != null ? (axisLengthUnit(img, a) ?? '') : ''
    }
    // Exported because "which of these can I actually analyse" is a question people answer in a
    // spreadsheet, and it is not derivable from the columns above without knowing the gate's rule.
    row.Blocked = isBlocked(img) ? 'yes' : 'no'
    return row
  }
  const tail = (img: CciaImage): Record<string, unknown> => ({
    Excluded: isExcluded(img) ? 'yes' : 'no',
    'Exclusion note': isExcluded(img) ? (img.note ?? '') : '',
  })
  const sample = images[0]
  const attrHeaders = sample
    ? attrCsvHeaders(attrKeys, [...Object.keys(head(sample)), ...Object.keys(tail(sample))])
    : attrKeys
  return images.map(img => ({
    ...head(img),
    ...Object.fromEntries(attrKeys.map((k, i) => [attrHeaders[i], img.attr?.[k] ?? ''])),
    ...tail(img),
  }))
}

// ── Search (find one image by uid or name) ──────────────────────────────────────
// The Filter pane's search box. The ONE list-search rule (`utils/textQuery.ts` `matchesQuery`: every
// word, case-insensitive substring) over the name and the uid — a uid is what a note, a filename or a
// task log quotes, a name is what the user remembers. Same answer as the header's jump search.

/** Does this image match the search text? Blank text matches everything. */
export const matchesImageSearch = (img: { uid: string; name?: string | null }, query: string): boolean =>
  matchesQuery([img.name, img.uid], query)

/**
 * What the search box offers while typing: a *Names* group and an *IDs* group, each matching `query`
 * (prefix matches ranked first, `filterSuggestions`), de-duplicated. Grouped because names and uids
 * are both short strings, and one flat list of them read as one mixed column.
 *
 * Capped at `limit` in total, because the box opens on focus with everything on offer and a 2000-image
 * set would otherwise render 4000 buttons into a popover nobody scrolls. The cap is SHARED: each group
 * is guaranteed half, and either takes what the other leaves — so a set with many names still offers
 * its uids instead of the names filling the whole list.
 */
export function imageSearchSuggestions(images: readonly { uid: string; name?: string | null }[],
                                       query: string, limit = 30): SuggestGroup[] {
  // Ranked substring of the whole text, as SuggestInput itself re-filters what it is given — so a
  // several-word query ("ln 4h") narrows the TABLE (every word, `matchesImageSearch`) but offers no
  // suggestion: a suggestion is one name or uid, and the box completes one, not a phrase.
  const names = filterSuggestions([...new Set(images.map(i => i.name ?? '').filter(Boolean))], query)
  const uids = filterSuggestions([...new Set(images.map(i => i.uid))], query)
  const half = Math.floor(limit / 2)
  const nUids = Math.min(uids.length, Math.max(half, limit - names.length))
  const nNames = Math.min(names.length, limit - nUids)
  return [
    { title: 'Names', options: names.slice(0, nNames) },
    { title: 'IDs', options: uids.slice(0, nUids) },
  ].filter(g => g.options.length > 0)
}
