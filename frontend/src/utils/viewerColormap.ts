// viewer colormap NAME → a representative hex "colour" for a legend swatch.
//
// Covers the single-hue channel colormaps used for image channels (red/green/blue/…, the viewer's `bop`
// set, and a few single-colour extras). Continuous maps (viridis/turbo/magma/…) and unknown names
// return null — they aren't a channel tint, so the channel legend skips them. Pure + unit-tested.
import { hslCssToRgb } from './viewerLabels'
import { distinctColors } from '../plots/plot'
import { toHex, parseHex } from './colour'

const NAPARI_COLORMAP_HEX: Record<string, string> = {
  red: '#ff0000', green: '#00ff00', blue: '#0000ff',
  magenta: '#ff00ff', cyan: '#00ffff', yellow: '#ffff00',
  gray: '#d4d4d4', grey: '#d4d4d4',
  // viewer `bop` single-hue colormaps (representative full-intensity colours)
  'bop blue': '#1e6fff', 'bop orange': '#ff7f0e', 'bop purple': '#9b30ff',
  // single-colour extras some pipelines use
  'i blue': '#0000ff', 'i green': '#00ff00', 'i red': '#ff0000',
}

/** A channel colour as the renderer should get it: a known NAME as the hex the viewer and the pickers
 *  show, anything else (a hex, an unknown name) unchanged. The renderer resolves names through its own
 *  napari-era table (`CMAP_RGB`, api/src/image_render.jl), which disagrees — gray is white there,
 *  'bop orange' another orange — so a request carries the hex the user saw. Stored configs keep names. */
export const colourForRender = (c: string): string => viewerColormapHex(c) ?? c

/** `{channel → colour}` through `colourForRender`. */
export const channelsForRender = (channels: Record<string, string> | undefined): Record<string, string> =>
  Object.fromEntries(Object.entries(channels ?? {}).map(([ch, c]) => [ch, colourForRender(c)]))

/** Hex for a viewer colormap name (case-insensitive), or null if it isn't a single-hue channel colour. */
export function viewerColormapHex(name: string | null | undefined): string | null {
  if (!name) return null
  return NAPARI_COLORMAP_HEX[name] ?? NAPARI_COLORMAP_HEX[name.toLowerCase()] ?? null
}

/** A view layer's `colormap` as a channel's single hex (lowercase `#rrggbb`): a channel colormap name
 *  (case-insensitive) or a hex (`#` optional), else null — a perceptual map such as viridis or a typo,
 *  which a black→colour channel ramp cannot draw. The ONE reading of a view's channel colour: the
 *  viewer applying a view and the view legend both go through it. */
export function channelColourHex(colormap: unknown): string | null {
  if (typeof colormap !== 'string') return null
  const cm = colormap.trim()
  const rgb = parseHex(cm)
  return viewerColormapHex(cm) ?? (rgb ? toHex(rgb) : null)
}

// Reverse of `viewerColormapHex`. The browser viewer stores channel colour as a 2-stop black→hex LUT
// and drops the colormap NAME, so a viewState snapshot has to reverse-lookup: what named palette is
// this hex? Feeds `buildViewState` → so a snapshot can carry a real colormap name that
// `seedConfigFromViewState` can read, instead of the always-null we used to emit (which made the
// batch/one-shot "fill from view" produce an empty channels map). Preference order matters — several
// names share a hex ('gray'/'grey', 'i red'/'red', …); the picker's canonical names are looked up
// first so a reverse from the palette round-trips.

export interface ColormapOption { value: string; label: string; hex: string }

/** A small, standard channel-colour palette for the batch-movie picker, rendered as swatches. Ordered
 *  so adjacent entries are distinct hues; blue / cyan / orange / magenta / yellow / purple are the more
 *  colour-blind-distinguishable set, with red + green kept for the classic channel assignments. Every
 *  `value` is a valid viewer colormap name (passed straight to the viewer); the `hex` is derived from
 *  NAPARI_COLORMAP_HEX (one source of truth, no divergent colour list). */
export const CHANNEL_COLORMAP_OPTIONS: ColormapOption[] = (
  [
    ['blue', 'blue'], ['cyan', 'cyan'], ['green', 'green'], ['yellow', 'yellow'],
    ['bop orange', 'orange'], ['red', 'red'], ['magenta', 'magenta'],
    ['bop purple', 'purple'], ['gray', 'gray'],
  ] as [string, string][]
).map(([value, label]) => ({ value, label, hex: viewerColormapHex(value) ?? '#888888' }))

// Hex → colormap name. Built from the picker's palette first (so those canonical names win when
// several map to the same hex — 'gray' over 'grey', 'red' over 'i red'), then padded with any names
// that AREN'T in the picker so a bop/i-colour still resolves.
const HEX_TO_NAPARI_COLORMAP: Record<string, string> = (() => {
  const out: Record<string, string> = {}
  for (const o of CHANNEL_COLORMAP_OPTIONS) out[o.hex.toLowerCase()] = o.value
  for (const [name, hex] of Object.entries(NAPARI_COLORMAP_HEX)) {
    const k = hex.toLowerCase()
    if (!(k in out)) out[k] = name
  }
  return out
})()

/** Viewer colormap NAME for a hex (case-insensitive), or null if unknown. Exact match only — a
 *  "close" match would silently rewrite the user's colour. */
export function viewerColormapForHex(hex: string | null | undefined): string | null {
  if (!hex) return null
  return HEX_TO_NAPARI_COLORMAP[hex.toLowerCase()] ?? null
}

/** The first Distinct channel colours: green, magenta, cyan, orange. Every pair stays apart under
 *  red-green colour blindness (`cvdSeparation` ≥ 12; the golden-angle hues they replace put channels 2
 *  and 4, green and yellow, at 5.5). The QUAREP-LiMi image checklist asks for CVD-accessible channel
 *  colours at its Minimal tier (Schmied et al. 2024, doi:10.1038/s41592-023-01987-9). */
const DISTINCT_CHANNEL_LEAD = ['green', 'magenta', 'cyan', 'bop orange'].map(n => NAPARI_COLORMAP_HEX[n])

/** The server's colours for a channel nobody coloured, by index mod 4 (`DEFAULT_CMAPS`, api/src/image_render.jl). */
export const SERVER_DEFAULT_HEXES = ['red', 'green', 'blue', 'yellow'].map(n => NAPARI_COLORMAP_HEX[n])

/** The colormap names the server can colour (`CMAP_RGB`, api/src/image_render.jl). It sends any other
 *  name as white, so for those its LUT is not the saved colour. */
export const SERVER_COLORMAP_NAMES = ['red', 'green', 'blue', 'cyan', 'magenta', 'yellow', 'gray', 'grey',
  'white', 'hilo', 'nan', 'bop blue', 'bop orange', 'bop purple']

/** Hex for channel `i` under the viewer's "Distinct" toggle — `DISTINCT_CHANNEL_LEAD`, then
 *  `distinctColors` (golden-angle hues) past it. Per-index, independent of the channel count, so a
 *  movie recorded with Distinct on names the same colours whatever else changed. The viewer toggle and
 *  the movie picker both read this, so a restored Distinct look shows as "distinct N" rather than an
 *  unnamed hex. */
export function distinctChannelHexes(n: number): string[] {
  return distinctColors(n).map((hsl, i) => DISTINCT_CHANNEL_LEAD[i] ?? toHex(hslCssToRgb(hsl)))
}

/** Every colour channel `c` has been under Distinct — now and before the CVD-safe lead — so a view
 *  saved with the old colours still restores as the toggle (`restoredChannelHex`), not as a pick. */
export function distinctChannelHexesEver(c: number): string[] {
  return [distinctChannelHexes(c + 1)[c], toHex(hslCssToRgb(distinctColors(c + 1)[c]))]
}

/** The Distinct colours as picker options, `distinct 1` … `distinct n`. */
export function distinctChannelOptions(n: number): ColormapOption[] {
  return distinctChannelHexes(n).map((hex, i) => ({ value: hex, label: `distinct ${i + 1}`, hex }))
}
