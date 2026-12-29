// Region composition per mm² of region (`matrixNormalize: 'density'`, app/src/plotting/region_area.jl):
// why a heatmap has no density. The server leaves every value empty when any image lacks a usable tissue
// outline (the counts cover every image), and says which images and why in `densityProblems`.

const WHY: Record<string, string> = {
  noShape: 'no tissue outline of this name, or one saved before shapes were: run Distance to region edge on all cells',
  notTissue: 'the outline is around a population, not all cells: pick a run on all cells',
  severalOutlines: 'the plotted segmentations have different outlines of this name: plot one at a time',
  extent: 'the outline could not read the image size: re-run it with the image available',
  axes: 'the outline is 2D vs 3D',
  frames: 'the outline misses frames of the movie',
}

/** The panel note for a density heatmap with no density, or null when there is nothing to say. */
export function regionDensityNote(problems: Record<string, string[]> | null | undefined): { text: string; tip: string } | null {
  const entries = Object.entries(problems ?? {}).filter(([, uids]) => uids.length > 0)
  if (!entries.length) return null
  const n = new Set(entries.flatMap(([, u]) => u)).size
  return { text: `No density: ${n} image${n === 1 ? '' : 's'} without an outline`,
           tip: entries.map(([k, u]) => `${u.length} · ${WHY[k] ?? k}`).join('\n') }
}
