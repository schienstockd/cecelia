/**
 * Which clustering RUN's populations a population list shows. A cluster pop (cell clusters, track
 * clusters, regions) picks its clusters from one run — `clusters.tissues` vs `clusters.tissues_af` —
 * and the server tags every pop with that run (`run`, "" for gates and derived pops) and when it ran
 * (`runAt`). Two runs on one segmentation used to list as one long run-mixed list in the viewer and the
 * canvas picker; this is the one rule both use to show only the runs picked.
 *
 * Default: the NEWEST run only (latest `runAt` — when the run itself last ran) — the one you are most
 * likely working with. Once picked, the pick holds by run NAME — on every image and in a set-wide list,
 * whatever each image's runs and stamps — and a run clustered later shows as an unlit chip until
 * clicked. A list none of whose runs were picked (another segmentation's runs) shows its newest. Kept per project in profile storage and shared by the viewer and the
 * canvas picker: the run you are working with is the same question in both. The `storage` event
 * carries a change to the pop-out viewer window.
 */
import { ref, watch, type Ref } from 'vue'
import { profileStorage } from './profileStorage'

/** A pop as the run filter reads it. */
export interface RunPop { run?: string; runAt?: string }
/** Per segmentation × pop type (`runGroupKey`), the runs picked to show. */
export type RunPicks = Readonly<Record<string, readonly string[]>>

/** One segmentation × pop type — run names repeat across them. */
export const runGroupKey = (vn: string, popType: string) => `${vn}::${popType}`

/** The distinct runs of a list of pops, in first-seen order; pops with no run ("" — gates) don't count. */
export function popRuns(pops: readonly RunPop[]): string[] {
  const out: string[] = []
  for (const p of pops) if (p.run && !out.includes(p.run)) out.push(p.run)
  return out
}

/** The run that ran last (latest `runAt`); without stamps, the last one listed. */
export function newestRun(pops: readonly RunPop[]): string | undefined {
  let best: string | undefined
  let bestAt = ''
  for (const p of pops) {
    if (!p.run) continue
    const at = p.runAt ?? ''
    if (best === undefined || at >= bestAt) { best = p.run; bestAt = at }
  }
  return best
}

/** The runs of `pops` shown: the picked ones; none of them here (or no pick) → the newest. */
export function shownRuns(picks: RunPicks, vn: string, popType: string, pops: readonly RunPop[]): string[] {
  const all = popRuns(pops)
  if (all.length <= 1) return all
  const picked = picks[runGroupKey(vn, popType)] ?? []
  const shown = all.filter(r => picked.includes(r))
  if (shown.length) return shown
  const n = newestRun(pops)
  return n ? [n] : all
}

/** Whether a pop is listed, given its group's `shown` runs — a pop with no run always is. */
export const runListed = (shown: readonly string[], run: string | undefined) => !run || shown.includes(run)

/** `picks` with exactly `shown` of the runs of `pops` shown. Refuses to hide every run (→ `picks`
 *  unchanged): a list emptied by its own filter reads as "no populations", and its chips would go too. */
export function withShownRuns(picks: RunPicks, vn: string, popType: string, pops: readonly RunPop[],
                              shown: readonly string[]): Record<string, string[]> {
  const all = popRuns(pops)
  const out = Object.fromEntries(Object.entries(picks).map(([k, v]) => [k, [...v]]))
  if (!all.some(r => shown.includes(r))) return out
  return { ...out, [runGroupKey(vn, popType)]: all.filter(r => shown.includes(r)) }
}

/** A pop as the eye sync reads it: its run, and whether its eye is on. */
export interface RunEyePop { vn: string; popType: string; path: string; run?: string; eye: boolean }
const eyeId = (p: RunEyePop) => `${p.vn}::${p.popType}::${p.path}`

/**
 * The eyes to flip so a recording matches the run filter (it draws from the eyes, not the list): a pop of
 * a hidden run with its eye on goes OFF and is remembered in `offByRuns`; a remembered pop whose run is
 * listed again goes back ON and is forgotten. Only eyes the filter turned off come back — one the user
 * turned off stays off. `shown(vn, popType)` = that group's shown runs (`shownRuns`).
 */
export function runEyeFlips(pops: readonly RunEyePop[], shown: (vn: string, popType: string) => readonly string[],
                            offByRuns: ReadonlySet<string>): { flips: (RunEyePop & { on: boolean })[]; offByRuns: Set<string> } {
  const next = new Set(offByRuns)
  const flips: (RunEyePop & { on: boolean })[] = []
  for (const p of pops) {
    const id = eyeId(p)
    if (!runListed(shown(p.vn, p.popType), p.run)) {
      if (p.eye) { flips.push({ ...p, on: false }); next.add(id) }
    } else if (next.delete(id) && !p.eye) flips.push({ ...p, on: true })
  }
  return { flips, offByRuns: next }
}

const storeKey = (projectUid: string) => `cc.popRunsShown.${projectUid}`
function readPicks(projectUid: string): Record<string, string[]> {
  if (!projectUid) return {}
  try {
    const v = JSON.parse(profileStorage.getItem(storeKey(projectUid)) ?? '{}')
    if (!v || typeof v !== 'object' || Array.isArray(v)) return {}
    return Object.fromEntries(Object.entries(v as Record<string, unknown>).filter(([, p]) => Array.isArray(p))
      .map(([k, p]) => [k, (p as unknown[]).filter((x): x is string => typeof x === 'string')]))
  } catch { return {} }
}

/** The project's run picks, live: `picks` follows the project and other windows; `setShown` stores. */
export function usePopRunFilter(projectUid: () => string): {
  picks: Ref<RunPicks>
  setShown: (vn: string, popType: string, pops: readonly RunPop[], shown: readonly string[]) => void
} {
  const picks = ref<RunPicks>(readPicks(projectUid()))
  watch(projectUid, uid => { picks.value = readPicks(uid) })
  if (typeof window !== 'undefined') {
    window.addEventListener('storage', e => {
      if (e.key === storeKey(projectUid())) picks.value = readPicks(projectUid())
    })
  }
  function setShown(vn: string, popType: string, pops: readonly RunPop[], shown: readonly string[]) {
    const uid = projectUid()
    const next = withShownRuns(picks.value, vn, popType, pops, shown)
    picks.value = next
    if (uid) profileStorage.setItem(storeKey(uid), JSON.stringify(next))
  }
  return { picks, setShown }
}
