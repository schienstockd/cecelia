// Which posters are out: one that shows a feature no release has yet waits for it (`Poster.from`).
// Pure. The site asks with the latest published release, the release zip with the version being released.

import type { Poster } from './shell.ts'

/** Major, minor, patch, then the prerelease's parts; null when it is not a version. */
function parse(v: string): { core: number[]; pre: (string | number)[] } | null {
  const m = v.trim().match(/^v?(\d+)\.(\d+)\.(\d+)(?:-([0-9A-Za-z.-]+))?(?:\+[0-9A-Za-z.-]+)?$/i)
  if (!m) return null
  // `rc10` counts as `rc.10`, so it comes after `rc9`: the update check's rule (api/src/update_api.jl → _parse_ver)
  const pre = (m[4] ?? '').replace(/^([A-Za-z]+)(\d+)/, '$1.$2').split('.').filter(Boolean).map(x => (/^\d+$/.test(x) ? +x : x))
  return { core: [+m[1], +m[2], +m[3]], pre }
}

/** Below 0 when `a` comes before `b`, 0 when they are the same, above 0 after; null when either is not a
 *  version. Precedence as in semver.org §11: a prerelease comes before its release. */
export function compareVersions(a: string, b: string): number | null {
  const x = parse(a), y = parse(b)
  if (!x || !y) return null
  for (let i = 0; i < 3; i++) if (x.core[i] !== y.core[i]) return x.core[i] - y.core[i]
  if (!x.pre.length || !y.pre.length) return y.pre.length - x.pre.length
  for (let i = 0; i < Math.min(x.pre.length, y.pre.length); i++) {
    const p = x.pre[i], q = y.pre[i]
    if (p === q) continue
    if (typeof p === 'number' && typeof q === 'number') return p - q
    if (typeof p !== typeof q) return typeof p === 'number' ? -1 : 1
    return p < q ? -1 : 1
  }
  return x.pre.length - y.pre.length
}

/** The posters version `release` may show. A poster with a `from` stays out when either version cannot be read. */
export function postersOut(posters: Poster[], release: string): Poster[] {
  return posters.filter(p => {
    if (p.from === undefined) return true
    const c = compareVersions(p.from, release)
    return c !== null && c <= 0
  })
}
