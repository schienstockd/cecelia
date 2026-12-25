// The release sweep's maturity table (docs/RELEASING.md step 4): every feature's tier, checklist, and
// the newest hand check recorded on a run of it, with what that suggests. Paste the output into the
// release PR; the maintainer decides each row there.
//
//   node scripts/maturity_sweep.mjs <projects dir> [<projects dir> …] [--cut <version being released>]
//
// The projects dirs are where your checked runs live (the dev dir's `projects/`, an installed app's).
// The Reports column comes from GitHub through `gh` ("Something wrong?" issues naming the feature).
// The logic is `frontend/src/utils/maturitySweep.ts` (tested); this bundles it with the frontend's
// rolldown so the records are read from source, then feeds it the task specs and the run logs.
import { readFileSync, readdirSync, existsSync, statSync } from 'node:fs'
import { join, dirname } from 'node:path'
import { fileURLToPath } from 'node:url'
import { createRequire } from 'node:module'
import { execFileSync } from 'node:child_process'

const ROOT = join(dirname(fileURLToPath(import.meta.url)), '..')
const dirs = process.argv.slice(2).filter((a, i, all) => a !== '--cut' && all[i - 1] !== '--cut')
if (!dirs.length) {
  console.error('usage: node scripts/maturity_sweep.mjs <projects dir> [<projects dir> …] [--cut <version>]')
  process.exit(2)
}

const { build } = createRequire(join(ROOT, 'frontend', 'package.json'))('rolldown')
const out = await build({ input: join(ROOT, 'frontend/src/utils/maturitySweep.ts'), platform: 'node',
                          write: false, output: { format: 'esm' }, logLevel: 'warn' })
const sweep = await import('data:text/javascript;base64,' + Buffer.from(out.output[0].code).toString('base64'))

// the release tags, so "releases behind" counts a new minor as one step (none outside a git checkout)
const releases = (() => { try { return execFileSync('git', ['tag', '--list', 'v*'], { cwd: ROOT, encoding: 'utf8' }).split('\n').filter(Boolean) } catch { return [] } })()
// The sweep runs before the version bump (RELEASING step 4 before 5), so Project.toml still names the
// last release; when that is already tagged, count up to the release being cut (`--cut 0.2.15`, else
// the next patch), so a check made on the last release reads as one release old.
const toml = readFileSync(join(ROOT, 'app/Project.toml'), 'utf8').match(/^version\s*=\s*"([^"]+)"/m)?.[1] ?? ''
const cutArg = process.argv.indexOf('--cut')
const nextPatch = v => v.replace(/^(\d+\.\d+\.)(\d+).*$/, (_, a, b) => a + (Number(b) + 1))
const current = cutArg > 0 ? process.argv[cutArg + 1]
  : releases.some(t => t.replace(/^v/, '') === toml) ? nextPatch(toml) : toml
// no tags (a shallow clone, no git): leave the list empty so releasesBehind falls back to patch steps
if (releases.length && !releases.includes(`v${current}`)) releases.push(`v${current}`)

const files = (dir, test) => readdirSync(dir).flatMap(n => {
  const p = join(dir, n)
  return statSync(p).isDirectory() ? files(p, test) : test(n) ? [p] : []
})
const tasks = files(join(ROOT, 'app/src/tasks'), n => n.endsWith('.json')).flatMap(p => {
  try {
    const s = JSON.parse(readFileSync(p, 'utf8'))
    return s && typeof s.fun_name === 'string'
      ? [{ fun_name: s.fun_name, label: s.label, comingSoon: s.comingSoon, composite: s.composite }] : []
  } catch { return [] }
})

const readJson = p => { try { return JSON.parse(readFileSync(p, 'utf8')) } catch { return null } }
const readJsonl = p => existsSync(p)
  ? readFileSync(p, 'utf8').split('\n').flatMap(l => { try { return l.trim() ? [JSON.parse(l)] : [] } catch { return [] } })
  : []

const checks = []
for (const root of dirs) {
  for (const proj of existsSync(root) ? readdirSync(root) : []) {
    const imgs = join(root, proj, '1')
    if (!existsSync(imgs) || !statSync(imgs).isDirectory()) continue
    for (const uid of readdirSync(imgs)) {
      const dir = join(imgs, uid)
      const entries = [...readJsonl(join(dir, 'runlog.archive.jsonl')), ...(readJson(join(dir, 'runlog.json')) ?? [])]
      const hits = entries.filter(e => e && e.handChecked)
      if (!hits.length) continue
      const name = readJson(join(dir, 'ccid.json'))?.name ?? uid
      for (const e of hits) {
        checks.push({ fun: String(e.fun ?? ''), by: String(e.handChecked.by ?? ''), at: String(e.handChecked.at ?? ''),
                      version: String(e.ceceliaVersion ?? ''), project: proj, image: String(name) })
      }
    }
  }
}

// "Something wrong?" reports (`problemReportUrl`): issues whose body names a feature. Read through the
// maintainer's own `gh`; without it the Reports column is empty and the footer says so.
const reports = (() => {
  try {
    const out = execFileSync('gh', ['issue', 'list', '--state', 'all', '--limit', '1000', '--search', '"Feature:" in:body',
                                    '--json', 'number,state,createdAt,body'], { cwd: ROOT, encoding: 'utf8' })
    return JSON.parse(out).flatMap(i => {
      const feature = sweep.reportFeature(i.body ?? '')
      return feature ? [{ number: i.number, feature, open: i.state === 'OPEN', createdAt: i.createdAt }] : []
    })
  } catch { return null }
})()

const rows = sweep.sweepRows(tasks, checks, current, releases, reports ?? [])
console.log(sweep.sweepMarkdown(rows))
const stray = sweep.unmatchedReports(rows, reports ?? [])
if (stray.length) console.log(`\nReports naming no feature in the table (renamed or exempt): ${stray.map(n => `#${n}`).join(' ')}`)
console.log(`\n_${checks.length} hand check(s) in ${dirs.join(', ')} · ` +
  `${reports ? `${reports.length} report(s)` : 'reports not read (gh unavailable)'} · Cecelia ${current}_`)

// The steps whose Methods text was audited against code that has changed since. Same bargain as `gh`:
// when Python can't run the script, the section is left out.
for (const python of ['python3', 'python']) {
  try {
    const stale = execFileSync(python, [join(ROOT, 'scripts/methods_audit_stale.py')],
                               { cwd: ROOT, encoding: 'utf8', stdio: ['ignore', 'pipe', 'ignore'] })
    console.log(`\n### Stale methods audits\n\n${stale.trim()}`)
    break
  } catch { /* not on PATH, or too old for the script: try the next name */ }
}
