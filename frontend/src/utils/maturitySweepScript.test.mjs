// scripts/maturity_sweep.mjs itself, on a run log holding both kinds of check. No PATH: it must not reach
// the real `gh`. (.mjs: the frontend's TypeScript has no node types.) The logic: maturitySweep.test.ts.
import { execFileSync } from 'node:child_process'
import { mkdirSync, mkdtempSync, rmSync, writeFileSync } from 'node:fs'
import { tmpdir } from 'node:os'
import { join } from 'node:path'
import { expect, it } from 'vitest'

it('a user\'s own tick (`userChecked`) is no maturity evidence', () => {
  const dir = mkdtempSync(join(tmpdir(), 'sweep-'))
  try {
    const img = join(dir, 'proj', '1', 'img')
    mkdirSync(img, { recursive: true })
    const by = { by: 'P', at: '2026-12-04T11:05:00' }
    writeFileSync(join(img, 'runlog.json'), JSON.stringify([
      { fun: 'behaviour.motif_discovery', ceceliaVersion: '0.2.14', handChecked: by },
      { fun: 'cleanupImages.driftCorrect', ceceliaVersion: '0.2.14', userChecked: by }]))
    const out = execFileSync(process.execPath, [join(process.cwd(), '..', 'scripts', 'maturity_sweep.mjs'), dir],
                             { encoding: 'utf8', env: { ...process.env, PATH: '' } })
    expect(out).toContain('1 hand check(s)')
    expect(out).toContain('reports not read')
  } finally {
    rmSync(dir, { recursive: true, force: true })
  }
}, 30_000)
