// scripts/maturity_sweep.mjs itself, on a run log holding both kinds of check. No PATH: it must not reach
// the real `gh`. (.mjs: the frontend's TypeScript has no node types.) The logic: maturitySweep.test.ts.
import { execFileSync } from 'node:child_process'
import { chmodSync, mkdirSync, mkdtempSync, rmSync, writeFileSync } from 'node:fs'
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
    expect(out).not.toContain('methods audits') // no Python on PATH: the section is left out
  } finally {
    rmSync(dir, { recursive: true, force: true })
  }
}, 30_000)

// a stand-in `python3` (a shell script, so not on Windows), printing what it was asked to run
it.skipIf(process.platform === 'win32')('prints the stale methods audits after the table', () => {
  const dir = mkdtempSync(join(tmpdir(), 'sweep-'))
  try {
    const python = join(dir, 'python3')
    writeFileSync(python, '#!/bin/sh\necho "ran ${1##*/}: 1 of 4 stale"\n')
    chmodSync(python, 0o755)
    const out = execFileSync(process.execPath, [join(process.cwd(), '..', 'scripts', 'maturity_sweep.mjs'), join(dir, 'none')],
                             { encoding: 'utf8', env: { ...process.env, PATH: dir } })
    expect(out.trimEnd().endsWith('### Stale methods audits\n\nran methods_audit_stale.py: 1 of 4 stale')).toBe(true)
  } finally {
    rmSync(dir, { recursive: true, force: true })
  }
}, 30_000)
