// RESULT-REVIEW: result-da3e6866
// Also covers result-3cc16fc2 — an edge limit saved flat, then edited in its new section, must run edited.
// A chain node saved before a param moved into a section holds it flat (`maxInside: 200`). The run lifts a
// section's entries only where no flat value exists (`_flatten_sections`, app/src/tasks/task/sections.jl),
// so the chain editor must show the flat value in the section and, on an edit, drop the flat copy.
import { describe, it, expect } from 'vitest'
import spec from '../../../app/src/tasks/spatialAnalysis/proximityProfile.json'
import { storedValueFor, withStoredValue } from '../tasks/paramValues'
import type { ParamDef, ParamValues } from '../tasks/types'

const params = spec.params as ParamDef[]
const section = params.find(p => p.type === 'section' && (p.params ?? []).some(c => c.key === 'maxInside'))!

// app/src/tasks/task/sections.jl `_flatten_sections`: a section entry never overwrites a flat key
function runParams(stored: ParamValues): ParamValues {
  const out: ParamValues = { ...stored }
  for (const p of params.filter(x => x.type === 'section')) {
    const v = out[p.key] as ParamValues | undefined
    if (!v || typeof v !== 'object') continue
    for (const [k, x] of Object.entries(v)) if (!(k in out)) out[k] = x
    delete out[p.key]
  }
  return out
}

describe('a param saved flat, edited in its section', () => {
  const saved: ParamValues = { distanceSource: 'regionEdge', edgeName: 'tissue', maxInside: 200, maxOutside: 50,
                               bandWidth: 30, nBands: 5 }

  it('the section shows the saved values', () => {
    expect(storedValueFor(section, saved)).toEqual({ maxInside: 200, maxOutside: 50 })
  })

  it('the run uses the edit, and keeps the untouched sibling', () => {
    const shown = storedValueFor(section, saved) as ParamValues
    const after = withStoredValue(section, section.key, { ...shown, maxInside: 100 }, saved)
    const run = runParams(after)
    expect(run.maxInside).toBe(100)
    expect(run.maxOutside).toBe(50)
  })

  it('a flat value written after an edit (an edge prefill) is what shows and survives the next edit', () => {
    const edited = withStoredValue(section, section.key, { maxInside: 100, maxOutside: 50 }, saved)
    const prefilled: ParamValues = { ...edited, maxOutside: 80 }
    expect(storedValueFor(section, prefilled)).toEqual({ maxInside: 100, maxOutside: 80 })
    const again = withStoredValue(section, section.key,
                                  { ...(storedValueFor(section, prefilled) as ParamValues), maxInside: 120 }, prefilled)
    expect(runParams(again)).toMatchObject({ maxInside: 120, maxOutside: 80 })
  })

  it('params saved flat before Region edge stay top-level, read as saved', () => {
    for (const k of ['proximitySuffix', 'structurePops', 'pops', 'referencePops', 'bandWidth', 'nBands']) {
      expect(params.some(p => p.key === k), `${k} top-level`).toBe(true)
    }
  })
})
