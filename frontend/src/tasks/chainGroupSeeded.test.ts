// RESULT-REVIEW: result-804cc41f
// A second coastal pass added in a chain node starts from its `entryDefaults` seed. None of its µm
// values may be pinned at the editor's scale: still at what that position starts with, every one is
// left to the server, which fills them per image from the same seed (`_fill_entry_um_defaults`).
import { describe, it, expect } from 'vitest'
import { withoutEntryUmDefaults, newEntryDefaults } from './paramValues'
import { isUmParam } from './umRange'
import coastal from '../../../app/src/tasks/segment/coastal.json'
import type { ParamDef, ParamValues } from './types'

const MODELS = (coastal as unknown as { params: ParamDef[] }).params.find(p => p.key === 'models')!
const UM = (MODELS.params ?? []).flatMap(p => p.type === 'section' ? (p.params ?? []) : [p])
  .filter(isUmParam).map(p => p.key)

describe('an added, seeded chain group entry stores no µm value', () => {
  for (const scale of [0.1, 1]) {
    it(`at ×${scale}`, () => {
      const first = newEntryDefaults(MODELS, 0, undefined, scale)
      const group = { 0: { model: first.model }, 1: newEntryDefaults(MODELS, 1, first, scale) }
      const out = withoutEntryUmDefaults(MODELS, group, scale, undefined) as Record<string, ParamValues>
      expect(UM.filter(k => k in out['1'])).toEqual([])
      expect(out['1'].affinityThreshold).toBe(group[1].affinityThreshold)   // not a length: kept
    })
  }
})
