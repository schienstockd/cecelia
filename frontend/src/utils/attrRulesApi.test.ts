import { beforeEach, describe, expect, it, vi } from 'vitest'

// the routes, echoed: what was sent is what was stored
const calls: { url: string; body: any }[] = []
let onAttrSet: (() => void) | null = null
vi.mock('./api', () => ({
  postJson: vi.fn(async (url: string, body: any) => {
    calls.push({ url, body })
    return { attrRules: body.rules }
  }),
}))
vi.mock('./imageAttrApi', () => ({
  setImageAttr: vi.fn(async (_p: string, _a: string, values: Record<string, string>) => { onAttrSet?.(); return values }),
}))

import { fillFromRules } from './attrRulesApi'
import { renameRuleAttr, withRegexRule, type AttrRule } from './attrRules'

const MOUSE = { attr: 'Mouse', source: 'name' as const, regex: '^M(\\d)' }
const GENO = { attr: 'Genotype', source: 'name' as const, regex: '-(WT|MERTK)' }

function liveSet(rules: AttrRule[]) {
  const set = {
    uid: 's1',
    attrRules: rules,
    images: [{ uid: 'a', name: 'M1a-WT.oir', attr: { Mouse: '1', Genotype: 'WT' } as Record<string, string> },
             { uid: 'n', name: 'M2b-MERTK.oir', attr: {} as Record<string, string> }],
  }
  const store = {
    setAttrValues: (attr: string, values: Record<string, string>) => {
      for (const i of set.images) if (i.uid in values) i.attr[attr] = values[i.uid]
    },
    setSetAttrRules: (_uid: string, r: AttrRule[]) => { set.attrRules = r },
  }
  return { set, store }
}

beforeEach(() => { calls.length = 0; onAttrSet = null })

describe('fillFromRules', () => {
  it('fills a new image and saves the rules with it seen', async () => {
    const { set, store } = liveSet(withRegexRule(withRegexRule([], MOUSE, ['a']), GENO, ['a']))
    expect(await fillFromRules('p', set, store)).toEqual({ Mouse: 1, Genotype: 1 })
    expect(set.images[1].attr).toEqual({ Mouse: '2', Genotype: 'MERTK' })
    expect(set.attrRules.every(r => r.seen.includes('n'))).toBe(true)
  })

  it('a rule the user changes while it runs is neither written from nor saved over', async () => {
    const { set, store } = liveSet(withRegexRule(withRegexRule([], MOUSE, ['a']), GENO, ['a']))
    // the first write (Mouse) awaits; meanwhile the user applies a corrected Genotype regex
    onAttrSet = () => {
      onAttrSet = null
      set.attrRules = withRegexRule(set.attrRules, { ...GENO, regex: '-(WT|KO)' }, ['a', 'n'])
    }
    expect(await fillFromRules('p', set, store)).toEqual({ Mouse: 1 })
    expect(set.images[1].attr.Genotype).toBeUndefined()
    const saved = calls.at(-1)!.body.rules as AttrRule[]
    expect(saved.find(r => r.kind === 'regex' && r.attr === 'Genotype')).toMatchObject({ regex: '-(WT|KO)' })
  })

  it('a rule renamed while it runs leaves the image unseen, so the next fill gives it the value', async () => {
    const { set, store } = liveSet(withRegexRule(withRegexRule([], GENO, ['a']), MOUSE, ['a']))
    onAttrSet = () => {   // after Genotype is written, before Mouse: the user renames Mouse → Animal
      onAttrSet = null
      set.attrRules = renameRuleAttr(set.attrRules, 'Mouse', 'Animal')
    }
    expect(await fillFromRules('p', set, store)).toEqual({ Genotype: 1 })
    const animal = set.attrRules.find(r => r.kind === 'regex' && r.attr === 'Animal')!
    expect(animal.seen).not.toContain('n')
    expect(await fillFromRules('p', set, store)).toEqual({ Animal: 1 })
    expect(set.images[1].attr.Animal).toBe('2')
  })

  it('nothing new, nothing sent', async () => {
    const { set, store } = liveSet(withRegexRule([], MOUSE, ['a', 'n']))
    expect(await fillFromRules('p', set, store)).toEqual({})
    expect(calls).toEqual([])
  })
})
