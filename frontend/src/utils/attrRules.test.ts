import { describe, expect, it } from 'vitest'
import {
  describeRule, fillBlanks, pendingFills, renameRuleAttr, ruleFor, ruleValues, withoutAttr, withRegexRule, withTableRule,
  type AttrRule, type RuleImage,
} from './attrRules'
import { parseTable } from './attrTable'

// names like the intravital set that asked for this: mouse, genotype and location in the file name
const img = (uid: string, name: string, attr: Record<string, string> = {}, extra: Partial<RuleImage> = {}): RuleImage =>
  ({ uid, name, attr, oriPath: `/data/20260716/${name}`, ...extra })

const MOUSE = { attr: 'Mouse', source: 'name' as const, regex: '^M(\\d)' }

describe('saving a rule', () => {
  it('a regex rule replaces the one before for that attribute; every image of the set is seen', () => {
    let rules = withRegexRule([], { ...MOUSE, regex: 'x' }, ['a'])
    rules = withRegexRule(rules, MOUSE, ['a', 'b'])
    expect(rules).toHaveLength(1)
    expect(rules[0]).toMatchObject({ kind: 'regex', attr: 'Mouse', regex: '^M(\\d)', seen: ['a', 'b'] })
  })

  it('a table rule takes its attributes off other rules; a table keeps the columns it still gives', () => {
    const t = parseTable('name,Genotype,Mouse\nM2b-WT.oir,WT,2')!
    let rules = withRegexRule([], MOUSE, ['a'])
    rules = withTableRule(rules, { table: t, key: { column: 0, kind: 'name' }, columns: [{ column: 1, attr: 'Genotype' }, { column: 2, attr: 'Mouse' }] }, ['a'])
    expect(rules.map(r => r.kind)).toEqual(['table'])          // the regex for Mouse went
    rules = withRegexRule(rules, MOUSE, ['a'])
    expect(ruleFor(rules, 'Genotype')?.kind).toBe('table')
    expect(ruleFor(rules, 'Mouse')?.kind).toBe('regex')
    expect(withoutAttr(rules, 'Genotype').map(r => r.kind)).toEqual(['regex'])   // table had nothing left
  })

  it('a rename moves the rule with the attribute', () => {
    const rules = renameRuleAttr(withRegexRule([], MOUSE, []), 'Mouse', 'Animal')
    expect(ruleFor(rules, 'Animal')).not.toBeNull()
    expect(ruleFor(rules, 'Mouse')).toBeNull()
  })
})

describe('pendingFills: images that join the set later', () => {
  const rules: AttrRule[] = withRegexRule([], MOUSE, ['a'])

  it('fills a blank attribute on an image the rule has not seen, and sees it', () => {
    const images = [img('a', 'M1a-WT.oir', { Mouse: '1' }), img('b', 'M2b-WT.oir')]
    const f = pendingFills(rules, images)
    expect(f.writes).toEqual({ Mouse: { b: '2' } })
    expect(f.changed).toBe(true)
    expect(f.rules[0].seen.sort()).toEqual(['a', 'b'])
    expect(pendingFills(f.rules, images).changed).toBe(false)   // once only
  })

  it('never overwrites a value, and never refills a seen image left blank', () => {
    const images = [img('a', 'M1a-WT.oir', { Mouse: '' }), img('b', 'M2b-WT.oir', { Mouse: '9' })]
    const f = pendingFills(rules, images)
    expect(f.writes).toEqual({})
    expect(f.rules[0].seen.sort()).toEqual(['a', 'b'])   // b is seen now, with its own value kept
  })

  it('waits for an image still converting', () => {
    const f = pendingFills(rules, [img('a', 'M1a.oir'), img('c', 'M3c.oir', {}, { status: 'converting' })])
    expect(f.writes).toEqual({})
    expect(f.changed).toBe(false)
  })

  it('an image moved out of the set leaves seen, so it is new again when it comes back', () => {
    const f = pendingFills(rules, [img('z', 'M4.oir', { Mouse: '4' })])
    expect(f.rules[0].seen).toEqual(['z'])
  })

  it('no rules, nothing to do', () => {
    expect(pendingFills(undefined, [img('a', 'M1.oir')])).toEqual({ writes: {}, rules: [], changed: false, fresh: [] })
  })

  it('a path rule reads the original path', () => {
    const r = withRegexRule([], { attr: 'Date', source: 'path', regex: '/(\\d{8})/' }, [])
    expect(pendingFills(r, [img('a', 'M1.oir')]).writes).toEqual({ Date: { a: '20260716' } })
  })
})

describe('table rules', () => {
  const t = parseTable('Image,Genotype\nM1a-WT,WT\nM2c-MERTK,MERTK\nM2c-MERTK,KO\n')!
  const rule = withTableRule([], { table: t, key: { column: 0, kind: 'name' }, columns: [{ column: 1, attr: 'Genotype' }] }, ['a'])[0]

  it('a row names its image as on apply: without the extension, first row wins', () => {
    const images = [img('a', 'M1a-WT.oir', { Genotype: 'WT' }), img('b', 'M2c-MERTK.oir')]
    expect(ruleValues(rule, [images[1]], images)).toEqual({ Genotype: { b: 'MERTK' } })
    expect(pendingFills([rule], images).writes).toEqual({ Genotype: { b: 'MERTK' } })
  })

  it('a key matching two images fills neither', () => {
    const images = [img('b', 'M2c-MERTK.oir'), img('c', 'M2c-MERTK.oir')]
    expect(ruleValues(rule, images, images)).toEqual({})
  })

  it('an image with no row stays blank', () => {
    expect(pendingFills([rule], [img('d', 'M9.oir')]).writes).toEqual({})
  })
})

describe('fillBlanks: the explicit fill', () => {
  it('fills every blank image, seen or not, and keeps values', () => {
    const rule = withRegexRule([], MOUSE, ['a', 'b', 'c'])[0]
    const images = [img('a', 'M1.oir', { Mouse: '' }), img('b', 'M2.oir', { Mouse: '7' }), img('c', 'M3.oir')]
    expect(fillBlanks(rule, 'Mouse', images)).toEqual({ a: '1', c: '3' })
  })
})

describe('describeRule', () => {
  it('names the source and the pattern, or the table', () => {
    expect(describeRule(withRegexRule([], MOUSE, [])[0])).toBe('From name: ^M(\\d)')
    const t = parseTable('Image,G\nx,1\ny,2')!
    expect(describeRule(withTableRule([], { table: t, key: { column: 0, kind: 'name' }, columns: [{ column: 1, attr: 'G' }] }, [])[0]))
      .toBe('From a table · 2 rows · by Name')
  })
})
