// RESULT-REVIEW: result-dc4fe597
// An image moved in from another set where the attribute's column was created but never given a value
// (`attr/create` seeds "" on every image of that set; "" is the canonical unset). It is not derived from
// anything, so its blank is no decision of the user's: the rule fills it.
import { describe, expect, it } from 'vitest'
import { pendingFills, withRegexRule } from './attrRules'

describe('pendingFills on an image moved into the set', () => {
  it('fills a blank the image brought from the set it came from', () => {
    const rules = withRegexRule([], { attr: 'Mouse', source: 'name', regex: '^M(\\d)' }, ['a'])
    const images = [
      { uid: 'a', name: 'M1a-WT.oir', attr: { Mouse: '1' } },
      { uid: 'm', name: 'M2b-WT.oir', attr: { Mouse: '' } },   // moved in, column created over there
    ]
    const f = pendingFills(rules, images)
    expect(f.writes).toEqual({ Mouse: { m: '2' } })
    expect(f.rules[0].seen.sort()).toEqual(['a', 'm'])
  })
})
