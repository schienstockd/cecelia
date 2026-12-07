// RESULT-REVIEW: result-2a0784eb
// A crop, split or projection of an image joins the set carrying its source's attributes (`add_image!(…;
// attr = img.attr)`), a value the user cleared on purpose included, and records its source (`derivedFrom`
// in the image payload). The saved rule must not fill it: the crop keeps the source's blank, or it lands
// in a group its own source was left out of.
import { describe, expect, it } from 'vitest'
import { pendingFills, withRegexRule } from './attrRules'

describe('pendingFills on a derived image', () => {
  const rules = withRegexRule([], { attr: 'Mouse', source: 'name', regex: '^M(\\d)' }, ['a'])

  it('keeps the blank a crop carried from its source', () => {
    const images = [
      { uid: 'a', name: 'M12a-WT.oir', attr: { Mouse: '' } },          // cleared on purpose
      { uid: 'c', name: 'M12a-WT.oir_crop', attr: { Mouse: '' }, derivedFrom: 'a' },   // its crop, new to the rule
    ]
    expect(pendingFills(rules, images).writes).toEqual({})
  })

  it('still fills a fresh import, which has no attributes yet', () => {
    expect(pendingFills(rules, [{ uid: 'n', name: 'M3b-WT.oir', attr: {} }]).writes).toEqual({ Mouse: { n: '3' } })
  })
})
