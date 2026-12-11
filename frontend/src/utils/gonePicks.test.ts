import { describe, it, expect } from 'vitest'
import { gonePick } from './gonePicks'

describe('gonePick', () => {
  const cols = ['live.track.speed', 'live.track.duration']
  it('a saved pick the loaded columns lack is gone', () => {
    expect(gonePick('live.track.straightness', cols, true)).toBe('live.track.straightness')
  })
  it('a saved pick that is there, or nothing saved, is not', () => {
    expect(gonePick('live.track.speed', cols, true)).toBeNull()
    expect(gonePick(undefined, cols, true)).toBeNull()
    expect(gonePick('', cols, true)).toBeNull()
  })
  it('before the columns are known nothing is gone', () => {
    expect(gonePick('live.track.straightness', [], false)).toBeNull()
  })
})
