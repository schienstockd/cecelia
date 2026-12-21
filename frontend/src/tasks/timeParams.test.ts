// Time params in the form (docs/MODULES.md → Time params). Expected values come from the definitions:
// `interval` = whole intervals in the window, `missed` = frames between two detections (n − 1),
// `points` = detections spanned (n + 1) — the same table app/test/suite/time_params.jl pins in Julia.
import { describe, it, expect } from 'vitest'
import type { ParamDef, TaskDef } from './types'
import { framesIn, timeParamFrames, runSeconds, autoTimeScale, heldFrames, framesKeysOf, framesReadback } from './timeParams'
import { withStoredValue, resolveInitialParams, flattenParams } from './paramValues'
import { umSliderRange } from './umRange'
import { timeFramesAdvisory, paramAdvisor } from './paramAdvisors'

const secs = (s: number) => ({ timeIncrement: s, timeIncrementUnit: 's' })
const mins = (m: number) => ({ timeIncrement: m, timeIncrementUnit: 'min' })

const p = (over: Partial<ParamDef> = {}): ParamDef =>
  ({ key: 'gap', label: 'Gap (min)', type: 'float', unit: 'min', default: 1, ...over }) as ParamDef

describe('framesIn', () => {
  it('counts whole intervals, rounding down', () => {
    expect(framesIn(1, 15)).toBe(4)       // 60 s / 15 s
    expect(framesIn(0.99, 15)).toBe(3)    // 59.4 s holds 3 whole intervals
    expect(framesIn(10, 120)).toBe(5)
  })
  it('is exact at a whole multiple despite float noise', () => {
    expect(framesIn(0.7, 6)).toBe(7)      // 0.7*60/6 = 6.999… in floats
  })
  it('is 0 for no interval or no duration', () => {
    expect(framesIn(1, 0)).toBe(0)
    expect(framesIn(0, 15)).toBe(0)
    expect(framesIn(-1, 15)).toBe(0)
  })
})

describe('timeParamFrames', () => {
  it('reads by timeAs', () => {
    expect(timeParamFrames(p({ timeAs: 'interval' }), 1, 15).frames).toBe(4)
    expect(timeParamFrames(p({ timeAs: 'missed' }), 1, 15).frames).toBe(3)
    expect(timeParamFrames(p({ timeAs: 'points' }), 1, 15).frames).toBe(5)
    expect(timeParamFrames(p({ timeAs: 'points' }), 10, 120).frames).toBe(6)
  })
  it('holds to minFrames, then maxFrames, and says which applied', () => {
    expect(timeParamFrames(p({ timeAs: 'missed', minFrames: 1 }), 0.1, 15))
      .toEqual({ frames: 1, floored: true, capped: false })
    expect(timeParamFrames(p({ timeAs: 'missed', maxFrames: 10 }), 10, 15))
      .toEqual({ frames: 10, floored: false, capped: true })
    expect(timeParamFrames(p({ timeAs: 'missed', minFrames: 1, maxFrames: 10 }), 1, 15))
      .toEqual({ frames: 3, floored: false, capped: false })
  })
})

describe('runSeconds', () => {
  it('reads an image as img_physical_sizes runs it', () => {
    expect(runSeconds(secs(15))).toBe(15)
    expect(runSeconds(mins(2))).toBe(120)
    expect(runSeconds({})).toBe(60)                                       // none recorded: 1 min/frame
    expect(runSeconds({ timeIncrement: 15 })).toBe(15)                    // no unit: seconds
    expect(runSeconds({ timeIncrement: 15, timeIncrementUnit: 'frame' })).toBe(15)  // unknown unit: seconds
    expect(runSeconds({ timeIncrement: 0, timeIncrementUnit: 's' })).toBe(0)
  })
})

describe('autoTimeScale', () => {
  it('is the coarsest interval over 15 s, snapped to 1-2-5', () => {
    expect(autoTimeScale([secs(15)])).toBe(1)
    expect(autoTimeScale([secs(15), mins(2)])).toBe(10)  // 120/15 = 8 → nearest on a log scale is 10
    expect(autoTimeScale([secs(30)])).toBe(2)
    expect(autoTimeScale([secs(3)])).toBe(0.2)
  })
  it('is 1 with no interval', () => {
    expect(autoTimeScale([])).toBe(1)
    expect(autoTimeScale(undefined)).toBe(1)
  })
})

describe('umSliderRange for a minutes param', () => {
  it('scales the span by the factor passed', () => {
    const r = umSliderRange(p({ min: 0, max: 5, step: 0.25 }), 10)
    expect(r.max).toBe(50)
  })
  it('leaves an unitless param alone', () => {
    const r = umSliderRange(p({ unit: undefined, min: 0, max: 5 }), 10)
    expect(r.max).toBe(5)
  })
})

describe('heldFrames', () => {
  const def = {
    params: [
      p({ key: 'maxGapMin', timeAs: 'missed', framesKey: 'maxLost' }),
      { key: 'adv', type: 'section', params: [p({ key: 'timeThreshMin', timeAs: 'interval', framesKey: 'timeThresh' })] },
    ],
  } as unknown as TaskDef

  it('collects old frame values flat, from flat or under their section', () => {
    expect(heldFrames(def, { maxLost: 3, adv: { timeThresh: 5 }, other: 1 })).toEqual({ maxLost: 3, timeThresh: 5 })
  })
  it('reads flat first, as _flatten_sections lifts a section entry only where none is flat', () => {
    expect(heldFrames(def, { timeThresh: 4, adv: { timeThresh: 5 } })).toEqual({ timeThresh: 4 })
  })
  it('the form keeps them and the run gets them as stored', () => {
    const form = resolveInitialParams(def, undefined, { maxLost: 3 })!
    expect(form.maxLost).toBe(3)
    expect(flattenParams(def, form).maxLost).toBe(3)
  })
})

describe('withStoredValue drops the old frames key on an edit', () => {
  it('flat', () => {
    expect(withStoredValue(p({ key: 'maxGapMin', framesKey: 'maxLost' }), 'maxGapMin', 2, { maxLost: 3 }))
      .toEqual({ maxGapMin: 2 })
  })
  it('section children, only the one edited', () => {
    const sec = { key: 'adv', type: 'section', params: [
      p({ key: 't', framesKey: 'timeThresh' }), p({ key: 'g', framesKey: 'maxLost' })] } as unknown as ParamDef
    expect(withStoredValue(sec, 'adv', { t: 1, g: 1 }, { adv: { t: 1.25, g: 1 }, timeThresh: 5, maxLost: 3 }))
      .toEqual({ adv: { t: 1, g: 1 }, maxLost: 3 })
  })
})

describe('timeFramesAdvisory', () => {
  const param = { key: 'maxGapMin', unit: 'min', timeAs: 'missed' as const, maxFrames: 10, framesKey: 'maxLost' }

  it('reads back frames at one interval', async () => {
    const a = timeFramesAdvisory(1, param, { images: [secs(15)], values: {} })
    expect(a?.message).toBe('≈ 3 frames at 15 s/frame')
  })
  it('gives a range across intervals and flags the cap', async () => {
    const a = timeFramesAdvisory(5, param, { images: [secs(15), mins(2)], values: {} })
    // 5 min: 20 intervals @15 s → 19 missed → capped 10; 2.5 intervals @2 min → 1 missed
    expect(a?.message).toBe('≈ 1–10 frames across 15 s–2 min/frame (capped)')
  })
  it('warns with the frames the run uses: rounded half to even, capped', () => {
    const at = (v: number) => timeFramesAdvisory(1, param, { images: [secs(15)], values: { maxLost: v } })?.message
    expect(at(2.5)).toBe('Runs as 2 frames, saved before minutes')
    expect(at(3.5)).toBe('Runs as 4 frames, saved before minutes')
    expect(at(12)).toBe('Runs as 10 frames, saved before minutes (capped)')
  })
  it('warns when an old frames value still runs', () => {
    const a = timeFramesAdvisory(1, param, { images: [secs(15)], values: { maxLost: 4 } })
    expect(a).toMatchObject({ severity: 'warn', message: 'Runs as 4 frames, saved before minutes' })
  })
  it('says nothing with no image', () => {
    expect(timeFramesAdvisory(1, param, { images: [], values: {} })).toBeNull()
  })
  it('is the advisor for every min param', () => {
    expect(paramAdvisor({ key: 'anything', unit: 'min' })).toBeDefined()
  })
})

describe('framesKeysOf', () => {
  it('a section retires only the changed children', () => {
    const sec = { key: 'adv', type: 'section', params: [
      p({ key: 't', framesKey: 'timeThresh' }), p({ key: 'g', framesKey: 'maxLost' })] } as unknown as ParamDef
    expect(framesKeysOf(sec, { t: 1, g: 1 }, { t: 2, g: 1 })).toEqual(['timeThresh'])
    expect(framesKeysOf(p({ framesKey: 'maxLost' }))).toEqual(['maxLost'])
    expect(framesKeysOf(undefined)).toEqual([])
  })
})

describe('framesReadback', () => {
  it('one row per distinct interval, ascending', () => {
    expect(framesReadback({ timeAs: 'interval' }, 1, [secs(30), secs(15), secs(30)]).map(r => [r.secs, r.frames]))
      .toEqual([[15, 4], [30, 2]])
  })
  it('an image with no interval reads back at the runner\'s 1 min/frame', () => {
    expect(framesReadback({ timeAs: 'interval' }, 5, [secs(15), {}]).map(r => [r.secs, r.frames]))
      .toEqual([[15, 20], [60, 5]])
  })
})
