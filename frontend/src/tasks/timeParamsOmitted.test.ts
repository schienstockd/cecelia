// RESULT-REVIEW: result-1cf671ee
import { describe, it, expect } from 'vitest'
import { OLD_DEFAULT, oldFrameValue } from './timeParams'
import { paramAdvisor, timeFramesAdvisory, umValueOrDefault } from './paramAdvisors'
import { clampParamsToSpec, topLevelDefaults, withStoredValue } from './paramValues'
import type { ParamDef, TaskDef } from './types'

// A chain node saved in frames left its µm radius and Advanced time threshold out. The server writes
// them down as `OLD_DEFAULT`; loading the node on the whiteboard merges today's defaults under it, and
// that must not turn them into minutes.
const speed = { key: 'maxSpeed', type: 'float', unit: 'um/min', default: 80, framesKey: 'maxSearchRadius', framesDefault: 20 } as ParamDef
const thresh = { key: 'timeThreshMin', type: 'float', unit: 'min', default: 1.25, framesKey: 'timeThresh', framesDefault: 5 } as ParamDef
const gap = { key: 'maxGapMin', type: 'float', unit: 'min', default: 1, framesKey: 'maxLost', framesDefault: 3 } as ParamDef
const min = { key: 'minSearchRadius', type: 'float', unit: 'um', min: 0.5, step: 0.5, default: 5 } as ParamDef
const params = [speed, gap, { key: 'advanced', type: 'section', params: [min, thresh] }] as ParamDef[]
const def = { params } as unknown as TaskDef
const served = { maxLost: 3, maxSearchRadius: OLD_DEFAULT, timeThresh: OLD_DEFAULT }
const loaded = clampParamsToSpec(def, { ...topLevelDefaults(def), ...served })
const px = (um: number) => [{ uid: 'a', timeIncrement: 2, timeIncrementUnit: 'min',
                              physicalSizeX: um, physicalSizeY: um, physicalSizeUnit: 'micrometer' }] as never

describe('a chain saved in frames, opened and edited on the whiteboard', () => {
  it('still holds every old setting after the load', () => {
    expect(loaded).toMatchObject(served)
  })
  it('an edit of one setting leaves the others in frames', () => {
    const edited = withStoredValue(gap, 'maxGapMin', 4, loaded)
    expect(edited).toMatchObject({ maxGapMin: 4, maxSearchRadius: OLD_DEFAULT, timeThresh: OLD_DEFAULT })
    expect(edited).not.toHaveProperty('maxLost')
  })
  it('says what runs: the old default, the radius at the image scale', () => {
    expect(oldFrameValue(speed, loaded, 1)).toBe(20)
    expect(oldFrameValue(speed, loaded, 0.1)).toBe(2)
    expect(oldFrameValue(speed, {}, 1)).toBeUndefined()
    expect(timeFramesAdvisory(1.25, thresh, { values: loaded })?.message).toBe('Runs as 5 frames, saved before minutes')
  })
  it('reads the minimum radius a node left out at the default the run fills', async () => {
    expect(umValueOrDefault('minSearchRadius', { values: {}, params, images: px(0.33) })).toBe(5)
    expect(umValueOrDefault('minSearchRadius', { values: {}, params, images: px(0.041) })).toBe(0.5)
    expect(umValueOrDefault('minSearchRadius', { values: { advanced: { minSearchRadius: 3 } }, params })).toBe(3)
    const a = await paramAdvisor(speed)?.advise(1, { values: {}, params, images: px(0.33) }, speed)
    expect(a?.message).toBe('≈ 5 µm/frame at 2 min/frame (raised to the minimum)')
  })
})
