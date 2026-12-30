// A chain opened while the task definitions could not be loaded is filled in once they are.
import { describe, expect, it } from 'vitest'
import cellpose from '../../../app/src/tasks/segment/cellpose.json'
import type { TaskDef } from '../tasks/types'
import { stepSpecData, withStepSpec } from './chainStepSpec'

const def = cellpose as unknown as TaskDef
const defFor = (fn: string) => (fn === def.fun_name ? def : undefined)
const stored = { fn: 'segment.cellpose', params: { outputValueName: 'Tcells' }, resource_pool: '' }

describe('a stored step and its task definition', () => {
  it('fills in a step applied without one, keeping what the file stored and the rest of its data', () => {
    const bare = { scope: 'image', ...stored, ...stepSpecData(undefined, stored) }
    expect(bare).toMatchObject({ label: 'cellpose', params: { outputValueName: 'Tcells' }, specMissing: true })
    const filled = withStepSpec(bare, defFor)
    expect(filled).toMatchObject({ scope: 'image', label: 'Cellpose segmentation', resource_pool: 'gpu', specMissing: false })
    expect(filled.params.outputValueName).toBe('Tcells')
    expect(Object.keys(filled.params).length).toBeGreaterThan(1)
  })

  it('leaves a step alone when it had one, or when there still is none', () => {
    const full = { ...stored, ...stepSpecData(def, stored), resource_pool: '' }     // the user chose "from task"
    expect(withStepSpec(full, defFor)).toBe(full)
    const bare = { ...stored, ...stepSpecData(undefined, stored) }
    expect(withStepSpec(bare, () => undefined)).toBe(bare)
  })
})
