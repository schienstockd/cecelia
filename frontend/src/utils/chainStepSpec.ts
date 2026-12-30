// What a stored chain step takes from its task spec when it is put on the canvas (ChainModule.vue).
import type { TaskDef } from '../tasks/types'
import { clampParamsToSpec, topLevelDefaults } from '../tasks/paramValues'

export interface StoredStep { fn: string; params?: Record<string, unknown>; resource_pool?: string }
export interface StepSpecData {
  manual: boolean
  params: Record<string, unknown>
  resource_pool: string
  label: string
  /** No definition was there to read: `withStepSpec` fills the step in once one is. */
  specMissing: boolean
}

export function stepSpecData(def: TaskDef | undefined, step: StoredStep): StepSpecData {
  // Saved params over the task-def defaults, so nodes created before a param was added (or with empty
  // params) still get sensible defaults rather than running with nothing.
  // µm params left out: the server scales them to each image (`topLevelDefaults`)
  const params = { ...(def ? topLevelDefaults(def) : {}), ...step.params } as Record<string, unknown>
  return {
    manual: !!def?.manual,            // a step the run waits at (docs/SCHEDULER.md → Manual steps)
    // Clamped: a stored value outside a since-tightened min/max would fail validation on every run.
    params: def ? clampParamsToSpec(def, params as Parameters<typeof clampParamsToSpec>[1]) : params,
    // '' is a REAL value meaning "inherit from the task spec" (chain.jl ChainNode) — every chain in
    // a project stores '' unless the user overrode it. Do NOT invent a pool name here: one the server
    // doesn't have matches no option, so the config select renders BLANK.
    resource_pool: step.resource_pool || def?.resource_pool || '',
    label: def?.label ?? step.fn.split('.').pop() ?? step.fn,
    specMissing: !def,
  }
}

/** A canvas step's data, filled in if it was applied before its definition was there and that has since
 *  arrived. Any other step comes back as the same object, so a value the user set is never touched. */
export function withStepSpec<T extends StoredStep & { specMissing?: boolean }>(
  data: T, defFor: (fn: string) => TaskDef | undefined,
): T {
  const def = data.specMissing ? defFor(data.fn) : undefined
  return def ? { ...data, ...stepSpecData(def, data) } : data
}
