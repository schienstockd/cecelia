// Types for gates.mjs, so its test (type-checked by vue-tsc) can import it.
import type { FixtureGate } from '../../user-docs/shots/spec.ts'
type Api = (url: string, body?: Record<string, unknown>) => Promise<{ ok: boolean; body: Record<string, unknown> }>
export function gatePath(g: FixtureGate): string
/** True when the population was added, false when it was there and now has `g`'s shape. */
export function addGate(api: Api, projectUid: string, imageUid: string, g: FixtureGate, srcImageDir: string): Promise<boolean>
