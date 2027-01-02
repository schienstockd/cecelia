// Types for orphan_tracks.mjs, so its test (type-checked by vue-tsc) can import it.
type Query = { projectUid: string; imageUid: string }
interface Page { evaluate(fn: (q: Query) => Promise<unknown>, arg: Query): Promise<unknown> }
export function orphanTracksProblem(page: Page, projectUid: string, imageUid: string): Promise<string | null>
