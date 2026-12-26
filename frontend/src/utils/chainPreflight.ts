// What a chain run will hit on each image, before it starts (`POST /api/chains/preflight`,
// app/src/tasks/chain/preflight.jl). The whiteboard's Run asks first and shows these grouped per image.

export interface PreflightProblem {
  imageUid: string; nodeId: string; fn: string; level: 'fail' | 'warn'; message: string
}

/** Problems grouped per image, images with a failure first, then by name. */
export function groupByImage(problems: readonly PreflightProblem[], nameOf: (uid: string) => string = u => u) {
  const by = new Map<string, PreflightProblem[]>()
  for (const p of problems) (by.get(p.imageUid) ?? by.set(p.imageUid, []).get(p.imageUid)!).push(p)
  return [...by.entries()]
    .map(([uid, ps]) => ({ uid, name: nameOf(uid), problems: ps, fails: ps.some(p => p.level === 'fail') }))
    .sort((a, b) => Number(b.fails) - Number(a.fails) || a.name.localeCompare(b.name))
}

/** A past run as `GET /api/chains/run` answers it: its frozen steps, what each ran with (overrides applied;
 *  null on a run from before that was recorded) and each image's step states. */
export interface PastChainRun {
  nodes: readonly { id: string; fn: string; params?: Record<string, unknown>; scope?: string }[]
  nodeParams?: Record<string, Record<string, unknown>> | null
  imageStates: Record<string, Record<string, string>>
}

/** The steps of a past chain run that will run `again`, as runs to check (`confirmTrackEdits`). */
export function chainRunsToCheck(
  projectUid: string, run: PastChainRun, again: (nodeId: string, status: string, imageUid: string) => boolean,
) {
  return run.nodes.map(n => ({
    funName: n.fn, params: run.nodeParams?.[n.id] ?? n.params ?? {}, projectUid,
    imageUids: Object.entries(run.imageStates).filter(([uid, st]) => again(n.id, st[n.id] ?? '', uid)).map(([uid]) => uid),
  })).filter(r => r.imageUids.length)
}

const ENDED = new Set(['done', 'failed', 'cancelled', 'skipped'])

/** What continuing the parked steps `nodeIds` of a live run lets go on, for `chainRunsToCheck`. An image
 *  runs its steps one at a time, on any branch, so its parked step holds back all it has left. With a set
 *  step still to run, that step holds back every other image too, so all of them count. That can name an
 *  image that is held by something else; one left out would lose its edits unasked. */
export function continuedSteps(run: PastChainRun, nodeIds: readonly string[], imageUid?: string) {
  const states = Object.values(run.imageStates)
  const everyImage = run.nodes.some(n => n.scope === 'set' && states.some(st => !ENDED.has(st[n.id] ?? '')))
  return (nodeId: string, status: string, uid: string) => !ENDED.has(status) && !nodeIds.includes(nodeId)
    && (everyImage || (imageUid ? uid === imageUid : nodeIds.some(id => run.imageStates[uid]?.[id] === 'waiting')))
}
