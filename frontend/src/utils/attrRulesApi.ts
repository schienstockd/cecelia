// Saving a set's attribute rules (`POST /api/sets/attr-rules`) and filling the images new to them.
// The rules themselves: `utils/attrRules.ts`.
import { postJson } from './api'
import { setImageAttr } from './imageAttrApi'
import { fillable, markSeen, pendingFills, ruleFor, type AttrRule, type RuleImage } from './attrRules'

/** Store the set's rules (`[]` clears); returns them as stored. */
export async function saveAttrRules(projectUid: string, setUid: string, rules: AttrRule[]): Promise<AttrRule[]> {
  const r = await postJson<{ attrRules?: AttrRule[] }>('/api/sets/attr-rules', { projectUid, setUid, rules })
  return r?.attrRules ?? rules
}

/** What the fill needs from the project store, so this file does not import it. */
export interface FillStore {
  setAttrValues: (attr: string, values: Record<string, string>) => void
  setSetAttrRules: (setUid: string, rules: AttrRule[]) => void
}

// a rule without its `seen` (the same rule after a fill marked images), keys sorted: the server may
// return them in another order
const canon = (v: unknown): unknown => Array.isArray(v) ? v.map(canon)
  : v && typeof v === 'object' ? Object.fromEntries(Object.keys(v).sort().map(k => [k, canon((v as Record<string, unknown>)[k])]))
  : v
const sig = (r: AttrRule | null) => (r ? JSON.stringify(canon({ ...r, seen: undefined })) : '')

/**
 * Fill the set's images that are new to its rules (`pendingFills`), then save the rules with them seen.
 * `set` is the store's live set: the user may apply, change or forget a rule while this awaits, so each
 * write is checked against it first — the attribute's rule must be the one the values came from, and the
 * image must still be fillable — and `seen` is added to the rules as they are by then, never a
 * snapshot saved over them. Returns attr → number of images filled (empty when there was nothing to do).
 */
export async function fillFromRules(projectUid: string, set: { uid: string; images: RuleImage[]; attrRules?: AttrRule[] | null },
                                    store: FillStore): Promise<Record<string, number>> {
  const before = set.attrRules ?? []
  const { writes, changed, fresh } = pendingFills(before, set.images)
  if (!changed) return {}
  const filled: Record<string, number> = {}
  for (const [attr, planned] of Object.entries(writes)) {
    if (sig(ruleFor(set.attrRules, attr)) !== sig(ruleFor(before, attr))) continue
    const values = Object.fromEntries(Object.entries(planned).filter(([uid]) => {
      const img = set.images.find(i => i.uid === uid)
      return img && fillable(img, attr)
    }))
    if (!Object.keys(values).length) continue
    store.setAttrValues(attr, await setImageAttr(projectUid, attr, values))
    filled[attr] = Object.keys(values).length
  }
  // seen: added to the rules as they are now, and only to one unchanged since the plan — a rule renamed,
  // edited or new meanwhile has not filled these images, so it stays free to on the next run
  const inSet = new Set(set.images.map(i => i.uid))
  const planned = new Set(before.map(sig))
  const latest = (set.attrRules ?? []).map(r => {
    const pruned = { ...r, seen: r.seen.filter(u => inSet.has(u)) }
    return planned.has(sig(r)) ? markSeen(pruned, fresh) : pruned
  })
  store.setSetAttrRules(set.uid, await saveAttrRules(projectUid, set.uid, latest))
  return filled
}
