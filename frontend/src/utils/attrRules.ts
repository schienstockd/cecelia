// How a set's image attributes are derived, kept so images that join the set later get the same values.
//
// A rule is saved each time attributes are written by one: the Metadata page's "Extract via regex",
// "From a table", and the design dialog's rules and table. Stored on the set (`meta.attr_rules`, `POST
// /api/sets/attr-rules`, `set_attr_rules!`); the backend keeps the shape opaque, so this file owns it.
//
// `seen` lists the set's images when the rule was applied, and those filled since. An image not in it
// joined the set later: its blank attributes are filled once (`pendingFills`), then it is seen. So a
// value cleared on purpose is not filled again — on the image, or on a crop or copy of it, which
// carries the blank (`fillable`) — and a value already there is never overwritten. "Fill blanks"
// (`fillBlanks`) is the explicit form: every blank image of the set, seen or not.
import { ruleValue, type RegexRule } from './experimentDesign'
import { imagesForKey, KEY_KIND_LABEL, type AttrColumn, type ParsedTable, type TableImage, type TableKey } from './attrTable'

/** The design dialog's regex rule, kept on the set. */
export interface RegexAttrRule extends RegexRule {
  kind: 'regex'
  seen: string[]
}

export interface TableAttrRule {
  kind: 'table'
  /** the table as parsed when it was applied */
  header: string[]
  rows: string[][]
  key: TableKey
  /** which column writes which attribute */
  columns: AttrColumn[]
  seen: string[]
}

export type AttrRule = RegexAttrRule | TableAttrRule

/** The image fields a rule reads: name and original path for a regex or key, uid, and the values. */
export type RuleImage = TableImage & { status?: string; derivedFrom?: string | null }

/** The attributes `rule` gives. */
export const ruleAttrs = (rule: AttrRule): string[] =>
  rule.kind === 'regex' ? [rule.attr] : rule.columns.map(c => c.attr)

/** The rule that gives `attr`, or null. */
export function ruleFor(rules: readonly AttrRule[] | null | undefined, attr: string): AttrRule | null {
  return (rules ?? []).find(r => ruleAttrs(r).includes(attr)) ?? null
}

/** `rules` without `attr`: a regex rule for it goes, a table rule keeps its other columns. */
export function withoutAttr(rules: readonly AttrRule[] | null | undefined, attr: string): AttrRule[] {
  const out: AttrRule[] = []
  for (const r of rules ?? []) {
    if (r.kind === 'regex') { if (r.attr !== attr) out.push(r); continue }
    const columns = r.columns.filter(c => c.attr !== attr)
    if (columns.length) out.push(columns.length === r.columns.length ? r : { ...r, columns })
  }
  return out
}

/** `rules` with `attr` renamed to `to`. */
export function renameRuleAttr(rules: readonly AttrRule[] | null | undefined, from: string, to: string): AttrRule[] {
  return (rules ?? []).map(r => r.kind === 'regex'
    ? (r.attr === from ? { ...r, attr: to } : r)
    : { ...r, columns: r.columns.map(c => (c.attr === from ? { ...c, attr: to } : c)) })
}

/** `rules` with a regex rule for `attr`, replacing whatever gave it before. `setUids` = the set's images
 *  now, all seen: applied to a selection, the rest were left out on purpose, and only images that join
 *  later are new to it. */
export function withRegexRule(rules: readonly AttrRule[] | null | undefined,
                              rule: RegexRule, setUids: readonly string[]): AttrRule[] {
  return [...withoutAttr(rules, rule.attr),
          { kind: 'regex', attr: rule.attr, source: rule.source, regex: rule.regex,
            ...(rule.spec ? { spec: rule.spec } : {}), seen: [...setUids] }]
}

/** `rules` with a table rule, replacing whatever gave its attributes before; `setUids` as `withRegexRule`. */
export function withTableRule(rules: readonly AttrRule[] | null | undefined,
                              plan: { table: ParsedTable; key: TableKey; columns: AttrColumn[] },
                              setUids: readonly string[]): AttrRule[] {
  let out = [...(rules ?? [])]
  for (const c of plan.columns) out = withoutAttr(out, c.attr)
  if (!plan.columns.length) return out
  return [...out, { kind: 'table', header: [...plan.table.header], rows: plan.table.rows.map(r => [...r]),
                    key: { ...plan.key }, columns: plan.columns.map(c => ({ ...c })), seen: [...setUids] }]
}

/** What `rule` gives each of `targets` (attr → uid → value, blanks left out). A table row names its
 *  image among all of `images`, as when it was applied: a key matching two images gives neither. */
export function ruleValues(rule: AttrRule, targets: readonly RuleImage[], images: readonly RuleImage[]):
    Record<string, Record<string, string>> {
  const out: Record<string, Record<string, string>> = {}
  const put = (attr: string, uid: string, v: string) => { if (v.trim()) (out[attr] ??= {})[uid] = v.trim() }
  if (rule.kind === 'regex') {
    for (const img of targets) put(rule.attr, img.uid, ruleValue({ uid: img.uid, name: img.name, oriPath: img.oriPath }, rule))
    return out
  }
  const want = new Set(targets.map(i => i.uid))
  const done = new Set<string>()
  for (const row of rule.rows) {
    const hits = imagesForKey(row[rule.key.column] ?? '', rule.key.kind, images)
    if (hits.length !== 1 || !want.has(hits[0].uid) || done.has(hits[0].uid)) continue
    done.add(hits[0].uid)   // the first row for an image, as on apply
    for (const c of rule.columns) put(c.attr, hits[0].uid, row[c.column] ?? '')
  }
  return out
}

const blank = (img: RuleImage, attr: string) => !(img.attr?.[attr] ?? '').trim()
const lacks = (img: RuleImage, attr: string) => !Object.prototype.hasOwnProperty.call(img.attr ?? {}, attr)
/** May a rule fill `attr` on an image new to it? A blank one, yes; but an image made from another (a
 *  crop, copy or projection, `derivedFrom`) carries its source's attributes, so a blank it carried was
 *  the source's, maybe cleared on purpose, and only an attribute it never had is filled. */
export const fillable = (img: RuleImage, attr: string) => (img.derivedFrom ? lacks(img, attr) : blank(img, attr))
// an image still being registered or converted: filled once it has settled
const settled = (img: RuleImage) => img.status !== 'pending' && img.status !== 'converting'

export interface RuleFills {
  /** attr → uid → value to write */
  writes: Record<string, Record<string, string>>
  /** the rules with `seen` updated: to save when `changed` */
  rules: AttrRule[]
  changed: boolean
  /** the images new to some rule, now seen */
  fresh: string[]
}

/**
 * What the saved rules give the images new to them: each settled image a rule has not seen gets its
 * blank attributes filled (`fillable`), and is seen from then on. A value already there is kept. `seen`
 * is pruned to the set's images, so an image moved out and back is new again.
 */
export function pendingFills(rules: readonly AttrRule[] | null | undefined, images: readonly RuleImage[]): RuleFills {
  const writes: RuleFills['writes'] = {}
  const inSet = new Set(images.map(i => i.uid))
  let changed = false
  const freshAll = new Set<string>()
  const out = (rules ?? []).map(rule => {
    const seen = new Set(rule.seen.filter(u => inSet.has(u)))
    if (seen.size !== rule.seen.length) changed = true
    const fresh = images.filter(i => !seen.has(i.uid) && settled(i))
    if (!fresh.length) return seen.size === rule.seen.length ? rule : { ...rule, seen: [...seen] }
    changed = true
    for (const [attr, byUid] of Object.entries(ruleValues(rule, fresh, images)))
      for (const [uid, v] of Object.entries(byUid)) {
        const img = fresh.find(i => i.uid === uid)!
        if (fillable(img, attr) && !(writes[attr]?.[uid])) (writes[attr] ??= {})[uid] = v
      }
    for (const i of fresh) { seen.add(i.uid); freshAll.add(i.uid) }
    return { ...rule, seen: [...seen] }
  })
  return { writes, rules: out, changed, fresh: [...freshAll] }
}

/** What `rule` gives every image of the set whose `attr` is blank, seen or not ("Fill blanks"). */
export function fillBlanks(rule: AttrRule, attr: string, images: readonly RuleImage[]): Record<string, string> {
  const targets = images.filter(i => blank(i, attr) && settled(i))
  return ruleValues(rule, targets, images)[attr] ?? {}
}

/** `rule` with `uids` marked seen. */
export const markSeen = (rule: AttrRule, uids: readonly string[]): AttrRule =>
  ({ ...rule, seen: [...new Set([...rule.seen, ...uids])] })

/** One line for how `rule` gives its attributes, e.g. "From name: ^M(\d+)" or "From a table · 12 rows · by Name". */
export function describeRule(rule: AttrRule): string {
  if (rule.kind === 'regex') return `From ${rule.source}: ${rule.regex}`
  return `From a table · ${rule.rows.length} rows · by ${KEY_KIND_LABEL[rule.key.kind]}`
}
