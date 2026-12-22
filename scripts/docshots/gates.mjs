// The gates a doc fixture recreates on its copy (`FixtureGate`, user-docs/shots/spec.ts), through the app's
// own routes. `api(url, body?)` → `{ok, body}`. Used by fixture.mjs; apart from it so it is tested without an app.

import { readFileSync } from 'node:fs'
import { join } from 'node:path'

const readJson = p => JSON.parse(readFileSync(p, 'utf8'))

/** "2.8k" → 2800: plotmeta's tick labels are raw values, abbreviated. */
const tickValue = s => { const m = String(s).trim().match(/^(-?[\d.]+)\s*([kM]?)$/); return m ? Number(m[1]) * (m[2] === 'k' ? 1e3 : m[2] === 'M' ? 1e6 : 1) : NaN }

/** A raw value's position on a plotted axis, between the two ticks around it (geometric between
 *  positive ticks: logicle is log-like there). The plot's own ticks, so no transform is re-derived. */
function axisPos(raw, ticks, extent, end) {
  if (raw === null) return extent[end === 'min' ? 0 : 1]
  const t = ticks.map(k => ({ pos: k.pos, v: tickValue(k.label) })).filter(k => Number.isFinite(k.v)).sort((a, b) => a.v - b.v)
  for (let i = 0; i < t.length - 1; i++) {
    const a = t[i], b = t[i + 1]
    if (raw < a.v || raw > b.v) continue
    const f = a.v > 0 ? Math.log(raw / a.v) / Math.log(b.v / a.v) : (raw - a.v) / (b.v - a.v)
    return a.pos + f * (b.pos - a.pos)
  }
  throw new Error(`value ${raw} is outside the axis ticks ${t.map(k => k.v).join(', ')}`)
}

/** The source image's own population `g.name` (top level), as its gating file stores it. */
function sourcePop(srcImageDir, g) {
  const file = join(srcImageDir, 'gating', `${g.segmentation ?? 'cells'}${g.popType && g.popType !== 'flow' ? `__${g.popType}` : ''}.json`)
  // under its `parent` path (the source's own tree), at the root when none
  let pops = readJson(file).populations ?? []
  for (const step of (g.parent ?? '').split('/').filter(Boolean)) pops = pops.find(p => p.name === step)?.children ?? []
  const pop = pops.find(p => p.name === g.name)
  if (!pop) throw new Error(`source ${file} has no population "${g.parent ?? ''}/${g.name}"`)
  return pop
}

/** A fixture gate's population path on the copy (`/qc/OTI`). */
export const gatePath = g => `${g.parent ?? ''}/${g.name}`

/** Gate `g`'s shape, as pop/add takes it: `{gate}`, `{boolean}` or `{filter}`. A box is placed by its
 *  channels' names, as the plot lists them; a `fromSource` one is `source`'s, as stored. */
async function shapeOf(api, q, g, source) {
  if (source) return source.gate ? { gate: source.gate } : source.boolean ? { boolean: source.boolean } : { filter: source.filter }
  const ch = (await api(`/api/gating/channels?${q}`)).body
  const col = name => {
    const i = (ch.channelNames ?? []).indexOf(name)
    if (i < 0 || !ch.channels?.[i]) throw new Error(`no gateable column for channel "${name}" (has ${(ch.channelNames ?? []).join(', ')})`)
    return ch.channels[i]
  }
  const x = col(g.x), y = col(g.y)
  const m = (await api(`/api/gating/plotmeta?${q}&x=${x}&y=${y}&pop=root&xt=logicle&yt=logicle`)).body
  if (!m.xTicks) throw new Error(`plotmeta for ${g.x} × ${g.y}: ${JSON.stringify(m).slice(0, 160)}`)
  return { gate: { kind: 'rectangle', x_channel: x, y_channel: y, x_transform: m.xSpec, y_transform: m.ySpec,
    x_min: axisPos(g.xRange[0], m.xTicks, m.xExtent, 'min'), x_max: axisPos(g.xRange[1], m.xTicks, m.xExtent, 'max'),
    y_min: axisPos(g.yRange[0], m.yTicks, m.yExtent, 'min'), y_max: axisPos(g.yRange[1], m.yTicks, m.yExtent, 'max') } }
}

/** Recreate gate `g` as a person's gate (the population manager's own route). A population of that name
 *  already there takes `g`'s shape and colour, so a changed recipe needs no fresh copy; then false. A
 *  `parent` path puts it under a gate listed before it. */
export async function addGate(api, projectUid, imageUid, g, srcImageDir) {
  const valueName = g.segmentation ?? 'cells', popType = g.popType ?? 'flow'
  const q = `projectUid=${projectUid}&imageUid=${imageUid}&valueName=${valueName}&popType=${popType}`
  const post = async (route, body) => {
    const r = await api(`/api/gating/pop/${route}`, { projectUid, imageUid, valueName, popType, ...body })
    if (!r.ok) throw new Error(`gate ${valueName}${gatePath(g)}: ${r.body.error ?? JSON.stringify(r.body).slice(0, 160)}`)
  }
  const tree = (await api(`/api/gating/pop-tree?${q}`)).body.tree
  // the parent's populations (docs/API.md's `{name,gate,filter,children}` is each node below the root's)
  let level = tree?.populations ?? []
  for (const step of (g.parent ?? '').split('/').filter(Boolean)) level = level.find(c => c.name === step)?.children ?? []
  const have = level.find(c => c.name === g.name), source = g.fromSource ? sourcePop(srcImageDir, g) : null
  const shape = await shapeOf(api, q, g, source)
  if (!have) {
    await post('add', { name: g.name, parent: g.parent ?? 'root', ...shape, ...(source ? { colour: g.colour ?? source.colour, show: source.show ?? true } : {}) })
    return true
  }
  const [kind] = Object.keys(shape), path = gatePath(g)
  if (!have[kind]) throw new Error(`${valueName}${path} is on the copy, but not as a ${kind}: delete it there, then rerun`)
  if (kind === 'gate') await post('set-gate', { path, ...shape })
  // pop/update changes only the filter keys it is sent: a single filter must clear an old list of conditions
  else await post('update', { path, ...(kind === 'filter' ? { filter: { conditions: null, ...shape.filter } } : shape) })
  if (g.colour) await post('update', { path, colour: g.colour })
  return false
}
