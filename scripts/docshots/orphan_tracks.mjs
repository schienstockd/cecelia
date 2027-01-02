// A ribbon shot whose tracks nothing can draw: the viewer's ribbon switch is on either way, so capture.mjs
// asks the app. Apart from it so it is tested without an app.

/** The problem with drawing `imageUid`'s cell-track ribbons, or null: tracks whose population is gone
 *  (`orphanTracks`, GET /api/viewer/pop-types), or no answer to say. */
export async function orphanTracksProblem(page, projectUid, imageUid) {
  const got = await page.evaluate(async q => {
    const res = await fetch(`/api/viewer/pop-types?${new URLSearchParams(q)}`)
    return res.json().catch(() => ({}))
  }, { projectUid, imageUid })
  if (!Array.isArray(got.orphanTracks)) return `viewer: can't tell whether the cell-track ribbons draw (${got.error ?? 'no answer'})`
  if (!got.orphanTracks.length) return null
  const names = got.orphanTracks.map(o => `${o.valueName} ${o.path ?? '(unknown population)'}`).join(', ')
  return `viewer: cell-track ribbons not drawn, their populations are gone: ${names}. Run \`pixi run doc-fixture\` to relink them`
}
