import { describe, it, expect } from 'vitest'

// A click whose outcome isn't visible where it was clicked (it refused, it failed, or it changed images
// that aren't on screen) says so with `useAnnounce` — log line AND toast — never the log rail alone,
// where the click looks like it did nothing (docs/UI.md → *Toast notifications*). These are the
// messages of such clicks; each must reach `announce`/`notify`, not a bare `log.warn`/`log.error`.
const SOURCES = import.meta.glob('/src/**/*.vue', { query: '?raw', import: 'default', eager: true }) as Record<string, string>

const CASES: Array<[string, RegExp]> = [
  ['/src/components/PhysicalSizeDialog.vue', /No values to copy yet\./],
  ['/src/components/PhysicalSizeDialog.vue', /Select at least one other image first\./],
  ['/src/components/PhysicalSizeDialog.vue', /No other selected images are flagged\./],
  ['/src/components/PhysicalSizeDialog.vue', /Copied to \$\{uids\.length\}/],
  ['/src/components/PhysicalSizeDialog.vue', /Filled \$\{targets\.length\}/],
  ['/src/modules/metadata/MetadataPanel.vue', /already exists\./],
  ['/src/modules/metadata/MetadataPanel.vue', /Invalid regular expression\./],
  ['/src/modules/metadata/MetadataPanel.vue', /Create at least one attribute before assigning group sequences\./],
]

/** The line of `text` carrying `msg`. */
const lineOf = (text: string, msg: RegExp) => text.split('\n').find(l => msg.test(l)) ?? ''

describe('foreground refusals and outcomes reach the screen', () => {
  it.each(CASES)('%s: %s goes through announce', (path, msg) => {
    const line = lineOf(SOURCES[path], msg)
    expect(line, `${path}: ${msg}`).not.toBe('')
    expect(line).toMatch(/\b(announce|notify)\(/)
    expect(line).not.toMatch(/\blog\.(warn|info|error)\(/)
  })

  it("PhysicalSizeDialog's failures (Apply, Copy, Fill) are announced, not only logged", () => {
    const text = SOURCES['/src/components/PhysicalSizeDialog.vue']
    expect(text).not.toMatch(/\blog\.error\(/)
    expect(text.match(/notify\('error'/g)?.length).toBe(3)
  })
})
