// "Where it lands" in a real browser: the preview renders images on the server in batches. Closing the
// dialog aborts the batch in flight and asks for no more.
import { afterEach, describe, expect, it, vi } from 'vitest'
import { h } from 'vue'
import RulePreviewDialog from './RulePreviewDialog.vue'
import { mountInto, unmountAll } from '../../test/browser/mount'
import { slowServer, until } from '../../test/browser/slowServer'

afterEach(() => vi.unstubAllGlobals())

describe('RulePreviewDialog', () => {
  it('closing the dialog stops the batch in flight', async () => {
    const reqs = slowServer(['/api/gating/rule-preview'])
    mountInto({ render: () => h(RulePreviewDialog, {
      projectUid: 'p', setUid: 's', sourceUid: 'img1', valueName: 'v', path: '/A', plotQuery: 'x=a&y=b' }) })
    await until(() => reqs.length === 1)
    expect(reqs[0]!.params.get('targets')).toBe('img1')
    unmountAll()
    expect(reqs[0]!.signal?.aborted).toBe(true)
  })
})
