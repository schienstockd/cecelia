// A card sheet in a real browser: a card render is a server-side image render. A newer request (a
// reshuffle, a recolour) aborts the older render instead of letting it run on, and closing the panel
// stops it too.
import { afterEach, describe, expect, it, vi } from 'vitest'
import { h, reactive } from 'vue'
import { createMemoryHistory, createRouter } from 'vue-router'
import CardsPanelInner from './CardsPanelInner.vue'
import type { CardFamily } from './cardsPanel'
import { mountInto, unmountAll } from '../../test/browser/mount'
import { slowServer, until } from '../../test/browser/slowServer'

afterEach(() => vi.unstubAllGlobals())

const family: CardFamily = {
  id: 'motif', title: 'Cards', endpoint: '/api/test/cards', emptyNoRoot: 'Pick an image',
  requireShownPops: false, requireSuffix: false,
  buildRequestBody: ctx => ({ projectUid: ctx.projectUid, rootUid: ctx.rootUid, valueName: ctx.valueName }),
}

function mount(state: { valueName?: string }) {
  const router = createRouter({ history: createMemoryHistory(), routes: [{ path: '/:p(.*)*', component: { render: () => null } }] })
  mountInto({ render: () => h('div', { style: 'width:500px;height:400px' }, [h(CardsPanelInner, {
    projectUid: 'p', imageUids: ['img1'], state, family, valueName: state.valueName })]) }, app => app.use(router))
}

describe('CardsPanelInner load', () => {
  it('a newer request aborts the older render', async () => {
    const reqs = slowServer(['/api/test/cards'])
    const state = reactive<{ valueName?: string }>({ valueName: 'a' })
    mount(state)
    await until(() => reqs.length === 1)
    state.valueName = 'b'
    await until(() => reqs.length === 2)
    expect(reqs[0]!.signal?.aborted).toBe(true)
    expect(reqs[1]!.signal?.aborted).toBe(false)
  })

  it('closing the panel stops its render', async () => {
    const reqs = slowServer(['/api/test/cards'])
    mount(reactive({ valueName: 'a' }))
    await until(() => reqs.length === 1)
    unmountAll()
    expect(reqs[0]!.signal?.aborted).toBe(true)
  })
})
